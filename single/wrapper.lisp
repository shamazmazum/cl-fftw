(in-package :cl-fftw/single)

;; Copiers
(core:def-copier-to-foreign   copy-to-foreign   single-float)
(core:def-copier-from-foreign copy-from-foreign single-float)
(core:def-copier-to-foreign   copy-complex-to-foreign   (complex single-float))
(core:def-copier-from-foreign copy-complex-from-foreign (complex single-float))

(define-foreign-library libfftw3f
  (:darwin (:or "libfftw3f.dylib"))
  (:unix  (:or "libfftw3f.so.3" "libfftw3f.so"))
  (:windows (:or "libfftw3f.dll"))
  (t (:default "fftw3f")))

(use-foreign-library libfftw3f)

;; FFT
(defcfun ("fftwf_plan_dft" %%plan-fft) :pointer
  (rank       :int)
  (dimensions (:pointer :int))
  (in         :pointer)
  (out        :pointer)
  (sign       :int)
  (flags      :uint))

(defcfun ("fftwf_destroy_plan" %%destroy-plan) :void
  (plan :pointer))

(defcfun ("fftwf_execute" %execute) :void
  (plan :pointer))

(sera:-> %plan-fft (function list (member -1 +1) t t)
         (values t &optional))
(defun %plan-fft (ctx dimensions sign inptr outptr)
  (declare (optimize (speed 3)))
  (let ((rank (length dimensions)))
    (with-foreign-object (dimptr :int rank)
      (core:fill-dim-array dimptr rank dimensions)
      (let ((plan (funcall
                   ctx (lambda ()
                         (%%plan-fft rank dimptr inptr outptr sign core:+fftw-estimate+)))))
        (when (null-pointer-p plan)
          (error 'core:fftw-error :message "Cannot create FFT plan"))
        plan))))

(sera:-> %destroy-fft-plan (function fft-plan)
         (values &optional))
(defun %destroy-fft-plan (ctx plan)
  (declare (optimize (speed 3)))
  (funcall
   ctx (lambda ()
         (%%destroy-plan
          (fft-plan-obj plan))))
  (values))

(defun %with-fft-plan (dimensions sign ctx f)
  (declare (optimize (speed 3)))
  (let* ((size (reduce #'* dimensions))
         (input  (make-array size :element-type '(complex single-float)))
         (output (make-array size :element-type '(complex single-float))))
    (declare (type integer size))
    (core:with-pointers-to-vector-data ((inptr input)
                                        (outptr output))
      (let ((plan (fft-plan (%plan-fft ctx dimensions sign inptr outptr)
                            dimensions input output)))
        (unwind-protect
             (funcall f plan)
          (%destroy-fft-plan ctx plan))))))

(defmacro with-fft-plan ((plan dimensions sign &key (ctx '#'funcall)) &body body)
  "Create an FFT plan and make sure it is destroyed when control
leaves @c(body)."
  `(%with-fft-plan
    ,dimensions ,sign ,ctx
    (lambda (,plan)
      (declare (type fft-plan ,plan))
      ,@body)))

(defun fft (plan array)
  "Perform FFT transform. @c(array)'s and @c(plan)'s dimensions must
be the same."
  (declare (optimize (speed 3)))
  (unless (equalp (array-dimensions array)
                  (fft-plan-dims plan))
    (error 'core:fftw-error :message "Array and plan have different dimensions"))
  (let ((result (make-array (array-dimensions array)
                            :element-type '(complex single-float))))
    (copy-complex-to-foreign array (fft-plan-src plan))
    (%execute (fft-plan-obj plan))
    (copy-complex-from-foreign (fft-plan-dst plan) result)
    result))

(sera:-> %fft ((simple-array (complex single-float)) (member -1 +1))
         (values (simple-array (complex single-float)) &optional))
(declaim (inline %fft))
(defun %fft (array sign)
  "Perform FFT transform. This is a version of FFT without previously
created plan."
  (with-fft-plan (plan (array-dimensions array) sign)
    (fft plan array)))

;; RFFT
(defcfun ("fftwf_plan_dft_r2c" %%plan-rfft) :pointer
  (rank  :int)
  (dims  (:pointer :int))
  (in    (:pointer :float))
  (out   (:pointer :float))
  (flags :uint))

(sera:-> %plan-rfft (function list t t)
         (values t &optional))
(defun %plan-rfft (ctx dimensions inptr outptr)
  (declare (optimize (speed 3)))
  (let ((rank (length dimensions)))
    (with-foreign-object (dimptr :int rank)
      (core:fill-dim-array dimptr rank dimensions)
      (let ((plan (funcall
                   ctx (lambda ()
                         (%%plan-rfft rank dimptr inptr outptr core:+fftw-estimate+)))))
        (when (null-pointer-p plan)
          (error 'core:fftw-error :message "Cannot create RFFT plan"))
        plan))))

(sera:-> %destroy-rfft-plan (function rfft-plan)
         (values &optional))
(defun %destroy-rfft-plan (ctx plan)
  (declare (optimize (speed 3)))
  (funcall
   ctx (lambda ()
         (%%destroy-plan
          (rfft-plan-obj plan))))
  (values))

(defun %with-rfft-plan (input-dimensions ctx f)
  (declare (optimize (speed 3)))
  (let* ((output-dimensions (core:rfft-dimensions input-dimensions))
         (input-size  (reduce #'* input-dimensions))
         (output-size (reduce #'* output-dimensions))
         (input  (make-array input-size  :element-type 'single-float))
         (output (make-array output-size :element-type '(complex single-float))))
    (declare (type integer input-size output-size))
    (core:with-pointers-to-vector-data ((inptr input)
                                        (outptr output))
      (let ((plan (rfft-plan (%plan-rfft ctx input-dimensions inptr outptr)
                             input-dimensions output-dimensions input output)))
        (unwind-protect
             (funcall f plan)
          (%destroy-rfft-plan ctx plan))))))

(defmacro with-rfft-plan ((plan dimensions &key (ctx '#'funcall)) &body body)
  "Create an RFFT (real-valued input forward FFT) plan and make sure
it is destroyed when control leaves @c(body)."
  `(%with-rfft-plan
    ,dimensions ,ctx
    (lambda (,plan)
      (declare (type rfft-plan ,plan))
      ,@body)))

(defun rfft (plan array)
  "Perform RFFT (real-valued input forward FFT) transform. @c(array)'s
and @c(plan)'s dimensions must be the same."
  (declare (optimize (speed 3)))
  (unless (equalp (array-dimensions array)
                  (rfft-plan-input-dims plan))
    (error 'core:fftw-error :message "Array and plan have different dimensions"))
  (let ((result (make-array (rfft-plan-output-dims plan)
                            :element-type '(complex single-float))))
    (copy-to-foreign array (rfft-plan-src plan))
    (%execute (rfft-plan-obj plan))
    (copy-complex-from-foreign (rfft-plan-dst plan) result)
    result))

(sera:-> %rfft ((simple-array single-float))
         (values (simple-array (complex single-float)) &optional))
(declaim (inline %rfft))
(defun %rfft (array)
  "Perform RFFT (real-valued input forward FFT) transform. This is a
version of RFFT without previously created plan."
  (with-rfft-plan (plan (array-dimensions array))
    (rfft plan array)))

;; IRFFT
(defcfun ("fftwf_plan_dft_c2r" %%plan-irfft) :pointer
  (rank  :int)
  (dims  (:pointer :int))
  (in    (:pointer :float))
  (out   (:pointer :float))
  (flags :uint))

(sera:-> %plan-irfft (function list t t)
         (values t &optional))
(defun %plan-irfft (ctx dimensions inptr outptr)
  (declare (optimize (speed 3)))
  (let ((rank (length dimensions)))
    (with-foreign-object (dimptr :int rank)
      (core:fill-dim-array dimptr rank dimensions)
      (let ((plan (funcall
                   ctx (lambda ()
                         (%%plan-irfft rank dimptr inptr outptr core:+fftw-estimate+)))))
        (when (null-pointer-p plan)
          (error 'core:fftw-error :message "Cannot create IRFFT plan"))
        plan))))

(sera:-> %destroy-irfft-plan (function irfft-plan)
         (values &optional))
(defun %destroy-irfft-plan (ctx plan)
  (declare (optimize (speed 3)))
  (funcall
   ctx (lambda ()
         (%%destroy-plan
          (irfft-plan-obj plan))))
  (values))

(defun %with-irfft-plan (real-dimensions ctx f)
  (declare (optimize (speed 3)))
  (let* ((complex-dimensions (core:rfft-dimensions real-dimensions))
         (real-size    (reduce #'* real-dimensions))
         (complex-size (reduce #'* complex-dimensions))
         (input  (make-array complex-size :element-type '(complex single-float)))
         (output (make-array real-size    :element-type 'single-float)))
    (declare (type integer real-size complex-size))
    (core:with-pointers-to-vector-data ((inptr input)
                                        (outptr output))
      (let ((plan (irfft-plan (%plan-irfft ctx real-dimensions inptr outptr)
                              real-dimensions complex-dimensions input output)))
        (unwind-protect
             (funcall f plan)
          (%destroy-irfft-plan ctx plan))))))

(defmacro with-irfft-plan ((plan dimensions &key (ctx '#'funcall)) &body body)
  "Create an IRFFT (real-valued input inverse FFT) plan and make sure
it is destroyed when control leaves @c(body)."
  `(%with-irfft-plan
    ,dimensions ,ctx
    (lambda (,plan)
      (declare (type irfft-plan ,plan))
      ,@body)))

(defun irfft (plan array)
  "Perform IRFFT (real-valued input inverse FFT)
transform. @c(array)'s dimensions must be compatible with @c(plan)'s
dimensions."
  (declare (optimize (speed 3)))
  (unless (equalp (array-dimensions array)
                  (irfft-plan-complex-dims plan))
    (error 'core:fftw-error :message "Array and plan have different dimensions"))
  (let ((result (make-array (irfft-plan-real-dims plan)
                            :element-type 'single-float)))
    (copy-complex-to-foreign array (irfft-plan-src plan))
    (%execute (irfft-plan-obj plan))
    (copy-from-foreign (irfft-plan-dst plan) result)
    result))

(sera:-> %irfft ((simple-array (complex single-float)) list)
         (values (simple-array single-float) &optional))
(declaim (inline %irfft))
(defun %irfft (array dimensions)
  "Perform IRFFT (real-valued input inverse FFT) transform. This is a
version of IRFFT without previously created plan."
  (with-irfft-plan (plan dimensions)
    (irfft plan array)))

;; R2R FFT

(defcfun ("fftwf_plan_r2r" %%plan-r2r) :pointer
  (rank  :int)
  (dims  (:pointer :int))
  (in    (:pointer :float))
  (out   (:pointer :float))
  (kind  (:pointer :int))
  (flags :uint))

(sera:-> %plan-r2r (function list list t t)
         (values t &optional))
(defun %plan-r2r (ctx dimensions codes inptr outptr)
  (declare (optimize (speed 3)))
  (let ((rank (length dimensions)))
    (with-foreign-objects ((dimptr  :int rank)
                           (kindptr :int rank))
      (core:fill-dim-array dimptr  rank dimensions)
      (core:fill-dim-array kindptr rank codes)
      (let ((plan (funcall
                   ctx (lambda ()
                         (%%plan-r2r rank dimptr inptr outptr kindptr
                                     core:+fftw-estimate+)))))
        (when (null-pointer-p plan)
          (error 'core:fftw-error :message "Cannot create R2R plan"))
        plan))))

(sera:-> %destroy-r2r-plan (function r2r-plan)
         (values &optional))
(defun %destroy-r2r-plan (ctx plan)
  (declare (optimize (speed 3)))
  (funcall
   ctx (lambda ()
         (%%destroy-plan
          (r2r-plan-obj plan))))
  (values))

(defun %with-r2r-plan (dimensions type ctx f)
  (declare (optimize (speed 3)))
  (let* ((size   (reduce #'* dimensions))
         (input  (make-array size :element-type 'single-float))
         (output (make-array size :element-type 'single-float))
         (codes  (core:r2r-codes dimensions type)))
    (declare (type integer size))
    (core:with-pointers-to-vector-data ((inptr input)
                                        (outptr output))
      (let ((plan (r2r-plan (%plan-r2r ctx dimensions codes inptr outptr)
                            dimensions input output)))
        (unwind-protect
             (funcall f plan)
          (%destroy-r2r-plan ctx plan))))))

(defmacro with-r2r-plan ((plan type dimensions &key (ctx '#'funcall)) &body body)
  "Create an R2R plan (which includes type I-IV sine and cosine
transforms) and make sure it is destroyed when control leaves
@c(body)."
  `(%with-r2r-plan
    ,dimensions ,type ,ctx
    (lambda (,plan)
      (declare (type r2r-plan ,plan))
      ,@body)))

(defun r2r (plan array)
  "Perform R2R (type I-IV cosine or sine) transform. @c(array)'s and
@c(plan)'s dimensions must be the same."
  (declare (optimize (speed 3)))
  (unless (equalp (array-dimensions array)
                  (r2r-plan-dims plan))
    (error 'core:fftw-error :message "Array and plan have different dimensions"))
  (let ((result (make-array (r2r-plan-dims plan)
                            :element-type 'single-float)))
    (copy-to-foreign array (r2r-plan-src plan))
    (%execute (r2r-plan-obj plan))
    (copy-from-foreign (r2r-plan-dst plan) result)
    result))

(sera:-> %r2r ((simple-array single-float) core:r2r-type)
         (values (simple-array single-float) &optional))
(declaim (inline %r2r))
(defun %r2r (array type)
  "Perform R2R (type I-IV cosine or sine) transform. This is a version
of R2R without previously created plan."
  (with-r2r-plan (plan type (array-dimensions array))
    (r2r plan array)))
