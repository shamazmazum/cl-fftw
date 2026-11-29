(in-package :cl-fftw/core)

(defconstant +forward+  -1
  "Designates a forward Fourier transform")

(defconstant +backward+ +1
  "Designates an inverse Fourier transform")

(define-condition fftw-error (error)
  ((message :initarg       :message
            :reader        fftw-error-message
            :documentation "Error message"))
  (:report (lambda (c s)
             (format s "FFTW error: ~a"
                     (fftw-error-message c))))
  (:documentation "Signalled on FFT error like passing arrays of wrong
dimensionality."))

;; Stuff used internally by single- and double-float parts

(defmacro def-copier-to-foreign (name type)
  `(progn
     (serapeum:-> ,name ((simple-array ,type)
                         (simple-array ,type (*)))
                  (values &optional))
     (defun ,name (src dst)
       (declare (optimize (speed 3)))
       (replace dst (sb-ext:array-storage-vector src))
       (values))))

(defmacro def-copier-from-foreign (name type)
  `(progn
     (serapeum:-> ,name ((simple-array ,type (*))
                         (simple-array ,type))
                  (values &optional))
     (defun ,name (src dst)
       (declare (optimize (speed 3)))
       (replace (sb-ext:array-storage-vector dst) src)
       (values))))

(defmacro with-pointers-to-vector-data (bindings &body body)
  (reduce
   (lambda (binding acc)
     (destructuring-bind (ptr vector) binding
       `(cffi:with-pointer-to-vector-data (,ptr ,vector)
          ,acc)))
   bindings
   :from-end t
   :initial-value `(progn ,@body)))

(defconstant +fftw-estimate+ 64)

(declaim (inline fill-dim-array))
(defun fill-dim-array (dimptr rank dimensions)
  (loop for i below rank
        for d in dimensions
        do (setf (cffi:mem-aref dimptr :int i) d)))

(defun rfft-dimensions (dimensions)
  (reduce
   (lambda (dim acc)
     (cons
      (if acc dim (1+ (floor dim 2))) acc))
   dimensions
   :from-end t
   :initial-value nil))

(declaim (inline make-array-type))
(defun make-array-type (type dimensions)
  (sb-kernel:make-array-type
   dimensions
   :complexp                 nil
   :element-type             type
   :specialized-element-type type))

(declaim (inline rfft-dimensions-for-type))
(defun rfft-dimensions-for-type (dims)
  (if (atom dims) dims
      (reduce
       (lambda (dim acc)
         (cons
          (cond
            (acc dim)
            ((integerp dim)
             (1+ (floor dim 2)))
            (t dim))
          acc))
       dims
       :from-end t
       :initial-value nil)))

(declaim (inline irfft-dimensions-for-type))
(defun irfft-dimensions-for-type (dims)
  (if (atom dims) dims
      (reduce
       (lambda (dim acc)
         (cons (if acc dim '*) acc))
       dims
       :from-end t
       :initial-value nil)))

(defun with-plan-type-deriver (call)
  (let ((lvar (car (last (sb-c::combination-args call)))))
    (when lvar
      (let ((type (sb-c::lvar-fun-type lvar t t)))
        (when (sb-kernel:fun-type-p type)
          (sb-kernel:fun-type-returns type))))))

;; R2R transform

(deftype r2r-type ()
  "Type of R2R transform. Can be :R(E/O)DFT00-11 or a list of those
symbols to specify its own type for each dimension in an array."
  `(or list
       (member :redft00 :redft01 :redft10 :redft11
               :rodft00 :rodft01 :rodft10 :rodft11)))

(defconstant +redft00+ 3)
(defconstant +redft01+ 4)
(defconstant +redft10+ 5)
(defconstant +redft11+ 6)
(defconstant +rodft00+ 7)
(defconstant +rodft01+ 8)
(defconstant +rodft10+ 9)
(defconstant +rodft11+ 10)

(serapeum:-> r2r-code ((and r2r-type (not list)))
             (values unsigned-byte &optional))
(defun r2r-code (type)
  (declare (optimize (speed 3)))
  (case type
    (:redft00 +redft00+)
    (:redft01 +redft01+)
    (:redft10 +redft10+)
    (:redft11 +redft11+)
    (:rodft00 +rodft00+)
    (:rodft01 +rodft01+)
    (:rodft10 +rodft10+)
    (:rodft11 +rodft11+)))

(serapeum:-> r2r-codes (list r2r-type)
             (values list &optional))
(defun r2r-codes (dims type)
  (declare (optimize (speed 3)))
  (if (atom type)
      (let ((code (r2r-code type)))
        (loop for _ in dims collect code))
      (labels ((%go (dims types)
                 (cond
                   ((and (null dims)
                         (null types))
                    nil)
                   ((and dims types)
                    (cons (r2r-code (car types))
                          (%go (cdr dims) (cdr types))))
                   (t
                    (error 'fftw-error
                           :message "R2R types list of the wrong length")))))
        (%go dims type))))

(serapeum:-> r2r-inverse-type ((and r2r-type (not list)))
             (values (and r2r-type (not list)) &optional))
(defun r2r-inverse-type (type)
  "Return R2R transform type which is an inverse to a specified type."
  (declare (optimize (speed 3)))
  (case type
    (:redft00 :redft00)
    (:redft01 :redft10)
    (:redft10 :redft01)
    (:redft11 :redft11)
    (:rodft00 :rodft00)
    (:rodft01 :rodft10)
    (:rodft10 :rodft01)
    (:rodft11 :rodft11)))

(serapeum:-> r2r-scaling (alexandria:array-index (and r2r-type (not list)))
             (values alexandria:non-negative-fixnum &optional))
(defun r2r-scaling (dimension type)
  "Calculate scaling coefficient for R2R forward and inverse
transforms. To get true inverse, the result must be divided by this
coefficient."
  (declare (optimize (speed 3)))
  (case type
    (:redft00 (* 2 (1- dimension)))
    (:rodft00 (* 2 (1+ dimension)))
    (t        (* 2     dimension))))
