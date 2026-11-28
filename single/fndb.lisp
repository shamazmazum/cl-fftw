(in-package :cl-fftw/single)

;; Need to define plan handles here
(sera:defconstructor fft-plan "FFT plan handle"
  (obj  t)
  (dims list)
  (src  (simple-array (complex single-float) (*)))
  (dst  (simple-array (complex single-float) (*))))

(sera:defconstructor rfft-plan "RFFT plan handle"
  (obj         t)
  (input-dims  list)
  (output-dims list)
  (src         (simple-array          single-float  (*)))
  (dst         (simple-array (complex single-float) (*))))

(sera:defconstructor irfft-plan "IRFFT plan handle"
  (obj  t)
  (real-dims    list)
  (complex-dims list)
  (src  (simple-array (complex single-float) (*)))
  (dst  (simple-array          single-float  (*))))

(sera:defconstructor r2r-plan "R2R plan handle"
  (obj  t)
  (dims list)
  (src  (simple-array single-float (*)))
  (dst  (simple-array single-float (*))))

(sb-c:defknown %with-fft-plan (list (member -1 +1) (function (fft-plan) *)) *
    (sb-c:call)
  :overwrite-fndb-silently t
  :derive-type #'core:with-plan-type-deriver)

(sb-c:defknown fft (fft-plan (simple-array (complex single-float)))
    (simple-array (complex single-float))
    (sb-c:any)
  :overwrite-fndb-silently t)

(sb-c:defknown %with-rfft-plan (list (function (rfft-plan) *)) *
    (sb-c:call)
  :overwrite-fndb-silently t
  :derive-type #'core:with-plan-type-deriver)

(sb-c:defknown rfft (rfft-plan (simple-array single-float))
    (simple-array (complex single-float))
    (sb-c:any)
  :overwrite-fndb-silently t)

(sb-c:defknown %with-irfft-plan (list (function (irfft-plan) *)) *
    (sb-c:call)
  :overwrite-fndb-silently t
  :derive-type #'core:with-plan-type-deriver)

(sb-c:defknown irfft (irfft-plan (simple-array (complex single-float)))
    (simple-array single-float)
    (sb-c:any)
  :overwrite-fndb-silently t)

(deftype r2r-type ()
  `(or list
       (member :redft00 :redft01 :redft10 :redft11
               :rodft00 :rodft01 :rodft10 :rodft11)))

(sb-c:defknown %with-r2r-plan (list r2r-type (function (r2r-plan) *)) *
    (sb-c:call)
  :overwrite-fndb-silently t
  :derive-type #'core:with-plan-type-deriver)

(sb-c:defknown r2r (r2r-plan (simple-array single-float))
    (simple-array single-float)
    (sb-c:any)
  :overwrite-fndb-silently t
  :derive-type #'sb-c::result-type-last-arg)
