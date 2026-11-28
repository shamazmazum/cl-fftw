(defpackage cl-fftw/core
  (:use #:cl)
  (:export #:+forward+
           #:+backward+
           #:fftw-error
           #:r2r-type
           #:r2r-inverse-type
           #:r2r-scaling
           ;; Utility stuff
           #:r2r-codes
           #:+fftw-estimate+
           #:fill-dim-array
           #:rfft-dimensions
           #:make-array-type
           #:rfft-dimensions-for-type
           #:irfft-dimensions-for-type
           #:with-plan-type-deriver
           #:with-pointers-to-vector-data
           #:def-copier-to-foreign
           #:def-copier-from-foreign))
