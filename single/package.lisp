(defpackage cl-fftw/single
  (:use #:cl #:cffi)
  (:local-nicknames (#:sera #:serapeum)
                    (#:core #:cl-fftw/core))
  (:export #:fft-plan
           #:with-fft-plan
           #:fft #:%fft
           #:rfft-plan
           #:with-rfft-plan
           #:rfft #:%rfft
           #:irfft-plan
           #:with-irfft-plan
           #:irfft #:%irfft
           #:r2r-plan
           #:with-r2r-plan
           #:r2r #:%r2r
           #:r2r-inverse-type
           #:r2r-scaling))
