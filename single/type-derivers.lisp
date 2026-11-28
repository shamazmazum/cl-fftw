(in-package :cl-fftw/single)

(sb-c:defoptimizer (fft sb-c:derive-type) ((plan array))
  (declare (ignore plan))
  (core:make-array-type
   (sb-kernel:specifier-type '(complex single-float))
   (sb-c::array-type-dimensions-or-give-up
    (sb-c::lvar-type array) nil)))

(sb-c:defoptimizer (rfft sb-c:derive-type) ((plan array))
  (declare (ignore plan))
  (core:make-array-type
   (sb-kernel:specifier-type '(complex single-float))
   (core:rfft-dimensions-for-type
    (sb-c::array-type-dimensions-or-give-up
     (sb-c::lvar-type array) nil))))

(sb-c:defoptimizer (irfft sb-c:derive-type) ((plan array))
  (declare (ignore plan))
  (core:make-array-type
   (sb-kernel:specifier-type 'single-float)
   (core:irfft-dimensions-for-type
    (sb-c::array-type-dimensions-or-give-up
     (sb-c::lvar-type array) nil))))
