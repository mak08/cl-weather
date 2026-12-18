;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Shared interpolation of regional U/V arrays.

(in-package "CL-WEATHER")

(defun regional-interpolate-field (uv row0 column0 row-weight column-weight &optional rotate)
  (let* ((info (uv-info uv))
         (u-values (uv-u-array uv))
         (v-values (uv-v-array uv))
         (lon-points (gribinfo-lon-points info))
         (i00 (+ (* row0 lon-points) column0))
         (i01 (1+ i00))
         (i10 (+ i00 lon-points))
         (i11 (1+ i10))
         (row-complement (- 1d0 row-weight))
         (column-complement (- 1d0 column-weight))
         (w00 (* row-complement column-complement))
         (w01 (* row-complement column-weight))
         (w10 (* row-weight column-complement))
         (w11 (* row-weight column-weight))
         (sum-weight 0d0)
         (u 0d0)
         (v 0d0)
         (speed 0d0)
         (missing-value (gribinfo-missing-value info))
         (bitmap-p (= 1 (gribinfo-bitmap-present info))))
    (declare (type uv uv)
             (fixnum row0 column0 lon-points i00 i01 i10 i11)
             (double-float row-weight column-weight row-complement
                           column-complement w00 w01 w10 w11 sum-weight
                           u v speed missing-value))
    (labels ((accumulate (index weight)
               (when (and (plusp weight)
                          (or (not bitmap-p)
                              (and (/= (aref u-values index) missing-value)
                                   (/= (aref v-values index) missing-value))))
                 (let ((u-value (aref u-values index))
                       (v-value (aref v-values index)))
                   (when rotate
                     (multiple-value-setq (u-value v-value)
                       (funcall rotate index u-value v-value)))
                   (incf sum-weight weight)
                   (incf u (* weight u-value))
                   (incf v (* weight v-value))
                   (incf speed (* weight (enorm u-value v-value)))))))
      (accumulate i00 w00)
      (accumulate i01 w01)
      (accumulate i10 w10)
      (accumulate i11 w11))
    (when (plusp sum-weight)
      (values (/ u sum-weight)
              (/ v sum-weight)
              (/ speed sum-weight)
              t))))

(defun regional-interpolate-uv (fraction row0 column0 row-weight column-weight
                                fc-0 fc-1 &optional rotate)
  (multiple-value-bind (u-0 v-0 speed-0 valid-0)
      (regional-interpolate-field fc-0 row0 column0 row-weight column-weight rotate)
    (multiple-value-bind (u-1 v-1 speed-1 valid-1)
        (regional-interpolate-field fc-1 row0 column0 row-weight column-weight rotate)
      (cond
        ((and valid-0 valid-1)
         (let ((u (linear fraction u-0 u-1))
               (v (linear fraction v-0 v-1))
               (speed (linear fraction speed-0 speed-1)))
           (values (angle u v) speed u v)))
        (valid-0
         (values (angle u-0 v-0) speed-0 u-0 v-0))
        (valid-1
         (values (angle u-1 v-1) speed-1 u-1 v-1))
        (t
         (values 0d0 0d0 0d0 0d0))))))

;;; EOF
