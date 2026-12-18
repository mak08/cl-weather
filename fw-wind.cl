;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Fairwinds regional RRFS wind forecasts.

(in-package "CL-WEATHER")

(defclass rrfs-wind (fw-datasource datakind-wind)
  ((location :initform "https://gribs.bonvent.world/rrfs/")
   (region :reader rrfs-region :initarg :region)
   (resolution :initform "3km")
   (maxstep :initform 48)))

(defclass rrfs-west-coast-wind (rrfs-wind)
  ((name :initform "rrfs-west-coast")
   (region :initform "west_coast")
   (maxstep :initform 48)))

(defclass rrfs-great-lakes-wind (rrfs-wind)
  ((name :initform "rrfs-great-lakes")
   (region :initform "great_lakes")
   (maxstep :initform 72)))

(defun rrfs-schedule (maxstep)
  (make-schedule :runs '(0 6 12 18)
                 :steps (loop for step from 0 to maxstep by 3 collect step)
                 ;; Fairwinds logs these runs at +4:25; allow delayed uploads through +5:55.
                 :dissem-start 265
                 :dissem-end 355))

(defmethod datasource-schedule ((source (eql 'rrfs-west-coast-wind)))
  (declare (ignore source))
  (rrfs-schedule 48))

(defmethod datasource-schedule ((source (eql 'rrfs-great-lakes-wind)))
  (declare (ignore source))
  (rrfs-schedule 72))

(defmethod local-pathname ((source rrfs-wind) step &key (relative nil))
  (declare (ignore step))
  (let* ((cycle (cycle source))
         (run (cycle-run cycle))
         (region (rrfs-region source))
         (maxstep (maxstep source))
         (pathname
           (make-pathname :directory (list :relative "rrfs" region
                                           (cycle-datestring cycle)
                                           (format nil "~2,'0d" run))
                          :name (format nil "rrfs.t~2,'0dz.~a.f000-f~3,'0d"
                                        run region maxstep)
                          :type "grib2")))
    (if relative pathname
        (merge-pathnames pathname (pathname *grib-directory*)))))

(defmethod probe-uris ((source rrfs-wind) step)
  (declare (ignore step))
  (check-uri-exists (data-uri source 0)))

(defmethod data-uri ((source rrfs-wind) step)
  (declare (ignore step))
  (let* ((cycle (cycle source))
         (run (cycle-run cycle))
         (region (rrfs-region source)))
    (format nil "~a~a/~a/~2,'0d/rrfs.t~2,'0dz.~a.f000-f~3,'0d.grib2"
            (location source) region (cycle-datestring cycle)
            run run region (maxstep source))))

(defun rrfs-timestamp-cycle (source timestamp)
  (loop with cycle = (current-cycle source)
        repeat 64
        for datasource = (get-datasource source cycle)
        for elapsed = (timestamp-difference timestamp (cycle-timestamp cycle))
        when (and (not (minusp elapsed))
                  (<= elapsed (* 3600 (maxstep datasource))))
          return cycle
        do (setf cycle (previous-cycle source cycle))
        finally (return (current-cycle source))))

(defmethod timestamp-cycle ((source (eql 'rrfs-west-coast-wind)) timestamp)
  (rrfs-timestamp-cycle source timestamp))

(defmethod timestamp-cycle ((source (eql 'rrfs-great-lakes-wind)) timestamp)
  (rrfs-timestamp-cycle source timestamp))

(defmethod cycle-forecast ((source rrfs-wind) timestamp)
  (let* ((elapsed (timestamp-difference timestamp (cycle-timestamp (cycle source))))
         (hours (floor elapsed 3600))
         (steps (schedule-steps (schedule source))))
    (when (minusp elapsed)
      (error "~a is in the past of cycle ~a" timestamp (cycle source)))
    (loop with selected = (first steps)
          for step in steps
          while (<= step hours)
          do (setf selected step)
          finally (return selected))))

(defmethod next-forecast ((source rrfs-wind) forecast)
  (or (find-if (lambda (step) (> step forecast))
               (schedule-steps (schedule source)))
      (maxstep source)))

;;; EOF
