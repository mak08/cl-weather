;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Description   GRIB data sources
;;; Author        Michael Kappert 2019
;;; Last Modified <michael 2026-04-10 20:56:02>

(in-package "CL-WEATHER")

;;; FW  waves

;;; https://kxdpgsxzhepthjpeghta.supabase.co/storage/v1/object/public/gribs/gfswave/20260328/00/20260328_00_0p50_006_to_240_gfswave-combined.grib2
;;;"https://kxdpgsxzhepthjpeghta.supabase.co/storage/v1/object/public/gribs/gfswave//20260328/00_20260328_0p50_006_to_240_gfswave-combined.grib2"

(defclass gfswave (fw-datasource datakind-wave)
  ((name :initform "gfswave")
   (location :initform "https://kxdpgsxzhepthjpeghta.supabase.co/storage/v1/object/public/gribs/gfswave/")
   (maxstep :initform 240)))
(defclass gfswave-combined (gfswave)
  ((name :initform "gfswave-combined")
   (schedule :initform (datasource-schedule 'gfswave-combined))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; FW

(defmethod datasource-schedule ((datasource (eql 'gfswave-combined)))
  (make-schedule :runs '(0)
                 :steps '(0)
                 ;; Prefetch before the independent 06:00 UTC game changeover.
                 ;; Keep the recovery window through 06:30 for delayed files.
                 :dissem-start 300
                 :dissem-end 390))

(defmethod current-cycle ((datasource (eql 'gfswave-combined)))
  "Cycle currently used by the router."
  ;; Fairwinds activates the daily 00Z wave run at 06:00 UTC.
  (timestamp-cycle datasource (now)))

(defmethod previous-cycle ((datasource (eql 'gfswave-combined)) cycle)
  (let ((timestamp (cycle-timestamp cycle)))
    (make-cycle :timestamp (adjust-timestamp timestamp (offset :hour -24)))))

(defconstant 24h (* 24 60 60))

(defmethod timestamp-cycle ((datasource (eql 'gfswave-combined)) timestamp)
  (let ((ts (timestamp-minimum (now) timestamp)))
    (make-cycle :timestamp (universal-to-timestamp
                            (* 24h (floor (timestamp-to-universal
                                           (adjust-timestamp ts (offset :hour -6))) 24h))))))

(defmethod cycle-forecast ((datasource gfswave-combined) timestamp)
  ;; Combined files start at hour 6, every 3 hours through 120, then every 6.
  (let* ((cycle (cycle datasource))
         (basetime (cycle-timestamp cycle)) 
         (difference (truncate
                      (timestamp-difference timestamp basetime)
                      3600)))
    (cond
      ((minusp difference)
       (error "~a is in the past of cycle ~a" timestamp cycle))
      ((< difference 120) (max 6 (* 3 (truncate difference 3))))
      (t (min (maxstep datasource) (* 6 (truncate difference 6)))))))

(defmethod next-forecast ((datasource gfswave-combined) forecast)
  ;; Do not request a frame beyond the combined file's horizon.
  (min (+ forecast (if (< forecast 120) 3 6)) (maxstep datasource)))

(defmethod local-pathname ((datasource gfswave-combined) step &key (relative nil))
  (let* ((srcname (name datasource))
         (cycle (cycle datasource))
         (date (cycle-datestring cycle))
         (file-name
           (format nil "~a.~a" srcname date))
         (file-dir
           (list :relative srcname date))
         (pathname
           (make-pathname :directory file-dir
                          :name file-name
                          :type "grib2")))
    (if relative pathname
        (merge-pathnames pathname
                         (pathname *grib-directory*)))))

(defmethod probe-uris ((datasource gfswave-combined) step)
  (check-uri-exists (data-uri datasource step)))

(defmethod data-uri ((datasource gfswave-combined) step)
  (let* ((cycle (cycle datasource))
         (run (format nil "~2,,,'0@a" (cycle-run cycle)))
         (date (cycle-datestring cycle)))
    ;; 20260328/00/20260328_00_0p50_006_to_240_gfswave-combined.grib2
    (format nil "~a~a/~a/~a_~a_0p50_006_to_240_gfswave-combined.grib2"
            (location datasource) date run date run)))

;;; EOF
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
