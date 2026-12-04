(in-package :cl-weather)

(defun test-hycom-current ()
  (let* ((time (parse-timestring "2026-12-03T12:00:00Z"))
         (cycle (make-cycle% :timestamp time))
         (source (make-instance 'hycom-east-australia-current :cycle cycle)))
    (assert (member 'hycom-east-australia-current *datasources*))
    (assert (equal "current" (datakind source)))
    (assert (equal '(12) (schedule-runs (schedule source))))
    (assert (equal '(0) (schedule-steps (schedule source))))
    (assert (= 192 (maxstep source)))
    (assert (= 24 (cycle-forecast source (adjust-timestamp time (:offset :hour 29)))))
    (assert (= 192 (next-forecast source 192)))
    (assert (= 0 (file-step source 24)))
    (assert (equal (local-pathname source 0) (local-pathname source 24)))
    (assert (search "hycom-east-australia.20261203.grib2"
                    (namestring (local-pathname source 0 :relative t))))
    (assert (equal "https://ncss.hycom.org/thredds/ncss/grid/FMRC_ESPC-D-V02_uv3z/runs/FMRC_ESPC-D-V02_uv3z_RUN_2026-12-03T12:00:00Z"
                   (data-uri source 0)))
    (assert (= 86400 (timestamp-difference time
                     (cycle-timestamp (previous-cycle 'hycom-east-australia-current cycle))))))
  (format t "~&HYCOM source, URL, daily cycle, combined-file and horizon tests passed.~%"))
