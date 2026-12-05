(in-package :cl-weather)
(fiveam:in-suite cl-weather-tests)

(fiveam:test copernicus-regional-sources
  (dolist (entry '((copernicus-east-australia-current "east_australia")
                   (copernicus-kuroshio-current "kuroshio")
                   (copernicus-tasman-current "tasman")))
    (destructuring-bind (id region) entry
      (let* ((base (parse-timestring "2026-12-05T00:00:00Z"))
             (cycle (make-cycle% :timestamp base))
             (source (get-datasource id cycle)))
        (fiveam:is (member id *datasources*))
        (fiveam:is (equal "current" (datakind source)))
        (fiveam:is (search (format nil "/20261205/global_~a_20261205.grb2" region) (data-uri source 0)))
        (fiveam:is (equal '(0) (schedule-steps (schedule source))))
        (fiveam:is (= 600 (schedule-dissem-start (schedule source))))
        (fiveam:is (= 0 (file-step source 168)))
        (fiveam:is (= 86400 (timestamp-difference base (cycle-timestamp (previous-cycle id cycle)))))
        (dolist (seconds '(43199 43200 43201))
          (let ((local-time:*clock* (make-ecmwf-test-clock :timestamp
                                   (adjust-timestamp base (:offset :sec seconds)))))
            (fiveam:is (timestamp=
                         (if (< seconds 43200) (adjust-timestamp base (:offset :day -1)) base)
                         (cycle-timestamp (timestamp-cycle id (adjust-timestamp base (:offset :day 1))))))))))))
