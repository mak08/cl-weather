;;; RRFS datasource metadata and Lambert wind interpolation, without network access.
(in-package "CL-WEATHER")
(fiveam:in-suite cl-weather-tests)

(fiveam:test rrfs-regional-schedules-and-paths
  (let* ((cycle (test-cycle "2026-12-18T12:00:00Z"))
         (west (get-datasource 'rrfs-west-coast-wind cycle))
         (lakes (get-datasource 'rrfs-great-lakes-wind cycle))
         (west-schedule (schedule west))
         (lakes-schedule (schedule lakes)))
    (fiveam:is (member 'rrfs-west-coast-wind *datasources*))
    (fiveam:is (member 'rrfs-great-lakes-wind *datasources*))
    (fiveam:is (equal '(0 6 12 18) (schedule-runs west-schedule)))
    (fiveam:is (= 265 (schedule-dissem-start west-schedule)))
    (fiveam:is (= 355 (schedule-dissem-end west-schedule)))
    (fiveam:is (equal '(0 3 6 9 12 15 18 21 24 27 30 33 36 39 42 45 48)
                      (schedule-steps west-schedule)))
    (fiveam:is (= 25 (length (schedule-steps lakes-schedule))))
    (fiveam:is (= 72 (maxstep lakes)))
    (fiveam:is (= 9 (cycle-forecast west (parse-timestring "2026-12-18T22:00:00Z"))))
    (fiveam:is (= 12 (next-forecast west 9)))
    (fiveam:is (equal
                "https://gribs.bonvent.world/rrfs/west_coast/20261218/12/rrfs.t12z.west_coast.f000-f048.grib2"
                (data-uri west 0)))
    (fiveam:is (equal
                "https://gribs.bonvent.world/rrfs/great_lakes/20261218/12/rrfs.t12z.great_lakes.f000-f072.grib2"
                (data-uri lakes 0)))
    (fiveam:is (equal
                "rrfs/west_coast/20261218/12/rrfs.t12z.west_coast.f000-f048.grib2"
                (namestring (local-pathname west 0 :relative t))))
    (fiveam:is (= 17 (length (datasource-info-gribpaths
                              (datasource-info-for-cycle 'rrfs-west-coast-wind cycle)))))))

(fiveam:test rrfs-combined-file-is-downloaded-once
  (let* ((source (get-datasource 'rrfs-west-coast-wind
                                               (test-cycle "2026-12-18T12:00:00Z")))
         (original (symbol-function 'download-step))
         (downloaded-steps nil))
    (unwind-protect
         (progn
           (setf (symbol-function 'download-step)
                               (lambda (datasource step &rest args)
                                 (declare (ignore datasource args))
                                 (push step downloaded-steps)))
           (download-datasource source))
      (setf (symbol-function 'download-step) original))
    (fiveam:is (equal '(0) (nreverse downloaded-steps)))))

(fiveam:test rrfs-lambert-grid-relative-wind
  (let* ((time (parse-timestring "2026-12-18T12:00:00Z"))
         (info (make-gribinfo :grid-size 4 :grid-template-number 30
                  :lat-points 2 :lon-points 2
                  :lat-start 21.138123d0 :lon-start 237.280472d0
                  :earth-radius 6371229d0
                  :lambert-lat-origin 38.5d0 :lambert-lon-origin 262.5d0
                  :lambert-lat-1 38.5d0 :lambert-lat-2 38.5d0
                  :x-inc 3000d0 :y-inc 3000d0
                  :j-scan-pos 1 :uv-relative-to-grid 1))
         (field (make-uv :info info :cycle time :source "rrfs"
                  :u-array (make-array 4 :element-type 'double-float
                                       :initial-contents '(10d0 10d0 10d0 10d0))
                  :v-array (make-array 4 :element-type 'double-float
                                       :initial-contents '(0d0 0d0 0d0 0d0))))
         (params (make-params :fc0 field :fc1 field))
         (n (sin (* 38.5d0 (/ pi 180d0))))
         (theta (* n (- 237.280472d0 262.5d0) (/ pi 180d0))))
    (multiple-value-bind (direction speed u v)
        (interpolate-uv 21.138123d0 237.280472d0 params)
      (declare (ignore direction))
      (fiveam:is (< (abs (- u (* 10d0 (cos theta)))) 1d-9))
      (fiveam:is (< (abs (- v (* 10d0 (sin theta)))) 1d-9))
      (fiveam:is (< (abs (- speed 10d0)) 1d-9)))
    (multiple-value-bind (direction speed u v)
        (interpolate-uv 0d0 0d0 params)
      (declare (ignore direction speed))
      (fiveam:is (= 0d0 u))
      (fiveam:is (= 0d0 v)))
    (multiple-value-bind (direction speed u v)
        (interpolate-uv 21.138123d0 237.180472d0 params)
      (declare (ignore direction speed))
      (fiveam:is (= 0d0 u))
      (fiveam:is (= 0d0 v)))))
