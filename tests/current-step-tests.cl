;;; Exercise real cache, frame selection and temporal weights without downloads.
(in-package :cl-weather)
(fiveam:in-suite cl-weather-tests)

(fiveam:test current-available-steps
  (let* ((*forecast-ht* (make-hash-table :test 'equal))
         (*datasource-ht* (make-hash-table :test 'equal))
         (base (parse-timestring "2026-12-05T00:00:00Z"))
         (cycle (make-cycle% :timestamp base))
         (source (get-datasource 'fw-current-english-channel cycle)))
    ;; Deliberately unsorted: three-hour frames, then six-hour long range.
    ;; The file horizon exceeds this source's old hardcoded 48-hour limit.
    (cache-current-forecasts
     source (loop for step in '(60 3 0 6 9 12 18 24 30 36 42 48 54)
                  collect (make-uv :cycle base :basetime base :step step
                                   :offset (* step 60))))
    (fiveam:is (= 60 (maxstep source)))
    (dolist (case '((0 0 3 0d0) (3 3 6 0d0) (4.5 3 6 0.5d0)
                    (9 9 12 0d0) (12 12 18 0d0) (15 12 18 0.5d0)
                    (57 54 60 0.5d0) (60 60 60 0d0) (72 60 60 0d0)))
      (destructuring-bind (hour lower upper weight) case
        (let ((params (get-params-for-cycle 'fw-current-english-channel
                       (adjust-timestamp base (:offset :sec (round (* hour 3600)))) :cycle cycle)))
          (fiveam:is (= lower (uv-step (params-fc0 params))))
          (fiveam:is (= upper (uv-step (params-fc1 params))))
          (fiveam:is (= weight (params-fraction params))))))
    ;; Independent instances must also work against the existing shared cache.
    (let ((other (make-instance 'fw-current-english-channel :cycle cycle)))
      (fiveam:is (= 3 (cycle-forecast other (adjust-timestamp base (:offset :sec 10800)))))
      (fiveam:is (= 60 (maxstep other))))
    ;; A purely six-hour file and a single-frame file retain endpoint holding.
    (dolist (steps '((0 6 12) (0)))
      (clrhash *forecast-ht*)
      (cache-current-forecasts source
       (loop for step in steps collect (make-uv :cycle base :basetime base
                                               :step step :offset (* step 60))))
      (fiveam:is (= (car (last steps)) (maxstep source)))
      (fiveam:is (= 0 (cycle-forecast source (adjust-timestamp base (:offset :sec 10800)))))
      (fiveam:is (= (or (second steps) 0) (next-forecast source 0))))))
