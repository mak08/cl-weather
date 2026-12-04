;;; Independent East Australian Current alternative, NOT the Fairwinds dataset.
(in-package :cl-weather)

(defclass hycom-east-australia-current (fw-current)
  ((name :initform "hycom-east-australia")
   (maxstep :initform 192)
   (location :initform "https://ncss.hycom.org/thredds/ncss/grid/FMRC_ESPC-D-V02_uv3z/runs/FMRC_ESPC-D-V02_uv3z_RUN_")))

;; Embed the converter so standalone saved Lisp images do not depend on a build
;; checkout. Python/numpy, libnetcdf and libeccodes must exist on the runtime host.
(defparameter *hycom-current-converter*
  #.(uiop:read-file-string
     (merge-pathnames "tools/hycom-current.py" (or *compile-file-truename* *load-truename*))))

(defmethod datasource-schedule ((source (eql 'hycom-east-australia-current)))
  ;; Daily 12Z run; allow the following day for NCSS publication. This is a
  ;; conservative polling window, not a provider-guaranteed release time.
  (make-schedule :runs '(12) :steps '(0) :dissem-start 1080 :dissem-end 1440))

(defmethod previous-cycle ((source (eql 'hycom-east-australia-current)) cycle)
  (move-cycle cycle :hours -24))

(defmethod current-cycle ((source (eql 'hycom-east-australia-current)))
  ;; Use the newest complete local run. NCSS can lag or skip a day; do not make
  ;; routing choose a missing run when the UI is displaying a downloaded one.
  (loop with nominal = (latest-complete-cycle source)
        for cycle = nominal then (previous-cycle source cycle)
        repeat 8
        when (and (< (timestamp-difference (now) (cycle-timestamp cycle)) (* 192 3600))
                  (probe-file (local-pathname (get-datasource source cycle) 0)))
          return cycle
        finally (return nominal)))

(defmethod timestamp-cycle ((source (eql 'hycom-east-australia-current)) timestamp)
  (declare (ignore timestamp))
  (current-cycle source))

(defmethod file-step ((source hycom-east-australia-current) step)
  (declare (ignore step))
  0)

(defun hycom-run-string (source)
  (format-timestring nil (cycle-timestamp (cycle source))
                     :format '(:year "-" (:month 2) "-" (:day 2) "T" (:hour 2) ":00:00Z")
                     :timezone +utc-zone+))

(defmethod data-uri ((source hycom-east-australia-current) step)
  (declare (ignore step))
  (concatenate 'string (location source) (hycom-run-string source)))

(defmethod probe-uris ((source hycom-east-australia-current) step)
  ;; NCSS returns 400/404 for HEAD and metadata suffixes. The converter checks
  ;; the run catalog under its shared download lock before requesting data.
  (declare (ignore source step))
  t)

(defmethod download-step-1 ((source hycom-east-australia-current) step local-path)
  (declare (ignore step))
  (uiop:run-program (list "python3" "-c" *hycom-current-converter*
                          "--cycle" (hycom-run-string source)
                          "--output" (namestring local-path))
                    :output *standard-output* :error-output *error-output*))
