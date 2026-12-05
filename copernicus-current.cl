;;; Copernicus Global regional currents: Fairwinds GRIB first, official subset fallback.
(in-package :cl-weather)

(defclass copernicus-regional-current (fw-current)
  ((region :reader copernicus-region)
   (maxstep :initform 168)))

(defclass copernicus-east-australia-current (copernicus-regional-current)
  ((name :initform "copernicus-east-australia") (region :initform "east_australia")))
(defclass copernicus-kuroshio-current (copernicus-regional-current)
  ((name :initform "copernicus-kuroshio") (region :initform "kuroshio")))
(defclass copernicus-tasman-current (copernicus-regional-current)
  ((name :initform "copernicus-tasman") (region :initform "tasman")))

(defmacro define-copernicus-cycle-methods (source)
  `(progn
     (defmethod datasource-schedule ((source (eql ',source)))
       ;; Fetch before the game's noon application; retry late publication.
       (make-schedule :runs '(0) :steps '(0) :dissem-start 600 :dissem-end 900))
     (defmethod current-cycle ((source (eql ',source)))
       (current-cycle-fw))
     (defmethod timestamp-cycle ((source (eql ',source)) timestamp)
       (declare (ignore timestamp))
       (current-cycle source))
     (defmethod previous-cycle ((source (eql ',source)) cycle)
       (move-cycle cycle :hours -24))))

(define-copernicus-cycle-methods copernicus-east-australia-current)
(define-copernicus-cycle-methods copernicus-kuroshio-current)
(define-copernicus-cycle-methods copernicus-tasman-current)

(defmethod file-step ((source copernicus-regional-current) step)
  (declare (ignore step)) 0)

(defmethod load-datasource-forecasts :around ((source copernicus-regional-current) step)
  ;; Preserve the normal previous-day fallback outside an access context too.
  (handler-case (call-next-method)
    (missing-file ()
      (error 'missing-forecast :cycle (cycle source) :offset step
             :resolution (resolution source) :filename (namestring (local-pathname source step))))))

(defmethod data-uri ((source copernicus-regional-current) step)
  (declare (ignore step))
  (let ((date (cycle-datestring (cycle source))))
    (format nil "~a~a/global_~a_~a.grb2" (location source) date (copernicus-region source) date)))

;; Reuse the native ecCodes writer and embed both scripts in saved images.
(defparameter *copernicus-current-converter*
  #.(uiop:read-file-string
     (merge-pathnames "tools/copernicus-current.py" (or *compile-file-truename* *load-truename*))))

(defun python-source-literal (source)
  "Quote embedded source as a Python string without shell interpolation."
  (with-output-to-string (out)
    (write-char #\" out)
    (loop for char across source do
      (case char
        (#\\ (write-string "\\\\" out))
        (#\" (write-string "\\\"" out))
        (#\Newline (write-string "\\n" out))
        (#\Return (write-string "\\r" out))
        (otherwise (write-char char out))))
    (write-char #\" out)))

(defmethod download-step ((source copernicus-regional-current) step
                          &key (retries 180) (async nil) (quiet nil))
  (declare (ignore async quiet))
  ;; The converter publishes only validated, complete files via atomic rename.
  ;; Do not let the generic downloader delete an existing valid cached file.
  (let ((path (local-pathname source step)))
    (handler-case
        (progn
          (uiop:run-program
           (list (or (uiop:getenv "BITSAILOR_COPERNICUS_PYTHON") "python3")
                 "-c"
                 (format nil "import sys, types~%m = types.ModuleType('bitsailor_current_grib')~%sys.modules[m.__name__] = m~%exec(~a, m.__dict__)~%exec(~a)~%"
                         (python-source-literal *hycom-current-converter*)
                         (python-source-literal *copernicus-current-converter*))
                 "--region" (copernicus-region source)
                 "--date" (cycle-datestring (cycle source)) "--output" (namestring path)
                 "--attempts" (princ-to-string retries))
           :input nil :output *standard-output* :error-output *error-output*)
          (unless (and (probe-file path)
                       (ignore-errors (grib-file-complete-p path)))
            (error "Copernicus converter completed without publishing ~a" path))
          t)
      (error (e)
        (log2:warning "Copernicus current download failed for ~a: ~a" (name source) e)
        nil))))
