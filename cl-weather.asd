;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Description
;;; Author         Michael Kappert 2018
;;; Last Modified <michael 2026-04-03 11:56:37>

(defsystem "cl-weather"
  :description "Load and prepare weather data"
  :depends-on ("makros" "log2" "cl-eccodes" "cl-geomath" "local-time" "cl-map")
  :in-order-to ((test-op (test-op "cl-weather/test")))
  :default-component-class cl-source-file.cl
  :serial t
  :components ((:file "package")
               (:file "common")
               (:file "macros")
               (:file "curl-wrapper")
               (:file "datatypes")
               (:file "gribfile")
               (:file "datasource")
               (:file "fw-datasource")
               (:file "fw-wind")
               (:file "fw-currents")
               (:file "fw-waves")
               (:file "datasource-download")
               (:static-file "tools/hycom-current.py")
               (:file "hycom-current")
               (:static-file "tools/copernicus-current.py")
               (:file "copernicus-current")
               (:file "download")
               (:file "cycle-update")
               (:file "forecast")
               (:file "interpolation-params")
               (:file "interpolation-simple")
               (:file "interpolation-regional")
               (:file "interpolation-regular-latlon")
               (:file "interpolation-lambert")
               (:file "interpolation-uv")
               (:file "tiles")))

(defsystem "cl-weather/test"
  :depends-on ("cl-weather" "fiveam")
  :default-component-class cl-source-file.cl
  :components ((:file "tests/interpolation-tests")
               (:file "tests/rrfs-tests" :depends-on ("tests/interpolation-tests"))
               (:file "tests/cleanup-tests" :depends-on ("tests/interpolation-tests"))
               (:file "tests/copernicus-current-tests" :depends-on ("tests/interpolation-tests"))
               (:file "tests/current-step-tests" :depends-on ("tests/interpolation-tests"))
               (:file "tests/startup-download-tests" :depends-on ("tests/interpolation-tests"))
               (:file "tests/forecast-access-tests" :depends-on ("tests/interpolation-tests")))
  :perform (test-op (operation system)
             (declare (ignore operation system))
             (unless (uiop:symbol-call :fiveam :run!
                                       (find-symbol "CL-WEATHER-TESTS" "CL-WEATHER"))
               (error "cl-weather tests failed"))))

;;; EOF
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
