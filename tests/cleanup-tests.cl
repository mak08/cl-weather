(in-package :cl-weather)
(fiveam:in-suite cl-weather-tests)

(defstruct cleanup-test-clock timestamp)
(defmethod local-time:clock-now ((clock cleanup-test-clock))
  (cleanup-test-clock-timestamp clock))

(fiveam:test cleanup-all-sources-and-retention-boundary
  (let* ((*grib-directory*
           (merge-pathnames (format nil "weather-cleanup-~a/" (gensym))
                            (uiop:temporary-directory)))
         (outside (merge-pathnames "fixtures/keep.grib2" *grib-directory*))
         (cache (merge-pathnames "cache/" *grib-directory*))
         (old '("1p00/20200101/00/20200101.gfs.t00z.pgrb2.1p00.f006.grib2"
                "archive/2020/01/01/20200101.gfs.t00z.pgrb2.1p00.f015.grib2"
                "ifs/0p25/20200101/00/ifs.0p25.20200101.t00z.f018.grib2"
                "arome/western_med/20200101/00/arome.t00z.western_med.f006-f048.grib2"
                "gfswave-combined/20200101/gfswave-combined.20200101.grib2"
                "copernicus-tasman/20200101/copernicus-tasman.20200101.grib2"
                "copernicus-tasman/20200101/copernicus-tasman.20200101.source.json"
                "new-source/partial.grib2.1"))
         (kept '("recent.grib2" "boundary.grib2" "future.grib2"
                 "hycom/.hycom-download.lock" "copernicus/run.lock"))
         (base (get-universal-time))
         (local-time:*clock* (make-cleanup-test-clock
                              :timestamp (universal-to-timestamp base))))
    (labels ((create (path age)
               (ensure-directories-exist path)
               (with-open-file (stream path :direction :output) (write-line "fixture" stream))
               ;; touch uses Unix seconds, whereas FILE-WRITE-DATE uses universal time.
               (uiop:run-program (list "touch" "-m" "-d"
                                      (format nil "@~d" (- base age 2208988800))
                                      (namestring path)))))
      (unwind-protect
           (progn
             (create outside (* 100 3600))
             (dolist (name old) (create (merge-pathnames name cache) (+ (* 72 3600) 1)))
             (loop for name in kept
                   for age in (list 60 (* 72 3600) -3600 (* 100 3600) (* 100 3600))
                   do (create (merge-pathnames name cache) age))
             (let ((*grib-directory* cache))
               (cleanup-cycles)
               (dolist (name (append old kept))
                 (fiveam:is (not (null (probe-file (merge-pathnames name cache))))))
               (cleanup-cycles :dry-run nil)
               (dolist (name old)
                 (fiveam:is (null (probe-file (merge-pathnames name cache)))))
               (dolist (name kept)
                 (fiveam:is (not (null (probe-file (merge-pathnames name cache))))))
               (fiveam:is (null (probe-file (merge-pathnames "archive/" cache))))
               (cleanup-cycles :dry-run nil))
             (fiveam:is (not (null (probe-file outside)))))
        (uiop:delete-directory-tree *grib-directory* :validate t)))))
