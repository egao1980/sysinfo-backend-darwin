(in-package #:sysinfo-backend-darwin/tests)

;;; sysinfo-protocol/suite: every check passes on this Mac.

(deftest darwin-suite
  (if (not (macos-p))
      (skip "macOS only")
      (multiple-value-bind (failures passed skipped) (suite:run-sysinfo-suite :backend (backend))
        (ok (null failures) (report failures))
        (ok (>= (length passed) 13) (format nil "passed ~s" passed))
        (ok (subsetp skipped '(suite::cpu-frequency)) (format nil "skipped ~s" skipped)))))

(deftest darwin-default-backend
  (if (not (macos-p))
      (skip "macOS only")
      (ok (typep si:*sysinfo-backend* 'sysinfo-backend-darwin:darwin-sysinfo-backend)
          "loading sets *sysinfo-backend*")))
