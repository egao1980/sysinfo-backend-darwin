(in-package #:sysinfo-backend-darwin/tests)

;;; psutil on the same Mac (uv run --with psutil). Skipped without uv.

(deftest darwin-psutil-parity
  (cond ((not (macos-p)) (skip "macOS only"))
        ((not (parity:psutil-available-p)) (skip "uv / psutil not available"))
        (t (multiple-value-bind (failures passed skipped)
               (parity:run-psutil-parity :backend (backend))
             (ok (null failures) (report failures))
             (ok (null skipped) (format nil "skipped ~s" skipped))
             (ok (>= (length passed) 14) (format nil "passed ~s" passed))))))
