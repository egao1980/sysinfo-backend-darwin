(in-package #:sysinfo-backend-darwin/tests)

(defmacro deftest-macos (name &body body)
  `(deftest ,name
     (if (not (macos-p)) (skip "macOS only") (progn ,@body))))

(deftest-macos process-errors
  (let ((b (backend)))
    (ok (signals (si:backend-process-info b 99999999) 'si:no-such-process))
    (ok (signals (si:backend-process-cmdline b 99999999) 'si:no-such-process))
    ;; launchd (pid 1) is root's: identity yes, argv no.
    (let ((launchd (si:backend-process-info b 1)))
      (ok (equal "launchd" (si:process-info-name launchd)))
      (ok (= 0 (si:process-info-uid launchd)))
      (ok (equal "root" (si:process-info-username launchd))))
    (ok (signals (si:backend-process-cmdline b 1) 'si:access-denied))))

(deftest-macos disk-usage-missing
  (ok (signals (si:backend-disk-usage (backend) "/no/such/dir-4b1f") 'si:sysinfo-error)))

(deftest-macos mount-options
  (ok (equal '("ro" "local" "rootfs")
             (sysinfo-backend-darwin::%mount-options (logior 1 #x1000 #x4000))))
  (ok (equal '("rw") (sysinfo-backend-darwin::%mount-options 0))))

(deftest-macos cpu-frequency-apple-silicon
  #+arm64 (ok (signals (si:backend-cpu-frequency (backend)) 'si:unsupported-metric))
  #-arm64 (ok (si:cpu-frequency-p (si:backend-cpu-frequency (backend)))))

;;; Status as psutil: p_stat is SRUN for nearly everything, so flags decide
;;; (psutil convert_status, giampaolo/psutil#2675).

(deftest-macos convert-status
  (let ((f #'sysinfo-backend-darwin::%convert-status))
    (ok (eq :running (funcall f 2 0 0)))
    (ok (eq :sleeping (funcall f 2 0 #x2)) "session leader")
    (ok (eq :idle (funcall f 2 #x200 #x2)) "P_SYSTEM before session leader")
    (ok (eq :idle (funcall f 2 #x2000 0)) "P_WEXIT")
    (ok (eq :idle (funcall f 2 #x10 0)) "P_PPWAIT")
    (ok (eq :zombie (funcall f 5 #x200 #x2)))
    (ok (eq :stopped (funcall f 4 0 #x2)))
    (ok (eq :sleeping (funcall f 3 0 0)))))

(deftest-macos process-status
  (let ((b (backend)))
    ;; launchd leads its session: psutil says sleeping.
    (ok (eq :sleeping (si:process-info-status (si:backend-process-info b 1))))
    (let ((statuses (remove nil (remove-duplicates
                     (mapcar (lambda (pid)
                               (handler-case (si:process-info-status (si:backend-process-info b pid))
                                 (si:process-lookup-error () nil)))
                             (si:backend-pids b))))))
      (ok (member :sleeping statuses) (format nil "statuses ~s" statuses))
      (ok (member :running statuses) (format nil "statuses ~s" statuses)))))
