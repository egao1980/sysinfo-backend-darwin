(defpackage #:sysinfo-backend-darwin/tests
  (:use #:cl #:rove)
  (:local-nicknames (#:si #:sysinfo-protocol)
                    (#:suite #:sysinfo-protocol/suite)
                    (#:parity #:sysinfo-protocol/parity)))

(in-package #:sysinfo-backend-darwin/tests)

(defun macos-p () (member :darwin *features*))

(defun backend () (sysinfo-backend-darwin:make-darwin-sysinfo-backend))

(defun report (failures)
  (format nil "~{~s~^~%~}" failures))
