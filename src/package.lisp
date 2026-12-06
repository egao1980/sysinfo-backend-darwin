(defpackage #:sysinfo-backend-darwin
  (:use #:cl)
  (:local-nicknames (#:si #:sysinfo-protocol))
  (:export #:darwin-sysinfo-backend
           #:make-darwin-sysinfo-backend
           #:use-darwin-sysinfo-backend))

(in-package #:sysinfo-backend-darwin)
