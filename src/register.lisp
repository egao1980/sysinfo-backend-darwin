(in-package #:sysinfo-backend-darwin)

;;; Loading on macOS makes this the default backend unless one is set.
#+darwin
(unless si:*sysinfo-backend*
  (use-darwin-sysinfo-backend))
