(in-package #:sysinfo-backend-darwin)

(defclass darwin-sysinfo-backend (si:sysinfo-backend) ()
  (:documentation "sysctl, Mach host statistics and libproc. Off macOS the class
exists but supports nothing."))

(defun make-darwin-sysinfo-backend ()
  (make-instance 'darwin-sysinfo-backend))

(defun use-darwin-sysinfo-backend ()
  "Make a darwin backend the default (*SYSINFO-BACKEND*). → the backend."
  (setf si:*sysinfo-backend* (make-darwin-sysinfo-backend)))

(defparameter +darwin-metrics+
  '(:cpu-count :cpu-times :per-cpu-times :load-average
    :virtual-memory :swap-memory :disk-partitions :disk-usage
    :net-io-counters :boot-time :pids :process-info :process-cmdline)
  ":cpu-frequency only on Intel Macs (hw.cpufrequency); Apple Silicon has no
sysctl for it.")

(defmethod si:backend-supports-p ((b darwin-sysinfo-backend) metric)
  #+darwin
  (or (and (member metric +darwin-metrics+) t)
      (and (eq metric :cpu-frequency)
           #+x86-64 t #-x86-64 nil))
  #-darwin
  (progn metric nil))
