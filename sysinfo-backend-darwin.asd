(defsystem "sysinfo-backend-darwin"
  :version "0.1.1"
  :description "macOS backend for sysinfo-protocol (sysctl, Mach host statistics, libproc)"
  :author "Nikolai Matiushev"
  :license "MIT"
  ;; libSystem only: already in the process, nothing to load or ship.
  :depends-on ((:version "sysinfo-protocol" "0.1.1") "cffi" "babel")
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "backend")
               (:file "ffi" :if-feature :darwin)
               (:file "cpu" :if-feature :darwin)
               (:file "memory" :if-feature :darwin)
               (:file "disk" :if-feature :darwin)
               (:file "net" :if-feature :darwin)
               (:file "process" :if-feature :darwin)
               (:file "register"))
  :in-order-to ((test-op (test-op "sysinfo-backend-darwin/tests"))))

(defsystem "sysinfo-backend-darwin/tests"
  :depends-on ("sysinfo-backend-darwin" "sysinfo-protocol/suite" "sysinfo-protocol/parity"
               (:version "rove" "0.15.1") (:version "rove-fixtures" "0.1.2"))
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "suite-test")
               (:file "parity-test")
               (:file "backend-test"))
  :perform (test-op (o c)
             (unless (symbol-call :rove :run c)
               (error "tests failed for ~A" (component-name c)))))
