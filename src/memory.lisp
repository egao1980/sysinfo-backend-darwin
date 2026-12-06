(in-package #:sysinfo-backend-darwin)

(defconstant +host-vm-info64+ 4)
(defconstant +vm-statistics64-size+ 416 "sizeof (vm_statistics64_data_t), macOS 27 SDK.")

(defun %vm-statistics64 ()
  "→ (values free active inactive wired speculative pageins pageouts), pages."
  (cffi:with-foreign-objects ((vm :uint8 +vm-statistics64-size+) (count :uint32))
    (setf (cffi:mem-ref count :uint32) (floor +vm-statistics64-size+ 4))
    (let ((kr (with-mach-host (host)
                (%host-statistics64 host +host-vm-info64+ vm count))))
      (unless (zerop kr)
        (error 'si:sysinfo-error :message "host_statistics64(HOST_VM_INFO64)" :cause kr))
      (values (cffi:mem-ref vm :uint32 0)    ; free_count
              (cffi:mem-ref vm :uint32 4)    ; active_count
              (cffi:mem-ref vm :uint32 8)    ; inactive_count
              (cffi:mem-ref vm :uint32 12)   ; wire_count
              (cffi:mem-ref vm :uint32 92)   ; speculative_count
              (cffi:mem-ref vm :uint64 32)   ; pageins
              (cffi:mem-ref vm :uint64 40))))) ; pageouts

(defmethod si:backend-virtual-memory ((b darwin-sysinfo-backend))
  ;; psutil _psosx.virtual_memory (Zabbix's formula).
  (let ((total (or (sysctlbyname-value "hw.memsize" :uint64)
                   (os-error "sysctl hw.memsize")))
        (page (%getpagesize)))
    (multiple-value-bind (free active inactive wired speculative) (%vm-statistics64)
      (let* ((free (* free page)) (active (* active page))
             (inactive (* inactive page)) (wired (* wired page))
             (speculative (* speculative page))
             (avail (min total (+ inactive free))))
        (si:make-virtual-memory
         :total total
         :available avail
         :used (min total (+ active wired))
         :free (max 0 (- free speculative))
         :percent (si:usage-percent (- total avail) total)
         :active active :inactive inactive :wired wired)))))

(defmethod si:backend-swap-memory ((b darwin-sysinfo-backend))
  ;; struct xsw_usage { u64 total, avail, used; u32 pagesize; boolean_t encrypted; }
  (with-sysctlbyname (xsw "vm.swapusage" 32)
    (let ((total (cffi:mem-ref xsw :uint64 0))
          (free (cffi:mem-ref xsw :uint64 8))
          (used (cffi:mem-ref xsw :uint64 16))
          (page (%getpagesize)))
      (multiple-value-bind (f a i w s pageins pageouts) (%vm-statistics64)
        (declare (ignore f a i w s))
        (si:make-swap-memory :total total :used used :free free
                             :percent (si:usage-percent used total)
                             :sin (* pageins page) :sout (* pageouts page))))))
