(in-package #:sysinfo-backend-darwin)

(defconstant +host-cpu-load-info+ 3)
(defconstant +processor-cpu-load-info+ 2)
(defconstant +clk-tck+ 100d0 "Mach CPU load ticks per second (psutil CLK_TCK).")

(defmethod si:backend-cpu-count ((b darwin-sysinfo-backend) logical)
  (let ((n (sysctlbyname-value (if logical "hw.logicalcpu" "hw.physicalcpu") :int)))
    (if (and n (plusp n))
        n
        (and logical (sysctlbyname-value "hw.ncpu" :int)))))

(defun %ticks->cpu-times (ptr)
  ;; CPU_STATE_USER 0, SYSTEM 1, IDLE 2, NICE 3.
  (flet ((s (i) (/ (cffi:mem-aref ptr :uint32 i) +clk-tck+)))
    (si:make-cpu-times :user (s 0) :system (s 1) :idle (s 2) :nice (s 3))))

(defmethod si:backend-cpu-times ((b darwin-sysinfo-backend))
  (cffi:with-foreign-objects ((info :uint32 4) (count :uint32))
    (setf (cffi:mem-ref count :uint32) 4)
    (let ((kr (with-mach-host (host)
                (%host-statistics host +host-cpu-load-info+ info count))))
      (unless (zerop kr)
        (error 'si:sysinfo-error :message "host_statistics(HOST_CPU_LOAD_INFO)" :cause kr))
      (%ticks->cpu-times info))))

(defmethod si:backend-per-cpu-times ((b darwin-sysinfo-backend))
  (cffi:with-foreign-objects ((ncpu :uint32) (info :pointer) (count :uint32))
    (let ((kr (with-mach-host (host)
                (%host-processor-info host +processor-cpu-load-info+ ncpu info count))))
      (unless (zerop kr)
        (error 'si:sysinfo-error :message "host_processor_info" :cause kr))
      (let ((array (cffi:mem-ref info :pointer)))
        (unwind-protect
             (loop for i below (cffi:mem-ref ncpu :uint32)
                   collect (%ticks->cpu-times (cffi:inc-pointer array (* i 4 4))))
          (%vm-deallocate (mach-task-self) (cffi:pointer-address array)
                          (* 4 (cffi:mem-ref count :uint32))))))))

(defmethod si:backend-cpu-frequency ((b darwin-sysinfo-backend))
  #-x86-64 (call-next-method)
  #+x86-64
  (let ((cur (sysctlbyname-value "hw.cpufrequency" :uint64)))
    (unless cur (call-next-method))
    (flet ((mhz (hz) (if hz (/ hz 1d6) 0d0)))
      (si:make-cpu-frequency :current (mhz cur)
                             :min (mhz (sysctlbyname-value "hw.cpufrequency_min" :uint64))
                             :max (mhz (sysctlbyname-value "hw.cpufrequency_max" :uint64))))))

(defmethod si:backend-load-average ((b darwin-sysinfo-backend))
  (cffi:with-foreign-object (avg :double 3)
    (unless (= 3 (%getloadavg avg 3))
      (error 'si:sysinfo-error :message "getloadavg failed"))
    (values (cffi:mem-aref avg :double 0)
            (cffi:mem-aref avg :double 1)
            (cffi:mem-aref avg :double 2))))

(defmethod si:backend-boot-time ((b darwin-sysinfo-backend))
  ;; struct timeval; psutil keeps whole seconds.
  (with-sysctlbyname (tv "kern.boottime" 16)
    (float (cffi:mem-ref tv :int64 0) 1d0)))
