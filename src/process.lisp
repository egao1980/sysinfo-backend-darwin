(in-package #:sysinfo-backend-darwin)

;;; As psutil: struct kinfo_proc (sysctl KERN_PROC_PID; any process, zombies
;;; too) for identity, proc_pidinfo(PROC_PIDTASKINFO) for memory / CPU /
;;; threads (own processes unless root), proc_pidpath for exe,
;;; KERN_PROCARGS2 for argv.

(cffi:defcfun ("proc_listallpids" %proc-listallpids) :int (buffer :pointer) (size :int))
(cffi:defcfun ("proc_pidinfo" %proc-pidinfo) :int
  (pid :int) (flavor :int) (arg :uint64) (buffer :pointer) (size :int))
(cffi:defcfun ("proc_pidpath" %proc-pidpath) :int
  (pid :int) (buffer :pointer) (size :uint32))

(defconstant +kinfo-proc-size+ 648)
(defconstant +proc-pidtaskinfo+ 4)
(defconstant +proc-taskinfo-size+ 96)

(defparameter +status-keywords+
  #(nil :idle :running :sleeping :stopped :zombie)
  "p_stat: SIDL 1, SRUN 2, SSLEEP 3, SSTOP 4, SZOMB 5.")

(defun %convert-status (p-stat p-flag e-flag)
  "Status keyword as psutil's convert_status: p_stat is SRUN for nearly
every process, so p_flag / e_flag decide (giampaolo/psutil#2675)."
  (cond ((= p-stat 5) :zombie)
        ((= p-stat 4) :stopped)
        ((logtest p-flag #x200) :idle)      ; P_SYSTEM
        ((logtest p-flag #x2000) :idle)     ; P_WEXIT
        ((logtest p-flag #x10) :idle)       ; P_PPWAIT
        ((logtest e-flag #x2) :sleeping)    ; EPROC_SLEADER
        (t (aref +status-keywords+ (min 5 (max 0 p-stat))))))

(defmethod si:backend-current-pid ((b darwin-sysinfo-backend))
  (%getpid))

(defun %pid-alive-p (pid)
  (or (zerop pid)
      (zerop (%kill pid 0))
      (= (errno) +eperm+)))

(defmethod si:backend-pid-exists-p ((b darwin-sysinfo-backend) pid)
  (and (<= pid #x7fffffff) (%pid-alive-p pid)))

(defun %kinfo-proc (pid)
  "→ plist of kinfo_proc fields, or NIL when PID does not exist."
  (call-with-sysctl-mib
   (list 1 14 1 pid)                    ; CTL_KERN KERN_PROC KERN_PROC_PID pid
   (lambda (kp len)
     (when (>= len +kinfo-proc-size+)
       (list :ppid (cffi:mem-ref kp :int32 560)                    ; e_ppid
             :uid (cffi:mem-ref kp :uint32 392)                    ; e_pcred.p_ruid
             :status (%convert-status (cffi:mem-ref kp :int8 36)   ; p_stat
                                      (cffi:mem-ref kp :int32 32)  ; p_flag
                                      (cffi:mem-ref kp :int32 612)) ; e_flag
             :nice (cffi:mem-ref kp :int8 242)                     ; p_nice
             :comm (c-string kp 243 17)                            ; p_comm
             :start (+ (cffi:mem-ref kp :int64 0)                  ; p_starttime
                       (/ (cffi:mem-ref kp :int32 8) 1d6)))))))

(defmethod si:backend-pids ((b darwin-sysinfo-backend))
  (let ((n (%proc-listallpids (cffi:null-pointer) 0)))
    (when (minusp n) (os-error "proc_listallpids"))
    (let ((cap (+ n 64)))
      (cffi:with-foreign-object (buf :int cap)
        (let* ((n (%proc-listallpids buf (* 4 cap)))
               (pids (loop for i below (max n 0) collect (cffi:mem-aref buf :int i))))
          ;; Some macOS versions leave out pid 0; psutil adds it back.
          (when (and (not (member 0 pids)) (%kinfo-proc 0))
            (push 0 pids))
          (sort (remove-duplicates pids) #'<))))))

(defun %task-info (pid)
  "→ (values virtual resident user-ticks system-ticks threads) or NIL when
refused. Signals NO-SUCH-PROCESS when PID is gone."
  (cffi:with-foreign-pointer (ti +proc-taskinfo-size+)
    (let ((n (%proc-pidinfo pid +proc-pidtaskinfo+ 0 ti +proc-taskinfo-size+)))
      (cond ((= n +proc-taskinfo-size+)
             (values (cffi:mem-ref ti :uint64 0) (cffi:mem-ref ti :uint64 8)
                     (cffi:mem-ref ti :uint64 16) (cffi:mem-ref ti :uint64 24)
                     (cffi:mem-ref ti :int32 84)))
            ((and (= (errno) +esrch+) (not (%pid-alive-p pid)))
             (error 'si:no-such-process :pid pid))
            (t nil)))))

(defun %exe (pid)
  (cffi:with-foreign-pointer (buf 4096)
    (let ((n (%proc-pidpath pid buf 4096)))
      (and (plusp n) (c-string buf 0 n)))))

(defparameter *mach-ticks-per-second* nil)

(defun %mach-tps ()
  (or *mach-ticks-per-second*
      (setf *mach-ticks-per-second* (mach-ticks-per-second))))

(defmethod si:backend-process-info ((b darwin-sysinfo-backend) pid)
  (let ((kp (and (<= pid #x7fffffff) (%kinfo-proc pid))))
    (unless kp (error 'si:no-such-process :pid pid))
    (let ((status (getf kp :status))
          (comm (getf kp :comm)))
      (multiple-value-bind (vms rss utime stime threads)
          (if (eq status :zombie) nil (%task-info pid))
        (let ((tps (%mach-tps)))
          (si:make-process-info
           :pid pid
           :ppid (getf kp :ppid)
           :name (%full-name pid comm)
           :exe (and (not (eq status :zombie)) (%exe pid))
           :status status
           :uid (getf kp :uid)
           :username (username (getf kp :uid))
           :create-time (float (getf kp :start) 1d0)
           :num-threads threads
           :rss rss :vms vms
           :cpu-user (and utime (/ utime tps))
           :cpu-system (and stime (/ stime tps))
           :nice (getf kp :nice)))))))

;;; argv (KERN_PROCARGS2): int argc, exec path, NUL padding, argv[argc], env…

(defun %parse-procargs (buf len)
  (let ((argc (cffi:mem-ref buf :int32 0))
        (pos 4))
    (flet ((skip-string ()
             (loop while (and (< pos len) (/= 0 (cffi:mem-ref buf :uint8 pos))) do (incf pos)))
           (skip-nuls ()
             (loop while (and (< pos len) (= 0 (cffi:mem-ref buf :uint8 pos))) do (incf pos))))
      (skip-string)                     ; exec path
      (skip-nuls)
      (loop repeat argc
            while (< pos len)
            collect (let ((start pos))
                      (skip-string)
                      (prog1 (c-string buf start (- pos start))
                        (incf pos)))))))

(defun %procargs (pid)
  "→ argv list, or NIL when refused / gone (errno says which)."
  (call-with-sysctl-mib (list 1 49 pid) #'%parse-procargs))  ; KERN_PROCARGS2

(defmethod si:backend-process-cmdline ((b darwin-sysinfo-backend) pid)
  (when (> pid #x7fffffff) (error 'si:no-such-process :pid pid))
  (or (%procargs pid)
      (let ((kp (%kinfo-proc pid)))
        (cond ((null kp) (error 'si:no-such-process :pid pid))
              ((eq :zombie (getf kp :status)) (error 'si:zombie-process :pid pid))
              ;; EINVAL also means another user's process.
              (t (error 'si:access-denied :pid pid :message "KERN_PROCARGS2"))))))

(defun %full-name (pid comm)
  "p_comm is cut at 16 bytes; psutil then takes argv[0]'s basename when it
starts with p_comm."
  (if (< (length comm) 15)
      comm
      (let ((argv (%procargs pid)))
        (or (and argv
                 (let* ((a0 (first argv))
                        (base (subseq a0 (1+ (or (position #\/ a0 :from-end t) -1)))))
                   (and (> (length base) (length comm))
                        (string= comm base :end2 (length comm))
                        base)))
            comm))))
