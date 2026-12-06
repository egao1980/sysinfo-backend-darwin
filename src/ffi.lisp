(in-package #:sysinfo-backend-darwin)

;;; libSystem through CFFI. Struct offsets are from the macOS SDK headers
;;; (checked with offsetof on macOS 27 / arm64; tests/backend-test.lisp
;;; repeats the checks that can be made from Lisp).

;;; errno

(cffi:defcfun ("__error" %errno-location) :pointer)

(defun errno () (cffi:mem-ref (%errno-location) :int))

(cffi:defcfun ("strerror" %strerror) :string (errnum :int))

(defconstant +eperm+ 1)
(defconstant +esrch+ 3)
(defconstant +enomem+ 12)
(defconstant +einval+ 22)

(defun os-error (what &optional (code (errno)))
  (error 'si:sysinfo-error
         :message (format nil "~a: ~a" what (%strerror code))
         :cause code))

;;; sysctl

(cffi:defcfun ("sysctl" %sysctl) :int
  (name :pointer) (namelen :uint) (oldp :pointer) (oldlenp :pointer)
  (newp :pointer) (newlen :size))

(cffi:defcfun ("sysctlbyname" %sysctlbyname) :int
  (name :string) (oldp :pointer) (oldlenp :pointer) (newp :pointer) (newlen :size))

(defun sysctlbyname-value (name type)
  "Fixed-size sysctl by NAME read as CFFI TYPE, or NIL when it fails."
  (cffi:with-foreign-objects ((buf type) (len :size))
    (setf (cffi:mem-ref len :size) (cffi:foreign-type-size type))
    (when (zerop (%sysctlbyname name buf len (cffi:null-pointer) 0))
      (cffi:mem-ref buf type))))

(defmacro with-sysctlbyname ((ptr name size) &body body)
  "Run BODY with PTR → SIZE bytes of sysctl NAME. Fails → SYSINFO-ERROR."
  (let ((len (gensym "LEN")))
    `(cffi:with-foreign-objects ((,ptr :uint8 ,size) (,len :size))
       (setf (cffi:mem-ref ,len :size) ,size)
       (unless (zerop (%sysctlbyname ,name ,ptr ,len (cffi:null-pointer) 0))
         (os-error (format nil "sysctlbyname ~a" ,name)))
       ,@body)))

(defun call-with-sysctl-mib (mib function)
  "Read the variable-size sysctl MIB (list of ints): size, allocate, read
\(retrying while it grows). Calls FUNCTION with (pointer length); returns
its value. → NIL (FUNCTION not called) when the sysctl fails; errno is kept."
  (let ((n (length mib)))
    (cffi:with-foreign-objects ((name :int n) (len :size))
      (loop for x in mib for i from 0 do (setf (cffi:mem-aref name :int i) x))
      (loop repeat 8
            do (setf (cffi:mem-ref len :size) 0)
               (unless (zerop (%sysctl name n (cffi:null-pointer) len (cffi:null-pointer) 0))
                 (return nil))
               (let ((size (+ (cffi:mem-ref len :size) 4096)))
                 (setf (cffi:mem-ref len :size) size)
                 (let ((buf (cffi:foreign-alloc :uint8 :count size)))
                   (unwind-protect
                        (cond ((zerop (%sysctl name n buf len (cffi:null-pointer) 0))
                               (return (funcall function buf (cffi:mem-ref len :size))))
                              ((/= (errno) +enomem+) (return nil)))
                     (cffi:foreign-free buf))))))))

;;; Mach

(cffi:defcfun ("mach_host_self" %mach-host-self) :uint32)
(cffi:defcfun ("mach_port_deallocate" %mach-port-deallocate) :int (task :uint32) (name :uint32))
(cffi:defcfun ("host_statistics" %host-statistics) :int
  (host :uint32) (flavor :int) (info :pointer) (count :pointer))
(cffi:defcfun ("host_statistics64" %host-statistics64) :int
  (host :uint32) (flavor :int) (info :pointer) (count :pointer))
(cffi:defcfun ("host_processor_info" %host-processor-info) :int
  (host :uint32) (flavor :int) (count :pointer) (info :pointer) (info-count :pointer))
(cffi:defcfun ("vm_deallocate" %vm-deallocate) :int
  (task :uint32) (address :uintptr) (size :uintptr))
(cffi:defcfun ("mach_timebase_info" %mach-timebase-info) :int (info :pointer))

(defun mach-task-self ()
  (cffi:mem-ref (cffi:foreign-symbol-pointer "mach_task_self_") :uint32))

(defmacro with-mach-host ((host) &body body)
  `(let ((,host (%mach-host-self)))
     (unwind-protect (progn ,@body)
       (%mach-port-deallocate (mach-task-self) ,host))))

(defun mach-ticks-per-second ()
  "Process CPU times (proc_taskinfo) are Mach absolute time units: ns on
Intel, 1/24 MHz on Apple Silicon."
  (cffi:with-foreign-object (tb :uint32 2)
    (%mach-timebase-info tb)
    (/ 1d9 (/ (cffi:mem-aref tb :uint32 0) (cffi:mem-aref tb :uint32 1)))))

;;; libc

(cffi:defcfun ("getpagesize" %getpagesize) :int)
(cffi:defcfun ("getpid" %getpid) :int)
(cffi:defcfun ("kill" %kill) :int (pid :int) (sig :int))
(cffi:defcfun ("getloadavg" %getloadavg) :int (loadavg :pointer) (nelem :int))
(cffi:defcfun ("access" %access) :int (path :string) (mode :int))

(cffi:defcfun ("getpwuid_r" %getpwuid-r) :int
  (uid :uint32) (pwd :pointer) (buf :pointer) (buflen :size) (result :pointer))

(defun username (uid)
  "Login name for UID, or the uid as a string when there is none (psutil)."
  (cffi:with-foreign-objects ((pwd :uint8 72) (buf :char 4096) (result :pointer))
    (if (and (zerop (%getpwuid-r uid pwd buf 4096 result))
             (not (cffi:null-pointer-p (cffi:mem-ref result :pointer))))
        (cffi:foreign-string-to-lisp (cffi:mem-ref pwd :pointer))  ; pw_name @0
        (princ-to-string uid))))

(defun c-string (ptr offset max)
  "NUL-terminated (at most MAX bytes) UTF-8 string at PTR + OFFSET. Bad
UTF-8 (argv, mount names are bytes) decodes to replacement characters."
  (let* ((p (cffi:inc-pointer ptr offset))
         (n (or (loop for i below max
                      when (zerop (cffi:mem-aref p :uint8 i)) return i)
                max))
         (babel-encodings:*suppress-character-coding-errors* t))
    (cffi:foreign-string-to-lisp p :count n)))
