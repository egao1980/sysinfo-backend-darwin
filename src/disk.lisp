(in-package #:sysinfo-backend-darwin)

;;; struct statfs (64-bit inodes): 2168 bytes.
(defconstant +statfs-size+ 2168)
(defconstant +mnt-nowait+ 2)

(cffi:defcfun (#+x86-64 "getfsstat$INODE64" #-x86-64 "getfsstat" %getfsstat) :int
  (buf :pointer) (bufsize :int) (mode :int))

(cffi:defcfun (#+x86-64 "statfs$INODE64" #-x86-64 "statfs" %statfs) :int
  (path :string) (buf :pointer))

;;; psutil's order and names (psutil/arch/osx/disk.c; it prints no nodev).
(defparameter +mount-flag-names+
  '((#x2 . "sync") (#x4 . "noexec") (#x8 . "nosuid") (#x20 . "union")
    (#x40 . "async") (#x100 . "exported") (#x400 . "quarantine")
    (#x1000 . "local") (#x2000 . "quota") (#x4000 . "rootfs")
    (#x8000 . "dovolfs") (#x100000 . "dontbrowse")
    (#x200000 . "ignore-ownership") (#x400000 . "automounted")
    (#x800000 . "journaled") (#x1000000 . "nouserxattr")
    (#x2000000 . "defwrite") (#x4000000 . "multilabel")
    (#x10000000 . "noatime")))

(defun %mount-options (flags)
  (cons (if (logtest flags 1) "ro" "rw")
        (loop for (bit . name) in +mount-flag-names+
              when (logtest flags bit) collect name)))

(defun %statfs-partition (ptr)
  (let ((device (c-string ptr 1112 1024)))
    (si:make-disk-partition
     :device (if (string= device "none") "" device)
     :mountpoint (c-string ptr 88 1024)
     :fstype (c-string ptr 72 16)
     :options (%mount-options (cffi:mem-ref ptr :uint32 64)))))

(defmethod si:backend-disk-partitions ((b darwin-sysinfo-backend) all)
  (let ((n (%getfsstat (cffi:null-pointer) 0 +mnt-nowait+)))
    (when (minusp n) (os-error "getfsstat"))
    ;; Room for mounts that appear between the two calls.
    (let ((size (* (+ n 8) +statfs-size+)))
      (cffi:with-foreign-pointer (buf size)
        (let ((n (%getfsstat buf size +mnt-nowait+)))
          (when (minusp n) (os-error "getfsstat"))
          (loop for i below n
                for p = (%statfs-partition (cffi:inc-pointer buf (* i +statfs-size+)))
                for device = (si:disk-partition-device p)
                ;; psutil all=False: the device is an existing absolute path.
                when (or all
                         (and (plusp (length device))
                              (char= #\/ (char device 0))
                              (zerop (%access device 0))))
                  collect p))))))

(cffi:defcfun ("getattrlist" %getattrlist) :int
  (path :string) (attrlist :pointer) (buf :pointer) (size :size) (options :uint32))

(defun %volume-space-used (path)
  "ATTR_VOL_SPACEUSED: bytes used by PATH's own APFS volume, not by its
siblings in the container (psutil#2152). NIL when unavailable."
  (cffi:with-foreign-objects ((al :uint8 24) (buf :uint8 16))
    (dotimes (i 24) (setf (cffi:mem-aref al :uint8 i) 0))
    ;; struct attrlist: bitmapcount = ATTR_BIT_MAP_COUNT, volattr at +8.
    (setf (cffi:mem-ref al :uint16 0) 5
          (cffi:mem-ref al :uint32 8) (logior #x80000000 #x00800000))
    (and (zerop (%getattrlist path al buf 16 0))
         (cffi:mem-ref buf :int64 4))))

(defmethod si:backend-disk-usage ((b darwin-sysinfo-backend) path)
  ;; statfs is 64-bit on macOS (statvfs block counts are 32-bit). USED is
  ;; the volume's own space where APFS reports it, as psutil.
  (cffi:with-foreign-pointer (buf +statfs-size+)
    (unless (zerop (%statfs path buf))
      (os-error (format nil "statfs ~a" path)))
    (let* ((bsize (cffi:mem-ref buf :uint32 0))
           (blocks (cffi:mem-ref buf :uint64 8))
           (bfree (cffi:mem-ref buf :uint64 16))
           (bavail (cffi:mem-ref buf :uint64 24))
           (total (* blocks bsize))
           (used (or (%volume-space-used path) (* (- blocks bfree) bsize)))
           (free (* bavail bsize)))
      (si:make-disk-usage :total total :used used :free free
                          :percent (si:usage-percent used (+ used free))))))
