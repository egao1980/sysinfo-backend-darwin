(in-package #:sysinfo-backend-darwin)

;;; sysctl {CTL_NET, PF_ROUTE, 0, 0, NET_RT_IFLIST2, 0}: a run of routing
;;; messages; RTM_IFINFO2 ones carry struct if_msghdr2 (64-bit counters in
;;; if_data64 at +32) followed by the interface's struct sockaddr_dl (+160).

(defconstant +rtm-ifinfo2+ 18)

(defun %parse-iflist2 (buf len)
  (loop with off = 0
        while (< (+ off 4) len)
        for msglen = (cffi:mem-ref buf :uint16 off)
        for type = (cffi:mem-ref buf :uint8 (+ off 3))
        until (zerop msglen)
        when (= type +rtm-ifinfo2+)
          collect (let* ((data (+ off 32))
                         (sdl (+ off 160))
                         (nlen (cffi:mem-ref buf :uint8 (+ sdl 5))))
                    (flet ((u64 (o) (cffi:mem-ref buf :uint64 (+ data o))))
                      (si:make-net-io-counters
                       :name (c-string buf (+ sdl 8) nlen)
                       :bytes-sent (u64 72) :bytes-recv (u64 64)
                       :packets-sent (u64 40) :packets-recv (u64 24)
                       :errin (u64 32) :errout (u64 48)
                       :dropin (u64 96) :dropout 0)))
        do (incf off msglen)))

(defmethod si:backend-net-io-counters ((b darwin-sysinfo-backend))
  (or (call-with-sysctl-mib '(4 17 0 0 6 0) #'%parse-iflist2)
      (os-error "sysctl NET_RT_IFLIST2")))
