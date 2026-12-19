;;;; -*- indent-tabs-mode: nil -*-

(defpackage #:slynk-miser
  (:use #:cl)
  (:import-from #:slynk-backend
                #:defimplementation #:import-slynk-mop-symbols #:import-to-slynk-mop)
  (:import-from #:miser-internal/kernel/primitives #:%primitive)
  (:import-from #:miser-internal/streams/streams #:file-stream-fd #:make-fd-stream))
(in-package #:slynk-miser)

(import-slynk-mop-symbols
 :miser-mop '(:class-name :method-qualifiers :slot-definition-documentation))
(import-to-slynk-mop '(cl:class-name cl:method-qualifiers))

(defun slynk-mop:slot-definition-documentation (slot)
  (documentation slot t))

(defimplementation gray-package-name ()
  "MISER-GRAY")

(defun check-socket-result (operation result)
  (when (and (integerp result) (minusp result))
    (error "~A: ~A" operation (%primitive 'os-error-message result)))
  result)

(defimplementation create-socket (host port &key backlog)
  (let* ((addresses (check-socket-result "getaddrinfo"
                                        (%primitive 'os-lookup (coerce host 'simple-string))))
         (address (or (and (plusp (length addresses)) (svref addresses 0))
                      (error "Could not resolve ~S." host)))
         (family (ecase (length address) (4 4) (16 6)))
         (fd (check-socket-result "socket" (%primitive 'os-socket family nil)))
         (listening nil))
    (unwind-protect
         (progn
           ;; Miser socket option 1 is SO_REUSEADDR.
           (check-socket-result "setsockopt" (%primitive 'os-socket-option fd 1 t))
           (check-socket-result "bind" (%primitive 'os-bind fd address port))
           (check-socket-result "listen" (%primitive 'os-listen fd (or backlog 5)))
           (setf listening t)
           fd)
      (unless listening
        (%primitive 'os-close fd)))))

(defimplementation local-port (socket)
  (svref (check-socket-result "getsockname" (%primitive 'os-socket-address socket nil)) 1))

(defimplementation close-socket (socket)
  (check-socket-result "close" (%primitive 'os-close socket)))

(defimplementation accept-connection (socket &key external-format buffering timeout)
  (declare (ignore timeout))
  (let ((fd (loop for result = (check-socket-result "accept" (%primitive 'os-accept socket))
                  when result return result))
        (stream nil))
    (unwind-protect
         (setf stream (make-fd-stream fd :direction :io
                                      :element-type (if external-format
                                                        'character
                                                        '(unsigned-byte 8))
                                      :external-format (or external-format :default)
                                      :buffering (ecase buffering
                                                   ((nil) :none)
                                                   ((t) :full)
                                                   (:line :line))))
      (unless stream
        (%primitive 'os-close fd)))))

(defimplementation wait-for-input (streams &optional timeout)
  (let* ((descriptors
           (loop for stream in streams
                 for fd = (and (typep stream 'file-stream) (file-stream-fd stream))
                 ;; Miser's poll only supports sockets on Windows.
                 when (and fd #+win32 (vectorp (%primitive 'os-socket-address fd nil)))
                   collect (cons stream fd)))
         (poll-streams (mapcar #'car descriptors))
         (buffered (remove-if-not #'listen poll-streams)))
    (or buffered
        (when descriptors
          (let ((ready (check-socket-result
                        "poll"
                        (%primitive 'os-poll (map 'vector #'cdr descriptors)
                                    (etypecase timeout
                                      (null nil)
                                      ((eql t) 0)
                                      (real (ceiling (* timeout 1000000))))))))
            (if ready
                (loop for stream in poll-streams for flag across ready
                      when flag collect stream)
                :interrupt))))))

(defimplementation getpid ()
  (miser-sys:getpid))

;;; Debugger

(defimplementation call-with-debugger-hook (hook fun)
  (let ((*debugger-hook* hook)
        ;; In batch mode Miser's invoke hook normally exits before consulting
        ;; *DEBUGGER-HOOK*. Defer to the latter so MREPL can bind its own hook.
        ;; BREAK clears *DEBUGGER-HOOK*, so handle it through the invoke hook.
        (miser-ext:*invoke-debugger-hook*
          (when hook
            (lambda (condition old-hook)
              (unless *debugger-hook*
                (funcall hook condition old-hook))))))
    (funcall fun)))

(defvar *debugger-frames*)

(defimplementation call-with-debugging-environment (debugger-loop-fn)
  (let ((*debugger-frames*
          (miser-internal/conditions/debugger::%frames most-positive-fixnum)))
    (funcall debugger-loop-fn)))

(defimplementation compute-backtrace (start end)
  (loop for frame in *debugger-frames* for index from 0
        while (or (null end) (< index end))
        when (>= index start) collect frame))

(defimplementation print-frame (frame stream)
  (prin1 (or (nth-value 2 (function-lambda-expression frame)) '(lambda)) stream))
