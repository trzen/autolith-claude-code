(in-package #:autolith-claude-code)

;;;; Pipe-backed SSE stream wrapper that invokes an on-cancel hook if Autolith
;;;; closes the stream before the reply finishes.

(defclass reply-stream (sb-gray:fundamental-character-input-stream)
  ((inner              :initarg :inner     :reader reply-stream-inner)
   (on-cancel          :initarg :on-cancel :reader reply-stream-on-cancel)
   (continuation-usage :initform nil       :accessor reply-stream-continuation-usage))
  (:documentation "Character input stream that notifies ON-CANCEL when closed
and carries extra token usage accumulated across automatic CLI continuations."))

(defmethod sb-gray:stream-read-char ((stream reply-stream))
  (read-char (reply-stream-inner stream) nil :eof))

(defmethod sb-gray:stream-unread-char ((stream reply-stream) character)
  (unread-char character (reply-stream-inner stream)))

(defmethod sb-gray:stream-read-char-no-hang ((stream reply-stream))
  (read-char-no-hang (reply-stream-inner stream) nil :eof))

(defmethod sb-gray:stream-listen ((stream reply-stream))
  (listen (reply-stream-inner stream)))

(defmethod sb-gray:stream-read-line ((stream reply-stream))
  (multiple-value-bind (line missing-newline-p)
      (read-line (reply-stream-inner stream) nil nil)
    (if line
        (values line missing-newline-p)
        (values "" t))))

(defmethod sb-gray:stream-read-sequence ((stream reply-stream) sequence &optional (start 0) end)
  (read-sequence sequence (reply-stream-inner stream) :start start :end end))

(defmethod open-stream-p ((stream reply-stream))
  (open-stream-p (reply-stream-inner stream)))

(defmethod close ((stream reply-stream) &key abort)
  (prog1 (close (reply-stream-inner stream) :abort abort)
    (when (reply-stream-on-cancel stream)
      (funcall (reply-stream-on-cancel stream)))))

(defparameter *emit-timeout-seconds* 300
  "Maximum seconds an SSE write waits for Autolith to drain the pipe.")

(defun make-pipe ()
  (sb-sys:without-interrupts
    (multiple-value-bind (read write) (sb-posix:pipe)
      (let ((reader nil)
            (writer nil)
            (ok-p   nil))
        (unwind-protect
             (progn
               (set-fd-nonblocking write)
               (setf reader (sb-sys:make-fd-stream read :input t :buffering :full
                                                        :external-format :utf-8 :auto-close t)
                     ;; Unbuffered binary fd-stream so ALL writes go through our
                     ;; nonblocking poll(2) writer and (close writer) never blocks in
                     ;; SBCL's internal flush/wait-until-fd-usable loop.
                     writer (sb-sys:make-fd-stream write :output t :buffering :none
                                                         :element-type '(unsigned-byte 8)
                                                         :auto-close t)
                     ok-p   t)
               (values reader writer))
          (unless ok-p
            (if reader
                (ignore-errors (close reader :abort t))
                (ignore-errors (sb-posix:close read)))
            (if writer
                (ignore-errors (close writer :abort t))
                (ignore-errors (sb-posix:close write)))))))))

(defun write-sse-text (writer text &key cancel-p (timeout *emit-timeout-seconds*))
  (write-octets-bounded writer
                        (sb-ext:string-to-octets text :external-format :utf-8)
                        :timeout timeout :cancel-p cancel-p))

(defun emit (writer event &key cancel-p (timeout *emit-timeout-seconds*))
  (write-sse-text writer
                  (format nil "event: ~A~%data: ~A~2%" (at event "type") (json-encode event))
                  :cancel-p cancel-p :timeout timeout))

(defun emit-keepalive (writer &key cancel-p (timeout *emit-timeout-seconds*))
  (write-sse-text writer (format nil "data:~2%")
                  :cancel-p cancel-p :timeout timeout))
