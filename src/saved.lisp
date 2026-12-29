(in-package #:autolith-claude-code)

;;;; Where each finished reply is in the sessions that the CLI saves, so a new
;;;; process can resume there with the same prompt cache. Losing these files only
;;;; costs a replay.

(defparameter *maximum-saved-replies* 256
  "Maximum reply resume points kept per conversation after compaction.")

(defvar *cache-directory* nil
  "Optional directory pathname override for saved reply resume points.")

(defvar *saved-replies-lock*
  (sb-thread:make-mutex :name "claude-code saved replies"))

(defun make-uuid ()
  (let ((bytes (ironclad:random-data 16)))
    (setf (ldb (byte 4 4) (aref bytes 6)) 4
          (ldb (byte 2 6) (aref bytes 8)) 2)
    (let ((hex (ironclad:byte-array-to-hex-string bytes)))
      (format nil "~{~A~^-~}" (loop for (start end) in '((0 8) (8 12) (12 16) (16 20) (20 32))
                                    collect (subseq hex start end))))))

(defun saved-replies-path (conversation &optional (cache-dir *cache-directory*))
  (if cache-dir
      (merge-pathnames conversation (uiop:ensure-directory-pathname cache-dir))
      (uiop:xdg-cache-home "autolith-claude-code/" conversation)))

(defun encode-saved-token (value)
  "Encode optional string VALUE for the saved-replies file: NIL -> \"-\", string -> string."
  (if (stringp value) value "-"))

(defun decode-saved-token (token)
  (unless (equal token "-") token))

(defun valid-context-digest-p (token)
  (and (stringp token)
       (= (length token) 32)
       (every (lambda (ch) (digit-char-p ch 16)) token)))

(defun parse-saved-entry (line)
  "Parse a 5-column LINE into (KEY SESSION-ID MESSAGE-ID CONTEXT-DIGEST EFFORT), or NIL."
  (let ((parts (uiop:split-string line)))
    (when (= (length parts) 5)
      (let ((ctx-token (fourth parts)))
        (when (or (equal ctx-token "-") (valid-context-digest-p ctx-token))
          (list (first parts)
                (second parts)
                (third parts)
                (decode-saved-token ctx-token)
                (decode-saved-token (fifth parts))))))))

(defun read-saved-entries (path)
  "Return deduplicated (KEY SESSION-ID MESSAGE-ID CONTEXT-DIGEST EFFORT) entries, newest last."
  (let ((entries '()))
    (with-open-file (stream path :if-does-not-exist nil)
      (when stream
        (loop for line = (read-line stream nil)
              while line
              for entry = (parse-saved-entry line)
              when entry do (push entry entries))))
    (let ((seen (make-hash-table :test 'equal))
          (kept '()))
      (dolist (entry entries kept)
        (unless (gethash (first entry) seen)
          (setf (gethash (first entry) seen) t)
          (push entry kept))))))

(defun prune-saved-replies (path)
  "Atomically compact PATH to at most *MAXIMUM-SAVED-REPLIES* newest unique entries."
  (let* ((entries (read-saved-entries path))
         (trimmed (if (> (length entries) *maximum-saved-replies*)
                      (nthcdr (- (length entries) *maximum-saved-replies*) entries)
                      entries))
         (temp (make-pathname :name (format nil "~A.tmp.~A" (pathname-name path) (make-uuid))
                              :type nil
                              :defaults path)))
    (unwind-protect
         (progn
           (with-open-file (stream temp :direction :output :if-exists :supersede
                                        :if-does-not-exist :create)
             (dolist (entry trimmed)
               (format stream "~A ~A ~A ~A ~A~%"
                       (first entry) (second entry) (third entry)
                       (encode-saved-token (fourth entry))
                       (encode-saved-token (fifth entry)))))
           (uiop:rename-file-overwriting-target temp path))
      (when (probe-file temp)
        (ignore-errors (delete-file temp))))))

(defun save-reply (conversation key session-id message-id
                   &key context-state effort (cache-dir *cache-directory*))
  (ignore-errors
   (sb-thread:with-mutex (*saved-replies-lock*)
     (let ((path (saved-replies-path conversation cache-dir))
           (size 0))
       (ensure-directories-exist path)
       (with-open-file (stream path :direction :output :if-exists :append
                                    :if-does-not-exist :create)
         (format stream "~A ~A ~A ~A ~A~%"
                 key session-id message-id
                 (encode-saved-token context-state)
                 (encode-saved-token effort))
         (setf size (file-length stream)))
       (when (> size (* *maximum-saved-replies* 280))
         (prune-saved-replies path))))))

(defun saved-replies (conversation &optional (cache-dir *cache-directory*))
  "Return a table from reply key to (SESSION-ID MESSAGE-ID CONTEXT-DIGEST EFFORT)."
  (let ((table (make-hash-table :test 'equal)))
    (ignore-errors
     (sb-thread:with-mutex (*saved-replies-lock*)
       (with-open-file (stream (saved-replies-path conversation cache-dir) :if-does-not-exist nil)
         (when stream
           (loop for line = (read-line stream nil)
                 while line
                 for entry = (parse-saved-entry line)
                 when entry
                   do (setf (gethash (first entry) table) (rest entry)))))))
    table))
