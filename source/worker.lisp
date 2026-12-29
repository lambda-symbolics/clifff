(in-package #:clifff)

;;;; -- Worker Protocol --

(defparameter *worker-protocol-version* 1
  "The private protocol shared by clifff worker processes.")

(define-condition worker-protocol-error (error)
  ((message
    :initarg       :message
    :reader        worker-protocol-error-message
    :type          string
    :documentation "What went wrong in the exchange with the helper.")
   (form
    :initarg       :form
    :initform      nil
    :reader        worker-protocol-error-form
    :type          t
    :documentation "The form the helper sent, or NIL when it sent none."))
  (:report
   (lambda (condition stream)
     (format stream "~A~@[: ~S~]"
             (worker-protocol-error-message condition)
             (worker-protocol-error-form condition))))
  (:documentation "The helper closed its stream or sent a form outside the protocol.

The parent restarts the helper and retries once after this condition."))

(defun worker--write-form (stream form)
  "Write one portable protocol FORM to STREAM and flush it."
  (with-standard-io-syntax
    (write form :stream stream :circle t)
    (terpri stream)
    (finish-output stream))
  nil)

(defun worker--read-message (stream eof-value)
  "Read one request or response with the protocol's reader settings."
  (with-standard-io-syntax
    (let ((*read-eval* nil))
      (read stream nil eof-value))))

(defun worker--read-form (stream)
  "Read one portable helper response, or signal a protocol error on EOF."
  (let* ((end-marker (gensym "CLIFFF-WORKER-END-"))
         (form       (worker--read-message stream end-marker)))
    (when (eq form end-marker)
      (error 'worker-protocol-error
             :message "The clifff helper closed its response stream."))
    form))

(defun worker--response-p (value request-id)
  "Return true when VALUE is a complete response for REQUEST-ID."
  (and (listp value)
       (eq (first value) ':clifff-response)
       (= (or (getf (rest value) :version) 0)
          *worker-protocol-version*)
       (= (or (getf (rest value) :id) 0) request-id)
       (member (getf (rest value) :status) '(:ok :error))
       (let ((content (getf (rest value) :content)))
         (or (stringp content)
             (and (eq (getf (rest value) :status) ':ok)
                  (listp content)
                  (eq (getf content :kind) ':files))))
       t))


;;;; -- Parent-Side Lifecycle --

(defclass worker ()
  ((command
    :initarg       :command
    :reader        worker--command
    :type          list
    :documentation "The argv list starting a process that calls WORKER-MAIN.")
   (log-pathname
    :initarg       :log-pathname
    :initform      nil
    :accessor      worker--log-pathname
    :type          (or null pathname)
    :documentation "The private file receiving helper diagnostics, or NIL before configuration.")
   (process
    :initform      nil
    :accessor      worker-process
    :type          t
    :documentation "The live helper process, or NIL.")
   (input
    :initform      nil
    :accessor      worker--input
    :type          t
    :documentation "The request stream connected to the helper.")
   (output
    :initform      nil
    :accessor      worker--output
    :type          t
    :documentation "The response stream connected to the helper.")
   (next-request-id
    :initform      1
    :accessor      worker--next-request-id
    :type          (integer 1)
    :documentation "The next request identifier sent to the helper.")
   (owned-signature
    :initform      nil
    :accessor      worker--owned-signature
    :type          list
    :documentation "The last library, workspace and cache acknowledged by the helper.")
   (lock
    :initform      (make-lock "clifff worker")
    :reader        worker--lock
    :type          t
    :documentation "Serialize helper lifecycle and request exchange."))
  (:documentation "A restartable process containing a native fff index."))

(defun make-worker (&key command log-pathname)
  "Create a lazy supervised fff worker started with COMMAND."
  (unless (and (listp command)
               command
               (every #'stringp command))
    (clifff--fail ':worker "COMMAND must be a non-empty list of strings."))
  (unless (or (null log-pathname) (pathnamep log-pathname))
    (clifff--fail ':worker "LOG-PATHNAME must be NIL or a pathname."))
  (make-instance 'worker :command command :log-pathname log-pathname))

(defun worker--alive-p (worker)
  "Return true when WORKER has a live process and open protocol streams."
  (let ((process (worker-process worker)))
    (and process
         (uiop:process-alive-p process)
         (open-stream-p (worker--input worker))
         (open-stream-p (worker--output worker))
         t)))

(defun worker--detach-unlocked (worker)
  "Close inherited streams and forget WORKER without signaling its process."
  (dolist (stream (list (worker--input worker) (worker--output worker)))
    (when (and stream (open-stream-p stream))
      (handler-case (close stream :abort t)
        (stream-error ()
          nil))))
  (setf (worker-process worker) nil
        (worker--input worker) nil
        (worker--output worker) nil
        (worker--next-request-id worker) 1
        (worker--owned-signature worker) nil)
  nil)

(defun worker--close-unlocked (worker &key abort-p)
  "Close WORKER without a shutdown deadline, or abort a failed transport immediately."
  (let ((process       (worker-process worker))
        (input         (worker--input worker))
        (shutdown-sent nil))
    (when (and process (uiop:process-alive-p process))
      (when (and (not abort-p) input (open-stream-p input))
        (setf shutdown-sent
              (handler-case
                  (progn
                    (worker--write-form
                     input (list :clifff-shutdown :version *worker-protocol-version*))
                    t)
                (stream-error ()
                 nil))))
      (unless shutdown-sent
        ; mallet:suppress no-ignore-errors -- best-effort stop of a helper that may already be gone
        (ignore-errors (uiop:terminate-process process :urgent t))))
    (when process
      ; mallet:suppress no-ignore-errors -- best-effort reap of a helper that may already be gone
      (ignore-errors (uiop:wait-process process))))
  (worker--detach-unlocked worker))

(defun worker-close (worker)
  "Stop WORKER and its isolated native fff index."
  (with-lock-held ((worker--lock worker))
    (worker--close-unlocked worker)))

(defun worker-detach (worker)
  "Forget inherited WORKER streams without affecting the parent process."
  (with-lock-held ((worker--lock worker))
    (worker--detach-unlocked worker)))

(defun worker--start-unlocked (worker)
  "Start WORKER and validate its protocol handshake."
  (let ((log-pathname (worker--log-pathname worker)))
    (unless log-pathname
      (clifff--fail ':worker
                    "The worker needs a diagnostic LOG-PATHNAME before startup."))
    (ensure-directories-exist log-pathname)
    (with-open-file (stream log-pathname
                            :direction         :output
                            :if-exists         :append
                            :if-does-not-exist :create)
      (finish-output stream))
    (worker--close-unlocked worker :abort-p t)
    ;; Publish the child before an interrupt can leave it out of reach of cleanup.
    (#+sbcl sb-sys:without-interrupts #-sbcl progn
      (let ((process
              (uiop:launch-program
               (worker--command worker)
               :input                  :stream
               :output                 :stream
               :error-output           log-pathname
               :if-error-output-exists :append
               :wait                   nil)))
        (setf (worker-process worker) process
              (worker--input worker) (uiop:process-info-input process)
              (worker--output worker) (uiop:process-info-output process)
              (worker--next-request-id worker) 1)))
    (handler-case
        (let ((handshake (worker--read-form (worker--output worker))))
          (unless (equal handshake
                         (list :clifff-worker
                               :version *worker-protocol-version*))
            (error 'worker-protocol-error
                   :message "Invalid clifff helper handshake"
                   :form    handshake)))
      (error (cause)
        (clifff--fail
         ':worker
         (format nil "Could not start the clifff helper: ~A" cause)
         :pathname (first (worker--command worker))
         :cause    cause))))
  worker)

(defun worker--ensure-unlocked (worker)
  "Return a live WORKER, starting it when necessary."
  (unless (worker--alive-p worker)
    (worker--start-unlocked worker))
  worker)

(defun worker--request-form
    (request-id &key library-path base-path cache-directory operation arguments)
  "Return one complete helper request for OPERATION and ARGUMENTS."
  (list :clifff-request
        :version *worker-protocol-version*
        :id              request-id
        :library-path    (namestring library-path)
        :base-path       (namestring base-path)
        :cache-directory (namestring cache-directory)
        :operation       operation
        :arguments       arguments))

(defun worker--recover-unlocked (worker)
  "Stop WORKER and reset only the databases it acknowledged owning."
  (let ((signature (worker--owned-signature worker)))
    (worker--close-unlocked worker :abort-p t)
    (when signature
      (worker--reset-databases (pathname (third signature))))))

(defun worker--exchange
    (worker &key library-path base-path cache-directory operation arguments)
  "Exchange one request, returning content and an optional remote error."
  (worker--ensure-unlocked worker)
  (let ((request-id (worker--next-request-id worker))
        (signature  (mapcar #'namestring (list library-path base-path cache-directory))))
    (incf (worker--next-request-id worker))
    (worker--write-form
     (worker--input worker)
     (worker--request-form request-id :library-path    library-path
                                      :base-path       base-path
                                      :cache-directory cache-directory
                                      :operation       operation
                                      :arguments       arguments))
    (let ((response     (worker--read-form (worker--output worker)))
          (acknowledged nil))
      (when (and (listp response) (eq (first response) ':clifff-owned))
        (unless (and (eql (getf (rest response) :version) *worker-protocol-version*)
                     (eql (getf (rest response) :id) request-id)
                     (equal (getf (rest response) :signature) signature))
          (error 'worker-protocol-error
                 :message "Invalid clifff ownership acknowledgement" :form response))
        (setf (worker--owned-signature worker) signature
              acknowledged t
              response (worker--read-form (worker--output worker))))
      (unless (and (worker--response-p response request-id)
                   (or acknowledged (eq (getf (rest response) :status) ':error)))
        (error 'worker-protocol-error
               :message "Invalid or unacknowledged clifff helper response" :form response))
      (if (eq (getf (rest response) :status) ':ok)
          (values (getf (rest response) :content) nil)
          (values nil (getf (rest response) :content))))))

(defun worker--reset-databases (cache-directory)
  "Discard rebuildable databases while preserving native lockfile identity.

On BSD, LMDB identifies its System V semaphore set through the lockfile's
inode. After helper death, the next exclusive open reinitializes that set;
deleting the lockfile first would strand it until system restart."
  (dolist (name '("frecency/" "history/"))
    (let ((directory (merge-pathnames name cache-directory)))
      (when (probe-file directory)
        (dolist (file (uiop:directory-files directory))
          (unless (string= (file-namestring file) "lock.mdb")
            (delete-file file)))
        (dolist (child (uiop:subdirectories directory))
          (uiop:delete-directory-tree child :validate t)))))
  nil)

(defun worker--attempt (worker &rest arguments)
  "Exchange one request under WORKER's lock. Return the content, remote error
and local failure as separate values. Abort incomplete exchanges before another
caller can reuse the streams or send shutdown."
  (let ((complete-p nil)
        (failure    nil))
    (#+sbcl sb-sys:without-interrupts #-sbcl progn
      (unwind-protect
           (handler-case
               (multiple-value-prog1
                   (#+sbcl sb-sys:with-local-interrupts #-sbcl progn
                     (apply #'worker--exchange worker arguments))
                 (setf complete-p t))
             (error (cause)
               (setf failure cause)
               (values nil nil cause)))
        (unless complete-p
          ;; A failed reset must prevent a retry, but must not replace a cancellation.
          (handler-case (worker--recover-unlocked worker)
            (error (cause)
              (when failure (error cause)))))))))

(defun worker-request
    (worker &key library-path base-path cache-directory log-pathname
      operation arguments)
  "Run one search, resetting fff databases before one transport retry.
Return rendered text, or the file-result plist for :STRUCTURED-FILES."
  (unless (and (pathnamep library-path) (probe-file library-path))
    (clifff--fail ':worker "LIBRARY-PATH must name the fff C library."
                  :pathname library-path))
  (unless (and (pathnamep base-path) (probe-file base-path))
    (clifff--fail ':worker "BASE-PATH must name an existing directory."
                  :pathname base-path))
  (unless (pathnamep cache-directory)
    (clifff--fail ':worker "CACHE-DIRECTORY must be a pathname."))
  (unless (pathnamep log-pathname)
    (clifff--fail ':worker "LOG-PATHNAME must be a pathname."))
  (unless (keywordp operation)
    (clifff--fail ':worker "OPERATION must be a keyword."))
  (unless (handler-case (list-length arguments)
            (type-error () nil))
    (clifff--fail ':arguments "ARGUMENTS must be a proper list."))
  (when (member operation '(:multi-content :structured-multi-content))
    (setf arguments (cons (validate-literal-patterns (first arguments))
                          (rest arguments))))
  (let ((library-path    (truename library-path))
        (base-path       (uiop:ensure-directory-pathname (truename base-path)))
        (cache-directory (uiop:ensure-directory-pathname cache-directory))
        (log-pathname    log-pathname))
    (with-lock-held ((worker--lock worker))
      ;; Recover the old owner before a log switch can discard its process state.
      (when (and (worker-process worker) (not (worker--alive-p worker)))
        (worker--recover-unlocked worker))
      (when (or (not (equal log-pathname (worker--log-pathname worker)))
                (and (worker--owned-signature worker)
                     (not (equal (namestring library-path)
                                 (first (worker--owned-signature worker))))))
        (worker--close-unlocked worker))
      (setf (worker--log-pathname worker) log-pathname)
      (loop for attempt from 1 to 2
            do (multiple-value-bind (content remote-error failure)
                   (worker--attempt worker
                                    :library-path    library-path
                                    :base-path       base-path
                                    :cache-directory cache-directory
                                    :operation       operation
                                    :arguments       arguments)
                 (cond
                   (remote-error
                    (clifff--fail operation remote-error :pathname base-path :cause ':remote))
                   ((null failure)
                    (return content))
                   ((typep failure 'clifff-error)
                    (error failure))
                   ((= attempt 2)
                    (clifff--fail
                     operation
                     (format nil "The isolated fff helper failed twice: ~A Diagnostic log: ~A"
                             failure (worker--log-pathname worker))
                     :pathname base-path
                     :cause    failure))))))))

(defun worker-file-count
    (worker glob &key library-path base-path cache-directory log-pathname)
  "Return how many indexed files under BASE-PATH match GLOB, through WORKER.

The other arguments are those of WORKER-REQUEST. Hosts use the count to check
that a path filter names existing files before searching under it."
  (parse-integer
   (worker-request worker
                   :library-path    library-path
                   :base-path       base-path
                   :cache-directory cache-directory
                   :log-pathname    log-pathname
                   :operation       ':file-count
                   :arguments       (list glob))))


;;;; -- Child-Side Dispatch --

(defun worker--request-p (request)
  "Return true when REQUEST has the complete clifff protocol shape."
  (and (listp request)
       (eq (first request) ':clifff-request)
       (= (or (getf (rest request) :version) 0) *worker-protocol-version*)
       (integerp (getf (rest request) :id))
       (stringp (getf (rest request) :library-path))
       (stringp (getf (rest request) :base-path))
       (stringp (getf (rest request) :cache-directory))
       (keywordp (getf (rest request) :operation))
       (listp (getf (rest request) :arguments))
       t))

(defun worker--engine-signature (request)
  "Return the engine configuration identity carried by REQUEST."
  (list (getf (rest request) :library-path)
        (getf (rest request) :base-path)
        (getf (rest request) :cache-directory)))

(defun worker--make-engine (request)
  "Construct an engine from one validated worker REQUEST."
  (make-engine
   :library-path    (pathname (getf (rest request) :library-path))
   :base-path       (pathname (getf (rest request) :base-path))
   :cache-directory (pathname (getf (rest request) :cache-directory))))

(defun worker--dispatch (engine request)
  "Execute one validated worker REQUEST with ENGINE."
  (let ((arguments (getf (rest request) :arguments))
        (operation (getf (rest request) :operation)))
    (case operation
      (:files
       (render-file-result
        (apply #'engine-search-files engine arguments)))
      (:structured-files
       (apply #'engine-search-files engine arguments))
      (:content
       (render-content-result
        (apply #'engine-search-content engine arguments)))
      (:multi-content
       (render-content-result
        (apply #'engine-search-multi-content engine arguments)))
      (:structured-content
       (multiple-value-call #'structured--render
         (apply #'engine-search-structured-content engine arguments)))
      (:structured-multi-content
       (multiple-value-call #'structured--render
         (apply #'engine-search-structured-multi-content engine arguments)))
      (:file-count
       (format nil "~D"
        (getf (engine-search-files engine (first arguments) :glob-p t :page-size 1)
              :total-matched)))
      (otherwise
       (clifff--fail operation
                     (format nil "Unknown clifff worker operation ~S."
                             operation))))))

(defun worker--error-text (condition)
  "Return bounded printable text for one worker CONDITION."
  (let ((text (princ-to-string condition)))
    (subseq text 0 (min (length text) 2000))))

(defun worker-main (&optional (protocol-output *standard-output*))
  "Serve fff requests on standard input and PROTOCOL-OUTPUT.
Native helpers run with masked floating-point traps as C and Rust expect."
  #+sbcl (sb-ext:disable-debugger)
  #+sbcl (sb-int:set-floating-point-modes :traps nil)
  (let ((engine    nil)
        (signature nil))
    (unwind-protect
         (progn
           (worker--write-form
            protocol-output
            (list :clifff-worker :version *worker-protocol-version*))
           (loop for request = (worker--read-message *standard-input* nil)
                 while request
                 do (when (and (listp request)
                               (eq (first request) ':clifff-shutdown)
                               (= (or (getf (rest request) :version) 0)
                                  *worker-protocol-version*))
                      (return))
                    (let ((request-id (and (listp request)
                                           (getf (rest request) :id))))
                      (handler-case
                          (progn
                            (unless (worker--request-p request)
                              (clifff--fail ':worker
                                            "Invalid clifff worker request."))
                            (let ((new-signature
                                    (worker--engine-signature request)))
                              (unless (equal new-signature signature)
                                (when engine
                                  (engine-close engine))
                                (setf engine (worker--make-engine request)
                                      signature new-signature)))
                            (worker--write-form
                             protocol-output
                             (list :clifff-owned :version *worker-protocol-version*
                                   :id request-id :signature signature))
                            (worker--write-form
                             protocol-output
                             (list :clifff-response
                                   :version *worker-protocol-version*
                                   :id      request-id
                                   :status  ':ok
                                   :content (worker--dispatch engine request))))
                        (serious-condition (condition)
                          (worker--write-form
                           protocol-output
                           (list :clifff-response
                                 :version *worker-protocol-version*
                                 :id     request-id
                                 :status ':error
                                 :content
                                 (worker--error-text condition))))))))
      (when engine
        ; mallet:suppress no-ignore-errors -- the helper exits next, so a failed close changes nothing
        (ignore-errors (engine-close engine)))))
  nil)
