(in-package #:mcparen)

;;;; -- Streamable HTTP Transport --

(defparameter *mcp-http-default-connect-timeout* 10
  "The default Streamable HTTP connection timeout in seconds.")

(defparameter *mcp-http-default-sse-retry-milliseconds* 1000
  "The default delay before resuming an interrupted MCP SSE stream.")

(defparameter *mcp-http-sse-resumption-limit* 1024
  "The maximum resumptions attempted for one Streamable HTTP request.")

(defparameter *mcp-http-sse-retry-maximum-digits* 8
  "The maximum decimal digits accepted in one SSE retry field.")

(defparameter *mcp-http-sse-retry-maximum-milliseconds* 60000
  "The maximum accepted SSE reconnection delay in milliseconds.")

(defparameter *mcp-http-idle-no-progress-resumption-limit* 32
  "The maximum consecutive idle GET resumptions without a valid event.")

(defparameter *mcp-http-idle-listener-join-timeout* 1.0
  "Seconds allowed for an idle GET listener to stop after its body closes.")

(defparameter *mcp-http-managed-header-names*
  '("Content-Type"
    "Accept"
    "Mcp-Session-Id"
    "MCP-Protocol-Version"
    "Mcp-Method"
    "Mcp-Name"
    "Last-Event-ID")
  "Headers owned by the Streamable HTTP transport.")

(-> mcp-http--identity-exchange-scope (function) t)
(defun mcp-http--identity-exchange-scope (function)
  "Call FUNCTION synchronously and preserve all values it returns."
  (funcall function))

(defclass mcp-streamable-http-transport (mcp-transport)
  ((url
    :initarg       :url
    :reader        mcp-http-transport-url
    :type          string
    :documentation "The Streamable HTTP endpoint.")
   (headers-function
    :initarg  :headers-function
    :initform (constantly nil)
    :reader   mcp-http-transport-headers-function
    :type     function
    :documentation
    "A function returning request headers. It is called for every request.")
   (exchange-scope-function
    :initarg  :exchange-scope-function
    :initform #'mcp-http--identity-exchange-scope
    :reader   mcp-http-transport-exchange-scope-function
    :type     function
    :documentation
    "A function that synchronously calls a zero-argument thunk around each
complete HTTP exchange, preserving its values and unwinding on failures.")
   (listener-failure-projector
    :initarg       :listener-failure-projector
    :initform      #'identity
    :reader        mcp-http--listener-failure-projector
    :type          function
    :documentation "A function projecting a terminal listener condition before retention.")
   (connect-timeout
    :initarg       :connect-timeout
    :initform      *mcp-http-default-connect-timeout*
    :reader        mcp-http-transport-connect-timeout
    :type          real
    :documentation "The connection timeout in seconds.")
   (request-handler
    :initarg       :request-handler
    :initform      nil
    :reader        mcp-http-transport-request-handler
    :type          t
    :documentation "An optional function handling server-originated requests.")
   (notification-handler
    :initarg       :notification-handler
    :initform      nil
    :reader        mcp-http-transport-notification-handler
    :type          t
    :documentation "An optional function receiving server notifications.")
   (maximum-message-characters
    :initarg       :maximum-message-characters
    :initform      *mcp-maximum-message-characters*
    :reader        mcp-http-transport-maximum-message-characters
    :type          integer
    :documentation "The maximum characters accepted in one HTTP JSON document.")
   (state-lock
    :initform      (make-lock "mcparen HTTP state")
    :reader        mcp-http-transport-state-lock
    :type          t
    :documentation "The lock protecting session and negotiated protocol state.")
   (open-epoch
    :initform      0
    :accessor      mcp-http-transport-open-epoch
    :type          integer
    :documentation "The local identity of an HTTP opening, independent of server-issued session IDs.")
   (session-identifier
    :initform      nil
    :accessor      mcp-http-transport-session-identifier
    :type          t
    :documentation "The server-issued opaque MCP session identifier.")
   (pending-session-identifier
    :initform nil
    :accessor mcp-http-transport-pending-session-identifier
    :type     t
    :documentation
    "A valid initialize response session awaiting client validation.")
   (protocol-version
    :initform      nil
    :accessor      mcp-http-transport-protocol-version
    :type          t
    :documentation "The negotiated MCP protocol version.")
   (listener-condition-variable
    :initform      (make-condition-variable)
    :reader        mcp-http-transport-listener-condition-variable
    :type          t
    :documentation "The condition interrupting listener reconnection waits.")
   (listener-thread
    :initform      nil
    :accessor      mcp-http-transport-listener-thread
    :type          t
    :documentation "The owned idle Streamable HTTP GET listener thread.")
   (listener-body
    :initform      nil
    :accessor      mcp-http-transport-listener-body
    :type          t
    :documentation "The response body currently read by the idle listener.")
   (listener-stopping-p
    :initform      t
    :accessor      mcp-http-transport-listener-stopping-p
    :type          boolean
    :documentation "True when the idle listener must stop or remain stopped.")
   (listener-support-state
    :initform ':unknown
    :accessor mcp-http-transport-listener-support-state
    :type     keyword
    :documentation
    "The idle GET support state for the current initialized session.")
   (listener-generation
    :initform      0
    :accessor      mcp-http-transport-listener-generation
    :type          (integer 0)
    :documentation "The token preventing an old listener from changing new state.")
   (listener-failure
    :initform      nil
    :accessor      mcp-http-transport-listener-failure
    :type          t
    :documentation "The terminal protocol failure from the idle listener.")
   (legacy-ingress-projector
    :initarg       :legacy-ingress-projector
    :initform      (lambda (kind value) (declare (ignore kind)) value)
    :reader        mcp-http-transport-legacy-ingress-projector
    :type          function
    :documentation "The function used to project data received over HTTP+SSE.")
   (legacy-sse-p
    :initform      nil
    :accessor      mcp-http-transport-legacy-sse-p
    :documentation "True if the HTTP+SSE binding is in use.")
   (legacy-post-url
    :initform      nil
    :accessor      mcp-http-transport-legacy-post-url
    :documentation "The validated HTTP+SSE POST URL.")
   (legacy-pending-requests
    :initform      (make-hash-table :test #'equal)
    :reader        mcp-http-transport-legacy-pending-requests
    :documentation "The requests awaiting responses on the HTTP+SSE stream.")
   (legacy-callback-thread
    :initform      nil
    :accessor      mcp-http-transport-legacy-callback-thread
    :documentation "The thread that dispatches HTTP+SSE callbacks.")
   (legacy-callback-condition
    :initform      (make-condition-variable)
    :reader        mcp-http-transport-legacy-callback-condition
    :documentation "The condition used to wake the HTTP+SSE callback thread.")
   (legacy-callbacks
    :initform      nil
    :accessor      mcp-http-transport-legacy-callbacks
    :documentation "The ordered queue of server requests and notifications.")
   (open-p
    :initform      nil
    :accessor      mcp-http-transport-open-p
    :type          boolean
    :documentation "True after the logical HTTP transport has opened."))
  (:documentation "A synchronous MCP Streamable HTTP client transport."))

(-> make-mcp-streamable-http-transport
    (string &key (:headers-function function)
                 (:exchange-scope-function function)
                 (:listener-failure-projector function)
                 (:connect-timeout real)
                 (:legacy-ingress-projector function)
                 (:request-handler t)
                 (:notification-handler t)
                 (:maximum-message-characters integer))
    mcp-streamable-http-transport)
(defun make-mcp-streamable-http-transport
    (url &key (headers-function (constantly nil))
              (exchange-scope-function
                #'mcp-http--identity-exchange-scope)
              (listener-failure-projector #'identity)
              (connect-timeout *mcp-http-default-connect-timeout*)
              (legacy-ingress-projector (lambda (kind value) (declare (ignore kind)) value))
              request-handler notification-handler
              (maximum-message-characters *mcp-maximum-message-characters*))
  "Create a Streamable HTTP transport for URL.

HEADERS-FUNCTION should resolve credentials only when called so callers do not
need to retain secret header values in a long-lived client object.

EXCHANGE-SCOPE-FUNCTION receives a zero-argument thunk for each complete HTTP
exchange. It must call the thunk synchronously exactly once and preserve all
returned values. The default calls the thunk without adding a scope.

LISTENER-FAILURE-PROJECTOR receives the terminal listener condition before
it is retained. It runs without the HTTP state lock, may run outside the
exchange scope, and must not acquire client lifecycle locks. The default
retains the original condition. The projector must return a condition.

LEGACY-INGRESS-PROJECTOR runs in the HTTP+SSE GET exchange scope. It receives
:ENDPOINT and a validated POST URL, or :REQUEST, :NOTIFICATION, :RESPONSE or
:INITIALIZE-RESPONSE and a JSON-RPC message. Return the URL unchanged to accept
it. Return a valid message of the same kind or NIL to discard it. Keep response
IDs unchanged."
  (unless (and (stringp url) (plusp (length url)))
    (error 'mcp-transport-error
           :message   "An MCP Streamable HTTP endpoint must be a non-empty URL."
           :transport nil
           :cause     nil))
  (unless (and (realp connect-timeout) (plusp connect-timeout))
    (error 'mcp-transport-error
           :message   "The MCP HTTP connection timeout must be positive."
           :transport nil
           :cause     nil))
  (unless (functionp exchange-scope-function)
    (error 'mcp-transport-error
           :message   "The MCP HTTP exchange scope must be a function."
           :transport nil
           :cause     nil))
  (unless (functionp listener-failure-projector)
    (error 'mcp-transport-error
           :message   "The MCP HTTP listener failure projector must be a function."
           :transport nil
           :cause     nil))
  (unless (functionp legacy-ingress-projector)
    (error 'mcp-transport-error
           :message   "The MCP HTTP+SSE ingress projector must be a function."
           :transport nil))
  (unless (and (integerp maximum-message-characters)
               (plusp maximum-message-characters))
    (error 'mcp-transport-error
           :message   "The MCP HTTP message limit must be a positive integer."
           :transport nil
           :cause     nil))
  (make-instance 'mcp-streamable-http-transport
                 :url                        url
                 :headers-function           headers-function
                 :exchange-scope-function    exchange-scope-function
                 :listener-failure-projector listener-failure-projector
                 :legacy-ingress-projector   legacy-ingress-projector
                 :connect-timeout            connect-timeout
                 :request-handler            request-handler
                 :notification-handler       notification-handler
                 :maximum-message-characters maximum-message-characters))

(-> mcp-http--call-with-exchange-scope
    (mcp-streamable-http-transport function)
    t)
(defun mcp-http--call-with-exchange-scope (transport function)
  "Call FUNCTION inside TRANSPORT's complete HTTP exchange scope."
  (funcall
   (mcp-http-transport-exchange-scope-function transport)
   function))

(defmethod mcp-transport-open-p
    ((transport mcp-streamable-http-transport))
  "Return the logical open state of the HTTP transport."
  (with-lock-held ((mcp-http-transport-state-lock transport))
    (mcp-http-transport-open-p transport)))

(-> mcp-http--binding-unlocked (mcp-streamable-http-transport) (or null integer))
(defun mcp-http--binding-unlocked (transport)
  "Return the usable open epoch of TRANSPORT under the HTTP state lock."
  (when (and (mcp-http-transport-open-p transport)
             (or (not (mcp-http-transport-legacy-sse-p transport))
                 (and (mcp-http-transport-legacy-post-url transport)
                      (not (mcp-http-transport-listener-stopping-p transport))
                      (not (mcp-http-transport-listener-failure transport)))))
    (mcp-http-transport-open-epoch transport)))

(defmethod mcp-transport--capture-binding ((transport mcp-streamable-http-transport))
  "Capture the open epoch of the HTTP transport."
  (with-lock-held ((mcp-http-transport-state-lock transport))
    (mcp-http--binding-unlocked transport)))

(defmethod mcp-transport-open
    ((transport mcp-streamable-http-transport))
  "Open the logical HTTP transport without making an eager request."
  (with-lock-held ((mcp-http-transport-state-lock transport))
    (unless (mcp-http-transport-open-p transport)
      (incf (mcp-http-transport-open-epoch transport)))
    (setf (mcp-http-transport-open-p transport) t))
  transport)

(defmethod mcp-transport-set-protocol-version
    ((transport mcp-streamable-http-transport) version)
  "Record VERSION if it is compatible with the selected HTTP binding."
  (with-lock-held ((mcp-http-transport-state-lock transport))
    ;; Some servers negotiate 2024-11-05 over a working Streamable HTTP endpoint.
    (when (and version
               (if (mcp-http-transport-legacy-sse-p transport)
                   (not (member version '("2024-11-05" "2024-10-07") :test #'equal))
                   (equal version "2024-10-07")))
      (error 'mcp-protocol-error
             :message (format nil "MCP protocol ~S does not match the selected HTTP binding." version)
             :method  "initialize"))
    (setf (mcp-http-transport-protocol-version transport) version))
  transport)

(defmethod mcp-transport-commit-initialize-session
    ((transport mcp-streamable-http-transport))
  "Promote the session staged by a validated InitializeResult."
  (with-lock-held ((mcp-http-transport-state-lock transport))
    (when (mcp-http-transport-pending-session-identifier transport)
      (when (mcp-http-transport-session-identifier transport)
        (error 'mcp-protocol-error
               :message
               "The MCP HTTP transport already has an active session."
               :method  "initialize"
               :payload nil))
      (setf (mcp-http-transport-session-identifier transport)
            (mcp-http-transport-pending-session-identifier transport)
            (mcp-http-transport-pending-session-identifier transport)
            nil)))
  transport)

(-> mcp-http--header-name= (t string) boolean)
(defun mcp-http--header-name= (candidate expected)
  "Return true when CANDIDATE names HTTP header EXPECTED."
  (and (or (stringp candidate) (symbolp candidate))
       (string-equal (string candidate) expected)))

(-> mcp-http--header-value (t string) t)
(defun mcp-http--header-value (headers name)
  "Return case-insensitive header NAME from hash-table or alist HEADERS."
  (cond
    ((hash-table-p headers)
     (loop for key being the hash-keys of headers
             using (hash-value value)
           when (mcp-http--header-name= key name)
             do (return value)))
    ((listp headers)
     (loop for entry in headers
           when (and (consp entry)
                     (mcp-http--header-name= (first entry) name))
             do (return (rest entry))))
    (t
     nil)))

(-> mcp-http--valid-header-value-p (t) boolean)
(defun mcp-http--valid-header-value-p (value)
  "Return true when VALUE is a non-empty HTTP header value without line breaks."
  (and (stringp value)
       (plusp (length value))
       (not (find #\Return value))
       (not (find #\Newline value))))

(-> mcp-http--valid-session-identifier-p (t) boolean)
(defun mcp-http--valid-session-identifier-p (value)
  "Return true when VALUE contains only visible ASCII session characters."
  (and (stringp value)
       (plusp (length value))
       (every (lambda (character)
                (<= #x21 (char-code character) #x7e))
              value)))

(-> mcp-http--base64-utf8 (string) string)
(defun mcp-http--base64-utf8 (value)
  "Encode VALUE as standard padded Base64 over UTF-8 octets."
  (let ((octets   (babel:string-to-octets value :encoding ':utf-8))
        (alphabet "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"))
    (with-output-to-string (output)
      (loop for index from 0 below (length octets) by 3
            for left = (- (length octets) index)
            for word = (logior (ash (aref octets index) 16)
                               (if (> left 1) (ash (aref octets (+ index 1)) 8) 0)
                               (if (> left 2) (aref octets (+ index 2)) 0))
            do (write-char (char alphabet (ldb (byte 6 18) word)) output)
               (write-char (char alphabet (ldb (byte 6 12) word)) output)
               (write-char (if (> left 1) (char alphabet (ldb (byte 6 6) word)) #\=) output)
               (write-char (if (> left 2) (char alphabet (ldb (byte 6 0) word)) #\=) output)))))

(-> mcp-http--encode-routing-value (string) string)
(defun mcp-http--encode-routing-value (value)
  "Protect routing VALUE against HTTP whitespace, controls and sentinel ambiguity."
  (if (and (plusp (length value))
           (every (lambda (character)
                    (or (char= character #\Tab) (<= #x20 (char-code character) #x7e)))
                  value)
           (not (find (char value 0) '(#\Space #\Tab)))
           (not (find (char value (1- (length value))) '(#\Space #\Tab)))
           (not (and (<= 9 (length value)) (string= "=?base64?" value :end2 9))))
      value
      (format nil "=?base64?~A?=" (mcp-http--base64-utf8 value))))

(defvar *mcp-http-tool-routing-headers* nil
  "Validated headers dynamically supplied by the high-level tools/call API.")

(-> mcp-http--modern-routing-headers (t) list)
(defun mcp-http--modern-routing-headers (message)
  "Mirror mandatory routing fields of one modern POST MESSAGE."
  (let* ((method (and message (json-get message "method")))
         (params (and method (json-get message "params")))
         (name   (cond
                   ((equal method "resources/read")
                    (json-get params "uri"))
                   ((member method '("tools/call" "prompts/get") :test #'equal)
                    (json-get params "name")))))
    (when method
      (append (list (cons "Mcp-Method" method))
              (when name
                (list (cons "Mcp-Name" (mcp-http--encode-routing-value name))))
              (when (equal method "tools/call")
                *mcp-http-tool-routing-headers*)))))

(-> mcp-http--request-headers
    (mcp-streamable-http-transport
     &key (:method keyword) (:last-event-identifier t) (:message t))
    list)
(defun mcp-http--request-headers
    (transport &key (method ':post) last-event-identifier message)
  "Resolve and validate the headers for one request over TRANSPORT."
  (let ((headers
          (handler-case
              (copy-tree
               (funcall (mcp-http-transport-headers-function transport)))
            (error (cause)
              (error 'mcp-transport-error
                     :message   "Could not resolve MCP HTTP request headers."
                     :transport transport
                     :cause     cause)))))
    (unless (listp headers)
      (error 'mcp-transport-error
             :message   "The MCP HTTP header provider must return an alist."
             :transport transport
             :cause     nil))
    (dolist (entry headers)
      (unless (and (consp entry)
                   (or (stringp (first entry)) (symbolp (first entry)))
                   (mcp-http--valid-header-value-p (rest entry)))
        (error 'mcp-transport-error
               :message   "The MCP HTTP header provider returned an invalid header."
               :transport transport
               :cause     nil))
      (when (or (find (first entry) *mcp-http-managed-header-names*
                      :test #'mcp-http--header-name=)
                (let ((name (string (first entry))))
                  (and (<= 10 (length name))
                       (string-equal "Mcp-Param-" name :end2 10))))
        (error 'mcp-transport-error
               :message
               (format nil
                       "The MCP HTTP header provider cannot override ~A."
                       (first entry))
               :transport transport
               :cause     nil)))
    (when (and last-event-identifier
               (not
                (mcp-http--valid-header-value-p
                 last-event-identifier)))
      (error 'mcp-protocol-error
             :message "The MCP SSE event identifier is not a valid HTTP header value."
             :method  nil
             :payload nil))
    (with-lock-held ((mcp-http-transport-state-lock transport))
      (mcp-transport--check-binding message (mcp-http--binding-unlocked transport))
      (append
       headers
       (ecase method
         (:post
          (list (cons "Content-Type" "application/json")
                (cons "Accept" "application/json, text/event-stream")))
         (:get
          (list (cons "Accept" "text/event-stream")))
         (:delete
          nil))
       (when (and (eq method ':post)
                  (equal (mcp-http-transport-protocol-version transport)
                         *mcp-modern-protocol-version*))
         (mcp-http--modern-routing-headers message))
       (when last-event-identifier
         (list (cons "Last-Event-ID" last-event-identifier)))
       (when (mcp-http-transport-session-identifier transport)
         (list
          (cons "Mcp-Session-Id"
                (mcp-http-transport-session-identifier transport))))
       (when (member (mcp-http-transport-protocol-version transport)
                     '("2025-06-18" "2025-11-25" "2026-07-28") :test #'equal)
         (list
          (cons "MCP-Protocol-Version"
                (mcp-http-transport-protocol-version transport))))))))

(-> mcp-http--close-body (t) null)
(defun mcp-http--close-body (body)
  "Close a response BODY stream without masking the protocol outcome."
  (when (and (streamp body) (open-stream-p body))
    (handler-case
        (close body)
      (error ()
        nil)))
  nil)

(-> mcp-http--deadline (real) integer)
(defun mcp-http--deadline (timeout)
  "Return the internal-real-time deadline TIMEOUT seconds from now."
  (+ (get-internal-real-time)
     (ceiling (* timeout internal-time-units-per-second))))

(-> mcp-http--remaining-seconds (integer) real)
(defun mcp-http--remaining-seconds (deadline)
  "Return non-negative seconds remaining before DEADLINE."
  (max 0
       (/ (- deadline (get-internal-real-time))
          internal-time-units-per-second)))

(-> mcp-http--timeout-condition-p (condition) boolean)
(defun mcp-http--timeout-condition-p (condition)
  "Return true when CONDITION represents a local network or runtime timeout."
  (labels ((named-type-p (package-name type-name)
             "Test CONDITION against TYPE-NAME when its package and class are present."
             (let* ((package (find-package package-name))
                    (symbol  (and package
                                  (find-symbol type-name package))))
               (and symbol
                    (find-class symbol nil)
                    (typep condition symbol)))))
    (or (typep condition 'ls-compat:timeout-expired)
        (named-type-p "SB-SYS" "IO-TIMEOUT")
        (named-type-p "USOCKET" "TIMEOUT-ERROR")
        (named-type-p "USOCKET" "DEADLINE-TIMEOUT-ERROR"))))

(-> mcp-http--signal-timeout
    (mcp-streamable-http-transport real
     &key (:operation string) (:cause t))
    null)
(defun mcp-http--signal-timeout
    (transport timeout &key operation cause)
  "Signal a typed timeout for OPERATION after configured TIMEOUT seconds."
  (error 'mcp-timeout
         :message
         (format nil "~A timed out after ~,2F seconds." operation timeout)
         :transport transport
         :cause     cause
         :operation operation
         :seconds   timeout))

(-> mcp-http--require-time-remaining
    (mcp-streamable-http-transport integer
     &key (:timeout real) (:operation string))
    real)
(defun mcp-http--require-time-remaining
    (transport deadline &key timeout operation)
  "Return time remaining before DEADLINE or signal OPERATION timeout."
  (let ((remaining (mcp-http--remaining-seconds deadline)))
    (unless (plusp remaining)
      (mcp-http--signal-timeout
       transport timeout
       :operation operation
       :cause     nil))
    remaining))

(-> mcp-http--read-sse-line (stream integer (or null character))
    (values (or null string) (or null character)))
(defun mcp-http--read-sse-line (stream limit previous-ending)
  "Return a complete SSE line and the terminator, or two NIL values at EOF.
If PREVIOUS-ENDING was CR, skip an initial LF on this read."
  (let* ((characters-p (subtypep (stream-element-type stream) 'character))
         ;; The initial byte order mark takes one character or three UTF-8 bytes.
         (capacity     (+ (if characters-p limit (* 4 limit))
                          (if previous-ending 0 (if characters-p 1 3))))
         (buffer       (make-array (min capacity 256)
                                   :element-type (if characters-p 'character '(unsigned-byte 8))
                                   :adjustable   t
                                   :fill-pointer 0)))
    (loop for unit = (if characters-p (read-char stream nil nil) (read-byte stream nil nil))
          for code = (if (characterp unit) (char-code unit) unit)
          for first-p = t then nil
          do (cond
               ((and first-p (eql previous-ending #\Return) (eql code 10))
                nil)
               ((or (null unit) (= code 13) (= code 10))
                (let ((line (if characters-p
                                buffer
                                ;; At EOF, only count characters for the line limit.
                                ;; The final UTF-8 character may be incomplete.
                                (babel:octets-to-string buffer :encoding ':utf-8
                                                               :errorp   (not (null unit))))))
                  (when (and (null previous-ending) (plusp (length line))
                             (char= (char line 0) (code-char #xfeff)))
                    (setf line (subseq line 1)))
                  (when (> (length line) limit)
                    (mcp-message-too-large-error "MCP SSE line" limit))
                  (if unit
                      (return (values line (code-char code)))
                      (return (values nil nil)))))
               ((>= (length buffer) capacity)
                (mcp-message-too-large-error "MCP SSE line" limit))
               (t
                (vector-push-extend unit buffer))))))

(-> mcp-http--body-length (t) (or null (integer 0)))
(defun mcp-http--body-length (headers)
  "Return the Content-Length of an identity body without transfer coding."
  (let ((encoding (mcp-http--header-value headers "Content-Encoding"))
        (length   (mcp-http--header-value headers "Content-Length")))
    (unless (or (mcp-http--header-value headers "Transfer-Encoding")
                (and encoding (not (equalp encoding "identity"))))
      (when length
        (let ((count (if (stringp length) (parse-integer length :junk-allowed t) length)))
          (unless (and (typep count '(integer 0))
                       (or (integerp length)
                           (every (lambda (character) (find character "0123456789")) length)))
            (error 'mcp-protocol-error :message "Invalid HTTP Content-Length."))
          count)))))

(-> mcp-http--read-utf8-body (stream integer string &key (:length (or null (integer 0)))) string)
(defun mcp-http--read-utf8-body (stream limit source &key length)
  "Read a bounded UTF-8 body. If LENGTH is given, read exactly that many octets."
  (let* ((octet-limit (* 4 limit))
         (octets      (make-array (min octet-limit 256 (or length 256))
                                  :element-type '(unsigned-byte 8)
                                  :adjustable   t
                                  :fill-pointer 0)))
    (when (and length (> length octet-limit))
      (mcp-message-too-large-error source limit))
    (loop until (and length (= (length octets) length))
          do (let ((octet (read-byte stream nil nil)))
               (unless octet
                 (when length
                   (error 'mcp-protocol-error :message "The MCP HTTP body ended before Content-Length."))
                 (return))
               (when (>= (length octets) octet-limit)
                 (mcp-message-too-large-error source limit))
               (vector-push-extend octet octets)))
    (let ((text (babel:octets-to-string octets :encoding ':utf-8)))
      (when (> (length text) limit)
        (mcp-message-too-large-error source limit))
      text)))

(-> mcp-http--body->string (mcp-streamable-http-transport t string &key (:headers t)) string)
(defun mcp-http--body->string (transport body source &key headers)
  "Decode the response body within the configured character limit."
  (let ((limit  (mcp-http-transport-maximum-message-characters transport))
        (length (mcp-http--body-length headers)))
    (cond
      ((streamp body)
       (mcp-http--read-utf8-body body limit source :length length))
      ((or (null body) (typep body '(vector (unsigned-byte 8))))
       (when (and length (/= length (length body)))
         (error 'mcp-protocol-error :message "The MCP HTTP body does not match Content-Length."))
       (when (> (length body) (* 4 limit))
         (mcp-message-too-large-error source limit))
       (let ((text (if body (babel:octets-to-string body :encoding ':utf-8) "")))
         (when (> (length text) limit)
           (mcp-message-too-large-error source limit))
         text))
      (t
       (error 'mcp-protocol-error :message "The MCP HTTP response body is not binary.")))))

(-> mcp-http--require-empty-ack (mcp-streamable-http-transport t t &key (:headers t)) null)
(defun mcp-http--require-empty-ack (transport body message &key headers)
  "Check that an acknowledgement has no framed message body."
  (when (or (mcp-http--header-value headers "Content-Length")
            (mcp-http--header-value headers "Transfer-Encoding")
            (and (vectorp body) (plusp (length body))))
    (unless (zerop (length (string-trim '(#\Space #\Tab #\Newline #\Return)
                                       (mcp-http--body->string transport body "MCP HTTP acknowledgement"
                                                               :headers headers))))
      (error 'mcp-protocol-error
             :message "The MCP HTTP acknowledgement contained a body."
             :method  (json-get message "method"))))
  nil)

(-> mcp-http--response-message
    (string &key (:limit integer))
    hash-table)
(defun mcp-http--response-message
    (body &key (limit *mcp-maximum-message-characters*))
  "Decode one JSON-RPC object from an HTTP response BODY."
  (let ((trimmed (string-trim '(#\Space #\Tab #\Newline #\Return) body)))
    (when (zerop (length trimmed))
      (error 'mcp-protocol-error
             :message "The MCP HTTP server returned an empty JSON response."
             :method  nil
             :payload nil))
    (let ((message
            (json-decode
             trimmed
             :limit       limit
             :source-name "MCP HTTP JSON response")))
      (json-rpc-message-validate message)
      message)))

(-> mcp-http--expire-session
    (mcp-streamable-http-transport t t)
    null)
(defun mcp-http--expire-session (transport request-session cause)
  "Clear REQUEST-SESSION when it is current and signal its expiry."
  (when request-session
    (with-lock-held ((mcp-http-transport-state-lock transport))
      (when (equal
             request-session
             (mcp-http-transport-session-identifier transport))
        (setf (mcp-http-transport-session-identifier transport) nil
              (mcp-http-transport-pending-session-identifier transport) nil
              (mcp-http-transport-protocol-version transport) nil
              (mcp-http-transport-open-p transport) nil)))
    (error 'mcp-session-expired
           :message   "The MCP HTTP session expired."
           :transport transport
           :cause     cause))
  nil)

(-> mcp-http--stage-initialize-session-header
    (mcp-streamable-http-transport t
     &key (:request-session t) (:initialize-request-p boolean)
          (:allow-repeated-session-p boolean))
    null)
(defun mcp-http--stage-initialize-session-header
    (transport response-session
     &key request-session initialize-request-p allow-repeated-session-p)
  "Validate and stage an initialization session header.

A repeated response header matching the session carried by a subsequent HTTP
POST is tolerated for compatibility with the reference Python MCP SDK. A
missing, invalid, or changed session identifier still follows the normal
protocol checks."
  (when initialize-request-p
    (with-lock-held ((mcp-http-transport-state-lock transport))
      (setf (mcp-http-transport-pending-session-identifier transport) nil)))
  (when (and initialize-request-p request-session)
    (error 'mcp-protocol-error
           :message
           "An MCP initialize request carried an existing session identifier."
           :method  "initialize"
           :payload nil))
  (when response-session
    (unless (mcp-http--valid-session-identifier-p response-session)
      (error 'mcp-protocol-error
             :message "The MCP server returned an invalid session identifier."
             :method  nil
             :payload nil))
    (cond
      (initialize-request-p
       (with-lock-held ((mcp-http-transport-state-lock transport))
         (setf (mcp-http-transport-pending-session-identifier transport)
               response-session)))
      ((and allow-repeated-session-p
            request-session
            (equal response-session request-session)))
      (t
       (error 'mcp-protocol-error
              :message
              "The MCP server returned a new session identifier outside initialization."
              :method  nil
              :payload nil))))
  nil)

(-> mcp-http--check-modern-post-error
    (mcp-streamable-http-transport t t &key (:status integer) (:headers t))
    null)
(defun mcp-http--check-modern-post-error (transport message body &key status headers)
  "Signal a recognized modern RPC error or classify a discovery rejection."
  (let* ((method      (json-get message "method"))
         (discover-p  (equal method "server/discover"))
         (fallback-p  (and discover-p (member status '(400 404 405))))
         (text        (mcp-http--body->string transport body "MCP HTTP error response"
                                             :headers headers))
         (response    (handler-case
                          (let ((value (json-decode text
                                                    :limit       (mcp-http-transport-maximum-message-characters transport)
                                                    :source-name "MCP HTTP error response")))
                            (when (eq (json-rpc-message-validate value :allow-unassigned-error-id-p t)
                                      ':response)
                              value))
                        (mcp-message-too-large (condition)
                          (error condition))
                        (mcp-protocol-error () nil)))
         (error-value (and response (json-get response "error")))
         (code        (and (hash-table-p error-value) (json-get error-value "code")))
         (identifier  (and response (json-get response "id"))))
    (when (or (and (mcp-modern-rpc-error-code-p code)
                   (or (null identifier) (equal identifier (json-get message "id"))))
              (and (= status 404) (eql code -32601)
                   identifier (equal identifier (json-get message "id"))))
      (error 'mcp-modern-http-rpc-error
             :message (json-get error-value "message")
             :method  method
             :payload response
             :code    code
             :data    (json-get error-value "data")
             :status  status))
    (when fallback-p
      (error 'mcp-legacy-http-probe-response
             :message   "The discovery probe received an unrecognized HTTP rejection."
             :transport transport)))
  nil)

(defmethod mcp-transport-legacy-probe-error-p
    ((transport mcp-streamable-http-transport) condition)
  "Permit legacy discovery after an unrecognized HTTP or RPC rejection."
  (or (typep condition 'mcp-legacy-http-probe-response)
      (and (typep condition 'mcp-rpc-error)
           (not (typep condition 'mcp-modern-http-rpc-error))
           (equal (mcp-protocol-error-method condition) "server/discover")
           (not (mcp-modern-rpc-error-code-p (mcp-rpc-error-code condition))))))

(-> mcp-http--exchange
    (mcp-streamable-http-transport keyword
     &key (:message t)
          (:deadline integer)
          (:timeout real)
          (:operation string)
          (:last-event-identifier t)
          (:streaming-p boolean)
          (:url string)
          (:legacy-sse-p boolean))
    (values t integer t))
(defun mcp-http--exchange
    (transport method
     &key message deadline timeout operation last-event-identifier streaming-p
       (url (mcp-http-transport-url transport)) legacy-sse-p)
  "Perform one HTTP exchange and return the owned binary body, status, and headers."
  (unless (or (mcp-transport--bound-request-p message) (mcp-transport-open-p transport))
    (error 'mcp-transport-error
           :message   "The MCP HTTP transport is closed."
           :transport transport))
  (let* ((remaining       (mcp-http--require-time-remaining transport deadline
                                                             :timeout timeout :operation operation))
         (request-headers (mcp-http--request-headers transport :method method :message message
                                                     :last-event-identifier last-event-identifier))
         (request-session (mcp-http--header-value request-headers "Mcp-Session-Id"))
         (modern-p        (mcp-http--modern-p transport))
         (initialize-p    (and (eq method ':post) (hash-table-p message)
                               (equal (json-get message "method") "initialize"))))
    (handler-case
        (multiple-value-bind (body status headers status-cause)
            (handler-case
                (apply #'dexador:request url
                       :method          method
                       :headers         request-headers
                       :want-stream     t
                       :connect-timeout (min remaining (mcp-http-transport-connect-timeout transport))
                       :read-timeout    (unless streaming-p remaining)
                       :max-redirects   0
                       :force-binary    t
                       :keep-alive      nil
                       (when message
                         (list :content (json-encode message :limit
                                                     (mcp-http-transport-maximum-message-characters transport)))))
              (dexador.error:http-request-failed (cause)
                (values (dexador.error:response-body cause)
                        (dexador.error:response-status cause)
                        (dexador.error:response-headers cause)
                        cause)))
          (let ((released-p nil))
            (unwind-protect
                 (progn
                   (unless (<= 200 status 299)
                     (when (= status 404)
                       (mcp-http--expire-session transport request-session status-cause))
                     (when (and (>= status 400) (or modern-p initialize-p)
                                (eq method ':post) (not legacy-sse-p))
                       (mcp-http--check-modern-post-error transport message body :status status :headers headers))
                     (error 'mcp-http-status-error
                            :message   (format nil "The MCP HTTP server returned status ~D." status)
                            :transport transport
                            :cause     status-cause
                            :status    status))
                   (unless (or modern-p legacy-sse-p (eq method ':delete))
                     (mcp-http--stage-initialize-session-header
                      transport (mcp-http--header-value headers "Mcp-Session-Id")
                      :request-session          request-session
                      :initialize-request-p     initialize-p
                      :allow-repeated-session-p (eq method ':post)))
                   (setf released-p t)
                   (values body status headers))
              (unless released-p
                (mcp-http--close-body body)))))
      (mcp-error (condition)
        (error condition))
      (error (cause)
        (if (mcp-http--timeout-condition-p cause)
            (mcp-http--signal-timeout transport timeout :operation operation :cause cause)
            (error 'mcp-transport-error
                   :message   (format nil "The MCP HTTP request failed: ~A" cause)
                   :transport transport
                   :cause     cause))))))

(-> mcp-http--server-response
    (t t t)
    hash-table)
(defun mcp-http--server-response (identifier result error-value)
  "Return a JSON-RPC response to a server-originated request."
  (let ((response
          (json-object "jsonrpc" "2.0" "id" identifier)))
    (if error-value
        (setf (gethash "error" response) error-value)
        (setf (gethash "result" response) result))
    response))

(-> mcp-http--send-server-response
    (mcp-streamable-http-transport hash-table
     &key (:deadline integer) (:timeout real))
    null)
(defun mcp-http--send-server-response (transport response &key deadline timeout)
  "POST one JSON-RPC response to the server."
  (if (mcp-http-transport-legacy-sse-p transport)
      (mcp-http--legacy-post transport response :deadline deadline :timeout timeout)
      (multiple-value-bind (body status headers)
          (mcp-http--exchange transport ':post
                              :message   response
                              :deadline  deadline
                              :timeout   timeout
                              :operation "MCP HTTP server response")
        (unwind-protect
             (progn
               (unless (= status 202)
                 (error 'mcp-protocol-error
                        :message (format nil "The MCP server acknowledged a client response with status ~D, not 202."
                                         status)))
               (mcp-http--require-empty-ack transport body response :headers headers))
          (mcp-http--close-body body))))
  nil)

(-> mcp-http--modern-p (mcp-streamable-http-transport) boolean)
(defun mcp-http--modern-p (transport)
  "Return true for the stateless HTTP binding."
  (equal (mcp-http-transport-protocol-version transport) *mcp-modern-protocol-version*))

(-> mcp-http--dispatch-server-message
    (mcp-streamable-http-transport hash-table
     &key (:expected-identifier t)
          (:deadline (or null integer))
          (:timeout (or null real))
          (:reject-responses-p boolean))
    (values t boolean))
(defun mcp-http--dispatch-server-message
    (transport message
     &key expected-identifier deadline timeout reject-responses-p)
  "Dispatch MESSAGE and return its response plus a matching-response flag."
  (let ((kind       (json-rpc-message-validate message))
        (identifier (json-get message "id" :absent))
        (method     (json-get message "method")))
    (cond
      ((and (eq kind ':response) reject-responses-p)
       (error 'mcp-protocol-error
              :message
              "The MCP idle GET stream emitted a JSON-RPC response."
              :method  nil
              :payload message))
      ((and (eq kind ':response)
            (equal identifier expected-identifier))
       (values message t))
      ((eq kind ':request)
       (when (mcp-http--modern-p transport)
         (error 'mcp-protocol-error
                :message "A modern MCP server sent a request on an HTTP SSE stream."
                :method  method
                :payload message))
       (let ((handler (mcp-http-transport-request-handler transport)))
         (let ((response
                 (handler-case
                     (cond
                       ((string= method "ping")
                        (mcp-http--server-response
                         identifier (json-object) nil))
                       (handler
                        (mcp-http--server-response
                         identifier
                         (funcall
                          handler method (json-get message "params"))
                         nil))
                       (t
                        (mcp-http--server-response
                         identifier
                         nil
                         (json-object
                          "code" -32601
                          "message"
                          (format nil
                                  "Client method ~S is not supported."
                                  method)))))
                   (mcp-rpc-error (cause)
                     (mcp-http--server-response
                      identifier
                      nil
                      (json-object
                       "code" (mcp-rpc-error-code cause)
                       "message" (mcp-error-message cause)
                       "data" (mcp-rpc-error-data cause))))
                   (error (cause)
                     (mcp-http--server-response
                      identifier
                      nil
                      (json-object
                       "code" -32603
                       "message"
                       "The MCP client request handler failed."
                       "data"
                       (bounded-diagnostic cause :limit 512)))))))
           (let* ((response-timeout
                    (or timeout
                        (mcp-http-transport-connect-timeout transport)))
                  (response-deadline
                    (or deadline
                        (mcp-http--deadline response-timeout))))
             (mcp-http--send-server-response
              transport response
              :deadline response-deadline
              :timeout  response-timeout))))
       (values nil nil))
      ((eq kind ':notification)
       (let ((handler
               (mcp-http-transport-notification-handler transport)))
         (when handler
           (funcall handler method (json-get message "params"))))
       (values nil nil))
      ((and (eq kind ':response) (mcp-http--modern-p transport))
       (error 'mcp-protocol-error
              :message "The MCP SSE response ID does not match its POST request."
              :method  nil
              :payload message))
      ((eq kind ':response)
       ;; A late response for another request may share an SSE stream. Its
       ;; owning request will receive its response through its own stream.
       (values nil nil))
      (t
       (error 'mcp-protocol-error
              :message "The MCP SSE stream emitted an unclassified message."
              :method  nil
              :payload message)))))

(-> mcp-http--content-type-p (t string) boolean)
(defun mcp-http--content-type-p (header expected)
  "Return true when HEADER's media type equals EXPECTED."
  (and
   (stringp header)
   (let* ((separator (position #\; header))
          (media-type
            (string-trim
             '(#\Space #\Tab)
             (subseq header 0 separator))))
     (string-equal media-type expected))))

(-> mcp-http--sse-field (string) (values string string))
(defun mcp-http--sse-field (line)
  "Return the field name and normalized value from one SSE LINE."
  (let ((separator (position #\: line)))
    (if separator
        (let ((value (subseq line (1+ separator))))
          (values
           (subseq line 0 separator)
           (if (and (plusp (length value))
                    (char= (char value 0) #\Space))
               (subseq value 1)
               value)))
        (values line ""))))

(-> mcp-http--valid-retry-value-p (string) boolean)
(defun mcp-http--valid-retry-value-p (value)
  "Return true when VALUE is a bounded decimal SSE retry interval."
  (and (plusp (length value))
       (<= (length value) *mcp-http-sse-retry-maximum-digits*)
       (every (lambda (character) (char<= #\0 character #\9)) value)
       (<= (parse-integer value)
           *mcp-http-sse-retry-maximum-milliseconds*)))

(-> mcp-http--read-sse-fragment
    (mcp-streamable-http-transport stream t
     &key (:deadline (or null integer))
          (:timeout (or null real))
          (:last-event-identifier t)
          (:retry-milliseconds integer)
          (:reject-responses-p boolean) (:receive (or null function)) (:watch-p boolean)
          (:previous-ending (or null character))
          (:on-event (or null function)))
    (values t boolean t integer boolean))
(defun mcp-http--read-sse-fragment
    (transport stream expected-identifier
     &key deadline timeout last-event-identifier retry-milliseconds
         reject-responses-p receive watch-p previous-ending on-event)
  "Read one SSE fragment and return the response and resumption state.
Pass the event type, text and line ending to ON-EVENT. If the next read
continues on STREAM, pass that ending as PREVIOUS-ENDING."
  (let ((data-lines        nil)
        (event-type        "message")
        (pending-id        last-event-identifier)
        (data-characters   0)
        (matching-response nil)
        (matching-p        nil)
        (progress-p        nil)
        (limit             (mcp-http-transport-maximum-message-characters transport)))
    (labels ((clear-event ()
               "Clear the accumulated data for the next SSE event."
               (setf data-lines nil
                      data-characters 0
                      event-type "message"))

             (finish-event ()
               "Commit the event ID even if the block contains no data."
               (setf last-event-identifier pending-id)
               (when data-lines
                 (let ((text (format nil "~{~A~^~%~}" (nreverse data-lines)))
                       (type event-type))
                   (setf text (string-trim '(#\Space #\Tab #\Newline #\Return) text))
                   (cond
                     (on-event
                      (setf progress-p t)
                      (funcall on-event type text previous-ending))
                     ((plusp (length text))
                      (setf progress-p t)
                      (let ((message (json-decode text :limit limit :source-name "MCP SSE event data")))
                        (if (and receive
                                 (eq (json-rpc-message-validate message) ':notification))
                            (unless (funcall receive message)
                              (return-from mcp-http--read-sse-fragment
                                (values nil nil last-event-identifier retry-milliseconds progress-p)))
                            (multiple-value-setq (matching-response matching-p)
                              (mcp-http--dispatch-server-message
                               transport message
                               :expected-identifier expected-identifier
                               :deadline            deadline
                               :timeout             timeout
                               :reject-responses-p  reject-responses-p)))
                        (when (and watch-p matching-p)
                          (setf matching-response (mcp-subscription--project-watch-response matching-response))))))))
               (clear-event)))
      (loop
        (when deadline
          (mcp-http--require-time-remaining
           transport deadline
           :timeout   timeout
           :operation "MCP HTTP request"))
        (multiple-value-bind (line ending)
            (mcp-http--read-sse-line stream limit previous-ending)
          (unless line
            (return))
          (setf previous-ending ending)
          (cond
            ((zerop (length line))
             (finish-event))
            ((char= (char line 0) #\:)
             nil)
            (t
             (multiple-value-bind (field value)
                 (mcp-http--sse-field line)
               (cond
                 ((string= field "data")
                  (let ((additional (+ (length value) (if data-lines 1 0))))
                    (when (> (+ data-characters additional) limit)
                      (mcp-message-too-large-error "MCP SSE event data" limit))
                    (incf data-characters additional)
                    (push value data-lines)))
                 ((and on-event (string= field "event"))
                  (setf event-type (if (zerop (length value)) "message" value)))
                 ((string= field "id")
                  (unless (or watch-p (find (code-char 0) value))
                    (setf pending-id (and (plusp (length value)) value))))
                 ((and (string= field "retry")
                       (mcp-http--valid-retry-value-p value))
                  (setf retry-milliseconds (parse-integer value)))))))
          (when matching-p
            (return)))))
    (values matching-response
            matching-p
            last-event-identifier
            retry-milliseconds
            progress-p)))

(-> mcp-http--sleep-before-resumption
    (mcp-streamable-http-transport integer
     &key (:deadline integer)
          (:timeout real)
          (:operation string))
    null)
(defun mcp-http--sleep-before-resumption
    (transport retry-milliseconds &key deadline timeout operation)
  "Respect RETRY-MILLISECONDS without extending OPERATION's DEADLINE."
  (let* ((remaining
           (mcp-http--require-time-remaining
            transport deadline
            :timeout   timeout
            :operation operation))
         (delay (/ retry-milliseconds 1000)))
    (if (< remaining delay)
        (progn
          (sleep remaining)
          (mcp-http--signal-timeout
           transport timeout
           :operation operation
           :cause     nil))
        (sleep delay)))
  nil)

(-> mcp-http--require-sse-body
    (t t string)
    stream)
(defun mcp-http--require-sse-body (body headers method)
  "Return BODY as an SSE stream after validating its content type."
  (unless (mcp-http--content-type-p
           (mcp-http--header-value headers "Content-Type")
           "text/event-stream")
    (error 'mcp-protocol-error
           :message
           (format nil
                   "The MCP HTTP response for ~A is not text/event-stream."
                   method)
           :method  method
           :payload nil))
  (unless (streamp body)
    (error 'mcp-protocol-error
           :message "The MCP SSE response is not a stream."
           :method  method
           :payload nil))
  body)

(-> mcp-http--read-sse-response
    (mcp-streamable-http-transport stream t
     &key (:deadline integer) (:timeout real))
    hash-table)
(defun mcp-http--read-sse-response
    (transport initial-stream identifier &key deadline timeout)
  "Read and resume SSE fragments until IDENTIFIER's response arrives."
  (let ((stream                initial-stream)
        (last-event-identifier nil)
        (retry-milliseconds    *mcp-http-default-sse-retry-milliseconds*))
    (loop for resumption-count from 0
          do
             (multiple-value-bind
                   (response matching-p next-event-identifier next-retry)
                 (unwind-protect
                      (mcp-http--read-sse-fragment
                       transport stream identifier
                       :deadline              deadline
                       :timeout               timeout
                       :last-event-identifier last-event-identifier
                       :retry-milliseconds    retry-milliseconds)
                   (mcp-http--close-body stream))
               (setf last-event-identifier next-event-identifier
                     retry-milliseconds next-retry)
               (when matching-p
                 (return response)))
             (unless (and (stringp last-event-identifier)
                          (plusp (length last-event-identifier)))
               (error 'mcp-protocol-error
                      :message
                      (format nil
                              "The MCP SSE stream ended before response identifier ~S and supplied no resumable event identifier."
                              identifier)
                      :method  nil
                      :payload nil))
             (when (>= resumption-count *mcp-http-sse-resumption-limit*)
               (error 'mcp-protocol-error
                      :message
                      (format nil
                              "The MCP SSE request exceeded its ~D-resumption safety limit."
                              *mcp-http-sse-resumption-limit*)
                      :method  nil
                      :payload nil))
             (mcp-http--sleep-before-resumption
              transport retry-milliseconds
              :deadline  deadline
              :timeout   timeout
              :operation "MCP HTTP request")
             (multiple-value-bind (body status headers)
                 (mcp-http--exchange
                  transport ':get
                  :deadline              deadline
                  :timeout               timeout
                  :operation             "MCP HTTP SSE resumption"
                  :last-event-identifier last-event-identifier)
               (declare (ignore status))
               (handler-case
                   (setf stream
                         (mcp-http--require-sse-body
                          body headers "SSE resumption"))
                 (error (cause)
                   (mcp-http--close-body body)
                   (error cause)))))))

(-> mcp-http--listener-active-p-unlocked
    (mcp-streamable-http-transport integer)
    boolean)
(defun mcp-http--listener-active-p-unlocked (transport generation)
  "Return true when GENERATION is TRANSPORT's active idle listener."
  (and (= generation
          (mcp-http-transport-listener-generation transport))
       (not (mcp-http-transport-listener-stopping-p transport))
       (mcp-http-transport-open-p transport)))

(-> mcp-http--listener-stop-requested-p
    (mcp-streamable-http-transport integer)
    boolean)
(defun mcp-http--listener-stop-requested-p (transport generation)
  "Return true when listener GENERATION must stop."
  (with-lock-held ((mcp-http-transport-state-lock transport))
    (not
     (mcp-http--listener-active-p-unlocked transport generation))))

(-> mcp-http--listener-publish-body
    (mcp-streamable-http-transport integer stream)
    boolean)
(defun mcp-http--listener-publish-body (transport generation body)
  "Publish BODY when GENERATION still owns TRANSPORT's listener."
  (let ((published-p
          (with-lock-held ((mcp-http-transport-state-lock transport))
            (when
                (mcp-http--listener-active-p-unlocked
                 transport generation)
              (setf (mcp-http-transport-listener-body transport) body
                    (mcp-http-transport-listener-support-state transport)
                    ':supported)
              t))))
    (unless published-p
      (mcp-http--close-body body))
    (if published-p t nil)))

(-> mcp-http--listener-clear-body
    (mcp-streamable-http-transport integer t)
    null)
(defun mcp-http--listener-clear-body (transport generation body)
  "Forget BODY when it still belongs to listener GENERATION."
  (with-lock-held ((mcp-http-transport-state-lock transport))
    (when (and
           (= generation
              (mcp-http-transport-listener-generation transport))
           (eq body (mcp-http-transport-listener-body transport)))
      (setf (mcp-http-transport-listener-body transport) nil)))
  nil)

(-> mcp-http--listener-mark-expired
    (mcp-streamable-http-transport integer)
    null)
(defun mcp-http--listener-mark-expired (transport generation)
  "Expire the session owned by listener GENERATION."
  (with-lock-held ((mcp-http-transport-state-lock transport))
    (when (= generation
             (mcp-http-transport-listener-generation transport))
      (setf (mcp-http-transport-open-p transport) nil
            (mcp-http-transport-session-identifier transport) nil
            (mcp-http-transport-pending-session-identifier transport) nil
            (mcp-http-transport-protocol-version transport) nil
            (mcp-http-transport-listener-stopping-p transport) t
            (mcp-http-transport-listener-support-state transport)
            ':unknown)
      (condition-notify
       (mcp-http-transport-listener-condition-variable transport))))
  nil)

(-> mcp-http--listener-mark-unsupported
    (mcp-streamable-http-transport integer)
    null)
(defun mcp-http--listener-mark-unsupported (transport generation)
  "Remember that idle GET is unsupported for listener GENERATION."
  (with-lock-held ((mcp-http-transport-state-lock transport))
    (when (= generation
             (mcp-http-transport-listener-generation transport))
      (setf (mcp-http-transport-listener-stopping-p transport) t
            (mcp-http-transport-listener-support-state transport)
            ':unsupported)
      (condition-notify
       (mcp-http-transport-listener-condition-variable transport))))
  nil)

(-> mcp-http--listener-record-failure
    (mcp-streamable-http-transport integer t)
    null)
(defun mcp-http--listener-record-failure
    (transport generation condition)
  "Project and record terminal listener CONDITION for GENERATION."
  (let ((projected
          (or (handler-case
                  (let ((value (funcall (mcp-http--listener-failure-projector
                                         transport)
                                       condition)))
                    (and (typep value 'condition) value))
                (error () nil))
              (make-condition 'mcp-transport-error
                              :message   "MCP HTTP listener failure could not be projected."
                              :transport nil
                              :cause     nil))))
    (let ((body
            (with-lock-held ((mcp-http-transport-state-lock transport))
              (when (and (= generation (mcp-http-transport-listener-generation transport))
                         (or (not (mcp-http-transport-legacy-sse-p transport))
                             (mcp-http--listener-active-p-unlocked transport generation)))
                (setf (mcp-http-transport-listener-stopping-p transport) t
                      (mcp-http-transport-listener-support-state transport) ':failed
                      (mcp-http-transport-listener-failure transport) projected)
                (condition-notify (mcp-http-transport-listener-condition-variable transport))
                (when (mcp-http-transport-legacy-sse-p transport)
                  (setf (mcp-http-transport-legacy-callbacks transport) nil)
                  (condition-notify (mcp-http-transport-legacy-callback-condition transport))
                  (mcp-http--wake-legacy-requests-unlocked transport)
                  (mcp-http-transport-listener-body transport))))))
      (mcp-http--close-body body)))
  nil)

(-> mcp-http--listener-wait-before-resumption
    (mcp-streamable-http-transport integer integer)
    boolean)
(defun mcp-http--listener-wait-before-resumption
    (transport generation retry-milliseconds)
  "Wait interruptibly before resuming idle listener GENERATION."
  (let ((deadline
          (mcp-http--deadline (/ retry-milliseconds 1000))))
    (with-lock-held ((mcp-http-transport-state-lock transport))
      (loop
        for remaining = (mcp-http--remaining-seconds deadline)
        unless
            (mcp-http--listener-active-p-unlocked transport generation)
          do (return nil)
        unless (plusp remaining)
          do (return t)
        do
           (condition-wait
            (mcp-http-transport-listener-condition-variable transport)
            (mcp-http-transport-state-lock transport)
            :timeout remaining)))))

(-> mcp-http--idle-get
    (mcp-streamable-http-transport t)
    (values t t keyword))
(defun mcp-http--idle-get (transport last-event-identifier)
  "Open one unbounded idle GET stream or return a lifecycle outcome."
  (let* ((headers
           (mcp-http--request-headers
            transport
            :method                ':get
            :last-event-identifier last-event-identifier))
         (request-session
           (mcp-http--header-value headers "Mcp-Session-Id"))
         (connect-timeout
           (mcp-http-transport-connect-timeout transport)))
    (handler-case
        (multiple-value-bind (body status response-headers)
            (ls-compat:with-timeout connect-timeout
              (dexador:request
               (mcp-http-transport-url transport)
               :method          :get
               :headers         headers
               :want-stream     t
               :connect-timeout connect-timeout
               :read-timeout    nil
               :max-redirects   0
               :force-binary    t
               :keep-alive      nil))
          (let ((released-p nil))
            (unwind-protect
                 (progn
                   (cond
                     ((= status 404)
                      (return-from mcp-http--idle-get
                        (values nil nil ':expired)))
                     ((= status 405)
                      (return-from mcp-http--idle-get
                        (values nil nil ':unsupported)))
                     ((/= status 200)
                      (return-from mcp-http--idle-get
                        (values nil nil ':retry))))
                   (mcp-http--stage-initialize-session-header
                    transport
                    (mcp-http--header-value
                     response-headers "Mcp-Session-Id")
                    :request-session      request-session
                    :initialize-request-p nil)
                   (setf released-p t)
                   (values body response-headers ':stream))
              (unless released-p
                (mcp-http--close-body body)))))
      (dexador.error:http-request-failed (cause)
        (let ((status (dexador.error:response-status cause)))
          (mcp-http--close-body (dexador.error:response-body cause))
          (values
           nil nil
           (cond
             ((eql status 404)
              ':expired)
             ((eql status 405)
              ':unsupported)
             (t
              ':retry)))))
      (ls-compat:timeout-expired ()
        (values nil nil ':retry))
      (mcp-error (condition)
        (error condition))
      (error ()
        (values nil nil ':retry)))))

(-> mcp-http--listener-no-progress-condition () mcp-protocol-error)
(defun mcp-http--listener-no-progress-condition ()
  "Return the failure used when idle GET reconnects without useful events."
  (make-condition
   'mcp-protocol-error
   :message
   (format nil
           "The MCP idle GET listener exceeded its ~D-resumption no-progress limit."
           *mcp-http-idle-no-progress-resumption-limit*)
   :method  nil
   :payload nil))

(-> mcp-http--idle-listener-loop
    (mcp-streamable-http-transport integer)
    null)
(defun mcp-http--idle-listener-loop (transport generation)
  "Receive unsolicited server messages for one initialized HTTP session."
  (unwind-protect
       (handler-case
           (let ((last-event-identifier nil)
                 (retry-milliseconds
                   *mcp-http-default-sse-retry-milliseconds*)
                 (no-progress-count     0))
             (loop
               (when
                   (mcp-http--listener-stop-requested-p
                    transport generation)
                 (return))
               (unless
                   (mcp-http--call-with-exchange-scope
                    transport
                    (lambda ()
                      (handler-case
                          (block exchange
                            (multiple-value-bind (body headers outcome)
                                (mcp-http--idle-get
                                 transport last-event-identifier)
                              (case outcome
                                (:expired
                                 (mcp-http--listener-mark-expired
                                  transport generation)
                                 (return-from exchange nil))
                                (:unsupported
                                 (mcp-http--listener-mark-unsupported
                                  transport generation)
                                 (return-from exchange nil))
                                (:retry
                                 (incf no-progress-count))
                                (:stream
                                 (let ((progress-p nil))
                                   (unwind-protect
                                        (handler-case
                                            (progn
                                              (mcp-http--require-sse-body
                                               body headers "idle GET")
                                              (unless
                                                  (mcp-http--listener-publish-body
                                                   transport generation body)
                                                (return-from exchange nil))
                                              (multiple-value-bind
                                                    (ignored-response
                                                     ignored-matching-p
                                                     next-event-identifier
                                                     next-retry
                                                     fragment-progress-p)
                                                  (mcp-http--read-sse-fragment
                                                   transport body nil
                                                   :last-event-identifier
                                                   last-event-identifier
                                                   :retry-milliseconds
                                                   retry-milliseconds
                                                   :reject-responses-p t)
                                                (declare
                                                 (ignore
                                                  ignored-response
                                                  ignored-matching-p))
                                                (setf
                                                 last-event-identifier
                                                 next-event-identifier
                                                 retry-milliseconds next-retry
                                                 progress-p
                                                 fragment-progress-p)))
                                          (mcp-error (condition)
                                            (mcp-http--listener-record-failure
                                             transport generation condition)
                                            (return-from exchange nil))
                                          (error ()
                                            (when
                                                (mcp-http--listener-stop-requested-p
                                                 transport generation)
                                              (return-from exchange nil))))
                                     (mcp-http--close-body body)
                                     (mcp-http--listener-clear-body
                                      transport generation body))
                                   (if progress-p
                                       (setf no-progress-count 0)
                                       (incf no-progress-count))))))
                            (when
                                (>= no-progress-count
                                    *mcp-http-idle-no-progress-resumption-limit*)
                              (mcp-http--listener-record-failure
                               transport generation
                               (mcp-http--listener-no-progress-condition))
                              (return-from exchange nil))
                            t)
                        (error (condition)
                          (mcp-http--listener-record-failure
                           transport generation condition)
                          nil))))
                 (return))
               (unless
                   (mcp-http--listener-wait-before-resumption
                    transport generation retry-milliseconds)
                 (return))))
         (error (condition)
           (mcp-http--listener-record-failure
            transport generation condition)))
    (with-lock-held ((mcp-http-transport-state-lock transport))
      (when (and
             (= generation
                (mcp-http-transport-listener-generation transport))
             (eq (current-thread)
                 (mcp-http-transport-listener-thread transport)))
        (setf (mcp-http-transport-listener-thread transport) nil
              (mcp-http-transport-listener-body transport) nil))
      (condition-notify
       (mcp-http-transport-listener-condition-variable transport))))
  nil)

(-> mcp-http--join-listener-thread (t real) boolean)
(defun mcp-http--join-listener-thread (thread timeout)
  "Join THREAD within TIMEOUT, destroying it only after the bounded wait."
  (cond
    ((or (null thread) (eq thread (current-thread)))
     t)
    (t
     (let ((deadline (mcp-http--deadline timeout)))
       (loop while (thread-alive-p thread)
             while
               (plusp (mcp-http--remaining-seconds deadline))
             do (sleep 0.01))
       (when (thread-alive-p thread)
         (handler-case
             (destroy-thread thread)
           (error ()
             nil)))
       (unless (thread-alive-p thread)
         (handler-case
             (join-thread thread)
           (error ()
             nil)))
       (not (thread-alive-p thread))))))

(-> mcp-http--stop-idle-listener
    (mcp-streamable-http-transport &key (:failed-start-generation (or null integer)))
    null)
(defun mcp-http--stop-idle-listener (transport &key failed-start-generation)
  "Stop the HTTP listener and any HTTP+SSE callbacks.

If FAILED-START-GENERATION is given, undo the partial start of that listener."
  (multiple-value-bind (thread body callback-thread)
      (with-lock-held ((mcp-http-transport-state-lock transport))
        (when failed-start-generation
          (unless (= failed-start-generation (mcp-http-transport-listener-generation transport))
            (return-from mcp-http--stop-idle-listener nil))
          (setf (mcp-http-transport-legacy-sse-p transport) nil
                (mcp-http-transport-legacy-post-url transport) nil))
        (incf (mcp-http-transport-listener-generation transport))
        (setf (mcp-http-transport-listener-stopping-p transport) t
              (mcp-http-transport-legacy-callbacks transport) nil)
        (mcp-http--wake-legacy-requests-unlocked transport)
        (condition-notify (mcp-http-transport-listener-condition-variable transport))
        (condition-notify (mcp-http-transport-legacy-callback-condition transport))
        (values (mcp-http-transport-listener-thread transport)
                (mcp-http-transport-listener-body transport)
                (mcp-http-transport-legacy-callback-thread transport)))
    (mcp-http--close-body body)
    (mcp-http--join-listener-thread thread *mcp-http-idle-listener-join-timeout*)
    (mcp-http--join-listener-thread callback-thread *mcp-http-idle-listener-join-timeout*)
    (with-lock-held ((mcp-http-transport-state-lock transport))
      (when (eq thread (mcp-http-transport-listener-thread transport))
        (setf (mcp-http-transport-listener-thread transport) nil))
      (when (eq callback-thread (mcp-http-transport-legacy-callback-thread transport))
        (setf (mcp-http-transport-legacy-callback-thread transport) nil))
      (when (eq body (mcp-http-transport-listener-body transport))
        (setf (mcp-http-transport-listener-body transport) nil))))
  nil)

(-> mcp-http--start-idle-listener
    (mcp-streamable-http-transport)
    mcp-streamable-http-transport)
(defun mcp-http--start-idle-listener (transport)
  "Start exactly one idle GET listener for TRANSPORT's ready session."
  (mcp-http--stop-idle-listener transport)
  (with-lock-held ((mcp-http-transport-state-lock transport))
    (when (mcp-http-transport-open-p transport)
      (let ((generation
              (incf
               (mcp-http-transport-listener-generation transport))))
        (setf (mcp-http-transport-listener-stopping-p transport) nil
              (mcp-http-transport-listener-support-state transport)
              ':unknown
              (mcp-http-transport-listener-failure transport) nil
              (mcp-http-transport-listener-body transport) nil
              (mcp-http-transport-listener-thread transport)
              (make-thread
               (lambda ()
                 (mcp-http--idle-listener-loop
                  transport generation))
               :name "mcparen HTTP idle listener")))))
  transport)

(defmethod mcp-transport-session-ready
    ((transport mcp-streamable-http-transport))
  "Start an idle GET listener for an initialized Streamable HTTP session."
  (unless (mcp-http-transport-legacy-sse-p transport)
    (mcp-http--start-idle-listener transport))
  transport)

(-> mcp-http--call-with-timeout
    (mcp-streamable-http-transport real function
     &key (:operation string))
    t)
(defun mcp-http--call-with-timeout
    (transport timeout function &key operation)
  "Call FUNCTION under one absolute TIMEOUT for HTTP OPERATION."
  (handler-case
      (ls-compat:with-timeout timeout
        (funcall function))
    (mcp-error (condition)
      (error condition))
    (error (cause)
      (if (mcp-http--timeout-condition-p cause)
          (mcp-http--signal-timeout transport timeout :operation operation :cause cause)
          (error 'mcp-transport-error
                 :message   (format nil "~A failed: ~A" operation cause)
                 :transport transport
                 :cause     cause)))))


;;;; -- HTTP+SSE --

(defclass mcp-http-legacy-pending-request ()
  ((initialize-p
    :initarg       :initialize-p
    :reader        mcp-http--legacy-initialize-p
    :documentation "Whether this request negotiates the protocol version.")
   (response
    :initform      nil
    :accessor      mcp-http--legacy-response
    :documentation "The response received for this request.")
   (ready
    :initform      (make-condition-variable)
    :reader        mcp-http--legacy-response-ready
    :documentation "The condition used to wake the request thread."))
  (:documentation "A request awaiting a response on the HTTP+SSE stream."))

(-> mcp-http--wake-legacy-requests-unlocked (mcp-streamable-http-transport) null)
(defun mcp-http--wake-legacy-requests-unlocked (transport)
  "Wake all HTTP+SSE request threads while holding the state lock."
  (maphash (lambda (identifier pending)
             (declare (ignore identifier))
             (condition-notify (mcp-http--legacy-response-ready pending)))
           (mcp-http-transport-legacy-pending-requests transport))
  nil)

(-> mcp-http--legacy-url (mcp-streamable-http-transport string) string)
(defun mcp-http--legacy-url (transport reference)
  "Resolve REFERENCE to an HTTP+SSE POST URL on the configured origin."
  (flet ((effective-port (url)
           (or (uri-port url) (if (string-equal (uri-scheme url) "https") 443 80))))
    (or (handler-case
            (when (and (plusp (length reference))
                       (every (lambda (character)
                                (and (> (char-code character) 32)
                                     (/= (char-code character) 127)
                                     (char/= character #\\)))
                              reference))
              (let* ((base     (uri (mcp-http-transport-url transport)))
                     (endpoint (quri:merge-uris reference base)))
                (when (and (member (uri-scheme endpoint) '("http" "https") :test #'string-equal)
                           (string-equal (uri-scheme base) (uri-scheme endpoint))
                           (uri-host endpoint)
                           (string-equal (uri-host base) (uri-host endpoint))
                           (= (effective-port base) (effective-port endpoint))
                           (null (quri:uri-userinfo endpoint))
                           (null (quri:uri-fragment endpoint)))
                  (quri:render-uri endpoint))))
          (error () nil))
        (error 'mcp-protocol-error
               :message "The MCP HTTP+SSE POST URL must be on the configured origin and contain no userinfo or fragment."
               :method  "initialize"))))

(-> mcp-http--legacy-post (mcp-streamable-http-transport hash-table &key (:deadline integer) (:timeout real)) null)
(defun mcp-http--legacy-post (transport message &key deadline timeout)
  "Send MESSAGE to the advertised HTTP+SSE endpoint."
  (let ((url (with-lock-held ((mcp-http-transport-state-lock transport))
               (mcp-transport--check-binding message (mcp-http--binding-unlocked transport))
               (when (mcp-http-transport-listener-failure transport)
                 (error (mcp-http-transport-listener-failure transport)))
               (unless (mcp-http-transport-listener-stopping-p transport)
                 (mcp-http-transport-legacy-post-url transport)))))
    (unless url
      (error 'mcp-transport-error :message "The MCP HTTP+SSE stream is closed." :transport transport))
    (let ((endpoint (mcp-http--legacy-url transport url)))
      (mcp-http--call-with-exchange-scope
       transport
       (lambda ()
         (mcp-http--call-with-timeout
          transport
          (mcp-http--require-time-remaining transport deadline :timeout timeout
                                           :operation                   "MCP HTTP+SSE POST")
          (lambda ()
            (mcp-http--close-body
             (mcp-http--exchange transport ':post :message message :deadline deadline
                                 :timeout timeout :operation "MCP HTTP+SSE POST"
                                 :url endpoint :legacy-sse-p t)))
          :operation "MCP HTTP+SSE POST")))))
  nil)

(-> mcp-http--legacy-callback-loop (mcp-streamable-http-transport integer) null)
(defun mcp-http--legacy-callback-loop (transport generation)
  "Dispatch server callbacks in wire order without blocking the SSE reader."
  (loop
    (let ((message
            (with-lock-held ((mcp-http-transport-state-lock transport))
              (loop while (mcp-http--listener-active-p-unlocked transport generation)
                    do (when (mcp-http-transport-legacy-callbacks transport)
                         (return (pop (mcp-http-transport-legacy-callbacks transport))))
                       (condition-wait (mcp-http-transport-legacy-callback-condition transport)
                                       (mcp-http-transport-state-lock transport))))))
      (unless message
        (return))
      (unless
          (handler-case
              (mcp-http--call-with-exchange-scope
               transport
               (lambda ()
                 (handler-case
                     (progn (mcp-http--dispatch-server-message transport message) t)
                   (error (condition)
                     (mcp-http--listener-record-failure transport generation condition)
                     nil))))
            (error (condition)
              (mcp-http--listener-record-failure transport generation condition)
              nil))
        (return))))
  nil)

(-> mcp-http--legacy-read-endpoint (mcp-streamable-http-transport stream)
    (values string character))
(defun mcp-http--legacy-read-endpoint (transport body)
  "Return the validated POST URL and the line ending of the first HTTP+SSE event."
  (mcp-http--read-sse-fragment
   transport body nil :retry-milliseconds 0
   :on-event
   (lambda (type data ending)
     (when (string= type "endpoint")
       (let* ((url       (mcp-http--legacy-url transport data))
              (projected (funcall (mcp-http-transport-legacy-ingress-projector transport) ':endpoint url)))
         (unless (equal url projected)
           (error 'mcp-protocol-error :message "The MCP HTTP+SSE POST URL was rejected."
                                      :method  "initialize"))
         (return-from mcp-http--legacy-read-endpoint (values url ending))))
     (error 'mcp-protocol-error
            :message "Expected an MCP HTTP+SSE endpoint event first."
            :method  "initialize")))
  (error 'mcp-protocol-error
         :message "The MCP HTTP+SSE stream ended before the endpoint event."
         :method  "initialize"))

(-> mcp-http--legacy-dispatch (mcp-streamable-http-transport string integer) null)
(defun mcp-http--legacy-dispatch (transport data generation)
  "Deliver the response or queue the callback from DATA for GENERATION."
  (let* ((received   (json-decode data :limit    (mcp-http-transport-maximum-message-characters transport)
                                    :source-name "MCP SSE event data"))
         (kind       (json-rpc-message-validate received))
         (response-p (eq kind ':response))
         (identifier (when response-p (json-get received "id")))
         (requests   (mcp-http-transport-legacy-pending-requests transport))
         (lock       (mcp-http-transport-state-lock transport))
         (pending    (when response-p
                       (with-lock-held (lock)
                         (when (mcp-http--listener-active-p-unlocked transport generation)
                           (gethash identifier requests)))))
         (message    (unless (and response-p (null pending))
                       (funcall (mcp-http-transport-legacy-ingress-projector transport)
                                (if (and pending (mcp-http--legacy-initialize-p pending))
                                    ':initialize-response
                                    kind)
                                received))))
    (unless message
      (return-from mcp-http--legacy-dispatch nil))
    (unless (and (eq (json-rpc-message-validate message) kind)
                 (or (not response-p) (equal identifier (json-get message "id"))))
      (error 'mcp-protocol-error :message "The MCP HTTP+SSE ingress projector changed the message kind or response ID."))
    (with-lock-held (lock)
      (when (mcp-http--listener-active-p-unlocked transport generation)
        (if response-p
            (when (and (eq pending (gethash identifier requests))
                       (null (mcp-http--legacy-response pending)))
              (setf (mcp-http--legacy-response pending) message)
              (condition-notify (mcp-http--legacy-response-ready pending)))
            (progn
              (when (>= (length (mcp-http-transport-legacy-callbacks transport)) 128)
                (error 'mcp-transport-error
                       :message   "The MCP HTTP+SSE callback queue is full."
                       :transport transport))
              (setf (mcp-http-transport-legacy-callbacks transport)
                    (nconc (mcp-http-transport-legacy-callbacks transport) (list message)))
              (condition-notify (mcp-http-transport-legacy-callback-condition transport)))))))
  nil)

(-> mcp-http--legacy-listener
    (mcp-streamable-http-transport integer &key (:deadline integer) (:timeout real))
    null)
(defun mcp-http--legacy-listener (transport generation &key deadline timeout)
  "Own one HTTP+SSE GET exchange and publish the validated POST URL."
  (handler-case
      (mcp-http--call-with-exchange-scope
       transport
       (lambda ()
         (let ((body nil))
           (unwind-protect
                (handler-case
                    (multiple-value-bind (endpoint ending)
                        (mcp-http--call-with-timeout
                         transport
                         (mcp-http--require-time-remaining transport deadline :timeout timeout
                                                          :operation                   "MCP HTTP+SSE GET")
                         (lambda ()
                           (multiple-value-bind (stream status headers)
                               (mcp-http--exchange transport ':get :deadline deadline :timeout timeout
                                                   :operation "MCP HTTP+SSE GET" :streaming-p t :legacy-sse-p t)
                             (setf body stream)
                             (unless (= status 200)
                               (error 'mcp-protocol-error :message "Expected HTTP 200 for the MCP HTTP+SSE GET."
                                                          :method  "initialize"))
                             (mcp-http--require-sse-body body headers "initialize")
                             (unless (mcp-http--listener-publish-body transport generation body)
                               (return-from mcp-http--legacy-listener nil))
                             (mcp-http--legacy-read-endpoint transport body)))
                         :operation "MCP HTTP+SSE GET")
                      (with-lock-held ((mcp-http-transport-state-lock transport))
                        (unless (mcp-http--listener-active-p-unlocked transport generation)
                          (return-from mcp-http--legacy-listener nil))
                        (setf (mcp-http-transport-legacy-post-url transport) endpoint)
                        (condition-notify (mcp-http-transport-listener-condition-variable transport)))
                      (mcp-http--read-sse-fragment
                       transport body nil :retry-milliseconds 0 :previous-ending ending
                       :on-event
                       (lambda (type data terminator)
                         (declare (ignore terminator))
                         (when (mcp-http--listener-stop-requested-p transport generation)
                           (return-from mcp-http--legacy-listener nil))
                         (when (string= type "message")
                           (mcp-http--legacy-dispatch transport data generation))))
                      (error 'mcp-transport-error :message "The MCP HTTP+SSE stream ended." :transport transport))
                  (error (condition)
                    (unless (mcp-http--listener-stop-requested-p transport generation)
                      (mcp-http--listener-record-failure transport generation condition))))
             (mcp-http--listener-clear-body transport generation body)
             (mcp-http--close-body body)))))
    (error (condition)
      (unless (mcp-http--listener-stop-requested-p transport generation)
        (mcp-http--listener-record-failure transport generation condition))))
  nil)

(-> mcp-http--legacy-open (mcp-streamable-http-transport &key (:deadline integer) (:timeout real)) null)
(defun mcp-http--legacy-open (transport &key deadline timeout)
  "Start the HTTP+SSE listener and wait for the POST URL."
  (let ((generation nil)
        (started-p  nil)
        (lock       (mcp-http-transport-state-lock transport)))
    (unwind-protect
         (with-lock-held (lock)
           (unless (and (mcp-http-transport-open-p transport)
                        (not (mcp-http-transport-legacy-sse-p transport)))
             (error 'mcp-transport-error
                    :message   "The MCP HTTP transport changed during initialization."
                    :transport transport))
           (setf generation (incf (mcp-http-transport-listener-generation transport))
                 (mcp-http-transport-legacy-sse-p transport) t
                 (mcp-http-transport-legacy-post-url transport) nil
                 (mcp-http-transport-listener-stopping-p transport) nil
                 (mcp-http-transport-listener-failure transport) nil
                 (mcp-http-transport-legacy-callback-thread transport)
                 (make-thread (lambda () (mcp-http--legacy-callback-loop transport generation))
                              :name "mcparen HTTP+SSE callbacks")
                 (mcp-http-transport-listener-thread transport)
                 (make-thread (lambda () (mcp-http--legacy-listener transport generation
                                                                   :deadline deadline :timeout timeout))
                              :name "mcparen HTTP+SSE reader"))
           (loop
             (when (mcp-http-transport-listener-failure transport)
               (error (mcp-http-transport-listener-failure transport)))
             (unless (mcp-http--listener-active-p-unlocked transport generation)
               (error 'mcp-transport-error :message "The MCP HTTP+SSE stream is closed." :transport transport))
             (when (mcp-http-transport-legacy-post-url transport)
               (setf started-p t)
               (return))
             (condition-wait (mcp-http-transport-listener-condition-variable transport) lock
                             :timeout (mcp-http--require-time-remaining
                                       transport deadline :timeout timeout :operation "MCP HTTP+SSE GET"))))
      (when (and generation (not started-p))
        (mcp-http--stop-idle-listener transport :failed-start-generation generation))))
  nil)

(-> mcp-http--legacy-request (mcp-streamable-http-transport hash-table &key (:deadline integer) (:timeout real)) hash-table)
(defun mcp-http--legacy-request (transport request &key deadline timeout)
  "POST REQUEST and wait for its response on the HTTP+SSE stream."
  (let ((identifier (json-get request "id"))
        (pending    (make-instance 'mcp-http-legacy-pending-request
                                   :initialize-p (equal (json-get request "method") "initialize")))
        (requests   (mcp-http-transport-legacy-pending-requests transport))
        (lock       (mcp-http-transport-state-lock transport)))
    (unless (json-rpc-identifier-p identifier)
      (error 'mcp-protocol-error :message "An MCP request requires a valid JSON-RPC identifier."))
    (with-lock-held (lock)
      (when (gethash identifier requests)
        (error 'mcp-protocol-error :message "The MCP request identifier is already in use."))
      (setf (gethash identifier requests) pending))
    (unwind-protect
         (progn
           (mcp-http--legacy-post transport request :deadline deadline :timeout timeout)
           (with-lock-held (lock)
             (loop
               (when (mcp-http--legacy-response pending)
                 (return (mcp-http--legacy-response pending)))
               (unless (eq (gethash identifier requests) pending)
                 (error 'mcp-transport-error :message "The MCP HTTP+SSE connection changed." :transport transport))
               (when (mcp-http-transport-listener-failure transport)
                 (error (mcp-http-transport-listener-failure transport)))
               (when (mcp-http-transport-listener-stopping-p transport)
                 (error 'mcp-transport-error :message "The MCP HTTP+SSE stream is closed." :transport transport))
               (condition-wait (mcp-http--legacy-response-ready pending) lock
                               :timeout (mcp-http--require-time-remaining
                                         transport deadline :timeout timeout :operation "MCP HTTP+SSE request")))))
      (with-lock-held (lock)
        (when (eq (gethash identifier requests) pending)
          (remhash identifier requests))))))

(defvar *mcp-http-listener-stop-tag* nil
  "Identity of the interruptible subscription read on the current thread.")

(-> mcp-http--interrupt-listener (t t) null)
(defun mcp-http--interrupt-listener (reader tag)
  "Unwind READER only while it owns the subscription identified by TAG."
  (flet ((stop ()
           "Leave the selected exchange; its owner closes the body on unwind."
           (when (eq *mcp-http-listener-stop-tag* tag)
             (throw tag nil))))
    (if (eq reader (current-thread))
        (stop)
        ;; The reader can finish before the interrupt is sent.
        (when (thread-alive-p reader)
          (handler-case
              (bordeaux-threads:interrupt-thread reader #'stop)
            (error (condition)
              (when (thread-alive-p reader)
                (error condition)))))))
  nil)

(-> mcp-http--listen
    (mcp-streamable-http-transport hash-table real
     &key (:receive function) (:install-cancel function) (:watch-p boolean))
    (or null hash-table))
(defun mcp-http--listen (transport request timeout &key receive install-cancel watch-p)
  "Own a subscription response. For a managed watch, scope only the POST and body open."
  (let ((body    nil)
        (headers nil))
    (labels ((open-body ()
               "Acquire the body inside the exchange scope, including when scope cleanup fails."
               (multiple-value-bind (stream status response-headers)
                   (mcp-http--call-with-timeout
                    transport timeout
                    (lambda ()
                      (mcp-http--exchange
                       transport ':post
                       :message     request
                       :deadline    (mcp-http--deadline timeout)
                       :timeout     timeout
                       :operation   "MCP HTTP subscription"
                       :streaming-p t))
                    :operation "MCP HTTP subscription")
                 (declare (ignore status))
                 (setf body stream headers response-headers)))

             (read-body ()
               "Read the final response or run the long-lived SSE reader."
               (let ((content-type (mcp-http--header-value headers "Content-Type")))
                 (cond
                   ((mcp-http--content-type-p content-type "application/json")
                    (when watch-p
                      (error 'mcp-protocol-error
                             :message "The MCP tool watch did not open an SSE stream."
                             :method  "subscriptions/listen"))
                    (let ((response
                            (mcp-http--call-with-timeout
                             transport timeout
                             (lambda ()
                               (mcp-http--response-message
                                (mcp-http--body->string transport body "MCP subscription error" :headers headers)
                                :limit (mcp-http-transport-maximum-message-characters transport)))
                             :operation "MCP subscription error response")))
                      (unless (nth-value 1 (gethash "error" response))
                        (error 'mcp-protocol-error
                               :message "A modern MCP subscription requires an SSE response."
                               :method  "subscriptions/listen"
                               :payload response))
                      response))
                   (t
                    (mcp-http--require-sse-body body headers "subscriptions/listen")
                    (setf headers nil)
                    (let ((tag    (list ':http-subscription))
                          (reader (current-thread)))
                      (catch tag
                        (let ((*mcp-http-listener-stop-tag* tag))
                          (funcall install-cancel
                                   (lambda (wire-p)
                                     (declare (ignore wire-p))
                                     (mcp-http--interrupt-listener reader tag)))
                          (values (mcp-http--read-sse-fragment
                                   transport body (json-get request "id")
                                   :retry-milliseconds 0
                                   :receive            receive
                                   :watch-p            watch-p))))))))))
      (if watch-p
          (unwind-protect
               (progn
                 (mcp-http--call-with-exchange-scope transport #'open-body)
                 (read-body))
            (mcp-http--close-body body))
          (mcp-http--call-with-exchange-scope
           transport
           (lambda ()
             (unwind-protect (progn (open-body) (read-body))
               (mcp-http--close-body body))))))))

(defmethod mcp-transport-listen
    ((transport mcp-streamable-http-transport) request timeout &key receive install-cancel)
  "Read a modern subscription from the response to a Streamable HTTP POST."
  (when (mcp-http-transport-legacy-sse-p transport)
    (error 'mcp-protocol-error :message "MCP subscriptions/listen requires Streamable HTTP."
                               :method  (json-get request "method")))
  (mcp-http--listen transport request timeout :receive receive :install-cancel install-cancel))

(-> mcp-http--streamable-request
    (mcp-streamable-http-transport hash-table &key (:deadline integer) (:timeout real))
    (values (or null hash-table) boolean))
(defun mcp-http--streamable-request (transport request &key deadline timeout)
  "Return the response to REQUEST and NIL, or NIL and true for HTTP+SSE fallback."
  (let ((method     (json-get request "method"))
        (identifier (json-get request "id")))
    (values
     (mcp-http--call-with-exchange-scope
      transport
      (lambda ()
        (mcp-http--call-with-timeout
         transport timeout
         (lambda ()
           (multiple-value-bind (body status headers)
               (handler-case
                   (mcp-http--exchange transport ':post :message request :deadline deadline
                                       :timeout timeout :operation "MCP HTTP request")
                 (mcp-http-status-error (condition)
                   (unless (and (equal method "initialize")
                                (member (mcp-http-status-error-status condition) '(400 404 405)))
                     (error condition))
                   (return-from mcp-http--streamable-request
                     (values nil t))))
             (declare (ignore status))
             (unwind-protect
                  (let ((content-type (mcp-http--header-value headers "Content-Type")))
                    (cond
                      ((mcp-http--content-type-p content-type "text/event-stream")
                       (mcp-http--require-sse-body body headers method)
                       (if (mcp-http--modern-p transport)
                           (multiple-value-bind (response matched-p)
                               (mcp-http--read-sse-fragment
                                transport body identifier
                                :deadline deadline :timeout timeout :retry-milliseconds 0)
                             (unless matched-p
                               (error 'mcp-transport-error
                                      :message   "The modern MCP SSE response ended early."
                                      :transport transport))
                             response)
                           (mcp-http--read-sse-response
                            transport body identifier :deadline deadline :timeout timeout)))
                      ((mcp-http--content-type-p content-type "application/json")
                       (mcp-http--response-message
                        (mcp-http--body->string transport body "MCP HTTP JSON response" :headers headers)
                        :limit (mcp-http-transport-maximum-message-characters transport)))
                      (t
                       (error 'mcp-protocol-error
                              :message (format nil "The MCP HTTP response has unsupported content type ~S."
                                               content-type)
                              :method  method))))
               (mcp-http--close-body body))))
         :operation "MCP HTTP request")))
     nil)))

(defmethod mcp-transport-request
    ((transport mcp-streamable-http-transport) request timeout)
  "Send REQUEST using the selected HTTP binding."
  (let ((deadline (mcp-http--deadline timeout)))
    (if (mcp-http-transport-legacy-sse-p transport)
        (mcp-http--legacy-request transport request :deadline deadline :timeout timeout)
        (multiple-value-bind (response try-http-sse-p)
            (mcp-http--streamable-request transport request :deadline deadline :timeout timeout)
          (if try-http-sse-p
              (let ((legacy-request (alexandria:copy-hash-table request)))
                (setf (gethash "params" legacy-request)
                      (alexandria:copy-hash-table (json-get request "params")))
                (setf (gethash "protocolVersion" (json-get legacy-request "params")) "2024-11-05")
                (mcp-http--legacy-open transport :deadline deadline :timeout timeout)
                (mcp-http--legacy-request transport legacy-request :deadline deadline :timeout timeout))
              response)))))

(defmethod mcp-transport-notify
    ((transport mcp-streamable-http-transport) notification timeout)
  "Send NOTIFICATION over the selected HTTP binding."
  (when (mcp-http-transport-legacy-sse-p transport)
    (return-from mcp-transport-notify
      (mcp-http--legacy-post transport notification :deadline (mcp-http--deadline timeout) :timeout timeout)))
  (let ((deadline (mcp-http--deadline timeout)))
    (mcp-http--call-with-exchange-scope
     transport
     (lambda ()
       (mcp-http--call-with-timeout
        transport timeout
        (lambda ()
          (multiple-value-bind (body status headers)
              (mcp-http--exchange transport ':post
                                  :message   notification
                                  :deadline  deadline
                                  :timeout   timeout
                                  :operation "MCP HTTP notification")
            (unwind-protect
                 (progn
                   (unless (= status 202)
                     (error 'mcp-protocol-error
                            :message (format nil "The MCP server acknowledged a notification with status ~D, not 202."
                                             status)
                            :method  (json-get notification "method")))
                   (mcp-http--require-empty-ack transport body notification :headers headers))
              (mcp-http--close-body body))))
        :operation "MCP HTTP notification"))))
  nil)

(-> mcp-http--reset-state (mcp-streamable-http-transport) null)
(defun mcp-http--reset-state (transport)
  "Clear the HTTP protocol and session state of TRANSPORT."
  (with-lock-held ((mcp-http-transport-state-lock transport))
    (setf (mcp-http-transport-open-p transport) nil
          (mcp-http-transport-session-identifier transport) nil
          (mcp-http-transport-pending-session-identifier transport) nil
          (mcp-http-transport-protocol-version transport) nil
          (mcp-http-transport-listener-stopping-p transport) t
          (mcp-http-transport-listener-support-state transport) ':unknown
          (mcp-http-transport-listener-failure transport) nil
          (mcp-http-transport-legacy-sse-p transport) nil
          (mcp-http-transport-legacy-post-url transport) nil)
    (clrhash (mcp-http-transport-legacy-pending-requests transport)))
  nil)

(defmethod mcp-transport-close
    ((transport mcp-streamable-http-transport))
  "Stop the HTTP transport and attempt to end any Streamable HTTP session."
  (mcp-http--stop-idle-listener transport)
  (unwind-protect
       (when (with-lock-held ((mcp-http-transport-state-lock transport))
               (and (mcp-http-transport-open-p transport)
                    (not (mcp-http-transport-legacy-sse-p transport))
                    (mcp-http-transport-session-identifier transport)))
         (let ((timeout (mcp-http-transport-connect-timeout transport)))
           (handler-case
               (mcp-http--call-with-exchange-scope
                transport
                (lambda ()
                  (mcp-http--close-body
                   (mcp-http--exchange transport ':delete :deadline (mcp-http--deadline timeout)
                                       :timeout timeout :operation "MCP HTTP DELETE"))))
             (error () nil))))
    (mcp-http--reset-state transport))
  nil)

(defmethod mcp-transport-detach
    ((transport mcp-streamable-http-transport))
  "Forget inherited HTTP session state without terminating the parent session."
  (mcp-http--stop-idle-listener transport)
  (mcp-http--reset-state transport))
