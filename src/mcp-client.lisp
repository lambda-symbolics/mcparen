(in-package #:mcparen)

;;;; -- Protocol Values --

(defparameter *mcp-protocol-version* "2025-11-25"
  "The newest legacy MCP protocol version requested at initialization.")

(defparameter *mcp-supported-protocol-versions*
  '("2026-07-28" "2025-11-25" "2025-06-18" "2025-03-26" "2024-11-05" "2024-10-07")
  "The MCP protocol versions this client implements, newest first.")

(defparameter *mcp-task-protocol-versions*
  '("2025-11-25")
  "The supported MCP versions that define task-augmented requests.")

(defparameter *mcp-default-startup-timeout* 15
  "The default initialization and discovery timeout in seconds.")

(defparameter *mcp-default-tool-timeout* 60
  "The default tool-call timeout in seconds.")

(defparameter *mcp-pagination-maximum-pages* 1000
  "The defensive maximum number of pages read from one MCP list method.")

(defparameter *mcp-pagination-maximum-items* 10000
  "The maximum aggregate items returned by one MCP list method.")

(defparameter *mcp-pagination-maximum-aggregate-bytes* (* 16 1024 1024)
  "The maximum aggregate encoded item and cursor bytes in one MCP list.")

(defparameter *mcp-pagination-maximum-aggregate-nodes* 100000
  "The maximum aggregate item and cursor tree nodes in one MCP list.")

(defparameter *mcp-pagination-restart-limit* 8
  "The maximum session changes tolerated while reading one paginated list.")

(-> mcp-protocol-version-supported-p (t) boolean)
(defun mcp-protocol-version-supported-p (version)
  "Return true when VERSION names a protocol revision implemented by Mcparen."
  (if (and (stringp version)
           (member version
                   *mcp-supported-protocol-versions*
                   :test #'string=))
      t
      nil))

(-> mcp-protocol-version-supports-tasks-p (t) boolean)
(defun mcp-protocol-version-supports-tasks-p (version)
  "Return true when VERSION defines MCP task-augmented requests."
  (if (and (stringp version)
           (member version
                   *mcp-task-protocol-versions*
                   :test #'string=))
      t
      nil))

(defclass mcp-tool ()
  ((name
    :initarg       :name
    :reader        mcp-tool-name
    :type          string
    :documentation "The server-local MCP tool name.")
   (title
    :initarg       :title
    :initform      nil
    :reader        mcp-tool-title
    :type          t
    :documentation "The optional human-readable display title.")
   (description
    :initarg       :description
    :initform      ""
    :reader        mcp-tool-description
    :type          string
    :documentation "The model-visible MCP tool description.")
   (input-schema
    :initarg       :input-schema
    :reader        mcp-tool-input-schema
    :type          hash-table
    :documentation "The JSON Schema accepted by the MCP tool.")
   (output-schema
    :initarg       :output-schema
    :initform      nil
    :reader        mcp-tool-output-schema
    :type          t
    :documentation "The optional JSON Schema produced by the MCP tool.")
   (annotations
    :initarg       :annotations
    :initform      nil
    :reader        mcp-tool-annotations
    :type          t
    :documentation "Optional behavior hints supplied by the MCP server.")
   (execution
    :initarg  :execution
    :initform nil
    :reader   mcp-tool-execution
    :type     t
    :documentation
    "Optional execution metadata supplied by the MCP server. Mcparen only
interprets it for protocol revisions that define task-augmented requests.")
   (task-support
    :initarg  :task-support
    :initform "forbidden"
    :reader   mcp-tool-task-support
    :type     string
    :documentation
    "The validated taskSupport policy, defaulting to forbidden when absent.")
   (raw
    :initarg       :raw
    :reader        mcp-tool-raw
    :type          hash-table
    :documentation "The complete portable MCP tool object."))
  (:documentation "Validated metadata for one server-provided MCP tool."))

(-> mcp-tool-read-only-p (mcp-tool) boolean)
(defun mcp-tool-read-only-p (tool)
  "Return true only when TOOL explicitly declares itself read-only."
  (let ((annotations (mcp-tool-annotations tool)))
    (and (hash-table-p annotations)
         (json-true-p (json-get annotations "readOnlyHint")))))

(-> mcp-tool-destructive-p (mcp-tool) boolean)
(defun mcp-tool-destructive-p (tool)
  "Return true unless TOOL explicitly declares itself non-destructive."
  (let ((annotations (mcp-tool-annotations tool)))
    (if (hash-table-p annotations)
        (multiple-value-bind (value present-p)
            (gethash "destructiveHint" annotations)
          (if present-p
              (json-true-p value)
              t))
        t)))

(-> mcp-tool-task-required-p (mcp-tool) boolean)
(defun mcp-tool-task-required-p (tool)
  "Return true when TOOL requires task-based execution."
  (if (string= (mcp-tool-task-support tool) "required")
      t
      nil))

(defclass mcp-call-result ()
  ((content
    :initarg       :content
    :initform      nil
    :reader        mcp-call-result-content
    :type          list
    :documentation "The ordered MCP content blocks.")
   (structured-content
    :initarg       :structured-content
    :initform      nil
    :reader        mcp-call-result-structured-content
    :type          t
    :documentation "The optional structured tool result.")
   (error-p
    :initarg       :error-p
    :initform      nil
    :reader        mcp-call-result-error-p
    :type          boolean
    :documentation "True when the server reports a tool execution error.")
   (raw
    :initarg       :raw
    :reader        mcp-call-result-raw
    :type          hash-table
    :documentation "The complete portable CallToolResult object."))
  (:documentation "The ordered and structured result of one MCP tool call."))

(-> mcp-content-block-type (hash-table) t)
(defun mcp-content-block-type (block)
  "Return the type string of MCP content BLOCK."
  (json-get block "type"))

(-> mcp-call-result-text (mcp-call-result) string)
(defun mcp-call-result-text (result)
  "Render RESULT into a faithful text projection without discarding blocks."
  (let ((sections nil))
    (dolist (block (mcp-call-result-content result))
      (let ((type (mcp-content-block-type block)))
        (push
         (cond
           ((and (stringp type)
                 (string= type "text")
                 (stringp (json-get block "text")))
            (json-get block "text"))
           ((and (stringp type) (string= type "resource_link"))
            (format nil "Resource: ~A~@[ (~A)~]"
                    (or (json-get block "uri") "unknown")
                    (json-get block "name")))
           ((and (stringp type) (string= type "image"))
            (format nil "Image content (~A)"
                    (or (json-get block "mimeType")
                        "unknown media type")))
           ((and (stringp type) (string= type "audio"))
            (format nil "Audio content (~A)"
                    (or (json-get block "mimeType")
                        "unknown media type")))
           (t
            (json-encode block)))
         sections)))
    (when (mcp-call-result-structured-content result)
      (push
       (format nil "Structured content:~%~A"
               (json-encode
                (mcp-call-result-structured-content result)))
       sections))
    (format nil "~{~A~^~2%~}" (nreverse sections))))


;;;; -- Client Lifecycle --

(defclass mcp-client ()
  ((transport
    :initarg       :transport
    :reader        mcp-client-transport
    :type          mcp-transport
    :documentation "The connection transport.")
   (protocol-mode
    :initarg       :protocol-mode
    :reader        mcp-client-protocol-mode
    :type          (member :auto :legacy)
    :documentation "Whether to probe modern MCP or directly initialize legacy MCP.")
   (client-info
    :initarg       :client-info
    :reader        mcp-client-client-info
    :type          hash-table
    :documentation "The implementation information sent during initialization.")
   (client-capabilities
    :initarg       :client-capabilities
    :reader        mcp-client-client-capabilities
    :type          hash-table
    :documentation "The optional client capabilities offered to the server.")
   (startup-timeout
    :initarg       :startup-timeout
    :reader        mcp-client-startup-timeout
    :type          real
    :documentation "The initialization and discovery timeout in seconds.")
   (tool-timeout
    :initarg       :tool-timeout
    :reader        mcp-client-tool-timeout
    :type          real
    :documentation "The default tool-call timeout in seconds.")
   (lock
    :initform      (make-lock "mcparen client")
    :reader        mcp-client-lock
    :type          t
    :documentation "The lock serializing lifecycle and protocol requests.")
   (subscriptions
    :initform      (make-hash-table :test 'eq)
    :reader        mcp-client--subscriptions
    :type          hash-table
    :documentation "Active modern subscriptions owned by this client.")
   (next-request-identifier
    :initform      1
    :accessor      mcp-client-next-request-identifier
    :type          (integer 1)
    :documentation "The next positive JSON-RPC request identifier.")
   (connection-generation
    :initform      0
    :accessor      mcp-client--connection-generation
    :type          (integer 0)
    :documentation "The generation distinguishing reinitialized sessions.")
   (dispatch-binding
    :initform      nil
    :accessor      mcp-client--dispatch-binding
    :type          t
    :documentation "The transport binding associated with the initialized generation.")
   (connected-p
    :initform      nil
    :accessor      mcp-client-connected-p
    :type          boolean
    :documentation "True after initialization and its ready notification.")
   (protocol-version
    :initform      nil
    :accessor      mcp-client-protocol-version
    :type          t
    :documentation "The negotiated MCP protocol version.")
   (server-capabilities
    :initform      nil
    :accessor      mcp-client-server-capabilities
    :type          t
    :documentation "The capabilities returned by the MCP server.")
   (server-info
    :initform      nil
    :accessor      mcp-client-server-info
    :type          t
    :documentation "The implementation information returned by the server.")
   (instructions
    :initform      nil
    :accessor      mcp-client-instructions
    :type          t
    :documentation "Optional server instructions for the client."))
  (:documentation "One restartable, thread-safe MCP client session."))

(-> make-mcp-client
    (t
     &key (:name string)
          (:version string)
          (:title t)
          (:protocol-mode (member :auto :legacy))
          (:capabilities hash-table)
          (:startup-timeout real)
          (:tool-timeout real))
    mcp-client)
(defun make-mcp-client
    (transport
     &key (name "mcparen")
       (version "0.1.0")
       title
       (protocol-mode ':legacy)
       (capabilities (json-object))
       (startup-timeout *mcp-default-startup-timeout*)
       (tool-timeout *mcp-default-tool-timeout*))
  "Create a lazy MCP client over TRANSPORT."
  (unless (typep transport 'mcp-transport)
    (error 'mcp-protocol-error
           :message "An MCP client requires an MCP transport."
           :method  nil
           :payload nil))
  (unless (and (plusp (length name)) (plusp (length version)))
    (error 'mcp-protocol-error
           :message "MCP client name and version must be non-empty."
           :method  nil
           :payload nil))
  (unless (and (plusp startup-timeout) (plusp tool-timeout))
    (error 'mcp-protocol-error
           :message "MCP startup and tool timeouts must be positive."
           :method  nil
           :payload nil))
  (let ((client-info
          (json-object "name" name "version" version)))
    (when title
      (setf (gethash "title" client-info) title))
    (make-instance 'mcp-client
                   :transport           transport
                   :protocol-mode       protocol-mode
                   :client-info         client-info
                   :client-capabilities capabilities
                   :startup-timeout     startup-timeout
                   :tool-timeout        tool-timeout)))

(-> mcp-client--project-retained-state (mcp-client (or function null)) null)
(defun mcp-client--project-retained-state (client projector)
  "Replace selected retained values, or reset them when PROJECTOR is NIL."
  (flet ((project (field value cleared)
           (if projector
               (funcall projector field value)
               cleared)))
    (with-lock-held ((mcp-client-lock client))
      (let ((transport (mcp-client-transport client)))
        (setf (mcp-client-instructions client)
              (project ':instructions (mcp-client-instructions client) nil)
              (mcp-client-server-capabilities client)
              (project ':server-capabilities
                       (mcp-client-server-capabilities client) nil)
              (mcp-client-server-info client)
              (project ':server-info (mcp-client-server-info client) nil))
        (typecase transport
          (mcp-stdio-transport
           (with-lock-held ((mcp-stdio-transport-state-lock transport))
             (setf (mcp-stdio-transport-stderr-text transport)
                   (project ':stderr-text
                            (mcp-stdio-transport-stderr-text transport) ""))))
          (mcp-streamable-http-transport
           (with-lock-held ((mcp-http-transport-state-lock transport))
             (setf (mcp-http-transport-session-identifier transport)
                   (project ':session-identifier
                            (mcp-http-transport-session-identifier transport)
                            nil)
                   (mcp-http-transport-pending-session-identifier transport)
                   (project ':pending-session-identifier
                            (mcp-http-transport-pending-session-identifier
                             transport)
                            nil)
                   (mcp-http-transport-legacy-post-url transport)
                   (project ':legacy-post-url
                            (mcp-http-transport-legacy-post-url transport)
                            nil)
                   (mcp-http-transport-listener-failure transport)
                   (project ':listener-failure
                            (mcp-http-transport-listener-failure transport)
                            nil))))))))
  nil)

(-> mcp-client-project-retained-state (mcp-client function) null)
(defun mcp-client-project-retained-state (client projector)
  "Replace selected current CLIENT values with PROJECTOR's results.

PROJECTOR receives a field keyword and the current value, including NIL if
absent. The client fields are :INSTRUCTIONS, :SERVER-CAPABILITIES and
:SERVER-INFO. The transport fields are :STDERR-TEXT for stdio, and
:SESSION-IDENTIFIER, :PENDING-SESSION-IDENTIFIER, :LEGACY-POST-URL and
:LISTENER-FAILURE for HTTP. Return the current value to leave a field untouched.

Callbacks run under the relevant state locks. They must not reenter the
client or transport and must return a value suitable for the field.
This mutates retained values only, without starting or stopping a session."
  (mcp-client--project-retained-state client projector))

(-> mcp-client-clear-retained-state (mcp-client) null)
(defun mcp-client-clear-retained-state (client)
  "Reset the fields visited by MCP-CLIENT-PROJECT-RETAINED-STATE.

Clear stderr text to the empty string and the other fields to NIL.
This does not close CLIENT or erase independent copies of these values."
  (mcp-client--project-retained-state client nil))

(-> mcp-client-connection-generation (mcp-client) integer)
(defun mcp-client-connection-generation (client)
  "Return CLIENT's current connection generation under its lifecycle lock."
  (with-lock-held ((mcp-client-lock client))
    (mcp-client--connection-generation client)))

(-> mcp-client--next-identifier-unlocked (mcp-client) integer)
(defun mcp-client--next-identifier-unlocked (client)
  "Return and advance CLIENT's request identifier while its lock is held."
  (prog1 (mcp-client-next-request-identifier client)
    (incf (mcp-client-next-request-identifier client))))

(-> mcp-client--notification (string &optional t) hash-table)
(defun mcp-client--notification (method &optional params)
  "Return a JSON-RPC notification for METHOD and optional PARAMS."
  (let ((message (json-object "jsonrpc" "2.0" "method" method)))
    (when params
      (setf (gethash "params" message) params))
    message))

(-> mcp-client--validate-response
    (hash-table t string)
    hash-table)
(defun mcp-client--validate-response (response identifier method)
  "Return RESPONSE's result or signal its structured JSON-RPC error."
  (unless (and (eq (json-rpc-message-validate response) ':response)
               (equal (json-get response "id" :absent) identifier))
    (error 'mcp-protocol-error
           :message
           (format nil "The MCP response for ~A has invalid JSON-RPC metadata."
                   method)
           :method  method
           :payload response))
  (multiple-value-bind (rpc-error error-present-p)
      (gethash "error" response)
    (when error-present-p
      (error 'mcp-rpc-error
             :message
             (format nil "~A failed: ~A"
                     method
                     (json-get rpc-error "message"))
             :method  method
             :payload response
             :code    (json-get rpc-error "code")
             :data    (json-get rpc-error "data")))
    (json-get response "result")))

(-> mcp-client--send-cancellation
    (mcp-client t real &key (:binding t))
    null)
(defun mcp-client--send-cancellation (client identifier timeout &key binding)
  "Best-effort cancel IDENTIFIER after the request deadline."
  (handler-case
      (let* ((message
               (mcp-client--notification
                "notifications/cancelled"
                (json-object "requestId" identifier "reason" "Client request timeout")))
             (*mcp-bound-request* (and binding (cons message binding))))
        (mcp-transport-notify (mcp-client-transport client) message (min timeout 2)))
    (error ()
      nil))
  nil)

(-> mcp-client--request-object (mcp-client string t &key (:params t)) hash-table)
(defun mcp-client--request-object (client method identifier &key params)
  "Build a request, adding the standard per-request metadata for modern MCP."
  (let ((request (json-object "jsonrpc" "2.0" "id" identifier "method" method)))
    (when (equal (mcp-client-protocol-version client) *mcp-modern-protocol-version*)
      (let ((body (json-object))
            (meta (json-object)))
        (when params
          (maphash (lambda (key value) (setf (gethash key body) value)) params)
          (let ((original (json-get params "_meta")))
            (when (hash-table-p original)
              (maphash (lambda (key value) (setf (gethash key meta) value)) original))))
        (setf (gethash "io.modelcontextprotocol/protocolVersion" meta)
              *mcp-modern-protocol-version*
              (gethash "io.modelcontextprotocol/clientInfo" meta)
              (mcp-client-client-info client)
              (gethash "io.modelcontextprotocol/clientCapabilities" meta)
              (mcp-client-client-capabilities client)
              (gethash "_meta" body) meta
              params body)))
    (when params
      (setf (gethash "params" request) params))
    request))

(-> mcp-client--send-request
    (mcp-client string hash-table &key (:timeout real) (:modern-p boolean) (:binding t))
    t)
(defun mcp-client--send-request (client method request &key timeout modern-p binding)
  "Send REQUEST through CLIENT and validate its response."
  (let ((transport           (mcp-client-transport client))
        (identifier          (json-get request "id"))
        (*mcp-bound-request* (and binding (cons request binding))))
    (handler-case
        (let ((result (mcp-client--validate-response
                       (mcp-transport-request transport request timeout)
                       identifier method)))
          (when (and modern-p
                     (not (and (hash-table-p result)
                               (equal (json-get result "resultType") "complete"))))
            (error 'mcp-protocol-error
                   :message "The modern MCP request did not return a complete result."
                   :method  method
                   :payload result))
          result)
      (mcp-timeout (condition)
        (when (and (mcp-client-connected-p client)
                   (not (and modern-p (typep transport 'mcp-streamable-http-transport))))
          (mcp-client--send-cancellation client identifier timeout :binding binding))
        (error condition)))))

(-> mcp-client--request-with-identifier
    (mcp-client string &key (:params t) (:timeout real) (:identifier t))
    t)
(defun mcp-client--request-with-identifier (client method &key params timeout identifier)
  "Send METHOD with PARAMS and preallocated IDENTIFIER."
  (mcp-client--send-request
   client method (mcp-client--request-object client method identifier :params params)
   :timeout  timeout
   :modern-p (equal (mcp-client-protocol-version client) *mcp-modern-protocol-version*)))

(-> mcp-client--mark-connected (mcp-client) mcp-client)
(defun mcp-client--mark-connected (client)
  "Record the initialized connection and binding under the client lifecycle lock."
  (setf (mcp-client--dispatch-binding client)
        (mcp-transport--capture-binding (mcp-client-transport client))
        (mcp-client-connected-p client) t)
  (incf (mcp-client--connection-generation client))
  client)

(-> mcp-client--discover-unlocked (mcp-client) t)
(defun mcp-client--discover-unlocked (client)
  "Probe modern MCP, returning :LEGACY only on binding-specific fallback."
  (let ((transport (mcp-client-transport client)))
    (mcp-transport-open transport)
    (setf (mcp-client-protocol-version client) *mcp-modern-protocol-version*)
    (mcp-transport-set-protocol-version transport *mcp-modern-protocol-version*)
    (handler-case
        (mcp-client--request-with-identifier
         client "server/discover"
         :timeout    (min 2 (mcp-client-startup-timeout client))
         :identifier (mcp-client--next-identifier-unlocked client))
      (mcp-error (condition)
        (if (mcp-transport-legacy-probe-error-p transport condition)
            ':legacy
            (error condition))))))

(-> mcp-client--establish-unlocked (mcp-client) mcp-client)
(defun mcp-client--establish-unlocked (client)
  "Discover a modern endpoint or perform the legacy handshake."
  (let ((result (when (eq (mcp-client-protocol-mode client) ':auto)
                  (mcp-client--discover-unlocked client))))
    (cond
      ((or (null result) (eq result ':legacy))
       (setf (mcp-client-protocol-version client) nil)
       (mcp-transport-set-protocol-version (mcp-client-transport client) nil)
       (mcp-client--initialize-unlocked client))
      (t
       (let ((versions     (json-get result "supportedVersions"))
             (capabilities (json-get result "capabilities"))
             (meta         (json-get result "_meta")))
         (unless (and (vectorp versions)
                      (not (stringp versions))
                      (every #'stringp versions)
                      (find *mcp-modern-protocol-version* versions :test #'string=)
                      (hash-table-p capabilities))
           (error 'mcp-protocol-error
                  :message "The discovery result lacks a compatible modern version or valid capabilities."
                  :method  "server/discover"
                  :payload result))
         (setf (mcp-client-server-capabilities client) capabilities
               (mcp-client-server-info client)
               (and (hash-table-p meta) (json-get meta "io.modelcontextprotocol/serverInfo"))
               (mcp-client-instructions client) (json-get result "instructions"))
         (mcp-client--mark-connected client))))))

(-> mcp-client--initialize-unlocked (mcp-client) mcp-client)
(defun mcp-client--initialize-unlocked (client)
  "Open and initialize CLIENT while its protocol lock is held."
  (mcp-transport-open (mcp-client-transport client))
  (let* ((identifier        (mcp-client--next-identifier-unlocked client))
         (requested-version *mcp-protocol-version*)
         (result
           (mcp-client--request-with-identifier
            client
            "initialize"
            :params     (json-object
                         "protocolVersion" requested-version
                         "capabilities" (mcp-client-client-capabilities client)
                         "clientInfo" (mcp-client-client-info client))
            :timeout    (mcp-client-startup-timeout client)
            :identifier identifier)))
    (unless (hash-table-p result)
      (error 'mcp-protocol-error
             :message "The MCP initialize result is not an object."
             :method  "initialize"
             :payload result))
    (let ((version (json-get result "protocolVersion")))
      (unless (and (mcp-protocol-version-supported-p version)
                   (not (equal version *mcp-modern-protocol-version*)))
        (mcp-transport-close (mcp-client-transport client))
        (error 'mcp-protocol-error
               :message
               (format nil "The MCP server selected unsupported protocol ~S."
                       version)
               :method  "initialize"
               :payload result))
      (let ((capabilities (json-get result "capabilities"))
            (server-info  (json-get result "serverInfo")))
        (unless (and
                 (hash-table-p capabilities)
                 (hash-table-p server-info)
                 (let ((name           (json-get server-info "name"))
                       (server-version (json-get server-info "version")))
                   (and (stringp name)
                        (plusp (length name))
                        (stringp server-version)
                        (plusp (length server-version)))))
          (mcp-transport-close (mcp-client-transport client))
          (error 'mcp-protocol-error
                 :message
                 "The MCP initialize result lacks valid capabilities or serverInfo."
                 :method  "initialize"
                 :payload result))
       (mcp-transport-set-protocol-version
        (mcp-client-transport client) version)
       (setf (mcp-client-protocol-version client) version
             (mcp-client-server-capabilities client)
             capabilities
             (mcp-client-server-info client)
             server-info
             (mcp-client-instructions client)
             (json-get result "instructions"))))
    (mcp-transport-commit-initialize-session
     (mcp-client-transport client))
    (mcp-transport-notify
     (mcp-client-transport client)
     (mcp-client--notification "notifications/initialized")
     (mcp-client-startup-timeout client))
    (mcp-transport-session-ready
     (mcp-client-transport client))
    (mcp-client--mark-connected client)))

(-> mcp-client--connect-unlocked (mcp-client) mcp-client)
(defun mcp-client--connect-unlocked (client)
  "Initialize CLIENT and clean up every partial connection on failure."
  (handler-case
      (mcp-client--establish-unlocked client)
    (error (cause)
      (handler-case
          (mcp-transport-close (mcp-client-transport client))
        (error ()
          nil))
      (setf (mcp-client-connected-p client) nil
            (mcp-client--dispatch-binding client) nil
            (mcp-client-protocol-version client) nil
            (mcp-client-server-capabilities client) nil
            (mcp-client-server-info client) nil
            (mcp-client-instructions client) nil)
      (error cause))))

(-> mcp-client-connect (mcp-client) mcp-client)
(defun mcp-client-connect (client)
  "Initialize CLIENT if necessary and return it."
  (with-lock-held ((mcp-client-lock client))
    (unless (and (mcp-client-connected-p client)
                 (mcp-transport-open-p
                  (mcp-client-transport client)))
      (setf (mcp-client-connected-p client) nil)
      (mcp-client--connect-unlocked client)))
  client)

(defgeneric mcp-client--stop-subscription (subscription)
  (:documentation "Stop a subscription without writing cancellation during client teardown."))

(-> mcp-client--stop-subscriptions-unlocked (mcp-client) null)
(defun mcp-client--stop-subscriptions-unlocked (client)
  "End every subscription owned by CLIENT while the lifecycle lock is held."
  (let ((subscriptions (mcp-client--subscriptions client)))
    (maphash (lambda (subscription active-p)
               (declare (ignore active-p))
               (mcp-client--stop-subscription subscription))
             subscriptions)
    (clrhash subscriptions))
  nil)

(-> mcp-client-close (mcp-client) null)
(defun mcp-client-close (client)
  "Close CLIENT and clear negotiated session state."
  (with-lock-held ((mcp-client-lock client))
    (mcp-client--stop-subscriptions-unlocked client)
    (unwind-protect
         (mcp-transport-close (mcp-client-transport client))
      (setf (mcp-client-connected-p client) nil
            (mcp-client--dispatch-binding client) nil
            (mcp-client-protocol-version client) nil
            (mcp-client-server-capabilities client) nil
            (mcp-client-server-info client) nil
            (mcp-client-instructions client) nil)
      (incf (mcp-client--connection-generation client))))
  nil)

(-> mcp-client-detach (mcp-client) null)
(defun mcp-client-detach (client)
  "Forget inherited transport resources without affecting their owning process."
  (with-lock-held ((mcp-client-lock client))
    (mcp-client--stop-subscriptions-unlocked client)
    (mcp-transport-detach (mcp-client-transport client))
    (setf (mcp-client-connected-p client) nil
          (mcp-client--dispatch-binding client) nil
          (mcp-client-protocol-version client) nil
          (mcp-client-server-capabilities client) nil
          (mcp-client-server-info client) nil
          (mcp-client-instructions client) nil)
    (incf (mcp-client--connection-generation client)))
  nil)

(defmacro with-mcp-client ((variable client) &body body)
  "Connect CLIENT as VARIABLE for BODY, then close it during unwinding."
  `(let ((,variable (mcp-client-connect ,client)))
     (unwind-protect
          (progn ,@body)
       (mcp-client-close ,variable))))

(-> mcp-client--request
    (mcp-client string &key (:params t) (:timeout real))
    t)
(defun mcp-client--request
    (client method &key params (timeout (mcp-client-startup-timeout client)))
  "Connect CLIENT and send one request, allowing concurrent operations."
  (mcp-client-connect client)
  (multiple-value-bind (identifier generation)
      (with-lock-held ((mcp-client-lock client))
        (values (mcp-client--next-identifier-unlocked client)
                (mcp-client--connection-generation client)))
    (handler-case
        (mcp-client--request-with-identifier client method
                                             :params     params
                                             :timeout    timeout
                                             :identifier identifier)
      (mcp-session-expired (condition)
        (when (equal (mcp-client-protocol-version client) *mcp-modern-protocol-version*)
          (error condition))
        (with-lock-held ((mcp-client-lock client))
          (when (= generation (mcp-client--connection-generation client))
            (mcp-transport-close (mcp-client-transport client))
            (setf (mcp-client-connected-p client) nil)
            (mcp-client--connect-unlocked client)))
        (let ((retry-identifier
                (with-lock-held ((mcp-client-lock client))
                  (mcp-client--next-identifier-unlocked client))))
          (mcp-client--request-with-identifier client method
                                               :params     params
                                               :timeout    timeout
                                               :identifier retry-identifier))))))


;;;; -- Server Features --

(-> mcp-client--require-capability (mcp-client string string &key (:connect-p boolean)) hash-table)
(defun mcp-client--require-capability (client name operation &key (connect-p t))
  "Return advertised capability NAME or reject unsupported OPERATION."
  (when connect-p
    (mcp-client-connect client))
  (let* ((capabilities (mcp-client-server-capabilities client))
         (capability
           (and (hash-table-p capabilities)
                (json-get capabilities name))))
    (unless (hash-table-p capability)
      (error 'mcp-protocol-error
             :message
             (format nil
                     "The MCP server does not advertise ~A support for ~A."
                     name operation)
             :method  operation
             :payload capabilities))
    capability))

(-> mcp-client-ping (mcp-client) boolean)
(defun mcp-client-ping (client)
  "Return true after SERVER acknowledges one ping."
  (mcp-client--request client "ping")
  t)

(-> mcp-client--pagination-bounds-validate () null)
(defun mcp-client--pagination-bounds-validate ()
  "Reject invalid reloadable pagination safety bounds."
  (dolist (bound
           (list
            (cons "page" *mcp-pagination-maximum-pages*)
            (cons "item" *mcp-pagination-maximum-items*)
            (cons "aggregate byte"
                  *mcp-pagination-maximum-aggregate-bytes*)
            (cons "aggregate node"
                  *mcp-pagination-maximum-aggregate-nodes*)
            (cons "session restart" *mcp-pagination-restart-limit*)))
    (unless (and (integerp (rest bound))
                 (plusp (rest bound)))
      (error 'mcp-protocol-error
             :message
             (format nil
                     "The MCP pagination ~A limit must be a positive integer."
                     (first bound))
             :method  nil
             :payload nil)))
  nil)

(-> mcp-client--json-node-count (t) integer)
(defun mcp-client--json-node-count (value)
  "Return the JSON nodes in decoded VALUE, counting each object key as a node."
  (let ((stack (list value))
        (nodes 0))
    (loop while stack
          for current = (pop stack)
          do (incf nodes)
             (cond
               ((hash-table-p current)
                (maphash (lambda (key member)
                           (declare (ignore key))
                           (incf nodes)
                           (push member stack))
                         current))
               ((and (vectorp current)
                     (not (stringp current)))
                (loop for element across current
                      do (push element stack)))))
    nodes))

(-> mcp-client--json-measure (t string) (values integer integer))
(defun mcp-client--json-measure (value source-name)
  "Return decoded VALUE's node count and UTF-8 encoded byte count.

VALUE comes from a bounded decoded response, so it is finite and acyclic.
SOURCE-NAME names it in any encoding failure."
  (values (mcp-client--json-node-count value)
          (length (json-encode-octets value :source-name source-name))))

(-> mcp-client--pagination-limit-error
    (string string integer)
    null)
(defun mcp-client--pagination-limit-error (method constraint limit)
  "Signal that METHOD exceeded pagination CONSTRAINT bounded by LIMIT."
  (error 'mcp-protocol-error
         :message
         (format nil
                 "~A exceeded the pagination ~A safety limit of ~D."
                 method constraint limit)
         :method  method
         :payload nil))

(-> mcp-client--list-all (mcp-client string string) list)
(defun mcp-client--list-all (client method result-key)
  "Read every cursor page of METHOD without carrying cursors across sessions."
  (mcp-client--pagination-bounds-validate)
  (let ((restart-marker (gensym "MCP-PAGINATION-RESTART-")))
    (labels ((generation ()
               "Return CLIENT's current connection generation."
               (mcp-client-connection-generation client))

             (read-session (initial-generation)
               "Read one paginated list within INITIAL-GENERATION."
               (let ((pages           nil)
                     (cursor          nil)
                     (seen-cursors    (make-hash-table :test #'equal))
                     (aggregate-items 0)
                     (aggregate-bytes 0)
                     (aggregate-nodes 0))
                 (loop repeat *mcp-pagination-maximum-pages*
                       do
                          (let ((result (mcp-client--request
                                         client method
                                         :params (and cursor
                                                      (json-object "cursor" cursor)))))
                            (unless (= initial-generation (generation))
                              (return-from read-session restart-marker))
                            (unless (hash-table-p result)
                              (error 'mcp-protocol-error
                                     :message
                                     (format nil
                                             "~A returned a non-object result."
                                             method)
                                     :method  method
                                     :payload result))
                            (let ((page-items
                                    (json-get result result-key)))
                              (unless (and (vectorp page-items)
                                           (not (stringp page-items)))
                                (error 'mcp-protocol-error
                                       :message
                                       (format nil
                                               "~A returned non-array ~A data."
                                               method result-key)
                                       :method  method
                                       :payload result))
                              (let* ((page-item-count
                                       (length page-items))
                                     (next-cursor
                                       (json-get result "nextCursor"))
                                     (cursor-nodes 0)
                                     (cursor-bytes 0))
                                (when next-cursor
                                  (unless (stringp next-cursor)
                                    (error 'mcp-protocol-error
                                           :message
                                           (format nil
                                                   "~A returned a non-string cursor."
                                                   method)
                                           :method  method
                                           :payload result))
                                  (when (gethash
                                         next-cursor seen-cursors)
                                    (error 'mcp-protocol-error
                                           :message
                                           (format
                                            nil
                                            "~A repeated pagination cursor ~S."
                                            method next-cursor)
                                           :method  method
                                           :payload result))
                                  (multiple-value-setq
                                      (cursor-nodes cursor-bytes)
                                    (mcp-client--json-measure
                                     next-cursor "MCP pagination cursor")))
                                (multiple-value-bind
                                      (page-nodes page-bytes)
                                    (mcp-client--json-measure
                                     page-items "MCP pagination page")
                                  (let ((prospective-items
                                          (+ aggregate-items
                                             page-item-count))
                                        (prospective-bytes
                                          (+ aggregate-bytes
                                             page-bytes
                                             cursor-bytes))
                                        (prospective-nodes
                                          (+ aggregate-nodes
                                             page-nodes
                                             cursor-nodes)))
                                    (when
                                        (> prospective-items
                                           *mcp-pagination-maximum-items*)
                                      (mcp-client--pagination-limit-error
                                       method
                                       "aggregate item count"
                                       *mcp-pagination-maximum-items*))
                                    (when
                                        (> prospective-bytes
                                           *mcp-pagination-maximum-aggregate-bytes*)
                                      (mcp-client--pagination-limit-error
                                       method
                                       "aggregate encoded bytes"
                                       *mcp-pagination-maximum-aggregate-bytes*))
                                    (when
                                        (> prospective-nodes
                                           *mcp-pagination-maximum-aggregate-nodes*)
                                      (mcp-client--pagination-limit-error
                                       method
                                       "aggregate node count"
                                       *mcp-pagination-maximum-aggregate-nodes*))
                                    (setf aggregate-items prospective-items
                                          aggregate-bytes prospective-bytes
                                          aggregate-nodes prospective-nodes)
                                    (push (coerce page-items 'list)
                                          pages)))
                                (unless next-cursor
                                  (return-from read-session
                                    (mapcan
                                     #'identity
                                     (nreverse pages))))
                                (setf (gethash next-cursor seen-cursors)
                                      t
                                      cursor next-cursor))))
                       finally
                          (error 'mcp-protocol-error
                                 :message
                                 (format nil
                                         "~A exceeded the ~D-page safety limit."
                                         method
                                         *mcp-pagination-maximum-pages*)
                                 :method  method
                                 :payload nil)))))
      (loop repeat *mcp-pagination-restart-limit*
            do
               (mcp-client-connect client)
               (let ((result (read-session (generation))))
                 (unless (eq result restart-marker)
                   (return result)))
            finally
               (error 'mcp-protocol-error
                      :message
                      (format nil
                              "~A changed sessions ~D times during pagination."
                              method *mcp-pagination-restart-limit*)
                      :method  method
                      :payload nil)))))

(-> mcp-client--raw->tool (t &optional t) mcp-tool)
(defun mcp-client--raw->tool
    (raw &optional (protocol-version *mcp-protocol-version*))
  "Validate RAW and return its MCP-TOOL projection for PROTOCOL-VERSION."
  (unless (hash-table-p raw)
    (error 'mcp-protocol-error
           :message "tools/list returned a non-object tool."
           :method  "tools/list"
           :payload raw))
  (let ((name          (json-get raw "name"))
        (title         (json-get raw "title" :absent))
        (description   (json-get raw "description" :absent))
        (input-schema  (json-get raw "inputSchema"))
        (output-schema (json-get raw "outputSchema" :absent))
        (annotations   (json-get raw "annotations" :absent))
        (execution     (json-get raw "execution" :absent)))
    (unless (and (stringp name)
                 (plusp (length name))
                 (or (eq title :absent) (stringp title))
                 (or (eq description :absent) (stringp description))
                 (hash-table-p input-schema)
                 (equal (json-get input-schema "type") "object")
                 (or (eq output-schema :absent)
                     (and (hash-table-p output-schema)
                          (equal
                           (json-get output-schema "type")
                           "object"))))
      (error 'mcp-protocol-error
             :message "tools/list returned invalid tool metadata."
             :method  "tools/list"
             :payload raw))
    (unless (eq annotations :absent)
      (unless (hash-table-p annotations)
        (error 'mcp-protocol-error
               :message "tools/list returned malformed tool annotations."
               :method  "tools/list"
               :payload raw))
      (multiple-value-bind (annotation-title title-present-p)
          (gethash "title" annotations)
        (when (and title-present-p
                   (not (stringp annotation-title)))
          (error 'mcp-protocol-error
                 :message
                 "tools/list returned a non-string annotation title."
                 :method  "tools/list"
                 :payload raw)))
      (dolist (key '("readOnlyHint"
                     "destructiveHint"
                     "idempotentHint"
                     "openWorldHint"))
        (multiple-value-bind (value present-p)
            (gethash key annotations)
          (when (and present-p
                     (not (json-boolean-p value)))
            (error 'mcp-protocol-error
                   :message
                   (format nil
                           "tools/list returned non-boolean annotation ~A."
                           key)
                   :method  "tools/list"
                   :payload raw)))))
    (let ((task-support "forbidden"))
      (when (and
             (mcp-protocol-version-supports-tasks-p protocol-version)
             (not (eq execution :absent)))
        (unless (hash-table-p execution)
          (error 'mcp-protocol-error
                 :message "tools/list returned malformed tool execution metadata."
                 :method  "tools/list"
                 :payload raw))
        (multiple-value-bind (value present-p)
            (gethash "taskSupport" execution)
          (when present-p
            (unless (and
                     (stringp value)
                     (member
                      value
                      '("forbidden" "optional" "required")
                      :test #'string=))
              (error 'mcp-protocol-error
                     :message
                     "tools/list returned an invalid execution taskSupport value."
                     :method  "tools/list"
                     :payload raw))
            (setf task-support value))))
      (make-instance 'mcp-tool
                     :name         name
                     :title        (unless (eq title :absent) title)
                     :description
                     (if (eq description :absent) "" description)
                     :input-schema input-schema
                     :output-schema
                     (unless (eq output-schema :absent) output-schema)
                     :annotations
                     (unless (eq annotations :absent) annotations)
                     :execution
                     (unless (eq execution :absent) execution)
                     :task-support task-support
                     :raw          raw))))

(-> mcp-client--optional-string-field-p (hash-table string) boolean)
(defun mcp-client--optional-string-field-p (object key)
  "Return true when optional string field KEY in OBJECT is valid."
  (multiple-value-bind (value present-p)
      (gethash key object)
    (or (not present-p)
        (stringp value))))

(-> mcp-client--content-block-valid-p (hash-table) boolean)
(defun mcp-client--content-block-valid-p (block)
  "Return true when BLOCK has the required shape for its MCP content type."
  (let ((type (json-get block "type")))
    (and
     (stringp type)
     (cond
       ((string= type "text")
        (stringp (json-get block "text")))
       ((or (string= type "image")
            (string= type "audio"))
        (and (stringp (json-get block "data"))
             (stringp (json-get block "mimeType"))))
       ((string= type "resource_link")
        (and (stringp (json-get block "uri"))
             (stringp (json-get block "name"))
             (mcp-client--optional-string-field-p block "title")
             (mcp-client--optional-string-field-p block "description")
             (mcp-client--optional-string-field-p block "mimeType")))
       ((string= type "resource")
        (let ((resource (json-get block "resource")))
          (and
           (hash-table-p resource)
           (stringp (json-get resource "uri"))
           (mcp-client--optional-string-field-p resource "mimeType")
           (multiple-value-bind (text text-present-p)
               (gethash "text" resource)
             (multiple-value-bind (blob blob-present-p)
                 (gethash "blob" resource)
               (and
                (not (eq text-present-p blob-present-p))
                (if text-present-p
                    (stringp text)
                    (stringp blob))))))))
       (t
        nil)))))

(-> mcp-client--modern-http-p (mcp-client) boolean)
(defun mcp-client--modern-http-p (client)
  "Return true if CLIENT selected the modern HTTP binding."
  (and (typep (mcp-client-transport client) 'mcp-streamable-http-transport)
       (equal (mcp-client-protocol-version client) *mcp-modern-protocol-version*)))

(-> mcp-client-list-tools (mcp-client) list)
(defun mcp-client-list-tools (client)
  "Return every MCP tool, following opaque pagination cursors safely."
  (mcp-client--require-capability client "tools" "tools/list")
  (loop for raw in (mcp-client--list-all client "tools/list" "tools")
        for tool = (mcp-client--raw->tool raw (mcp-client-protocol-version client))
        when (or (not (mcp-client--modern-http-p client))
                 (handler-case
                     (progn
                       (mcp-http--tool-header-paths (mcp-tool-input-schema tool))
                       t)
                   (mcp-invalid-tool-header (condition)
                     (warn "Skipping MCP tool ~S: ~A" (mcp-tool-name tool) condition)
                     nil)))
          collect tool))

(-> mcp-client--stale-tool-discovery ((or null integer) integer keyword) nil)
(defun mcp-client--stale-tool-discovery (expected observed reason)
  "Signal a tool discovery failure with local generations and no wire data."
  (error 'mcp-stale-tool-discovery
         :message             (if (eq reason ':session-expired)
                                  "The MCP session expired during the call. The outcome is unknown. The call was not retried."
                                  "Rediscover the MCP tool on the current connection before calling it.")
         :expected-generation expected
         :observed-generation observed
         :reason              reason))

(-> mcp-client--bound-tool-request
    (mcp-client mcp-tool hash-table &key (:generation (or null integer)) (:timeout real)) t)
(defun mcp-client--bound-tool-request (client tool params &key generation timeout)
  "Send one tools/call on the connection identified by GENERATION."
  (multiple-value-bind (request binding modern-p routing-headers)
      (with-lock-held ((mcp-client-lock client))
        (let* ((observed  (mcp-client--connection-generation client))
               (transport (mcp-client-transport client))
               (binding   (mcp-client--dispatch-binding client))
               (reason    (cond
                            ((or (null generation) (not (plusp generation)))
                             ':unknown-generation)
                            ((/= generation observed)
                             ':generation-mismatch)
                            ((not (and (mcp-client-connected-p client) binding
                                       (eql binding (mcp-transport--capture-binding transport))))
                             ':binding-unavailable))))
          (when reason
            (mcp-client--stale-tool-discovery generation observed reason))
          (mcp-client--require-capability client "tools" "tools/call" :connect-p nil)
          (values (mcp-client--request-object
                   client "tools/call" (mcp-client--next-identifier-unlocked client) :params params)
                  binding (equal (mcp-client-protocol-version client) *mcp-modern-protocol-version*)
                  (when (mcp-client--modern-http-p client)
                    (mcp-http--tool-routing-headers (mcp-tool-input-schema tool) (json-get params "arguments"))))))
    (let ((*mcp-http-tool-routing-headers* routing-headers))
      (handler-case
          (mcp-client--send-request client "tools/call" request :timeout timeout
                                                               :modern-p modern-p
                                                               :binding  binding)
        (mcp-request-binding-changed ()
          (mcp-client--stale-tool-discovery generation (mcp-client-connection-generation client) ':binding-changed))
        (mcp-session-expired ()
          (mcp-client--stale-tool-discovery generation (mcp-client-connection-generation client) ':session-expired))))))

(-> mcp-client-call-tool
    (mcp-client mcp-tool t &key (:timeout real) (:expected-generation (or null integer)))
    mcp-call-result)
(defun mcp-client-call-tool
    (client tool arguments &key (timeout (mcp-client-tool-timeout client))
                           (expected-generation nil expected-generation-p))
  "Call discovered server TOOL with JSON object ARGUMENTS.
If EXPECTED-GENERATION is supplied, use that generation of CLIENT without
reconnecting or replaying the call. Signal MCP-STALE-TOOL-DISCOVERY if the
generation is unknown or the connection is unavailable, replaced or expired."
  (unless (typep tool 'mcp-tool)
    (error 'mcp-protocol-error
           :message "An MCP tool call requires discovered tool metadata."
           :method  "tools/call"
           :payload tool))
  (when (mcp-tool-task-required-p tool)
    (error 'mcp-task-execution-unsupported
           :message
           "That MCP tool requires task execution, which this client does not support."
           :method  "tools/call"
           :payload (mcp-tool-raw tool)
           :tool    tool))
  (unless (hash-table-p arguments)
    (error 'mcp-protocol-error
           :message "MCP tool arguments must be a JSON object."
           :method  "tools/call"
           :payload arguments))
  (let* ((params (json-object "name" (mcp-tool-name tool) "arguments" arguments))
         (result
           (if expected-generation-p
               (mcp-client--bound-tool-request client tool params :generation expected-generation :timeout timeout)
               (progn
                 (mcp-client--require-capability client "tools" "tools/call")
                 (let ((*mcp-http-tool-routing-headers*
                         (when (mcp-client--modern-http-p client)
                           (mcp-http--tool-routing-headers (mcp-tool-input-schema tool) arguments))))
                   (mcp-client--request client "tools/call" :params params :timeout timeout))))))
    (unless (hash-table-p result)
      (error 'mcp-protocol-error
             :message "tools/call returned a non-object result."
             :method  "tools/call"
             :payload result))
    (let ((content (json-sequence->list (json-get result "content"))))
      (unless (and (every #'hash-table-p content)
                   (every #'mcp-client--content-block-valid-p content))
        (error 'mcp-protocol-error
               :message "tools/call returned an invalid content block."
               :method  "tools/call"
               :payload result))
      (multiple-value-bind (error-value error-present-p)
          (gethash "isError" result)
        (when (and error-present-p
                   (not (json-boolean-p error-value)))
          (error 'mcp-protocol-error
                 :message "tools/call returned a non-boolean isError value."
                 :method  "tools/call"
                 :payload result))
        (multiple-value-bind (structured structured-present-p)
            (gethash "structuredContent" result)
          (when (and structured-present-p
                     (not (hash-table-p structured)))
            (error 'mcp-protocol-error
                   :message
                   "tools/call returned non-object structuredContent."
                   :method  "tools/call"
                   :payload result)))
        (make-instance 'mcp-call-result
                       :content content
                       :structured-content
                       (json-get result "structuredContent")
                       :error-p (and error-present-p
                                     (json-true-p error-value))
                       :raw     result)))))

(-> mcp-client-list-resources (mcp-client) list)
(defun mcp-client-list-resources (client)
  "Return every server resource, following opaque pagination cursors."
  (mcp-client--require-capability client "resources" "resources/list")
  (mcp-client--list-all client "resources/list" "resources"))

(-> mcp-client-list-resource-templates (mcp-client) list)
(defun mcp-client-list-resource-templates (client)
  "Return every resource template, following opaque pagination cursors."
  (mcp-client--require-capability
   client "resources" "resources/templates/list")
  (mcp-client--list-all
   client "resources/templates/list" "resourceTemplates"))

(-> mcp-client-read-resource (mcp-client string) hash-table)
(defun mcp-client-read-resource (client uri)
  "Read resource URI and return its complete result object."
  (mcp-client--require-capability client "resources" "resources/read")
  (let ((result
          (mcp-client--request
           client "resources/read" :params (json-object "uri" uri))))
    (unless (hash-table-p result)
      (error 'mcp-protocol-error
             :message "resources/read returned a non-object result."
             :method  "resources/read"
             :payload result))
    result))

(-> mcp-client--legacy-resource-subscription (mcp-client string string) hash-table)
(defun mcp-client--legacy-resource-subscription (client method uri)
  "Send one session-scoped legacy subscription request without replay."
  (when (zerop (length uri))
    (error 'mcp-protocol-error
           :message "An MCP resource subscription needs a nonempty URI."
           :method  method
           :payload uri))
  (mcp-client-connect client)
  (multiple-value-bind (identifier generation)
      (with-lock-held ((mcp-client-lock client))
        (let* ((capabilities (mcp-client-server-capabilities client))
               (resources    (and (hash-table-p capabilities)
                                  (json-get capabilities "resources"))))
          (unless (and (member (mcp-client-protocol-version client)
                               '("2025-11-25" "2025-06-18") :test #'equal)
                       (hash-table-p resources)
                       (json-true-p (json-get resources "subscribe")))
            (error 'mcp-protocol-error
                   :message "The negotiated MCP server does not advertise legacy resource subscriptions."
                   :method  method
                   :payload capabilities)))
        (values (mcp-client--next-identifier-unlocked client)
                (mcp-client--connection-generation client)))
    (let ((result
            (handler-case
                (mcp-client--request-with-identifier
                 client method
                 :params     (json-object "uri" uri)
                 :timeout    (mcp-client-startup-timeout client)
                 :identifier identifier)
              (mcp-session-expired (condition)
                (with-lock-held ((mcp-client-lock client))
                  (when (= generation (mcp-client--connection-generation client))
                    (mcp-transport-close (mcp-client-transport client))
                    (setf (mcp-client-connected-p client) nil)))
                (error condition)))))
      (unless (hash-table-p result)
        (error 'mcp-protocol-error
               :message "The MCP subscription result is not an object."
               :method  method
               :payload result))
      result)))

(-> mcp-client-subscribe-resource (mcp-client string) hash-table)
(defun mcp-client-subscribe-resource (client uri)
  "Subscribe to updates for URI in the current 2025 MCP session."
  (mcp-client--legacy-resource-subscription client "resources/subscribe" uri))

(-> mcp-client-unsubscribe-resource (mcp-client string) hash-table)
(defun mcp-client-unsubscribe-resource (client uri)
  "Unsubscribe from updates for URI in the current 2025 MCP session."
  (mcp-client--legacy-resource-subscription client "resources/unsubscribe" uri))

(-> mcp-client-list-prompts (mcp-client) list)
(defun mcp-client-list-prompts (client)
  "Return every server prompt, following opaque pagination cursors."
  (mcp-client--require-capability client "prompts" "prompts/list")
  (mcp-client--list-all client "prompts/list" "prompts"))

(-> mcp-client-get-prompt
    (mcp-client string &optional (or null hash-table))
    hash-table)
(defun mcp-client-get-prompt (client name &optional arguments)
  "Resolve prompt NAME with optional string-valued ARGUMENTS."
  (mcp-client--require-capability client "prompts" "prompts/get")
  (let ((params (json-object "name" name)))
    (when arguments
      (setf (gethash "arguments" params) arguments))
    (let ((result (mcp-client--request client "prompts/get" :params params)))
      (unless (hash-table-p result)
        (error 'mcp-protocol-error
               :message "prompts/get returned a non-object result."
               :method  "prompts/get"
               :payload result))
      result)))
