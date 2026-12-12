(in-package #:mcparen)

;;;; -- Transport Protocol --

(defparameter *mcp-modern-protocol-version* "2026-07-28"
  "The implemented MCP revision with stateless per-request negotiation.")

(-> mcp-modern-rpc-error-code-p (t) boolean)
(defun mcp-modern-rpc-error-code-p (code)
  "Recognize modern-only MCP errors without confusing legacy RPC errors with them."
  (case code
    ((-32020 -32021 -32022)
     t)
    (otherwise
     nil)))

(define-condition mcp-legacy-http-probe-response (mcp-transport-error) ()
  (:documentation "An unrecognized HTTP rejection of the modern discovery probe."))

(define-condition mcp-modern-http-rpc-error (mcp-rpc-error)
  ((status :initarg       :status
           :reader        mcp-modern-http-rpc-error-status
           :type          integer
           :documentation "The HTTP response status."))
  (:documentation "A JSON-RPC error identified by the HTTP binding as modern."))

(define-condition mcp-http-status-error (mcp-transport-error)
  ((status :initarg       :status
           :reader        mcp-http-status-error-status
           :type          integer
           :documentation "The HTTP response status."))
  (:documentation "An HTTP error status without a recognized MCP response."))

(defclass mcp-transport ()
  ()
  (:documentation "The lifecycle and request boundary of one MCP connection."))

(defgeneric mcp-transport-open (transport)
  (:documentation "Open TRANSPORT if necessary and return it."))

(defgeneric mcp-transport-open-p (transport)
  (:documentation "Return true when TRANSPORT can exchange messages."))

(defgeneric mcp-transport-request (transport request timeout)
  (:documentation
   "Send JSON-RPC REQUEST and return its matching response within TIMEOUT seconds."))

(define-condition mcp-request-binding-changed (mcp-error) ()
  (:documentation "The transport no longer has the binding captured for a request."))

(defparameter *mcp-bound-request* nil
  "The JSON-RPC request and transport binding for one generation-bound send.")

(defgeneric mcp-transport--capture-binding (transport)
  (:documentation "Return the current transport binding for a guarded send, or NIL."))

(defmethod mcp-transport--capture-binding ((transport mcp-transport))
  "Return NIL for transports without generation-bound dispatch."
  nil)

(-> mcp-transport--bound-request-p (t) boolean)
(defun mcp-transport--bound-request-p (request)
  "Return true if REQUEST has a captured transport binding."
  (and *mcp-bound-request* (eq request (first *mcp-bound-request*))))

(-> mcp-transport--check-binding (t t) null)
(defun mcp-transport--check-binding (request current)
  "Check the binding for REQUEST against the current transport route."
  (when (and (mcp-transport--bound-request-p request)
             (not (eql current (rest *mcp-bound-request*))))
    (error 'mcp-request-binding-changed :message "The MCP request binding changed."))
  nil)

(defgeneric mcp-transport-notify (transport notification timeout)
  (:documentation "Send JSON-RPC NOTIFICATION within TIMEOUT seconds."))

(defgeneric mcp-transport-set-protocol-version (transport version)
  (:documentation "Record the negotiated MCP protocol VERSION on TRANSPORT."))

(defmethod mcp-transport-set-protocol-version
    ((transport mcp-transport) version)
  "Leave transports without version-specific headers unchanged."
  (declare (ignore version))
  transport)

(defgeneric mcp-transport-legacy-probe-error-p (transport condition)
  (:documentation "Whether a discovery failure indicates legacy MCP on TRANSPORT."))

(defmethod mcp-transport-legacy-probe-error-p ((transport mcp-transport) condition)
  "Do not infer support for legacy MCP from an unknown transport error."
  (declare (ignore condition))
  nil)

(-> mcp-subscription-wire-id (t) t)
(defun mcp-subscription-wire-id (params)
  "Extract the modern subscription correlation ID from PARAMS or RESULT."
  (let ((meta (and (hash-table-p params) (json-get params "_meta"))))
    (when (hash-table-p meta)
      (json-get meta "io.modelcontextprotocol/subscriptionId"))))

(-> mcp-subscription--project-watch-response (hash-table) hash-table)
(defun mcp-subscription--project-watch-response (response)
  "Keep completion metadata only, including no server diagnostic on RPC failure."
  (let* ((identifier (json-get response "id"))
         (result     (json-get response "result"))
         (wire-id    (mcp-subscription-wire-id result)))
    (json-object "jsonrpc" "2.0" "id" (and (integerp identifier) identifier)
                 "result"
                 (if (and (integerp identifier) (hash-table-p result) (eql identifier wire-id)
                          (equal (json-get result "resultType") "complete"))
                     (json-object "resultType" "complete"
                                  "_meta" (json-object "io.modelcontextprotocol/subscriptionId" wire-id))
                     (json-object)))))

(defgeneric mcp-transport-listen (transport request timeout &key receive install-cancel)
  (:documentation "Read one long-lived REQUEST; deliver notifications through RECEIVE and install a cancellation function. Return the final JSON-RPC response or NIL for EOF."))

(defmethod mcp-transport-listen
    ((transport mcp-transport) request timeout &key receive install-cancel)
  "Reject subscriptions on transports without a long-lived exchange."
  (declare (ignore timeout receive install-cancel))
  (error 'mcp-protocol-error
         :message "This MCP transport does not support subscriptions/listen."
         :method  "subscriptions/listen"
         :payload request))

(defgeneric mcp-transport-commit-initialize-session (transport)
  (:documentation
   "Commit session state staged by a validated initialization exchange."))

(defmethod mcp-transport-commit-initialize-session ((transport mcp-transport))
  "Leave transports without initialization-bound session state unchanged."
  transport)

(defgeneric mcp-transport-session-ready (transport)
  (:documentation
   "Start transport work that requires a fully initialized MCP session."))

(defmethod mcp-transport-session-ready ((transport mcp-transport))
  "Leave transports without initialized-session work unchanged."
  transport)

(defgeneric mcp-transport-close (transport)
  (:documentation "Close TRANSPORT and release all external resources."))

(defgeneric mcp-transport-detach (transport)
  (:documentation
   "Forget inherited resources after a fork without signaling their owner."))

(defmethod mcp-transport-detach ((transport mcp-transport))
  "Leave transports without inherited resources unchanged."
  (declare (ignore transport))
  nil)

(defmacro with-open-mcp-transport ((variable transport) &body body)
  "Open TRANSPORT as VARIABLE for BODY, then close it during unwinding."
  `(let ((,variable (mcp-transport-open ,transport)))
     (unwind-protect
          (progn ,@body)
       (mcp-transport-close ,variable))))
