;;;; call.lisp - gRPC call implementation

(in-package #:ag-grpc)

;;;; ========================================================================
;;;; Stream Timeout Wrapper Macro (MUST be defined early for compile order)
;;;; ========================================================================

(defmacro with-stream-timeout ((stream) &body body)
  "Execute BODY with timeout enforcement from STREAM's context.

Three-branch pattern:
1. Positive remaining → bt2:with-timeout with double-float coercion
2. Zero/negative remaining → check-context for immediate DEADLINE_EXCEEDED
3. No deadline → cooperative checking only

Maps DEADLINE exceptions only (timeout-related):
- bt2:timeout → grpc-status-error with DEADLINE_EXCEEDED
- cl-cancel:deadline-exceeded → grpc-status-error with DEADLINE_EXCEEDED

Does NOT map cancellation exceptions:
- cl-cancel:cancelled is handled by higher-level code

Preserves original condition in :cause slot (grpc-status-error-cause) for debugging.

When STREAM has client interceptors, a condition escaping BODY is recorded so
that the call-end hooks run by FINALIZE-CLIENT-STREAM receive it."
  (let ((ctx-var (gensym "CTX"))
        (deadline-var (gensym "DEADLINE"))
        (remaining-var (gensym "REMAINING"))
        (completed-var (gensym "COMPLETED"))
        (state-var (gensym "STATE")))
    `(let ((,completed-var nil)
           (,state-var (client-stream-interceptor-state ,stream)))
       (unwind-protect
            (multiple-value-prog1
             (handler-bind ((serious-condition
                              (lambda (c)
                                (when ,state-var
                                  (setf (client-call-state-error ,state-var) c)))))
             (let ((,ctx-var (stream-cancel-context ,stream)))
              (cl-cancel:with-cancel-context (,ctx-var ,ctx-var)
                (let* ((,deadline-var (cl-cancel:deadline ,ctx-var))
                       (,remaining-var (when ,deadline-var
                                         (- ,deadline-var (cl-cancel:get-current-time)))))
                  (cond
                    ((and ,remaining-var (> ,remaining-var 0))
                     (handler-case
                         (bt2:with-timeout ((coerce ,remaining-var 'double-float))
                           ,@body)
                       (bt2:timeout (c)
                         (error 'grpc-status-error
                                :code +grpc-status-deadline-exceeded+
                                :message "Deadline exceeded"
                                :cause c))
                       (cl-cancel:deadline-exceeded (c)
                         (error 'grpc-status-error
                                :code +grpc-status-deadline-exceeded+
                                :message (format nil "Deadline exceeded: ~A" c)
                                :cause c))))
                    (,deadline-var
                     (handler-case
                         (progn
                           (cl-cancel:check-cancellation ,ctx-var)
                           ,@body)
                       (cl-cancel:deadline-exceeded (c)
                         (error 'grpc-status-error
                                :code +grpc-status-deadline-exceeded+
                                :message (format nil "Deadline exceeded: ~A" c)
                                :cause c))))
                    (t
                     ,@body))))))
              (setf ,completed-var t)
              (when ,state-var
                (setf (client-call-state-error ,state-var) nil)))
         (unless ,completed-var
           (ignore-errors (finalize-client-stream ,stream)))))))

;;;; ========================================================================
;;;; Helper Functions
;;;; ========================================================================

(defmacro with-client-stream-setup ((channel stream-id) &body body)
  "Release an allocated transport stream if setup exits before returning it."
  (let ((complete (gensym "COMPLETE")))
    `(let ((,complete nil))
       (unwind-protect
            (multiple-value-prog1 (progn ,@body) (setf ,complete t))
         (unless ,complete
           (ignore-errors (channel-retire-stream ,channel ,stream-id)))))))

(defun get-response-encoding (headers)
  "Extract the grpc-encoding value from response headers.
Returns the encoding string (e.g., \"gzip\") or NIL if not present/identity."
  (let ((encoding-header (assoc "grpc-encoding" headers :test #'string-equal)))
    (when encoding-header
      (let ((encoding (rest encoding-header)))
        ;; "identity" means no compression, treat as nil
        (unless (string-equal encoding "identity")
          encoding)))))

(defun finalize-client-stream (stream)
  "Clean up stream and cancel its context.
Safe to call multiple times (idempotent).

Idempotency contract:
- Check cancel-fn is non-nil before calling
- Clear cancel-fn to nil before calling
- Retiring the transport more than once is harmless
- Client interceptors' call-end hooks run at most once (the first call)"
  (unwind-protect
       (when (client-stream-interceptor-state stream)
         (client-stream-end-interceptors stream))
    (unwind-protect
         (let ((cancel-fn (stream-cancel-fn stream)))
           (when cancel-fn
             (setf (stream-cancel-fn stream) nil)
             (funcall cancel-fn)))
      (ignore-errors
        (typecase stream
          (grpc-server-stream (channel-retire-stream (stream-call-channel stream) (stream-call-stream-id stream)))
          ((or grpc-client-stream grpc-bidi-stream)
           (let ((call (stream-call stream)))
             (channel-retire-stream (call-channel call) (call-stream-id call)))))))))

;;;; ========================================================================
;;;; Client Interceptor Plumbing
;;;;
;;;; Every client call path (unary, server-streaming, client-streaming,
;;;; bidirectional) checks (channel-interceptors channel) once. With no
;;;; interceptors nothing below runs and no per-call state is allocated.
;;;; Otherwise a CLIENT-CALL-STATE carries the CALL-INFO plist and the
;;;; call-start contexts until call-end has run exactly once.
;;;; ========================================================================

(defstruct (client-call-state (:constructor %make-client-call-state
                                  (interceptors call-info)))
  "Per-call bookkeeping for a call made through a channel with interceptors."
  (interceptors nil :type list)          ; interceptors whose call-start ran, in order
  (call-info nil :type list)             ; the CALL-INFO plist shared by all hooks
  (contexts nil :type list)              ; call-start return values, same order
  (error nil)                            ; condition that is ending the call, if any
  (ended nil))                           ; T once call-end has run

(defun abandoned-call-condition ()
  "Condition handed to call-end when a call ends without a status or an error,
for example a stream released before it finished."
  (make-condition 'grpc-status-error
                  :code +grpc-status-cancelled+
                  :message "Call abandoned before completion"))

(defun client-call-start (interceptors kind channel method metadata timeout request)
  "Build CALL-INFO and run CLIENT-INTERCEPTOR-CALL-START for each of INTERCEPTORS.
Returns a client-call-state. The metadata to send is (getf CALL-INFO :metadata)
after all call-start hooks have run. If a call-start hook signals, call-end
runs (in reverse) for the interceptors already started, with that condition,
before the condition propagates."
  (let* ((call-info (list :method method
                          :channel channel
                          :metadata (effective-call-metadata channel metadata :fresh t)
                          :timeout timeout
                          :type kind
                          :request request
                          :call nil
                          :stream nil))
         (state (%make-client-call-state nil call-info))
         (started nil)
         (contexts nil)
         (err nil)
         (done nil))
    (unwind-protect
         (handler-bind ((serious-condition (lambda (c) (setf err c))))
           (dolist (interceptor interceptors)
             (push (client-interceptor-call-start interceptor call-info) contexts)
             (push interceptor started))
           (setf done t))
      (setf (client-call-state-interceptors state) (reverse started)
            (client-call-state-contexts state) (reverse contexts))
      (unless done
        (client-call-end state nil (or err (abandoned-call-condition)))))
    state))

(defun client-call-end (state response error)
  "Run CLIENT-INTERCEPTOR-CALL-END in reverse order, once per call.
Returns the (possibly replaced) response; returns RESPONSE unchanged if
call-end already ran."
  (if (client-call-state-ended state)
      response
      (progn
        (setf (client-call-state-ended state) t)
        (run-client-interceptors-call-end (client-call-state-interceptors state)
                                          (client-call-state-call-info state)
                                          (client-call-state-contexts state)
                                          response error))))

(defun client-call-state-metadata (state)
  "The metadata to send, as left in CALL-INFO by the call-start hooks."
  (getf (client-call-state-call-info state) :metadata))

(defmacro with-client-call-end ((state) &body body)
  "Run BODY. If it exits non-locally, run call-end for STATE with the
condition that caused the exit (or a CANCELLED condition if there was none)."
  (let ((state-var (gensym "STATE")) (err (gensym "ERR")) (done (gensym "DONE")))
    `(let ((,state-var ,state) (,err nil) (,done nil))
       (unwind-protect
            (handler-bind ((serious-condition (lambda (c) (setf ,err c))))
              (multiple-value-prog1 (progn ,@body) (setf ,done t)))
         (unless ,done
           (client-call-end ,state-var nil (or ,err (abandoned-call-condition))))))))

(defun client-stream-send-hook (stream message)
  "Run the send-message hooks of STREAM's interceptors on MESSAGE."
  (let ((state (client-stream-interceptor-state stream)))
    (if state
        (run-client-interceptors-send-message (client-call-state-interceptors state)
                                              (client-call-state-call-info state)
                                              message)
        message)))

(defun client-stream-recv-hook (stream message)
  "Run the recv-message hooks of STREAM's interceptors on MESSAGE."
  (let ((state (client-stream-interceptor-state stream)))
    (if (and state message)
        (run-client-interceptors-recv-message (client-call-state-interceptors state)
                                              (client-call-state-call-info state)
                                              message)
        message)))

(defgeneric client-stream-outcome (stream)
  (:documentation "Return (values status-code status-message response) for a
finished client-side STREAM; STATUS-CODE is NIL if the stream has not finished."))

(defun client-stream-end-interceptors (stream)
  "Run call-end for STREAM's interceptors if it has not run yet.
The error passed is the condition that ended the stream, else a
grpc-status-error built from a non-OK final status, else NIL on OK, else (the
stream never finished) a CANCELLED condition. Returns the final response."
  (let ((state (client-stream-interceptor-state stream)))
    (multiple-value-bind (code message response) (client-stream-outcome stream)
      (if (or (null state) (client-call-state-ended state))
          response
          (client-call-end
           state response
           (cond ((client-call-state-error state))
                 ((null code) (abandoned-call-condition))
                 ((grpc-status-ok-p code) nil)
                 (t (make-condition 'grpc-status-error
                                    :code code
                                    :message (or message "")))))))))

;;;; ========================================================================
;;;; gRPC Call Object
;;;; ========================================================================

(defclass grpc-call ()
  ((channel :initarg :channel :accessor call-channel
            :documentation "The channel this call was made on")
   (rpc-method :initarg :method :accessor call-rpc-method
               :documentation "The RPC method path (e.g., /package.Service/Method)")
   (stream-id :initarg :stream-id :accessor call-stream-id
              :documentation "HTTP/2 stream ID")
   (request-metadata :initarg :request-metadata :accessor call-request-metadata
                     :initform nil
                     :documentation "Metadata sent with request")
   (response-headers :initform nil :accessor call-response-headers
                     :documentation "Response headers received")
   (response-trailers :initform nil :accessor call-response-trailers
                      :documentation "Response trailers received")
   (response :initform nil :accessor call-response
             :documentation "Deserialized response message")
   (status :initform nil :accessor call-status
           :documentation "gRPC status code")
   (status-message :initform nil :accessor call-status-message
                   :documentation "gRPC status message"))
  (:documentation "Represents a gRPC call"))

;;;; ========================================================================
;;;; Unary RPC
;;;; ========================================================================

(defun call-unary (channel method request &key metadata timeout response-type)
  "Make a unary RPC call.
CHANNEL - The gRPC channel to use
METHOD - The method path (e.g., \"/helloworld.Greeter/SayHello\")
REQUEST - The request message (a proto-message or byte vector)
METADATA - Optional call metadata (grpc-metadata object or alist), merged
           over the channel's default metadata (per-call wins)
TIMEOUT - Optional timeout in seconds (overrides channel default)
RESPONSE-TYPE - Optional response type symbol for deserialization

Runs the channel's client interceptors: call-start before the request headers
are sent, call-end when the call completes or fails. The response left by
call-end is stored in (call-response call).

Returns a grpc-call object. Check (call-status call) for success.
The response is available via (call-response call)."
  (let ((interceptors (channel-interceptors channel)))
    (if (null interceptors)
        (%call-unary channel method request
                     (effective-call-metadata channel metadata)
                     timeout response-type nil)
        (let ((state (client-call-start interceptors :unary channel method
                                        metadata timeout request)))
          (with-client-call-end (state)
            (let ((call (%call-unary channel method request
                                     (client-call-state-metadata state)
                                     timeout response-type state)))
              (setf (call-response call)
                    (client-call-end state (call-response call) nil))
              call))))))

(defun %call-unary (channel method request metadata timeout response-type state)
  "Unary call with METADATA already merged and interceptors' call-start done.
STATE is the client-call-state, or NIL when the channel has no interceptors."
  (ensure-connected channel)
  (let* ((stream (channel-new-stream channel))
         (stream-id (ag-http2:stream-id stream))
         (call (make-instance 'grpc-call
                              :channel channel
                              :method method
                              :stream-id stream-id
                              :request-metadata metadata))
         ;; Use provided timeout, fall back to channel default
         (effective-timeout (or timeout (channel-default-timeout channel))))
    (when state
      (setf (getf (client-call-state-call-info state) :call) call))
    ;; Create cl-cancel context for this call
    (multiple-value-bind (ctx cancel-fn)
        (if effective-timeout
            (cl-cancel:with-timeout (cl-cancel:ensure-cancellable) effective-timeout)
            (values (cl-cancel:ensure-cancellable) nil))
      (unwind-protect
           (progn
             ;; Send request headers (includes grpc-timeout for server-side enforcement)
             (channel-send-headers channel stream-id method
                                   :metadata metadata
                                   :timeout effective-timeout)
             ;; Send request message with END_STREAM
             (let ((request-bytes (if (typep request 'vector)
                                      request
                                      (ag-proto:serialize-to-bytes request))))
               (channel-send-message channel stream-id request-bytes :end-stream t))
             ;; Wrap blocking receive operations with layered timeout enforcement
             (flet ((do-receive ()
                      ;; Receive response headers
                      (let ((raw-headers (channel-receive-headers channel stream-id)))
                        (setf (call-response-headers call) raw-headers))
                      ;; Process headers and receive body/trailers (rest of the call)
                      (call-unary-process-response channel call stream-id response-type)))
               ;; Bind context and wrap with bt2:with-timeout for hard deadline
               (cl-cancel:with-cancel-context (ctx ctx)
                 (handler-case
                     (if effective-timeout
                         ;; bt2:with-timeout provides preemptive interruption
                         (bt2:with-timeout (effective-timeout)
                           (do-receive))
                         (do-receive))
                   ;; Map both deadline mechanisms to DEADLINE_EXCEEDED
                   ((or bt2:timeout cl-cancel:deadline-exceeded) (c)
                     (channel-cancel-stream channel stream-id)
                     (setf (call-status call) +grpc-status-deadline-exceeded+)
                     (setf (call-status-message call) "Deadline exceeded")
                     (error 'grpc-status-error
                            :code +grpc-status-deadline-exceeded+
                            :message "Deadline exceeded"
                            :headers (call-response-headers call)
                            :trailers nil
                            :cause c))
                   ;; Handle explicit cancellation
                   (cl-cancel:cancelled (c)
                     (channel-cancel-stream channel stream-id)
                     (setf (call-status call) +grpc-status-cancelled+)
                     (setf (call-status-message call) "Cancelled")
                     (error 'grpc-status-error
                            :code +grpc-status-cancelled+
                            :message "Cancelled"
                            :headers (call-response-headers call)
                            :trailers nil
                            :cause c))
                   ;; Peer closed the connection mid-call (read-frame sees EOF).
                   ;; Map to UNAVAILABLE so callers can retry on a fresh channel.
                   (end-of-file (c)
                     (setf (call-status call) +grpc-status-unavailable+)
                     (setf (call-status-message call) "Connection closed by peer")
                     (error 'grpc-status-error
                            :code +grpc-status-unavailable+
                            :message "Connection closed by peer"
                            :headers (call-response-headers call)
                            :trailers nil
                            :cause c)))))
             call)
        ;; Always clean up context
        (unwind-protect (when cancel-fn (funcall cancel-fn))
          (ignore-errors (channel-retire-stream channel stream-id)))))))

(defun call-unary-process-response (channel call stream-id response-type)
  "Process the response after headers are received.
Validates headers, receives body and trailers, extracts status."
    ;; Check initial response status
    (let ((status-header (assoc :status (call-response-headers call))))
      (unless (and status-header (string= (rest status-header) "200"))
        ;; Map HTTP status code to gRPC status
        (let ((http-status (if status-header
                               (parse-integer (rest status-header) :junk-allowed t)
                               0)))
          (setf (call-status call)
                (http-status-to-grpc-status (or http-status 0)))
          (setf (call-response-trailers call) (call-response-headers call))
          (error 'grpc-status-error
                 :code (call-status call)
                 :message (format nil "HTTP ~A" (or http-status "unknown"))
                 :headers (call-response-headers call)
                 :trailers (call-response-headers call)))))
    ;; Validate content-type (must be application/grpc or application/grpc+*)
    (let ((content-type-header (assoc "content-type" (call-response-headers call)
                                      :test #'string-equal)))
      (when content-type-header
        (let ((content-type (rest content-type-header)))
          (unless (or (string= content-type "application/grpc")
                      (and (>= (length content-type) 17)
                           (string= (subseq content-type 0 17) "application/grpc+")))
            ;; Invalid content-type - per spec, use UNKNOWN
            (setf (call-status call) +grpc-status-unknown+)
            (setf (call-response-trailers call) (call-response-headers call))
            (error 'grpc-status-error
                   :code (call-status call)
                   :message (format nil "invalid content-type: ~A" content-type)
                   :headers (call-response-headers call)
                   :trailers (call-response-headers call))))))
    ;; Note: Headers may contain grpc-status (trailers-only mode), but we need
    ;; to check if there's also a body or separate trailers, which take precedence.
    ;; So we don't return early here; we always try to receive body and trailers.

    ;; Get response encoding for decompression
    (let* ((encoding (get-response-encoding (call-response-headers call)))
           ;; Receive response message (may be nil)
           (response-data (channel-receive-message channel stream-id encoding)))
      (when response-data
        (setf (call-response call)
              (if response-type
                  (ag-proto:deserialize-from-bytes response-type response-data)
                  response-data))))
    ;; Receive trailers (contains gRPC status)
    (let ((raw-trailers (channel-receive-trailers channel stream-id)))
      (setf (call-response-trailers call) raw-trailers))
    ;; Check for extra data in buffer (multiple responses in unary call = error)
    (when (channel-stream-has-extra-data-p channel stream-id)
      (setf (call-status call) +grpc-status-unimplemented+)
      (setf (call-status-message call) "Multiple responses received in unary call")
      (error 'grpc-status-error
             :code (call-status call)
             :message (call-status-message call)
             :headers (call-response-headers call)
             :trailers (call-response-trailers call)))
    ;; Extract status - prefer trailers, fall back to headers (trailers-only mode)
    ;; But: if we got a body, we MUST use trailer status (ignore header status)
    (let* ((status-trailer (assoc "grpc-status" (call-response-trailers call)
                                  :test #'string-equal))
           (status-header (assoc "grpc-status" (call-response-headers call)
                                 :test #'string-equal))
           (has-body (not (null (call-response call)))))
      (cond
        ;; Case 1: Status in trailers - always use this
        (status-trailer
         (setf (call-status call) (parse-integer (rest status-trailer))))
        ;; Case 2: Status in headers but we got a body - protocol error (ignore header status)
        ((and status-header has-body)
         ;; grpc-status in headers but body present = protocol error
         (setf (call-status call) +grpc-status-internal+)
         (setf (call-status-message call) "grpc-status in headers but body present"))
        ;; Case 3: Status in headers, no body, no trailers = true trailers-only
        (status-header
         ;; Use the trailers from headers (copy them to trailers)
         (setf (call-response-trailers call) (call-response-headers call))
         (setf (call-status call) (parse-integer (rest status-header))))
        ;; Case 4: No status anywhere - protocol error
        (t
         (setf (call-status call) +grpc-status-internal+)
         (setf (call-status-message call) "missing grpc-status"))))
    (let ((message-trailer (assoc "grpc-message" (call-response-trailers call)
                                  :test #'string-equal)))
      (when message-trailer
        (setf (call-status-message call)
              (percent-decode (rest message-trailer)))))
    ;; Signal error if not OK
    (unless (grpc-status-ok-p (call-status call))
      (error 'grpc-status-error
             :code (call-status call)
             :message (call-status-message call)
             :headers (call-response-headers call)
             :trailers (call-response-trailers call)))
    ;; For unary calls, OK status but no response is an error
    ;; Per spec, use UNIMPLEMENTED for this case
    (when (and (grpc-status-ok-p (call-status call))
               (null (call-response call)))
      (setf (call-status call) +grpc-status-unimplemented+)
      (setf (call-status-message call) "OK status but no response message")
      (error 'grpc-status-error
             :code (call-status call)
             :message (call-status-message call)
             :headers (call-response-headers call)
             :trailers (call-response-trailers call))))

(defun ensure-connected (channel)
  "Ensure the channel is connected, connecting if necessary"
  (unless (channel-connected-p channel)
    (channel-connect channel)))

;;;; ========================================================================
;;;; Server Streaming RPC
;;;; ========================================================================

(defclass grpc-server-stream ()
  ((channel :initarg :channel :accessor stream-call-channel)
   (stream-id :initarg :stream-id :accessor stream-call-stream-id)
   (method :initarg :method :accessor stream-call-method)

   ;; cl-cancel integration
   (cancel-context :initarg :cancel-context
               :accessor stream-cancel-context
               :documentation "Context for cancellation/deadlines")
   (cancel-fn :initarg :cancel-fn
              :accessor stream-cancel-fn
              :initform nil
              :documentation "Cancel function for cleanup")

   (response-headers :initform nil :accessor stream-call-response-headers)
   (response-trailers :initform nil :accessor stream-call-response-trailers)
   (status :initform nil :accessor stream-call-status)
   (status-message :initform nil :accessor stream-call-status-message)
   (headers-received-p :initform nil :accessor stream-headers-received-p)
   (finished-p :initform nil :accessor stream-finished-p)
   (response-type :initarg :response-type :initform nil :accessor stream-call-response-type)
   (interceptor-state :initarg :interceptor-state :initform nil
                      :accessor client-stream-interceptor-state
                      :documentation "client-call-state, or NIL without interceptors"))
  (:documentation "Represents a server streaming gRPC call"))

(defmethod client-stream-outcome ((stream grpc-server-stream))
  (if (stream-finished-p stream)
      (values (stream-call-status stream) (stream-call-status-message stream) nil)
      (values nil nil nil)))

(defun call-server-stream (channel method request &key metadata timeout response-type)
  "Initiate a server streaming RPC call.
CHANNEL - The gRPC channel to use
METHOD - The method path (e.g., \"/package.Service/ServerStream\")
REQUEST - The request message (a proto-message or byte vector)
METADATA - Optional call metadata (grpc-metadata object or alist), merged
           over the channel's default metadata (per-call wins)
TIMEOUT - Optional timeout in seconds
RESPONSE-TYPE - Optional response type symbol for deserialization

Runs the channel's client interceptors: call-start before the request headers
are sent, send-message on REQUEST, recv-message on each received message, and
call-end once when the stream finishes or is released (FINALIZE-CLIENT-STREAM).

Returns a grpc-server-stream object. Use stream-receive-message to get responses."
  (let ((interceptors (channel-interceptors channel)))
    (if (null interceptors)
        (%call-server-stream channel method request
                             (effective-call-metadata channel metadata)
                             timeout response-type nil)
        (let ((state (client-call-start interceptors :server-streaming channel method
                                        metadata timeout request)))
          (with-client-call-end (state)
            (%call-server-stream channel method request
                                 (client-call-state-metadata state)
                                 timeout response-type state))))))

(defun %call-server-stream (channel method request metadata timeout response-type state)
  "Server-streaming call with METADATA merged and call-start done (see CALL-SERVER-STREAM)."
  (ensure-connected channel)
  (let* ((h2-stream (channel-new-stream channel))
         (stream-id (ag-http2:stream-id h2-stream))
         (effective-timeout (or timeout (channel-default-timeout channel))))
    (with-client-stream-setup (channel stream-id)
      ;; Create cl-cancel context for this stream
      (multiple-value-bind (ctx cancel-fn)
          (if effective-timeout
              (cl-cancel:with-timeout (cl-cancel:ensure-cancellable) effective-timeout)
              (values (cl-cancel:ensure-cancellable) nil))
        (let ((server-stream (make-instance 'grpc-server-stream
                                            :channel channel
                                            :stream-id stream-id
                                            :method method
                                            :response-type response-type
                                            :cancel-context ctx
                                            :cancel-fn cancel-fn
                                            :interceptor-state state)))
          (when state
            (setf (getf (client-call-state-call-info state) :stream) server-stream))
          ;; Register cleanup callback on HTTP/2 stream
          (setf (ag-http2:stream-cleanup-callback h2-stream)
                (lambda (stream)
                  (declare (ignore stream))
                  ;; Idempotent cleanup - check before calling
                  (let ((fn (stream-cancel-fn server-stream)))
                    (when fn
                      (funcall fn)
                      (setf (stream-cancel-fn server-stream) nil)))))
          ;; Send request headers
          (channel-send-headers channel stream-id method
                                :metadata metadata
                                :timeout effective-timeout)
          ;; Send request message with END_STREAM (single request for server streaming)
          (let* ((request (client-stream-send-hook server-stream request))
                 (request-bytes (if (typep request 'vector)
                                   request
                                   (ag-proto:serialize-to-bytes request))))
            (channel-send-message channel stream-id request-bytes :end-stream t))
          server-stream)))))

(defun stream-receive-headers (server-stream)
  "Receive and return response headers with timeout enforcement."
  (with-stream-timeout (server-stream)
    (stream-receive-headers-internal server-stream)))

(defun stream-receive-headers-internal (server-stream)
  "Internal implementation - context already bound."
  (unless (stream-headers-received-p server-stream)
    (let* ((channel (stream-call-channel server-stream))
           (stream-id (stream-call-stream-id server-stream))
           (raw-headers (channel-receive-headers channel stream-id)))
      (setf (stream-call-response-headers server-stream) raw-headers)
      (setf (stream-headers-received-p server-stream) t)
      ;; Check HTTP status
      (let ((status-header (assoc :status raw-headers)))
        (unless (and status-header (string= (rest status-header) "200"))
          (let ((http-status (if status-header
                                 (parse-integer (rest status-header) :junk-allowed t)
                                 0)))
            (setf (stream-call-status server-stream)
                  (http-status-to-grpc-status (or http-status 0)))
            (setf (stream-finished-p server-stream) t)
            (error 'grpc-status-error
                   :code (stream-call-status server-stream)
                   :message (format nil "HTTP ~A" (or http-status "unknown"))
                   :headers raw-headers
                   :trailers raw-headers))))))
  (stream-call-response-headers server-stream))

(defun stream-receive-message (server-stream)
  "Receive the next message from a server stream with timeout enforcement.
Returns the deserialized message, or NIL when the stream is exhausted.
After NIL is returned, use stream-call-status to check the final status."
  (with-stream-timeout (server-stream)
    (stream-receive-message-internal server-stream)))

(defun stream-receive-message-internal (server-stream)
  "Internal implementation - context already bound."
  (when (stream-finished-p server-stream)
    (return-from stream-receive-message-internal nil))
  ;; Ensure headers are received first (also wrapped with timeout)
  (stream-receive-headers server-stream)
  (let* ((channel (stream-call-channel server-stream))
         (stream-id (stream-call-stream-id server-stream))
         (response-type (stream-call-response-type server-stream))
         (encoding (get-response-encoding (stream-call-response-headers server-stream))))
    ;; Try to receive a message
    (let ((response-data (channel-receive-message channel stream-id encoding)))
      (cond (response-data
             (client-stream-recv-hook
              server-stream
              (if response-type
                  (ag-proto:deserialize-from-bytes response-type response-data)
                  response-data)))
            (t
             (stream-finish server-stream)
             (finalize-client-stream server-stream)
             nil)))))

(defun stream-finish (server-stream)
  "Finish the stream by receiving trailers with timeout enforcement."
  (unwind-protect
       (with-stream-timeout (server-stream) (stream-finish-internal server-stream))
    (finalize-client-stream server-stream)))

(defun stream-finish-internal (server-stream)
  "Internal implementation - context already bound."
  (unless (stream-finished-p server-stream)
    (let* ((channel (stream-call-channel server-stream))
           (stream-id (stream-call-stream-id server-stream)))
      ;; Receive trailers
      (let ((raw-trailers (channel-receive-trailers channel stream-id)))
        (setf (stream-call-response-trailers server-stream) raw-trailers))
      ;; Extract status from trailers (or headers for trailers-only)
      (let* ((trailers (stream-call-response-trailers server-stream))
             (headers (stream-call-response-headers server-stream))
             (status-trailer (assoc "grpc-status" trailers :test #'string-equal))
             (status-header (assoc "grpc-status" headers :test #'string-equal)))
        (cond
          (status-trailer
           (setf (stream-call-status server-stream) (parse-integer (rest status-trailer))))
          (status-header
           (setf (stream-call-response-trailers server-stream) headers)
           (setf (stream-call-status server-stream) (parse-integer (rest status-header))))
          (t
           (setf (stream-call-status server-stream) +grpc-status-internal+)
           (setf (stream-call-status-message server-stream) "missing grpc-status"))))
      ;; Extract status message
      (let ((message-trailer (assoc "grpc-message" (stream-call-response-trailers server-stream)
                                    :test #'string-equal)))
        (when message-trailer
          (setf (stream-call-status-message server-stream)
                (percent-decode (rest message-trailer)))))
      (setf (stream-finished-p server-stream) t)))
  server-stream)

(defun stream-status-ok-p (server-stream)
  "Return T if the stream completed successfully."
  (and (stream-finished-p server-stream)
       (stream-call-status server-stream)
       (grpc-status-ok-p (stream-call-status server-stream))))

;;;; ========================================================================
;;;; Convenience Functions
;;;; ========================================================================

(defun call-ok-p (call)
  "Return T if the call completed successfully"
  (and (call-status call)
       (grpc-status-ok-p (call-status call))))

(defun call-metadata (call &optional key)
  "Get call response metadata. If KEY is provided, return just that value."
  (if key
      (rest (assoc key (call-response-headers call) :test #'string-equal))
      (call-response-headers call)))

(defun call-trailing-metadata (call &optional key)
  "Get call trailing metadata. If KEY is provided, return just that value."
  (if key
      (rest (assoc key (call-response-trailers call) :test #'string-equal))
      (call-response-trailers call)))

;;;; ========================================================================
;;;; Simple Call Interface
;;;; ========================================================================

(defun grpc-call (channel method request &key metadata timeout response-type)
  "Simple interface for making a unary gRPC call.
Returns the response message directly, or signals an error on failure."
  (let ((call (call-unary channel method request
                          :metadata metadata
                          :timeout timeout
                          :response-type response-type)))
    (call-response call)))

;;;; ========================================================================
;;;; Method Path Utilities
;;;; ========================================================================

(defun make-method-path (service method)
  "Create a gRPC method path from service and method names.
Example: (make-method-path \"helloworld.Greeter\" \"SayHello\")
         => \"/helloworld.Greeter/SayHello\""
  (format nil "/~A/~A" service method))

(defun parse-method-path (path)
  "Parse a gRPC method path into (values service method)"
  (let* ((trimmed (string-left-trim "/" path))
         (slash-pos (position #\/ trimmed)))
    (if slash-pos
        (values (subseq trimmed 0 slash-pos)
                (subseq trimmed (1+ slash-pos)))
        (values trimmed nil))))

;;;; ========================================================================
;;;; Client Streaming RPC
;;;; ========================================================================

(defclass grpc-client-stream ()
  ((call :initarg :call :accessor stream-call
         :documentation "The underlying gRPC call")
   (channel :initarg :channel :accessor client-stream-channel
            :documentation "The gRPC channel")
   (stream-id :initarg :stream-id :accessor client-stream-id
              :documentation "HTTP/2 stream ID")

   ;; cl-cancel integration
   (cancel-context :initarg :cancel-context
               :accessor stream-cancel-context
               :documentation "Context for cancellation/deadlines")
   (cancel-fn :initarg :cancel-fn
              :accessor stream-cancel-fn
              :initform nil
              :documentation "Cancel function for cleanup")

   (response-type :initarg :response-type :accessor client-stream-response-type
                  :initform nil
                  :documentation "Response type for deserialization")
   (closed-p :initform nil :accessor client-stream-closed-p
             :documentation "True when client has finished sending")
   (interceptor-state :initarg :interceptor-state :initform nil
                      :accessor client-stream-interceptor-state
                      :documentation "client-call-state, or NIL without interceptors"))
  (:documentation "Represents a client streaming request"))

(defmethod client-stream-outcome ((stream grpc-client-stream))
  (let ((call (stream-call stream)))
    (values (and (client-stream-closed-p stream) (call-status call))
            (call-status-message call)
            (call-response call))))

(defun call-client-streaming (channel method &key metadata timeout response-type)
  "Initiate a client streaming RPC call.
CHANNEL - The gRPC channel to use
METHOD - The method path (e.g., \"/package.Service/RecordRoute\")
METADATA - Optional call metadata (grpc-metadata object or alist), merged
           over the channel's default metadata (per-call wins)
TIMEOUT - Optional timeout in seconds (overrides channel default)
RESPONSE-TYPE - Response type symbol for deserialization

Runs the channel's client interceptors: call-start before the request headers
are sent, send-message for each STREAM-SEND, recv-message on the response, and
call-end once from STREAM-CLOSE-AND-RECV (which returns call-end's response)
or when the stream is released (FINALIZE-CLIENT-STREAM).

Returns a grpc-client-stream object. Use stream-send to send messages,
then stream-close-and-recv to finish and get the response."
  (let ((interceptors (channel-interceptors channel)))
    (if (null interceptors)
        (%call-client-streaming channel method
                                (effective-call-metadata channel metadata)
                                timeout response-type nil)
        (let ((state (client-call-start interceptors :client-streaming channel method
                                        metadata timeout nil)))
          (with-client-call-end (state)
            (%call-client-streaming channel method
                                    (client-call-state-metadata state)
                                    timeout response-type state))))))

(defun %call-client-streaming (channel method metadata timeout response-type state)
  "Client-streaming call with METADATA merged and call-start done (see CALL-CLIENT-STREAMING)."
  (ensure-connected channel)
  (let* ((h2-stream (channel-new-stream channel))
         (stream-id (ag-http2:stream-id h2-stream))
         (effective-timeout (or timeout (channel-default-timeout channel)))
         (call (make-instance 'grpc-call
                              :channel channel
                              :method method
                              :stream-id stream-id
                              :request-metadata metadata)))
    (with-client-stream-setup (channel stream-id)
      ;; Create cl-cancel context for this stream
      (multiple-value-bind (ctx cancel-fn)
          (if effective-timeout
              (cl-cancel:with-timeout (cl-cancel:ensure-cancellable) effective-timeout)
              (values (cl-cancel:ensure-cancellable) nil))
        (let ((client-stream (make-instance 'grpc-client-stream
                                            :call call
                                            :channel channel
                                            :stream-id stream-id
                                            :response-type response-type
                                            :cancel-context ctx
                                            :cancel-fn cancel-fn
                                            :interceptor-state state)))
          (when state
            (setf (getf (client-call-state-call-info state) :call) call
                  (getf (client-call-state-call-info state) :stream) client-stream))
          ;; Register cleanup callback on HTTP/2 stream
          (setf (ag-http2:stream-cleanup-callback h2-stream)
                (lambda (stream)
                  (declare (ignore stream))
                  ;; Idempotent cleanup - check before calling
                  (let ((fn (stream-cancel-fn client-stream)))
                    (when fn
                      (funcall fn)
                      (setf (stream-cancel-fn client-stream) nil)))))
          ;; Send request headers (NOT end-stream, we're going to send data)
          (channel-send-headers channel stream-id method
                                :metadata metadata
                                :timeout effective-timeout
                                :end-stream nil)
          ;; Return the client stream object
          client-stream)))))

(defgeneric stream-send (stream message)
  (:documentation "Send a message on a streaming RPC.
MESSAGE can be a proto-message or a byte vector.
Returns the stream for chaining."))

(defmethod stream-send :around ((stream t) message)
  "Wrap all stream-send methods with context binding.
No timeout needed - send operations are non-blocking."
  (let ((ctx (stream-cancel-context stream)))
    (cl-cancel:with-cancel-context (ctx ctx)
      (call-next-method))))

(defmethod stream-send ((client-stream grpc-client-stream) message)
  "Send a message on a client stream."
  (when (client-stream-closed-p client-stream)
    (error "Cannot send on closed client stream"))
  (let* ((message (client-stream-send-hook client-stream message))
         (message-bytes (if (typep message 'vector)
                           message
                           (ag-proto:serialize-to-bytes message))))
    (channel-send-message (client-stream-channel client-stream)
                          (client-stream-id client-stream)
                          message-bytes
                          :end-stream nil))
  client-stream)

(defun stream-close-and-recv (client-stream)
  "Close the client stream and receive the server's response with timeout enforcement.
Signals END_STREAM to the server, then waits for the response.
Returns (values response status) where response is the deserialized message.
With client interceptors, the response is the one returned by their
recv-message and call-end hooks."
  (unwind-protect
       (multiple-value-bind (response status)
           ;; The recv hook runs inside WITH-STREAM-TIMEOUT so that a
           ;; condition it signals is the error call-end receives.
           (with-stream-timeout (client-stream)
             (multiple-value-bind (response status)
                 (stream-close-and-recv-internal client-stream)
               (values (client-stream-recv-hook client-stream response) status)))
         (if (client-stream-interceptor-state client-stream)
             (let ((call (stream-call client-stream)))
               (setf (call-response call) response)
               (setf (call-response call)
                     (client-stream-end-interceptors client-stream))
               (values (call-response call) status))
             (values response status)))
    ;; Clean up context when done (idempotent)
    (finalize-client-stream client-stream)))

(defun stream-close-and-recv-internal (client-stream)
  "Internal implementation - context already bound."
  (when (client-stream-closed-p client-stream)
    (error "Client stream already closed"))
  (setf (client-stream-closed-p client-stream) t)
  (let* ((channel (client-stream-channel client-stream))
         (stream-id (client-stream-id client-stream))
         (call (stream-call client-stream))
         (conn (channel-connection channel)))
    ;; Send empty DATA frame with END_STREAM to signal we're done sending
    (ag-http2:connection-send-data conn stream-id
                                   (make-array 0 :element-type '(unsigned-byte 8))
                                   :end-stream t)
    ;; Receive response headers
    (let ((raw-headers (channel-receive-headers channel stream-id)))
      (setf (call-response-headers call) raw-headers))
    ;; Check initial response status
    (let ((status-header (assoc :status (call-response-headers call))))
      (unless (and status-header (string= (rest status-header) "200"))
        (setf (call-status call) +grpc-status-unknown+)
        (return-from stream-close-and-recv-internal
          (values nil (call-status call)))))
    ;; Get response encoding for decompression
    (let* ((encoding (get-response-encoding (call-response-headers call)))
           ;; Receive response message
           (response-data (channel-receive-message channel stream-id encoding)))
      (when response-data
        (setf (call-response call)
              (if (client-stream-response-type client-stream)
                  (ag-proto:deserialize-from-bytes
                   (client-stream-response-type client-stream) response-data)
                  response-data))))
    ;; Receive trailers (contains gRPC status)
    (let ((raw-trailers (channel-receive-trailers channel stream-id)))
      (setf (call-response-trailers call) raw-trailers))
    ;; Check for extra data in buffer (multiple responses = protocol error)
    (when (channel-stream-has-extra-data-p channel stream-id)
      (setf (call-status call) +grpc-status-unimplemented+)
      (setf (call-status-message call) "Multiple responses received in client streaming call")
      (error 'grpc-status-error
             :code (call-status call)
             :message (call-status-message call)
             :headers (call-response-headers call)
             :trailers (call-response-trailers call)))
    ;; Extract status from trailers
    (let ((status-trailer (assoc "grpc-status" (call-response-trailers call)
                                 :test #'string-equal)))
      (setf (call-status call)
            (if status-trailer
                (parse-integer (rest status-trailer))
                +grpc-status-ok+)))
    (let ((message-trailer (assoc "grpc-message" (call-response-trailers call)
                                  :test #'string-equal)))
      (when message-trailer
        (setf (call-status-message call)
              (percent-decode (rest message-trailer)))))
    ;; Signal error if not OK
    (unless (grpc-status-ok-p (call-status call))
      (error 'grpc-status-error
             :code (call-status call)
             :message (call-status-message call)
             :headers (call-response-headers call)
             :trailers (call-response-trailers call)))
    ;; For client streaming, OK status but no response is a protocol error
    (when (and (grpc-status-ok-p (call-status call))
               (null (call-response call)))
      (setf (call-status call) +grpc-status-unimplemented+)
      (setf (call-status-message call) "OK status but no response message")
      (error 'grpc-status-error
             :code (call-status call)
             :message (call-status-message call)
             :headers (call-response-headers call)
             :trailers (call-response-trailers call)))
    (values (call-response call) (call-status call))))

(defmacro with-client-stream ((var channel method &key metadata timeout response-type) &body body)
  "Execute BODY with VAR bound to a client stream, ensuring proper cleanup.
After BODY executes, automatically calls stream-close-and-recv.
Returns (values response status).

Example:
  (with-client-stream (stream channel \"/pkg.Svc/Record\" :response-type 'summary)
    (stream-send stream point1)
    (stream-send stream point2)
    (stream-send stream point3))"
  `(let ((,var (call-client-streaming ,channel ,method
                                       :metadata ,metadata
                                       :timeout ,timeout
                                       :response-type ,response-type)))
     (unwind-protect
          (progn ,@body (stream-close-and-recv ,var))
       (finalize-client-stream ,var))))

;;;; ========================================================================
;;;; Bidirectional Streaming RPC
;;;; ========================================================================

(defclass grpc-bidi-stream ()
  ((call :initarg :call :accessor stream-call
         :documentation "The underlying gRPC call")
   (channel :initarg :channel :accessor bidi-stream-channel
            :documentation "The gRPC channel")
   (stream-id :initarg :stream-id :accessor bidi-stream-id
              :documentation "HTTP/2 stream ID")

   ;; cl-cancel integration
   (cancel-context :initarg :cancel-context
               :accessor stream-cancel-context
               :documentation "Context for cancellation/deadlines")
   (cancel-fn :initarg :cancel-fn
              :accessor stream-cancel-fn
              :initform nil
              :documentation "Cancel function for cleanup")

   (response-type :initarg :response-type :accessor bidi-stream-response-type
                  :initform nil
                  :documentation "Response type for deserialization")
   (buffer :initform (make-array 0 :element-type '(unsigned-byte 8)
                                   :adjustable t :fill-pointer 0)
           :accessor bidi-stream-buffer
           :documentation "Buffer for partial messages")
   (send-closed-p :initform nil :accessor bidi-stream-send-closed-p
                  :documentation "True when client has finished sending")
   (recv-finished-p :initform nil :accessor bidi-stream-recv-finished-p
                    :documentation "True when server stream is complete")
   (status :initform nil :accessor stream-status
           :documentation "Final gRPC status (set when stream ends)")
   (interceptor-state :initarg :interceptor-state :initform nil
                      :accessor client-stream-interceptor-state
                      :documentation "client-call-state, or NIL without interceptors"))
  (:documentation "Represents a bidirectional streaming RPC"))

(defmethod client-stream-outcome ((stream grpc-bidi-stream))
  (if (bidi-stream-recv-finished-p stream)
      (values (stream-status stream) (call-status-message (stream-call stream)) nil)
      (values nil nil nil)))

(defun call-bidirectional-streaming (channel method &key metadata timeout response-type)
  "Initiate a bidirectional streaming RPC call.
CHANNEL - The gRPC channel to use
METHOD - The method path (e.g., \"/package.Service/Chat\")
METADATA - Optional call metadata (grpc-metadata object or alist), merged
           over the channel's default metadata (per-call wins)
TIMEOUT - Optional timeout in seconds (overrides channel default)
RESPONSE-TYPE - Response type symbol for deserialization

Runs the channel's client interceptors: call-start before the request headers
are sent, send-message for each STREAM-SEND, recv-message for each message
read, and call-end once when the receive side finishes or the stream is
released (FINALIZE-CLIENT-STREAM).

Returns a grpc-bidi-stream object. Use stream-send to send messages,
stream-read-message to receive messages, and stream-close-send when done sending."
  (let ((interceptors (channel-interceptors channel)))
    (if (null interceptors)
        (%call-bidirectional-streaming channel method
                                       (effective-call-metadata channel metadata)
                                       timeout response-type nil)
        (let ((state (client-call-start interceptors :bidi-streaming channel method
                                        metadata timeout nil)))
          (with-client-call-end (state)
            (%call-bidirectional-streaming channel method
                                           (client-call-state-metadata state)
                                           timeout response-type state))))))

(defun %call-bidirectional-streaming (channel method metadata timeout response-type state)
  "Bidi call with METADATA merged and call-start done (see CALL-BIDIRECTIONAL-STREAMING)."
  (ensure-connected channel)
  (let* ((h2-stream (channel-new-stream channel))
         (stream-id (ag-http2:stream-id h2-stream))
         (effective-timeout (or timeout (channel-default-timeout channel)))
         (call (make-instance 'grpc-call
                              :channel channel
                              :method method
                              :stream-id stream-id
                              :request-metadata metadata)))
    (with-client-stream-setup (channel stream-id)
      ;; Create cl-cancel context for this stream
      (multiple-value-bind (ctx cancel-fn)
          (if effective-timeout
              (cl-cancel:with-timeout (cl-cancel:ensure-cancellable) effective-timeout)
              (values (cl-cancel:ensure-cancellable) nil))
        (let ((bidi-stream (make-instance 'grpc-bidi-stream
                                          :call call
                                          :channel channel
                                          :stream-id stream-id
                                          :response-type response-type
                                          :cancel-context ctx
                                          :cancel-fn cancel-fn
                                          :interceptor-state state)))
          (when state
            (setf (getf (client-call-state-call-info state) :call) call
                  (getf (client-call-state-call-info state) :stream) bidi-stream))
          ;; Register cleanup callback on HTTP/2 stream
          (setf (ag-http2:stream-cleanup-callback h2-stream)
                (lambda (stream)
                  (declare (ignore stream))
                  ;; Idempotent cleanup - check before calling
                  (let ((fn (stream-cancel-fn bidi-stream)))
                    (when fn
                      (funcall fn)
                      (setf (stream-cancel-fn bidi-stream) nil)))))
          ;; Send request headers (NOT end-stream, we're going to send data)
          (channel-send-headers channel stream-id method
                                :metadata metadata
                                :timeout effective-timeout
                                :end-stream nil)
          ;; Return the bidi stream object
          bidi-stream)))))

(defmethod stream-send ((bidi-stream grpc-bidi-stream) message)
  "Send a message on a bidirectional stream.
MESSAGE can be a proto-message or a byte vector.
Returns the bidi-stream for chaining."
  (when (bidi-stream-send-closed-p bidi-stream)
    (error "Cannot send on closed stream"))
  (let* ((message (client-stream-send-hook bidi-stream message))
         (message-bytes (if (typep message 'vector)
                           message
                           (ag-proto:serialize-to-bytes message))))
    (channel-send-message (bidi-stream-channel bidi-stream)
                          (bidi-stream-id bidi-stream)
                          message-bytes
                          :end-stream nil))
  bidi-stream)

(defun stream-close-send (bidi-stream)
  "Close the send side of a bidirectional stream.
After this, no more messages can be sent, but messages can still be received.
Non-blocking operation - no timeout needed, only context binding.
Returns the bidi-stream."
  (let ((ctx (stream-cancel-context bidi-stream)))
    (cl-cancel:with-cancel-context (ctx ctx)
      (stream-close-send-internal bidi-stream))))

(defun stream-close-send-internal (bidi-stream)
  "Internal implementation - context already bound."
  (when (bidi-stream-send-closed-p bidi-stream)
    (return-from stream-close-send-internal bidi-stream))
  (setf (bidi-stream-send-closed-p bidi-stream) t)
  (let* ((channel (bidi-stream-channel bidi-stream))
         (stream-id (bidi-stream-id bidi-stream))
         (conn (channel-connection channel)))
    ;; Send empty DATA frame with END_STREAM to signal we're done sending
    (ag-http2:connection-send-data conn stream-id
                                   (make-array 0 :element-type '(unsigned-byte 8))
                                   :end-stream t))
  bidi-stream)

(defmethod stream-read-message ((bidi-stream grpc-bidi-stream))
  "Read the next message from a bidirectional stream with timeout enforcement.
Returns the deserialized message, or NIL if the stream is finished.
When the stream ends, also sets stream-status.
With client interceptors, each message passes through their recv-message hooks
and call-end runs once when the receive side finishes."
  (with-stream-timeout (bidi-stream)
    (let ((message (stream-read-message-internal bidi-stream)))
      (cond ((null (client-stream-interceptor-state bidi-stream)) message)
            (message (client-stream-recv-hook bidi-stream message))
            (t (when (bidi-stream-recv-finished-p bidi-stream)
                 (client-stream-end-interceptors bidi-stream))
               nil)))))

(defun stream-read-message-internal (bidi-stream)
  "Internal implementation - context already bound."
  (when (bidi-stream-recv-finished-p bidi-stream)
    (return-from stream-read-message-internal nil))
  (let* ((call (stream-call bidi-stream))
         (channel (bidi-stream-channel bidi-stream))
         (stream-id (bidi-stream-id bidi-stream))
         (conn (channel-connection channel))
         (h2-stream (ag-http2:multiplexer-get-stream
                     (ag-http2:connection-multiplexer conn)
                     stream-id))
         (buffer (bidi-stream-buffer bidi-stream)))
    ;; First time reading: check for response headers
    (unless (call-response-headers call)
      (let ((raw-headers (channel-receive-headers channel stream-id)))
        (setf (call-response-headers call) raw-headers))
      ;; Check initial response status
      (let ((status-header (assoc :status (call-response-headers call))))
        (unless (and status-header (string= (rest status-header) "200"))
          (setf (stream-status bidi-stream) +grpc-status-unknown+)
          (setf (bidi-stream-recv-finished-p bidi-stream) t)
          (return-from stream-read-message-internal nil))))
    ;; Get response encoding for decompression
    (let ((encoding (get-response-encoding (call-response-headers call))))
      ;; Try to decode a message from the buffer first
      (multiple-value-bind (data compressed consumed)
          (decode-grpc-message buffer 0 encoding)
        (declare (ignore compressed))
        (when data
          ;; Got a complete message from buffer
          (let ((remaining (subseq buffer consumed)))
            (setf (fill-pointer buffer) 0)
            (loop for byte across remaining
                  do (vector-push-extend byte buffer)))
          (return-from stream-read-message-internal
            (if (bidi-stream-response-type bidi-stream)
                (ag-proto:deserialize-from-bytes (bidi-stream-response-type bidi-stream) data)
                data))))
      ;; Need to read more data
      (loop
      ;; Check if stream can still receive
      (unless (ag-http2:stream-can-recv-p h2-stream)
        ;; Stream is done, extract final status from trailers
        (let* ((trailers (ag-http2:stream-trailers h2-stream)))
          (setf (call-response-trailers call) trailers)
          (let ((status-trailer (assoc "grpc-status" trailers :test #'string-equal)))
            (setf (stream-status bidi-stream)
                  (if status-trailer
                      (parse-integer (rest status-trailer))
                      +grpc-status-ok+))
            (setf (call-status call) (stream-status bidi-stream)))
          ;; Check for any remaining data in buffer
          (multiple-value-bind (data compressed consumed)
              (decode-grpc-message buffer 0 encoding)
            (declare (ignore compressed consumed))
            (when data
              (return-from stream-read-message-internal
                (if (bidi-stream-response-type bidi-stream)
                    (ag-proto:deserialize-from-bytes (bidi-stream-response-type bidi-stream) data)
                    data))))
          ;; Extract error message from trailers
          (let ((message-trailer (assoc "grpc-message" trailers :test #'string-equal)))
            (when message-trailer
              (setf (call-status-message call)
                    (percent-decode (rest message-trailer)))))
          ;; Mark stream as finished
          (setf (bidi-stream-recv-finished-p bidi-stream) t)
          (finalize-client-stream bidi-stream)
          ;; Signal error if not OK
          (unless (grpc-status-ok-p (stream-status bidi-stream))
            (error 'grpc-status-error
                   :code (stream-status bidi-stream)
                   :message (call-status-message call)
                   :headers (call-response-headers call)
                   :trailers (call-response-trailers call)))
          (return-from stream-read-message-internal nil)))
      ;; Read a frame
      (ag-http2:connection-read-frame conn)
      ;; Copy any new data to our buffer
      (let ((new-data (ag-http2:stream-consume-data h2-stream)))
        (loop for byte across new-data
              do (vector-push-extend byte buffer)))
      ;; Try to decode a message
      (multiple-value-bind (data compressed consumed)
          (decode-grpc-message buffer 0 encoding)
        (declare (ignore compressed))
        (when data
          ;; Got a complete message
          (let ((remaining (subseq buffer consumed)))
            (setf (fill-pointer buffer) 0)
            (loop for byte across remaining
                  do (vector-push-extend byte buffer)))
          (return-from stream-read-message-internal
            (if (bidi-stream-response-type bidi-stream)
                (ag-proto:deserialize-from-bytes (bidi-stream-response-type bidi-stream) data)
                data))))))))

(defmacro do-bidi-recv ((var bidi-stream &optional result) &body body)
  "Iterate over all received messages in a bidirectional stream.
VAR is bound to each message in turn.
Returns RESULT (default NIL) when the stream is exhausted.

Example:
  (do-bidi-recv (msg stream)
    (format t \"Got: ~A~%\" msg))"
  (let ((stream-var (gensym "STREAM")))
    `(let ((,stream-var ,bidi-stream))
       (loop for ,var = (stream-read-message ,stream-var)
             while ,var
             do ,@body
             finally (return ,result)))))

;;;; ========================================================================
;;;; Convenience Macros
;;;; ========================================================================

(defmacro with-channel ((var host port &rest args &key connect timeout metadata tls tls-verify) &body body)
  "Execute BODY with VAR bound to a gRPC channel, ensuring proper cleanup.
The channel is automatically closed when BODY exits (normally or via error).

Example:
  (with-channel (ch \"localhost\" 50051)
    (call-unary ch \"/pkg.Svc/Method\" request))"
  (declare (ignore connect timeout metadata tls tls-verify))
  `(let ((,var (make-channel ,host ,port ,@args)))
     (unwind-protect
          (progn ,@body)
       (channel-close ,var))))

(defmacro with-call ((var channel method request &rest args
                      &key metadata timeout response-type) &body body)
  "Execute BODY with VAR bound to a completed unary call result.
Provides convenient access to call results with automatic error handling.

Example:
  (with-call (call ch \"/pkg.Svc/Method\" request :response-type 'response)
    (format t \"Response: ~A~%\" (call-response call)))"
  (declare (ignore metadata timeout response-type))
  `(let ((,var (call-unary ,channel ,method ,request ,@args)))
     ,@body))

(defmacro with-bidi-stream ((var channel method &rest args
                             &key metadata timeout response-type) &body body)
  "Execute BODY with VAR bound to a bidirectional stream.
Automatically closes the send side after BODY returns normally.
Cancels and releases the stream if BODY or send-side closure exits abnormally.

Example:
  (with-bidi-stream (stream ch \"/pkg.Svc/Chat\" :response-type 'msg)
    (stream-send stream msg1)
    (stream-send stream msg2)
    (stream-close-send stream)
    (do-bidi-recv (reply stream)
      (process reply)))"
  (declare (ignore metadata timeout response-type))
  (let ((completed (gensym "COMPLETED")))
    `(let ((,var (call-bidirectional-streaming ,channel ,method ,@args))
           (,completed nil))
       (unwind-protect
            (multiple-value-prog1 (progn ,@body)
              (unless (bidi-stream-send-closed-p ,var)
                (stream-close-send ,var))
              (setf ,completed t))
         (unless ,completed
           (ignore-errors (finalize-client-stream ,var)))))))

(defmacro with-server-stream ((var channel method request &rest args
                               &key metadata timeout response-type) &body body)
  "Execute BODY with VAR bound to a server streaming response.
Provides convenient iteration over server stream responses.
Cancels and releases the stream when BODY exits, including early exits.

Example:
  (with-server-stream (stream ch \"/pkg.Svc/List\" request :response-type 'item)
    (do-stream-messages (item stream)
      (process item)))"
  (declare (ignore metadata timeout response-type))
  `(let ((,var (call-server-stream ,channel ,method ,request ,@args)))
     (unwind-protect (progn ,@body)
       (finalize-client-stream ,var))))
