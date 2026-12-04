;;;; channel.lisp - gRPC channel (client connection)

(in-package #:ag-grpc)

;;;; ========================================================================
;;;; gRPC Channel
;;;;
;;;; A channel represents a connection to a gRPC server.
;;;; It manages the underlying HTTP/2 connection and provides
;;;; methods for making RPC calls.
;;;; ========================================================================

(defclass grpc-channel ()
  ((host :initarg :host :accessor channel-host
         :documentation "Server hostname")
   (port :initarg :port :accessor channel-port
         :documentation "Server port")
   (tls :initarg :tls :accessor channel-tls
        :initform nil
        :documentation "Use TLS encryption")
   ;; CL-SEC-2026-0003: Default to verifying TLS certificates
   (tls-verify :initarg :tls-verify :accessor channel-tls-verify
               :initform t
               :documentation "Verify TLS certificates (default: T)")
   (tls-client-certificate :initarg :tls-client-certificate
                           :accessor channel-tls-client-certificate
                           :initform nil
                           :documentation "Path to client certificate for mTLS")
   (tls-client-key :initarg :tls-client-key
                   :accessor channel-tls-client-key
                   :initform nil
                   :documentation "Path to client private key for mTLS")
   (connection :initarg :connection :accessor channel-connection
               :initform nil
               :documentation "HTTP/2 connection")
   (default-timeout :initarg :default-timeout :accessor channel-default-timeout
                    :initform 30
                    :documentation "Default timeout in seconds")
   (metadata :initarg :metadata :accessor channel-metadata
             :initform nil
             :documentation "Default metadata for all calls")
   (interceptors :initarg :interceptors :accessor channel-interceptors
                 :initform nil
                 :documentation "List of client interceptors")
   (keepalive :initarg :keepalive :accessor channel-keepalive
              :initform nil
              :documentation "Keepalive configuration (keepalive-config instance)")
   (keepalive-thread :initform nil :accessor channel-keepalive-thread
                     :documentation "Background thread sending HTTP/2 PING frames"))
  (:documentation "gRPC client channel"))

(defun make-channel (host port &key (connect t) (timeout 30 timeout-supplied-p) metadata
                                      tls (tls-verify t)
                                      tls-client-certificate tls-client-key
                                      keepalive)
  "Create a new gRPC channel to a server.
If CONNECT is true (default), immediately establish the connection.
TIMEOUT - Default timeout in seconds. Pass NIL to disable default timeout.
If TLS is true, use TLS encryption.
TLS-VERIFY defaults to T; set to NIL to disable certificate verification.
TLS-CLIENT-CERTIFICATE - Path to client certificate for mTLS.
TLS-CLIENT-KEY - Path to client private key for mTLS.
KEEPALIVE - A keepalive-config instance for HTTP/2 PING keepalive.
METADATA - Default metadata (grpc-metadata object or alist) sent with every
call; per-call metadata wins on duplicate keys. See EFFECTIVE-CALL-METADATA."
  (let ((channel (make-instance 'grpc-channel
                                :host host
                                :port port
                                :tls tls
                                :tls-verify tls-verify
                                :tls-client-certificate tls-client-certificate
                                :tls-client-key tls-client-key
                                :default-timeout (if timeout-supplied-p timeout 30)
                                :metadata metadata
                                :keepalive keepalive)))
    (when connect
      (channel-connect channel))
    channel))

(defun make-secure-channel (host port &key (connect t) timeout metadata (verify t)
                                           client-certificate client-key)
  "Create a new gRPC channel with TLS encryption.
Convenience function equivalent to (make-channel ... :tls t).
CLIENT-CERTIFICATE and CLIENT-KEY enable mTLS client authentication."
  (make-channel host port
                :connect connect
                :timeout timeout
                :metadata metadata
                :tls t
                :tls-verify verify
                :tls-client-certificate client-certificate
                :tls-client-key client-key))

(defun channel-connect (channel)
  "Establish the connection for this channel"
  (unless (channel-connection channel)
    (setf (channel-connection channel)
          (ag-http2:make-client-connection
           (channel-host channel)
           (channel-port channel)
           :tls (channel-tls channel)
           :verify (channel-tls-verify channel)
           :client-certificate (channel-tls-client-certificate channel)
           :client-key (channel-tls-client-key channel)))
    (channel-start-keepalive channel)))

(defun channel-connected-p (channel)
  "Return T if the channel has an active connection"
  (and (channel-connection channel)
       (eql (ag-http2:connection-state (channel-connection channel)) :open)))

(defun channel-close (channel)
  "Close the channel and its connection"
  (channel-stop-keepalive channel)
  (when (channel-connection channel)
    (ag-http2:connection-close (channel-connection channel))
    (setf (channel-connection channel) nil)))

;;;; ========================================================================
;;;; Keepalive
;;;; ========================================================================

(defun channel-start-keepalive (channel)
  "Start the keepalive thread if a keepalive config is set on CHANNEL.
Sends HTTP/2 PING frames at the configured interval to keep the
connection alive through NAT/firewalls and detect dead connections."
  (let ((config (channel-keepalive channel)))
    (when config
      (let ((interval (keepalive-ping-interval config))
            (conn (channel-connection channel)))
        (setf (channel-keepalive-thread channel)
              (bt:make-thread
               (lambda ()
                 (handler-case
                     (loop while (and (channel-keepalive-thread channel)
                                      conn
                                      (eql (ag-http2:connection-state conn) :open))
                           do (sleep interval)
                              (when (and (channel-keepalive-thread channel)
                                         (eql (ag-http2:connection-state conn) :open))
                                (bt2:with-lock-held ((ag-http2:connection-write-lock conn))
                                  (ag-http2:write-frame
                                   (ag-http2:make-ping-frame
                                    (make-array 8 :element-type '(unsigned-byte 8)
                                                  :initial-element 0))
                                   (ag-http2:connection-stream conn))
                                  (force-output (ag-http2:connection-stream conn)))))
                   (error () nil)))
               :name "grpc-keepalive"))))))

(defun channel-stop-keepalive (channel)
  "Stop the keepalive thread for CHANNEL."
  (let ((thread (channel-keepalive-thread channel)))
    (when thread
      (setf (channel-keepalive-thread channel) nil))))

;;;; ========================================================================
;;;; Channel Configuration
;;;; ========================================================================

(defun channel-set-default-metadata (channel metadata)
  "Set default metadata to be sent with every call made on CHANNEL.
METADATA is a grpc-metadata object, an alist of (\"key\" . value) pairs, or NIL.
Per-call metadata wins over a default with the same key (keys compare
case-insensitively); see EFFECTIVE-CALL-METADATA.
Internal keyword entries the channel keeps in the same slot (such as the
:RETRY-POLICY stored by CHANNEL-SET-RETRY-POLICY) are preserved and are never
sent on the wire."
  (let ((internal (loop for (key value) on (and (listp (channel-metadata channel))
                                                (channel-metadata channel))
                          by #'cddr
                        while (keywordp key)
                        nconc (list key value))))
    (setf (channel-metadata channel)
          (cond ((null internal) metadata)
                ((typep metadata 'grpc-metadata)
                 (append internal (metadata-entries metadata)))
                (t (append internal metadata))))))

(defun metadata-wire-entries (metadata)
  "Return the (key . value) entries of METADATA that belong on the wire.
METADATA may be NIL, a grpc-metadata object, or a list mixing (\"key\" . value)
conses with internal keyword/value pairs (for example :RETRY-POLICY policy);
keyword pairs are skipped. Returns the existing entry list without copying when
METADATA is a grpc-metadata object, so callers must not destructively modify it."
  (cond ((null metadata) nil)
        ((typep metadata 'grpc-metadata) (metadata-entries metadata))
        ((listp metadata)
         (if (loop for item in metadata
                   always (and (consp item) (stringp (car item))))
             metadata
             (loop for rest = metadata then (cdr rest)
                   while rest
                   for item = (car rest)
                   if (keywordp item)
                     do (setf rest (cdr rest))   ; skip the keyword's value too
                   else if (and (consp item) (stringp (car item)))
                     collect item)))
        (t (error "Invalid gRPC metadata: ~S" metadata))))

(defun effective-call-metadata (channel metadata &key fresh)
  "Return the metadata to send for one call on CHANNEL with per-call METADATA.
The result combines CHANNEL's default metadata with METADATA; an entry in
METADATA replaces every default entry with the same key (case-insensitive),
and internal keyword entries of the channel metadata are dropped.

When the channel has no default metadata and FRESH is false, METADATA itself
is returned (a list is converted to a grpc-metadata object), so a channel
without defaults costs nothing extra. With FRESH true the result is always a
new grpc-metadata object that the caller may modify without affecting
METADATA or the channel."
  (let ((defaults (metadata-wire-entries (channel-metadata channel))))
    (if (and (null defaults) (not fresh) (not (consp metadata)))
        metadata
        (let* ((call-entries (metadata-wire-entries metadata))
               (result (make-instance 'grpc-metadata)))
          (setf (metadata-entries result)
                (nconc
                 (loop for entry in defaults
                       unless (member (car entry) call-entries
                                      :key #'car :test #'string-equal)
                         collect (cons (string-downcase (car entry)) (cdr entry)))
                 (loop for entry in call-entries
                       collect (cons (string-downcase (car entry)) (cdr entry)))))
          result))))

(defun channel-set-default-timeout (channel seconds)
  "Set the default timeout for calls"
  (setf (channel-default-timeout channel) seconds))

(defun channel-add-interceptor (channel interceptor)
  "Add a client-interceptor to the end of CHANNEL's interceptor chain.
Every call made on CHANNEL (unary and all streaming kinds) runs the chain:
CLIENT-INTERCEPTOR-CALL-START in order before the request headers are sent,
CLIENT-INTERCEPTOR-CALL-END in reverse order when the call completes, and
CLIENT-INTERCEPTOR-SEND-MESSAGE / -RECV-MESSAGE for streaming messages.
See CLIENT-INTERCEPTOR-CALL-START for what CALL-INFO contains."
  (setf (channel-interceptors channel)
        (append (channel-interceptors channel) (list interceptor)))
  channel)

;;;; ========================================================================
;;;; Low-Level Stream Operations
;;;; ========================================================================

(defun channel-new-stream (channel)
  "Create a new HTTP/2 stream for an RPC call"
  (ag-http2:connection-new-stream (channel-connection channel)))

(defun channel-send-headers (channel stream-id method &key metadata timeout end-stream)
  "Send request headers for an RPC call"
  (let* ((conn (channel-connection channel))
         (authority (format nil "~A:~A" (channel-host channel) (channel-port channel)))
         (headers (make-request-headers method
                                        :authority authority
                                        :timeout (or timeout (channel-default-timeout channel))
                                        :metadata metadata
                                        :tls (channel-tls channel))))
    (ag-http2:connection-send-headers conn stream-id headers :end-stream end-stream)))

(defun channel-tls-p (channel)
  "Return T if the channel is using TLS encryption"
  (channel-tls channel))

(defun channel-send-message (channel stream-id message &key end-stream encoding)
  "Send a message on a stream.
ENCODING is the compression algorithm to use (e.g., \"gzip\"). If nil, no compression."
  (let* ((data (if (typep message 'vector)
                   message
                   (ag-proto:serialize-to-bytes message)))
         (compressed-p nil))
    ;; Compress if encoding is specified and message is non-empty
    ;; (empty messages don't benefit from compression and may confuse some servers)
    (when (and encoding (not (string-equal encoding "identity")) (plusp (length data)))
      (multiple-value-setq (data compressed-p)
        (compress-grpc-message data encoding)))
    ;; Frame and send
    (let ((frame (encode-grpc-message data :compressed compressed-p)))
      (ag-http2:connection-send-data (channel-connection channel)
                                     stream-id
                                     frame
                                     :end-stream end-stream))))

(defun channel-receive-headers (channel stream-id)
  "Receive response headers from a stream"
  (let* ((conn (channel-connection channel))
         (stream (ag-http2:multiplexer-get-stream
                  (ag-http2:connection-multiplexer conn)
                  stream-id)))
    ;; Read frames until we get headers
    (loop while (null (ag-http2:stream-headers stream))
          do (ag-http2:connection-read-frame conn))
    (ag-http2:stream-headers stream)))

(defun channel-receive-message (channel stream-id &optional encoding)
  "Receive a message from a stream.
Handles messages that span multiple HTTP/2 DATA frames.
ENCODING is the compression algorithm from grpc-encoding header (e.g., \"gzip\")."
  (let* ((conn (channel-connection channel))
         (stream (ag-http2:multiplexer-get-stream
                  (ag-http2:connection-multiplexer conn)
                  stream-id)))
    ;; Keep reading until we have a complete gRPC message or stream closes
    (loop
      ;; Try to decode from current buffer (non-destructively peek first)
      (let* ((buffer (ag-http2:stream-data-buffer stream))
             (result (decode-grpc-message buffer 0 encoding)))
        (when result
          ;; Got a complete message - consume exactly what we decoded
          (multiple-value-bind (data compressed consumed)
              (decode-grpc-message buffer 0 encoding)
            (declare (ignore compressed))
            ;; Remove consumed bytes from buffer
            (let ((remaining (subseq buffer consumed)))
              (setf (fill-pointer buffer) 0)
              (loop for byte across remaining
                    do (vector-push-extend byte buffer)))
            (return data))))
      ;; Need more data - check if stream can receive more
      (unless (ag-http2:stream-can-recv-p stream)
        ;; Stream closed without complete message
        (return nil))
      ;; Read another frame
      (ag-http2:connection-read-frame conn))))

(defun channel-receive-trailers (channel stream-id)
  "Receive trailers from a stream (contains gRPC status)"
  (let* ((conn (channel-connection channel))
         (stream (ag-http2:multiplexer-get-stream
                  (ag-http2:connection-multiplexer conn)
                  stream-id)))
    ;; Read until stream is closed
    (loop while (ag-http2:stream-can-recv-p stream)
          do (ag-http2:connection-read-frame conn))
    (ag-http2:stream-trailers stream)))

(defun channel-stream-has-extra-data-p (channel stream-id)
  "Check if the stream's data buffer has unconsumed data.
For unary calls, this indicates multiple messages were sent which is an error."
  (let* ((conn (channel-connection channel))
         (stream (ag-http2:multiplexer-get-stream
                  (ag-http2:connection-multiplexer conn)
                  stream-id)))
    (plusp (length (ag-http2:stream-data-buffer stream)))))

(defun channel-cancel-stream (channel stream-id)
  "Cancel an RPC and release its transport state, including unread responses.
Local cleanup runs even if sending RST_STREAM fails. Repeated cancellation is safe."
  (let* ((conn (channel-connection channel))
         (mux (and conn (ag-http2:connection-multiplexer conn)))
         (stream (and mux
                      (bt2:with-lock-held ((ag-http2::multiplexer-lock mux))
                        (gethash stream-id (ag-http2::multiplexer-streams mux))))))
    (when stream
      (unwind-protect
           (unless (eq :closed (ag-http2:stream-state stream))
             (ag-http2:connection-send-rst-stream conn stream-id ag-http2:+error-cancel+))
        (unwind-protect (ag-http2:multiplexer-close-stream mux stream-id)
          (ag-http2::multiplexer-forget-stream mux stream-id))))))

(defun channel-retire-stream (channel stream-id)
  "Release a completed call's transport state; cancel an unfinished call first."
  (let ((conn (channel-connection channel)))
    (when conn
      (let* ((mux (ag-http2:connection-multiplexer conn))
             (stream (ag-http2:multiplexer-get-stream mux stream-id)))
        (unless (eq :closed (ag-http2:stream-state stream))
          (ignore-errors (channel-cancel-stream channel stream-id))
          (ag-http2:multiplexer-close-stream mux stream-id))
        (ag-http2::multiplexer-forget-stream mux stream-id)))))
