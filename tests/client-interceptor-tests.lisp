;;;; client-interceptor-tests.lisp - Channel default metadata and client
;;;; interceptors, exercised against a real in-process server.
;;;;
;;;; Regression: channel-add-interceptor and channel-set-default-metadata used
;;;; to store their values on the channel without any call path reading them,
;;;; so interceptors never ran and default metadata never reached the server.

(in-package #:ag-grpc-tests)

(in-suite client-interceptor-tests)

;;;; ------------------------------------------------------------------
;;;; Helpers
;;;; ------------------------------------------------------------------

(defclass recording-interceptor (ag-grpc:client-interceptor)
  ((name :initarg :name :reader recording-name)
   (log :initarg :log :reader recording-log
        :documentation "A cons whose car accumulates (name event . data) entries")
   (add-metadata :initarg :add-metadata :initform nil :reader recording-add-metadata)
   (fail-start :initarg :fail-start :initform nil :reader recording-fail-start)
   (fail-recv :initarg :fail-recv :initform nil :reader recording-fail-recv)
   (replace-response :initarg :replace-response :initform nil
                     :reader recording-replace-response))
  (:documentation "Client interceptor that records every hook it sees."))

(defun record (interceptor event &rest data)
  (push (list* (recording-name interceptor) event data)
        (car (recording-log interceptor))))

(defmethod ag-grpc:client-interceptor-call-start ((i recording-interceptor) call-info)
  (record i :start (getf call-info :method) (getf call-info :type))
  (loop for (key . value) in (recording-add-metadata i)
        do (ag-grpc:metadata-set (getf call-info :metadata) key value))
  (when (recording-fail-start i)
    (error "interceptor ~A refused the call" (recording-name i)))
  (list :context-of (recording-name i)))

(defmethod ag-grpc:client-interceptor-call-end ((i recording-interceptor) call-info
                                                call-context response error)
  (declare (ignore call-info))
  (record i :end call-context response error)
  (if (and (recording-replace-response i) (null error))
      (funcall (recording-replace-response i) response)
      response))

(defmethod ag-grpc:client-interceptor-send-message ((i recording-interceptor) call-info message)
  (declare (ignore call-info))
  (record i :send message)
  message)

(defmethod ag-grpc:client-interceptor-recv-message ((i recording-interceptor) call-info message)
  (declare (ignore call-info))
  (record i :recv message)
  (when (recording-fail-recv i)
    (error "interceptor ~A rejected a message" (recording-name i)))
  message)

(defun events (log &optional name)
  "Recorded events in order, optionally only those of interceptor NAME."
  (remove-if-not (lambda (e) (or (null name) (eq name (first e))))
                 (reverse (car log))))

(defun events-of-kind (log kind &optional name)
  (remove-if-not (lambda (e) (eq kind (second e))) (events log name)))

(defun health-request (service)
  (make-instance 'ag-grpc::health-check-request :service service))

(defun health-response (status)
  (make-instance 'ag-grpc::health-check-response :status status))

(defmacro with-interceptor-test-server ((port seen) &body body)
  "Run BODY with an in-process server on PORT. SEEN is a cons whose car gets
an alist of (method . request metadata) pushed by every handler. Methods:
  /t.S/Echo     unary: echoes metadata key from the request's service field
  /t.S/Fail     unary: NOT_FOUND
  /t.S/List     server-streaming: 3 responses
  /t.S/ListFail server-streaming: 1 response then INTERNAL
  /t.S/Sum      client-streaming: one response counting requests
  /t.S/Chat     bidi: echoes every request"
  (let ((server (gensym "SERVER")) (thread (gensym "THREAD")))
    `(let ((,seen (list nil)))
       (declare (ignorable ,seen))
       (multiple-value-bind (,server ,thread ,port) (start-test-server)
         (flet ((note (method ctx)
                  (push (cons method (ag-grpc:metadata-to-alist (ag-grpc:context-metadata ctx)))
                        (car ,seen))))
           (ag-grpc:server-register-handler
            ,server "/t.S/Echo"
            (lambda (request ctx)
              (note "/t.S/Echo" ctx)
              (health-response
               (length (or (ag-grpc:context-metadata
                            ctx (ag-grpc::health-request-service request))
                           ""))))
            :request-type 'ag-grpc::health-check-request
            :response-type 'ag-grpc::health-check-response)
           (ag-grpc:server-register-handler
            ,server "/t.S/Fail"
            (lambda (request ctx)
              (declare (ignore request))
              (note "/t.S/Fail" ctx)
              (error 'ag-grpc:grpc-status-error
                     :code ag-grpc:+grpc-status-not-found+ :message "no such thing"))
            :request-type 'ag-grpc::health-check-request
            :response-type 'ag-grpc::health-check-response)
           (ag-grpc:server-register-handler
            ,server "/t.S/List"
            (lambda (request ctx stream)
              (declare (ignore request))
              (note "/t.S/List" ctx)
              (dotimes (i 3) (ag-grpc:stream-send stream (health-response (1+ i)))))
            :request-type 'ag-grpc::health-check-request
            :response-type 'ag-grpc::health-check-response
            :server-streaming t)
           (ag-grpc:server-register-handler
            ,server "/t.S/ListFail"
            (lambda (request ctx stream)
              (declare (ignore request))
              (note "/t.S/ListFail" ctx)
              (ag-grpc:stream-send stream (health-response 1))
              (error 'ag-grpc:grpc-status-error
                     :code ag-grpc:+grpc-status-internal+ :message "broke mid-stream"))
            :request-type 'ag-grpc::health-check-request
            :response-type 'ag-grpc::health-check-response
            :server-streaming t)
           (ag-grpc:server-register-handler
            ,server "/t.S/Sum"
            (lambda (ctx stream)
              (note "/t.S/Sum" ctx)
              (let ((n 0))
                (ag-grpc:do-stream-recv (msg stream) (when msg (incf n)))
                (health-response n)))
            :request-type 'ag-grpc::health-check-request
            :response-type 'ag-grpc::health-check-response
            :client-streaming t)
           (ag-grpc:server-register-handler
            ,server "/t.S/Chat"
            (lambda (ctx stream)
              (note "/t.S/Chat" ctx)
              (ag-grpc:do-stream-recv (msg stream)
                (ag-grpc:stream-send
                 stream (health-response (length (ag-grpc::health-request-service msg))))))
            :request-type 'ag-grpc::health-check-request
            :response-type 'ag-grpc::health-check-response
            :client-streaming t
            :server-streaming t))
         (unwind-protect (progn ,@body)
           (stop-test-server ,server ,thread))))))

(defmacro with-test-channel ((var port &rest args) &body body)
  `(let ((,var (ag-grpc:make-channel "127.0.0.1" ,port :timeout 5 ,@args)))
     (unwind-protect (progn ,@body)
       (ignore-errors (ag-grpc:channel-close ,var)))))

(defun seen-metadata (seen method)
  "Request metadata alist the server saw for the latest call to METHOD."
  (cdr (assoc method (car seen) :test #'string=)))

(defun seen-value (seen method key)
  (cdr (assoc key (seen-metadata seen method) :test #'string-equal)))

;;;; ------------------------------------------------------------------
;;;; Default metadata
;;;; ------------------------------------------------------------------

(test default-metadata-reaches-server
  "Channel default metadata is sent on every call, whichever way it was set."
  (with-interceptor-test-server (port seen)
    (with-test-channel (ch port :metadata '(("x-from-make-channel" . "one")))
      (ag-grpc:call-unary ch "/t.S/Echo" (health-request "x-from-make-channel")
                          :response-type 'ag-grpc::health-check-response)
      (is (equal "one" (seen-value seen "/t.S/Echo" "x-from-make-channel")))
      ;; A retry policy and default metadata must not disturb each other, and
      ;; the policy must never go on the wire.
      (ag-grpc:channel-set-retry-policy ch (ag-grpc:make-retry-policy))
      (let ((defaults (ag-grpc:make-grpc-metadata '(("x-tenant" . "blue")))))
        (ag-grpc:channel-set-default-metadata ch defaults)
        (ag-grpc:channel-set-retry-policy ch (ag-grpc:make-retry-policy))
        (is (eq defaults (ag-grpc::channel-metadata ch))
            "setting a retry policy leaves the default metadata object alone"))
      (is (typep (ag-grpc:channel-get-retry-policy ch) 'ag-grpc:retry-policy))
      (let ((call (ag-grpc:call-unary ch "/t.S/Echo" (health-request "x-tenant")
                                      :response-type 'ag-grpc::health-check-response)))
        (is (= 4 (ag-grpc::health-response-status (ag-grpc:call-response call)))
            "handler should see the 4-character default value"))
      (is (equal "blue" (seen-value seen "/t.S/Echo" "x-tenant")))
      (is (null (seen-value seen "/t.S/Echo" "x-from-make-channel"))
          "set-default-metadata replaces the earlier defaults")
      (is (notany (lambda (e) (search "retry" (car e)))
                  (seen-metadata seen "/t.S/Echo"))
          "internal keyword entries must not reach the server"))))

(test default-metadata-reaches-streaming-calls
  (with-interceptor-test-server (port seen)
    (with-test-channel (ch port :metadata '(("x-default" . "d")))
      (ag-grpc:with-server-stream (s ch "/t.S/List" (health-request "")
                                     :response-type 'ag-grpc::health-check-response)
        (loop while (ag-grpc:stream-receive-message s)))
      (ag-grpc:with-client-stream (s ch "/t.S/Sum"
                                     :response-type 'ag-grpc::health-check-response)
        (ag-grpc:stream-send s (health-request "a")))
      (ag-grpc:with-bidi-stream (s ch "/t.S/Chat"
                                   :response-type 'ag-grpc::health-check-response)
        (ag-grpc:stream-send s (health-request "a"))
        (ag-grpc:stream-close-send s)
        (ag-grpc:do-bidi-recv (m s) (identity m)))
      (dolist (method '("/t.S/List" "/t.S/Sum" "/t.S/Chat"))
        (is (equal "d" (seen-value seen method "x-default"))
            "~A should carry the default metadata" method)))))

(test per-call-metadata-overrides-default
  (with-interceptor-test-server (port seen)
    (with-test-channel (ch port :metadata '(("x-env" . "default") ("x-keep" . "kept")))
      (let ((per-call (ag-grpc:make-grpc-metadata '(("X-Env" . "per-call")))))
        (ag-grpc:call-unary ch "/t.S/Echo" (health-request "x-env")
                            :metadata per-call
                            :response-type 'ag-grpc::health-check-response)
        (is (equal "per-call" (seen-value seen "/t.S/Echo" "x-env")))
        (is (= 1 (count "x-env" (seen-metadata seen "/t.S/Echo")
                        :key #'car :test #'string-equal))
            "the default value must be replaced, not sent alongside")
        (is (equal "kept" (seen-value seen "/t.S/Echo" "x-keep")))
        (is (= 1 (ag-grpc:metadata-count per-call))
            "the caller's metadata object must not be modified")))))

(test effective-call-metadata-is-free-without-defaults
  "With no default metadata the per-call object is passed through untouched."
  (let ((ch (ag-grpc:make-channel "127.0.0.1" 1 :connect nil))
        (md (ag-grpc:make-grpc-metadata '(("a" . "1")))))
    (is (eq md (ag-grpc:effective-call-metadata ch md)))
    (is (null (ag-grpc:effective-call-metadata ch nil)))
    (ag-grpc:channel-set-retry-policy ch (ag-grpc:make-retry-policy))
    (is (eq md (ag-grpc:effective-call-metadata ch md))
        "a channel holding only a retry policy has no wire defaults")
    (is (not (eq md (ag-grpc:effective-call-metadata ch md :fresh t))))))

;;;; ------------------------------------------------------------------
;;;; Interceptors: metadata
;;;; ------------------------------------------------------------------

(defparameter *test-traceparent*
  "00-4bf92f3577b34da6a3ce929d0e0e4736-00f067aa0ba902b7-01")

(test interceptor-traceparent-reaches-unary-handler
  (with-interceptor-test-server (port seen)
    (with-test-channel (ch port)
      (let ((log (list nil))
            (per-call (ag-grpc:make-grpc-metadata '(("x-request-id" . "r1")))))
        (ag-grpc:channel-add-interceptor
         ch (make-instance 'recording-interceptor
                           :name :tracer :log log
                           :add-metadata `(("traceparent" . ,*test-traceparent*))))
        (multiple-value-bind (response status call)
            (let ((call (ag-grpc:call-unary ch "/t.S/Echo" (health-request "traceparent")
                                            :metadata per-call
                                            :response-type 'ag-grpc::health-check-response)))
              (values (ag-grpc:call-response call) (ag-grpc:call-status call) call))
          (is (typep call 'ag-grpc::grpc-call) "call-unary still returns the call object")
          (is (= ag-grpc:+grpc-status-ok+ status))
          (is (= (length *test-traceparent*) (ag-grpc::health-response-status response))))
        (is (equal *test-traceparent* (seen-value seen "/t.S/Echo" "traceparent")))
        (is (equal "r1" (seen-value seen "/t.S/Echo" "x-request-id"))
            "per-call metadata is still sent alongside interceptor metadata")
        (is (null (ag-grpc:metadata-get per-call "traceparent"))
            "interceptors modify a per-call copy, not the caller's object")
        (is (equal '((:tracer :start "/t.S/Echo" :unary))
                   (events-of-kind log :start)))))))

(defclass replacing-interceptor (ag-grpc:client-interceptor) ()
  (:documentation "Replaces the call's metadata object outright."))

(defmethod ag-grpc:client-interceptor-call-start ((i replacing-interceptor) call-info)
  (setf (getf call-info :metadata)
        (ag-grpc:make-grpc-metadata '(("x-only" . "this"))))
  nil)

(test interceptor-can-replace-metadata-object
  "Replacing CALL-INFO's :metadata with setf getf also works."
  (with-interceptor-test-server (port seen)
    (with-test-channel (ch port :metadata '(("x-default" . "d")))
      (ag-grpc:channel-add-interceptor ch (make-instance 'replacing-interceptor))
      (ag-grpc:call-unary ch "/t.S/Echo" (health-request "x-only")
                          :response-type 'ag-grpc::health-check-response)
      (is (equal "this" (seen-value seen "/t.S/Echo" "x-only")))
      (is (null (seen-value seen "/t.S/Echo" "x-default"))))))

(test metadata-interceptor-injects-metadata
  (with-interceptor-test-server (port seen)
    (with-test-channel (ch port)
      (ag-grpc:channel-add-interceptor
       ch (ag-grpc:make-metadata-interceptor (lambda () '(("x-injected" . "yes")))))
      (ag-grpc:call-unary ch "/t.S/Echo" (health-request "x-injected")
                          :response-type 'ag-grpc::health-check-response)
      (is (equal "yes" (seen-value seen "/t.S/Echo" "x-injected"))))))

;;;; ------------------------------------------------------------------
;;;; Interceptors: call-end
;;;; ------------------------------------------------------------------

(test interceptor-call-end-on-unary-success-may-replace-response
  (with-interceptor-test-server (port seen)
    (with-test-channel (ch port)
      (let ((log (list nil)))
        (ag-grpc:channel-add-interceptor
         ch (make-instance 'recording-interceptor :name :outer :log log))
        (ag-grpc:channel-add-interceptor
         ch (make-instance 'recording-interceptor
                           :name :inner :log log
                           :replace-response (lambda (r)
                                               (declare (ignore r))
                                               (health-response 99))))
        (let ((call (ag-grpc:call-unary ch "/t.S/Echo" (health-request "none")
                                        :response-type 'ag-grpc::health-check-response)))
          (is (= 99 (ag-grpc::health-response-status (ag-grpc:call-response call)))
              "call-end's returned response becomes call-response"))
        (is (equal '((:outer :start) (:inner :start) (:inner :end) (:outer :end))
                   (mapcar (lambda (e) (list (first e) (second e))) (events log)))
            "call-start runs in order, call-end in reverse")
        (destructuring-bind (name event context response error)
            (first (events-of-kind log :end :inner))
          (declare (ignore name event))
          (is (equal '(:context-of :inner) context) "call-end gets its call-start context")
          (is (= 0 (ag-grpc::health-response-status response)) "the real response")
          (is (null error)))
        (is (= 99 (ag-grpc::health-response-status
                   (fourth (first (events-of-kind log :end :outer)))))
            "the outer interceptor sees the inner one's replacement")))))

(test interceptor-call-end-on-unary-error-status
  (with-interceptor-test-server (port seen)
    (with-test-channel (ch port)
      (let ((log (list nil)))
        (ag-grpc:channel-add-interceptor
         ch (make-instance 'recording-interceptor :name :i :log log
                                                  :replace-response (constantly :ignored)))
        (let ((condition (handler-case
                             (progn (ag-grpc:call-unary ch "/t.S/Fail" (health-request "")
                                                        :response-type 'ag-grpc::health-check-response)
                                    nil)
                           (ag-grpc:grpc-status-error (e) e))))
          (is (typep condition 'ag-grpc:grpc-status-error) "the call still signals")
          (let ((end (events-of-kind log :end)))
            (is (= 1 (length end)))
            (destructuring-bind (name event context response error) (first end)
              (declare (ignore name event context))
              (is (null response))
              (is (eq condition error) "call-end gets the very condition the caller sees")
              (is (= ag-grpc:+grpc-status-not-found+
                     (ag-grpc:grpc-status-error-code error))))))))))

(test interceptor-call-end-on-signalled-error
  "A connection failure happens after call-start, so call-end still runs."
  (let* ((log (list nil))
         ;; Find a port with nothing listening.
         (port (let ((s (usocket:socket-listen "127.0.0.1" 0)))
                 (prog1 (usocket:get-local-port s) (usocket:socket-close s))))
         (ch (ag-grpc:make-channel "127.0.0.1" port :connect nil :timeout 2)))
    (ag-grpc:channel-add-interceptor ch (make-instance 'recording-interceptor :name :i :log log))
    (let ((condition (handler-case
                         (progn (ag-grpc:call-unary ch "/t.S/Echo" (health-request "")) nil)
                       (error (e) e))))
      (is (typep condition 'error))
      (is (= 1 (length (events-of-kind log :start))))
      (let ((end (events-of-kind log :end)))
        (is (= 1 (length end)))
        (is (eq condition (fifth (first end))))))))

(test interceptor-call-start-error-aborts-call
  (with-interceptor-test-server (port seen)
    (with-test-channel (ch port)
      (let ((log (list nil)))
        (ag-grpc:channel-add-interceptor ch (make-instance 'recording-interceptor
                                                           :name :first :log log))
        (ag-grpc:channel-add-interceptor ch (make-instance 'recording-interceptor
                                                           :name :refuser :log log
                                                           :fail-start t))
        (signals error (ag-grpc:call-unary ch "/t.S/Echo" (health-request "")))
        (is (null (car seen)) "the request must not be sent")
        (is (equal '((:first :start) (:refuser :start) (:first :end))
                   (mapcar (lambda (e) (list (first e) (second e))) (events log)))
            "only interceptors whose call-start completed get call-end")
        (is (search "refused" (princ-to-string (fifth (first (events-of-kind log :end))))))))))

;;;; ------------------------------------------------------------------
;;;; Interceptors: streaming
;;;; ------------------------------------------------------------------

(defun tracing-interceptor (log)
  (make-instance 'recording-interceptor
                 :name :i :log log
                 :add-metadata `(("traceparent" . ,*test-traceparent*))))

(test interceptor-hooks-run-for-server-streaming
  (with-interceptor-test-server (port seen)
    (with-test-channel (ch port)
      (let ((log (list nil)))
        (ag-grpc:channel-add-interceptor ch (tracing-interceptor log))
        (let ((received
                (ag-grpc:with-server-stream (s ch "/t.S/List" (health-request "req")
                                               :response-type 'ag-grpc::health-check-response)
                  (loop for m = (ag-grpc:stream-receive-message s)
                        while m collect (ag-grpc::health-response-status m)))))
          (is (equal '(1 2 3) received)))
        (is (equal *test-traceparent* (seen-value seen "/t.S/List" "traceparent")))
        (is (equal '((:i :start "/t.S/List" :server-streaming)) (events-of-kind log :start)))
        (is (= 1 (length (events-of-kind log :send))) "the single request is sent")
        (is (equal '(1 2 3) (mapcar (lambda (e) (ag-grpc::health-response-status (third e)))
                                    (events-of-kind log :recv))))
        (let ((end (events-of-kind log :end)))
          (is (= 1 (length end)) "call-end runs exactly once")
          (is (null (fifth (first end))) "OK status means no error"))
        (is (eq :end (second (car (last (events log))))) "call-end is the last hook")))))

(test interceptor-call-end-on-server-streaming-error-status
  (with-interceptor-test-server (port seen)
    (with-test-channel (ch port)
      (let ((log (list nil)))
        (ag-grpc:channel-add-interceptor ch (tracing-interceptor log))
        (ag-grpc:with-server-stream (s ch "/t.S/ListFail" (health-request "")
                                       :response-type 'ag-grpc::health-check-response)
          (loop while (ag-grpc:stream-receive-message s))
          (is (= ag-grpc:+grpc-status-internal+ (ag-grpc::stream-call-status s))))
        (let ((end (events-of-kind log :end)))
          (is (= 1 (length end)))
          (let ((error (fifth (first end))))
            (is (typep error 'ag-grpc:grpc-status-error))
            (is (= ag-grpc:+grpc-status-internal+ (ag-grpc:grpc-status-error-code error)))))))))

(test interceptor-call-end-when-stream-abandoned
  "Releasing a server stream before it finished reports CANCELLED."
  (with-interceptor-test-server (port seen)
    (with-test-channel (ch port)
      (let ((log (list nil)))
        (ag-grpc:channel-add-interceptor ch (tracing-interceptor log))
        (ag-grpc:with-server-stream (s ch "/t.S/List" (health-request "")
                                       :response-type 'ag-grpc::health-check-response)
          (ag-grpc:stream-receive-message s))
        (let ((end (events-of-kind log :end)))
          (is (= 1 (length end)))
          (is (= ag-grpc:+grpc-status-cancelled+
                 (ag-grpc:grpc-status-error-code (fifth (first end))))))))))

(test interceptor-hooks-run-for-client-streaming
  (with-interceptor-test-server (port seen)
    (with-test-channel (ch port)
      (let ((log (list nil)))
        (ag-grpc:channel-add-interceptor
         ch (make-instance 'recording-interceptor
                           :name :i :log log
                           :add-metadata `(("traceparent" . ,*test-traceparent*))
                           :replace-response (lambda (r)
                                               (health-response
                                                (* 10 (ag-grpc::health-response-status r))))))
        (multiple-value-bind (response status)
            (ag-grpc:with-client-stream (s ch "/t.S/Sum"
                                           :response-type 'ag-grpc::health-check-response)
              (ag-grpc:stream-send s (health-request "a"))
              (ag-grpc:stream-send s (health-request "b")))
          (is (= ag-grpc:+grpc-status-ok+ status))
          (is (= 20 (ag-grpc::health-response-status response))
              "stream-close-and-recv returns call-end's response"))
        (is (equal *test-traceparent* (seen-value seen "/t.S/Sum" "traceparent")))
        (is (equal '((:i :start "/t.S/Sum" :client-streaming)) (events-of-kind log :start)))
        (is (= 2 (length (events-of-kind log :send))))
        (is (= 1 (length (events-of-kind log :recv))))
        (let ((end (events-of-kind log :end)))
          (is (= 1 (length end)))
          (is (= 2 (ag-grpc::health-response-status (fourth (first end)))))
          (is (null (fifth (first end)))))))))

(test interceptor-call-end-on-client-streaming-recv-error
  "A recv-message hook that signals on the client-streaming response ends the
call with that condition; call-end must not report success."
  (with-interceptor-test-server (port seen)
    (with-test-channel (ch port)
      (let ((log (list nil)))
        (ag-grpc:channel-add-interceptor
         ch (make-instance 'recording-interceptor :name :i :log log :fail-recv t))
        (let ((condition (handler-case
                             (progn (ag-grpc:with-client-stream
                                        (s ch "/t.S/Sum"
                                         :response-type 'ag-grpc::health-check-response)
                                      (ag-grpc:stream-send s (health-request "a")))
                                    nil)
                           (error (e) e))))
          (is (search "rejected" (princ-to-string condition)) "the call still signals")
          (let ((end (events-of-kind log :end)))
            (is (= 1 (length end)))
            (is (eq condition (fifth (first end)))
                "call-end gets the condition the caller sees")))))))

(test interceptor-hooks-run-for-bidi-streaming
  (with-interceptor-test-server (port seen)
    (with-test-channel (ch port)
      (let ((log (list nil)))
        (ag-grpc:channel-add-interceptor ch (tracing-interceptor log))
        (let ((received
                (ag-grpc:with-bidi-stream (s ch "/t.S/Chat"
                                             :response-type 'ag-grpc::health-check-response)
                  (ag-grpc:stream-send s (health-request "a"))
                  (ag-grpc:stream-send s (health-request "bbb"))
                  (ag-grpc:stream-close-send s)
                  (let ((out nil))
                    (ag-grpc:do-bidi-recv (m s)
                      (push (ag-grpc::health-response-status m) out))
                    (nreverse out)))))
          (is (equal '(1 3) received)))
        (is (equal *test-traceparent* (seen-value seen "/t.S/Chat" "traceparent")))
        (is (equal '((:i :start "/t.S/Chat" :bidi-streaming)) (events-of-kind log :start)))
        (is (= 2 (length (events-of-kind log :send))))
        (is (= 2 (length (events-of-kind log :recv))))
        (let ((end (events-of-kind log :end)))
          (is (= 1 (length end)))
          (is (null (fifth (first end)))))))))

(test unary-without-interceptors-still-works-after-streams
  "Sanity: a channel without interceptors behaves exactly as before."
  (with-interceptor-test-server (port seen)
    (with-test-channel (ch port)
      (let ((call (ag-grpc:call-unary ch "/t.S/Echo" (health-request "x")
                                      :response-type 'ag-grpc::health-check-response)))
        (is (ag-grpc::call-ok-p call))
        (is (null (seen-metadata seen "/t.S/Echo")))))))
