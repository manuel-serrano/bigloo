;*=====================================================================*/
;*    .../prgm/project/bigloo/5.0.x/api/http/src/Llib/pipeline.scm     */
;*    -------------------------------------------------------------    */
;*    Author      :  Manuel Serrano                                    */
;*    Creation    :  Thu Sep  4 09:28:11 2008                          */
;*    Last change :  Mon Nov  2 10:58:10 2026 (serrano)                */
;*    Copyright   :  2008-26 Manuel Serrano                            */
;*    -------------------------------------------------------------    */
;*    The pipeline into which requests transit.                        */
;*=====================================================================*/

;*---------------------------------------------------------------------*/
;*    The module                                                       */
;*---------------------------------------------------------------------*/
(module __http_pipeline

   (include "stage.sch")

   (library pthread)

   (import __http_utils
	   __http_types
	   __http_scheduler
	   __http_parser
           __http_response)

   (export (stage-request ::scheduler ::thread ::int ::socket ::obj ::symbol)))

;*---------------------------------------------------------------------*/
;*    *socket-mutex* ...                                               */
;*---------------------------------------------------------------------*/
(define *socket-mutex* (make-spinlock "hop-sock"))

;*---------------------------------------------------------------------*/
;*    *keep-alive* ...                                                 */
;*---------------------------------------------------------------------*/
(define *keep-alive* 0)

;*---------------------------------------------------------------------*/
;*    keep-alive ...                                                   */
;*---------------------------------------------------------------------*/
(define (keep-alive)
   (synchronize *socket-mutex* *keep-alive*))

;*---------------------------------------------------------------------*/
;*    keep-alive-- ...                                                 */
;*---------------------------------------------------------------------*/
(define (keep-alive--)
   (synchronize *socket-mutex*
      (set! *keep-alive* (-fx *keep-alive* 1))))

;*---------------------------------------------------------------------*/
;*    keep-alive++ ...                                                 */
;*---------------------------------------------------------------------*/
(define (keep-alive++)
   (synchronize *socket-mutex*
      (set! *keep-alive* (+fx 1 *keep-alive*))))

;*---------------------------------------------------------------------*/
;*    hop-report-execution-time ...                                    */
;*---------------------------------------------------------------------*/
(define hop-report-execution-time
   (getenv "HOPPROFILE"))

;*---------------------------------------------------------------------*/
;*    with-time ...                                                    */
;*---------------------------------------------------------------------*/
(define-macro (with-time expr id msg)
   (let ((v (gensym)))
      `(if hop-report-execution-time
	   (multiple-value-bind (value real sys user)
	      (time (lambda () ,expr))
	      (trace 1 ,id (format " ~a.time " ,msg)
		 " real: " real
		 " sys: " sys
		 " user: " user)
	      value)
	   ,expr)))

;*---------------------------------------------------------------------*/
;*    stage-request ...                                                */
;*    -------------------------------------------------------------    */
;*    This stage is in charge of parsing the request. It produces a    */
;*    request object which is passed to the next stage.                */
;*---------------------------------------------------------------------*/
(define (stage-request scd::scheduler thread id sock timeout mode)
   (with-trace 'http "stage-request"
      (trace-item "scd=" scd)
      (trace-item "thread=" thread)
      (trace-item "id=" id)
      (let loop ((mode mode)
                 (timeout timeout)
                 (num 1))
         (with-stage-handler stage-request-error-handler (scd id sock mode)
            (when (>fx timeout 0)
               (input-port-timeout-set! (socket-input sock) (*fx 1000 timeout)))
            (let ((req (http-parse-request sock id)))
               (trace-item "req=" req)
               ;; decrement the keep-alive number (we have a valid connection)
               (when (eq? mode 'keep-alive) (keep-alive--))
               ;; start computing the answer
               (let ((keep-alive-timeout (stage scd thread stage-response id req)))
                  (when (fixnum? keep-alive-timeout)
                     (loop 'keep-alive keep-alive-timeout (+fx num 1)))))))))

;*---------------------------------------------------------------------*/
;*    debug-request ...                                                */
;*---------------------------------------------------------------------*/
(define (debug-request req)
   (with-access::http-request req (method scheme host port path header)
      (with-output-to-port (current-error-port)
	 (lambda ()
	    (display* method " " scheme "://"
	       host ":"
	       port " "
	       (let ((s (string-for-read path)))
		  (if (>fx (string-length s) 80)
		      (string-append (substring s 0 80) "...")
		      s)))
	    (newline)))))

;*---------------------------------------------------------------------*/
;*    stage-request-error-handler ...                                  */
;*---------------------------------------------------------------------*/
(define (stage-request-error-handler e scd::scheduler id sock mode)

   ;; is the error raised of a timeout in a keep-alive connection?
   (define (keep-alive-ellapsed-error? e)
      (and (eq? mode 'keep-alive)
	   (or (isa? e &io-timeout-error)
	       (isa? e &io-connection-error)
	       (and (isa? e &io-parse-error)
		    (with-access::&io-parse-error e (obj)
		       (eof-object? obj))))))

   (with-trace 'http "stage-request-error-handler"
      (trace-item "e=" e)
      (trace-item "id=" id)
      (trace-item "sock=" sock)

      (unless (keep-alive-ellapsed-error? e)
         (with-access::scheduler scd (onerror)
            (when onerror
               (onerror e #f)))
         (when (and (isa? e &io-unknown-host-error) (not (socket-down? sock)))
            (with-handler
               (lambda (e)
                  ;; this error handler is invoked when the attempt to
                  ;; notify the previous error to the client fails
                  (when (isa? e &error) (exception-notify e))
                  #unspecified)
               ;; we will try to answer the error to the client
               (unless (isa? e &io-sigpipe-error)
                  (let* ((req (instantiate::http-request
                                 (socket sock)))
                         (resp (instantiate::http-response-error
                                  (err e))))
                     (http-response resp req sock))))))
      
      ;; decrement the keep-alive number
      (when (eq? mode 'keep-alive) (keep-alive--))
      ;; abort this request
      (if (isa? e &io-connection-error)
          (socket-close sock)
          (socket-shutdown sock))
      ;; ignore the error
      #unspecified))

;*---------------------------------------------------------------------*/
;*    http-response-static? ...                                        */
;*---------------------------------------------------------------------*/
(define (http-response-static? resp)
   (or (isa? resp http-response-file)
       (isa? resp http-response-string)
       (isa? resp http-response-abort)))

;*---------------------------------------------------------------------*/
;*    stage-response ...                                               */
;*    -------------------------------------------------------------    */
;*    This stage is in charge of building a response to the received   */
;*    request.                                                         */
;*---------------------------------------------------------------------*/
(define (stage-response scd thread id req)
   (with-trace 'http "stage-response"
      (trace-item "scd=" scd)
      (trace-item "thread=" thread)
      (trace-item "id=" id)
      (trace-item "req=" req)
      (with-stage-handler response-error-handler (scd req)
         (with-access::scheduler scd (onrequest evloop)
            (let ((res (if evloop
                           (event-loop-exec evloop onrequest req)
                           (onrequest req))))
            (cond
               ((http-response-static? res)
                (stage scd thread stage-static-answer id req res))
               ((isa? res http-response-async)
                (stage scd thread stage-async-answer id req res))
               ((isa? res %http-response)
                (stage scd thread stage-dynamic-answer id req res))
               ((string? res)
                (stage scd thread stage-static-answer id req
                   (instantiate::http-response-string
                      (body res))))
               ((number? res)
                (stage scd thread stage-static-answer id req
                   (instantiate::http-response-string
                      (body (number->string res)))))
               (else
                (error scd "Illegal response" res))))))))

;*---------------------------------------------------------------------*/
;*    response-error-handler ...                                       */
;*---------------------------------------------------------------------*/
(define (response-error-handler e scd req)
   ;; notify the error
   (with-access::http-request req (id)
      (trace 1 id " ERROR"
	 (call-with-output-string (lambda (p) (display e p)))))
   ;; when the error is a response, we transmit it to the next stage
   ;; when the error is an exception, we create a response that it
   ;; then transmitted to the next stage
   (with-handler
      (lambda (e)
	 (exception-notify e)
	 ;; there is nothing we can do but aborting the request
	 (socket-shutdown (with-access::http-request req (socket) socket))
	 #unspecified)
      ;; try to send the error message
      (if (isa? e %http-response)
	  (with-access::http-request req (socket)
	     (http-response e req socket))
	  (begin
	     (exception-notify e)
	     ;; generate a legal response for the next stage (although
	     ;; this response denotes the error).
	     (let ((resp (instantiate::http-response-error
			    (err e))))
		(with-access::http-request req (socket)
		   (http-response resp req socket)
		   ;; abort this request
		   (socket-shutdown socket)
		   'close))))))

;*---------------------------------------------------------------------*/
;*    stage-static-answer ...                                          */
;*---------------------------------------------------------------------*/
(define (stage-static-answer scd thread id req res)
   (with-trace 'http "stage-static-answer"
      (trace-item "scd=" scd)
      (trace-item "thread=" thread)
      (trace-item "id=" id)
      (trace-item "req=" req)
      (trace-item "res=" res)
      (stage-exec scd thread id req res)))

;*---------------------------------------------------------------------*/
;*    stage-dynamic-answer ...                                         */
;*---------------------------------------------------------------------*/
(define (stage-dynamic-answer scd thread id req res)
   (with-trace 'http "stage-dynamic-answer"
      (trace-item "scd=" scd)
      (trace-item "thread=" thread)
      (trace-item "id=" id)
      (trace-item "req=" req)
      (trace-item "res=" res)
      (stage-exec scd thread id req res)))

;*---------------------------------------------------------------------*/
;*    stage-async-answer ...                                           */
;*---------------------------------------------------------------------*/
(define (stage-async-answer scd thread id req res)
   (with-trace 'http "stage-async-answer"
      (trace-item "scd=" scd)
      (trace-item "thread=" thread)
      (trace-item "id=" id)
      (trace-item "req=" req)
      (trace-item "res=" res)
      (with-stage-handler exec-error-handler (scd req)
         (with-access::http-request req (socket method scheme port host path connection)
            (let* ((in (socket-input socket))
                   (out (socket-output socket))
                   (rtmt (input-port-timeout in))
                   (wtmt (output-port-timeout out)))
               (input-port-timeout-set! in 0)
               (output-port-timeout-set! out 0)
               ;; persistent and asynchronous responses have to duplicate
               ;; the buffer they use as these buffers are reused by the 
               ;; next requests
               (input-port-buffer-set! in (string-copy (input-port-buffer in)))
               (output-port-buffer-set! out (string-copy (output-port-buffer out)))
               (with-access::http-response-async res (async)
                  (let ((mutex (make-mutex))
                        (condv (make-condition-variable)))
                     (let ((resps #f))
                        (synchronize mutex
                           (async
                              (lambda (r)
                                 (synchronize mutex
                                    (set! resps r)
                                    (condition-variable-broadcast! condv))))
                           (condition-variable-wait! condv mutex)
                           (input-port-timeout-set! in rtmt)
                           (output-port-timeout-set! out wtmt)
                           (let ((tmt (with-handler
                                         (lambda (e)
                                            (exec-error-handler e scd req))
                                         (stage-exec scd thread id req resps))))
                              (if (integer? tmt)
                                  (stage-request scd thread id socket tmt 'keep-alive)
                                  (begin
                                     (socket-shutdown socket)
                                     #f))))))))
            #f))))

;*---------------------------------------------------------------------*/
;*    stage-exec ...                                                   */
;*---------------------------------------------------------------------*/
(define (stage-exec scd thread id req res::%http-response)
   (with-trace 'http "stage-exec"
      (trace-item "scd=" scd)
      (trace-item "thread=" thread)
      (trace-item "id=" id)
      (trace-item "req=" req)
      (trace-item "res=" res)
      (with-stage-handler exec-error-handler (scd req)
         (with-access::http-request req (socket method scheme port host path)
            (let ((conn (http-response res req socket)))
               (case conn
                  ((keep-alive)
                   (let ((load (scheduler-load scd)))
                      (cond
                         ((>=fx load 90)
                          (socket-shutdown socket)
                          #f)
                         ((>=fx load 70)
                          (keep-alive++)
                          1)
                         (else
                          (keep-alive++)
                          (with-access::scheduler scd (keep-alive-timeout)
                             keep-alive-timeout)))))
                  ((persistent)
                   #f)
                  (else
                   (socket-shutdown socket)
                   #f)))))))

;*---------------------------------------------------------------------*/
;*    exec-error-handler ...                                           */
;*---------------------------------------------------------------------*/
(define (exec-error-handler e scd req)
   (with-access::http-request req (socket id)
      ;; first, close the socket, anycase
      (socket-shutdown socket)
      (unless (isa? e &io-sigpipe-error)
	 ;; signal the error, when this is an error
	 (trace 2 id "INTERRUPTED" (format " ~a" req))
	 ;; abort the request
	 (with-handler
	    (lambda (e2) #unspecified)
	    (begin
	       (exception-notify e)
	       #f))
	 #unspecified)))

