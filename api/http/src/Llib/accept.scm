;*=====================================================================*/
;*    .../prgm/project/bigloo/5.0.x/api/http/src/Llib/accept.scm       */
;*    -------------------------------------------------------------    */
;*    Author      :  Manuel Serrano                                    */
;*    Creation    :  Mon Sep  1 08:35:47 2008                          */
;*    Last change :  Mon Nov 16 06:19:47 2026 (serrano)                */
;*    Copyright   :  2008-26 Manuel Serrano                            */
;*    -------------------------------------------------------------    */
;*    http accept loop                                                 */
;*=====================================================================*/

;*---------------------------------------------------------------------*/
;*    The module                                                       */
;*---------------------------------------------------------------------*/
(module __http_accept

   (include "stage.sch")
 
   (library pthread)
   
   (cond-expand
      (enable-ssl (library ssl)))

   (import  __http_utils
	    __http_scheduler
	    __http_scheduler-nothread
	    __http_scheduler-pool
	    __http_pipeline)

   (export  (generic http-server-run ::http-scheduler ::socket
               #!key
               (wait::bool #f)
               (event-loop #f)
               (blacklist::pair-nil '()))

            (generic http-server-abort ::http-scheduler)))

;*---------------------------------------------------------------------*/
;*    tune-socket! ...                                                 */
;*---------------------------------------------------------------------*/
(define-inline (tune-socket! sock)
   (socket-option-set! sock :TCP_NODELAY #t))

;*---------------------------------------------------------------------*/
;*    server-exec ...                                                  */
;*---------------------------------------------------------------------*/
(define (server-exec scd::http-scheduler event-loop proc)
   (when (procedure? proc)
      (if event-loop
          (event-loop-exec event-loop proc scd)
          (proc scd))))

;*---------------------------------------------------------------------*/
;*    http-server-run ...                                              */
;*---------------------------------------------------------------------*/
(define-generic (http-server-run scd::http-scheduler serv::socket
                   #!key
                   (wait::bool #f)
                   (event-loop #f)
                   (blacklist::pair-nil '()))
   (with-trace 'http "http-server-run"
      (trace-item "scd=" scd)
      (with-access::http-scheduler scd (socket port)
         (if socket
             (error "http-server-run" "http-scheduler already running" scd)
             (begin
                (set! socket serv)
                (set! port (socket-port-number socket)))))
      (when event-loop (event-loop-inc! event-loop))
      (tune-socket! serv)
      (with-access::http-scheduler scd (onready)
         (server-exec scd event-loop onready))
      (with-access::http-scheduler scd (accept-timeout onend abort socket)
         (let ((table (blacklist-table blacklist))
               (timeout accept-timeout))
            (let loop ((id 1))
               (let ((sock (socket-accept serv)))
                  (cond
                     ((socket-blacklist? sock table)
                      (notify-reject sock)
                      (socket-shutdown sock)
                      (loop id))
                     ((>fx abort 0)
                      (when (=fx abort 1)
                         (set! abort 2)
                         (server-exec scd event-loop onend)))
                     (else
                      ;; tune the socket
                      (tune-socket! sock)
                      ;; process the request
                      (spawn scd stage-request event-loop
                         id sock timeout 'connect)
                      (loop (+fx id 1))))))))))

;*---------------------------------------------------------------------*/
;*    http-server-abort ::http-scheduler ...                           */
;*---------------------------------------------------------------------*/
(define-generic (http-server-abort scd::http-scheduler)
   (with-access::http-scheduler scd (abort socket port)
      (when socket
         (when (=fx abort 0)
            (socket-close socket)
            (set! socket #f)
            (set! port -1)
            (set! abort 1)))))
   
;*---------------------------------------------------------------------*/
;*    allocate-vector ...                                              */
;*---------------------------------------------------------------------*/
(define-macro (allocate-vector size fill)
   (let ((v (gensym)))
      `(let ((,v (make-vector ,size)))
	  (let loop ((i 0))
	     (if (=fx i ,size)
		 ,v
		 (begin
		    (vector-set! ,v i ,fill)
		    (loop (+fx i 1))))))))

;*---------------------------------------------------------------------*/
;*    http-server-run ::http-pool-scheduler ...                        */
;*---------------------------------------------------------------------*/
(define-method (http-server-run scd::http-pool-scheduler serv::socket
                  #!key
                  (wait::bool #f)
                  (event-loop #f)
                  (blacklist::pair-nil '()))
   
   (define dummybuf (make-string 512))
   (define idmutex (make-spinlock "pool-scheduler"))
   (define idcount 0)
   (define nbthreads (with-access::http-pool-scheduler scd (nfree) nfree))
   (define table (blacklist-table blacklist))
   (define timeout (with-access::http-pool-scheduler scd (accept-timeout) accept-timeout))
   
   (define (get-next-id)
      (if (=fx (trace-level) 0)
	  0
	  (synchronize idmutex
	     (let ((v (+fx idcount 1)))
		(set! idcount v)
		v))))
   
   (define (scheduler-load-add! scd inc)
      (with-access::http-pool-scheduler scd (mutex naccept)
	 (synchronize mutex
	    (set! naccept (+fx naccept inc)))))
   
   (define (accept-error-handler e scd)
      (tprint "accept-error-handler e=" e)
      (scheduler-load-add! scd -1)
      (exception-notify e)
      #unspecified)
   
   (define (connect-stage scd::http-pool-scheduler thread)
      (with-trace 'http "connect-stage"
         (trace-item "scd=" scd)
         (trace-item "thread=" thread)
         ;; We need to install our own handler (in addition to the one
         ;; installed by the scheduler when it builds the thread) because
         ;; we need to resume the connect-stage (with new connections)
         ;; on errors.
         (with-handler
            (make-scheduler-error-handler thread)
            (let loop ()
               (scheduler-load-add! scd 1)
               (with-stage-handler accept-error-handler (scd)
                  (with-access::scdthread thread (inbuf outbuf flushbuf)
                     (let ((sock (socket-accept serv
                                    :inbuf inbuf
                                    :outbuf outbuf)))
                        (with-access::http-pool-scheduler scd (abort onend mutex)
                           (cond
                              ((socket-blacklist? sock table)
                               (notify-reject sock)
                               (socket-shutdown sock)
                               (loop))
                              ((>fx abort 0)
                               (synchronize mutex
                                  (when (=fx abort 1)
                                     (set! abort 2)
                                     (server-exec scd event-loop onend))))
                              (else
                               (let ((id (get-next-id)))
                                  (scheduler-load-add! scd -1)
                                  (output-port-flush-buffer-set!
                                     (socket-output sock) flushbuf)
                                  ;; tune the socket
                                  (tune-socket! sock)
                                  ;; process the request
                                  (stage scd
                                     thread stage-request event-loop id sock
                                     timeout 'connect)
                                  ;; go back to the accept stage
                                  (loop))))))))))
         (with-access::http-pool-scheduler scd (abort)
            (unless (>fx abort 0)
               (connect-stage scd thread)))))
   
   (with-trace 'http "http-server-run"
      (trace-item "scd=" scd)
      (with-access::http-scheduler scd (socket port)
         (if socket
             (error "http-server-run" "http-scheduler already running" scd)
             (begin
                (set! socket serv)
                (set! port (socket-port-number socket)))))
      (when (<fx nbthreads 6)
         (error "hop" "scheduler-accept requires at least 4 threads" nbthreads))
      (when event-loop (event-loop-inc! event-loop))
      (tune-socket! serv)
      ;; spawn all the http threads
      (let loop ((i (if (>fx nbthreads 8) (-fx nbthreads 4) (/fx nbthreads 2))))
         (when (>fx i 0)
            (spawn scd connect-stage)
            (loop (-fx i 1))))
      ;; notify ready
      (with-access::http-pool-scheduler scd (onready)
         (server-exec scd event-loop onready))
      ;; wait for the abort thread is waiting
      (when wait
         (with-access::http-pool-scheduler scd (abort kthread mutex condv)
            (set! kthread
               (instantiate::pthread
                  (body (lambda ()
                           (synchronize mutex
                              (when (=fx abort 0)
                                 (condition-variable-wait! condv mutex)))))))
            (thread-join! (thread-start-joinable! kthread))
            (when event-loop (event-loop-dec! event-loop))))))

;*---------------------------------------------------------------------*/
;*    http-server-abort ::http-pool-scheduler ...                      */
;*---------------------------------------------------------------------*/
(define-method (http-server-abort scd::http-pool-scheduler)
   (with-access::http-pool-scheduler scd (kthread mutex condv onerror)
      (synchronize mutex
         (call-next-method))
      (when kthread
         (synchronize mutex
            (condition-variable-broadcast! condv)))))

;*---------------------------------------------------------------------*/
;*    http-server-run ...                                              */
;*---------------------------------------------------------------------*/
(define-method (http-server-run scd::http-nothread-scheduler serv::socket
                  #!key
                  (wait::bool #f)
                  (event-loop #f)
                  (blacklist::pair-nil '()))
   (with-trace 'http "http-server-run"
      (trace-item "scd=" scd)
      (with-access::http-scheduler scd (socket port)
         (if socket
             (error "http-server-run" "http-scheduler already running" scd)
             (begin
                (set! socket serv)
                (set! port (socket-port-number socket)))))
      (with-access::http-scheduler scd (accept-timeout abort onend)
         (letrec* ((table (blacklist-table blacklist))
                   (timeout accept-timeout)
                   (thread (nothread-scheduler-get-fake-thread
                              (lambda ()
                                 (let loop ()
                                    (with-handler
                                       (make-scheduler-error-handler thread)
                                       (with-access::scdthread thread (inbuf outbuf)
                                          (let loop ((id 1))
                                             (let ((s (socket-accept
                                                         serv
                                                         :inbuf inbuf
                                                         :outbuf outbuf)))
                                                (cond
                                                   ((socket-blacklist? s table)
                                                    ;; notify and close
                                                    (notify-reject s)
                                                    (socket-shutdown s)
                                                    (loop id))
                                                   ((>fx abort 0)
                                                    (when (=fx abort 1)
                                                       (set! abort 2)
                                                       (server-exec scd event-loop onend)))
                                                   (else
                                                    ;; tune the socket
                                                    (tune-socket! s)
                                                    ;; process the request
                                                    (spawn scd stage-request id s
                                                       timeout 'connect)
                                                    (loop (+fx id 1)))))))
                                       (loop)))))))
            (tune-socket! serv)
            (with-access::http-scheduler scd (onready)
               (server-exec scd event-loop onready))
            (if wait
                (thread-join! (thread-start-joinable! thread))
                (thread-start! thread))))))

;*---------------------------------------------------------------------*/
;*    blacklist-table ...                                              */
;*---------------------------------------------------------------------*/
(define (blacklist-table blacklist::pair-nil)
   (when (pair? blacklist)
      (let ((table (create-hashtable :size 512  :weak 'open-string)))
	 (for-each (lambda (ip)
		      (hashtable-put! table ip #t))
	    blacklist)
	 table)))

;*---------------------------------------------------------------------*/
;*    socket-blacklist? ...                                            */
;*---------------------------------------------------------------------*/
(define (socket-blacklist? sock::socket table)
   (when table
      (hashtable-get table (socket-host-address sock))))

;*---------------------------------------------------------------------*/
;*    notify-reject ...                                                */
;*---------------------------------------------------------------------*/
(define (notify-reject sock)
   #unspecified)

