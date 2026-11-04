;*=====================================================================*/
;*    .../prgm/project/bigloo/5.0.x/api/http/src/Llib/accept.scm       */
;*    -------------------------------------------------------------    */
;*    Author      :  Manuel Serrano                                    */
;*    Creation    :  Mon Sep  1 08:35:47 2008                          */
;*    Last change :  Wed Nov  4 07:59:07 2026 (serrano)                */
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
	    __http_scheduler-queue
	    __http_scheduler-pool
	    __http_pipeline)

   (export  (generic http-run-server ::scheduler ::socket
               #!key
               (wait::bool #f)
               (event-loop #f)
               (blacklist::pair-nil '()))))

;*---------------------------------------------------------------------*/
;*    tune-socket! ...                                                 */
;*---------------------------------------------------------------------*/
(define-inline (tune-socket! sock)
   (socket-option-set! sock :TCP_NODELAY #t))
    
;*---------------------------------------------------------------------*/
;*    http-run-server ...                                              */
;*---------------------------------------------------------------------*/
(define-generic (http-run-server scd::scheduler serv::socket
                   #!key
                   (wait::bool #f)
                   (event-loop #f)
                   (blacklist::pair-nil '()))
   (with-trace 'http "http-run-server"
      (trace-item "scd=" scd)
      (when event-loop (event-loop-inc! event-loop))
      (tune-socket! serv)
      (with-access::scheduler scd (onready)
         (when (procedure? onready)
            (if event-loop
                (event-loop-exec event-loop onready scd)
                (onready scd))))
      (let ((table (blacklist-table blacklist))
            (timeout (with-access::scheduler scd (accept-timeout) accept-timeout)))
         (let loop ((id 1))
            (let ((sock (socket-accept serv)))
               (if (socket-blacklist? sock table)
                   (begin
                      (notify-reject sock)
                      (socket-shutdown sock)
                      (loop id))
                   (begin
                      ;; tune the socket
                      (tune-socket! sock)
                      ;; process the request
                      (spawn scd stage-request event-loop
                         id sock timeout 'connect)
                      (loop (+fx id 1)))))))))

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
;*    http-run-server ::queue-scheduler ...                            */
;*---------------------------------------------------------------------*/
(define-method (http-run-server scd::queue-scheduler serv::socket
                  #!key
                  (wait::bool #f)
                  (event-loop #f)
                  (blacklist::pair-nil '()))
   (with-trace 'http "http-run-server"
      (trace-item "scd=" scd)
      (when event-loop (event-loop-inc! event-loop))
      (tune-socket! serv)
      (with-access::scheduler scd (onready)
         (when (procedure? onready)
            (if event-loop
                (event-loop-exec event-loop onready scd)
                (onready scd))))
      (with-access::queue-scheduler scd (mutex condv qlength max-qlength accept-timeout)   
         (let* ((acclen qlength)
                (socks (make-vector acclen))
                (table (blacklist-table blacklist))
                (timeout accept-timeout))
            (let loop ((id 1))
               (synchronize mutex
                  (when (>fx qlength max-qlength)
                     (condition-variable-wait! condv mutex)))
               (let* ((in-buffers (allocate-vector acclen (make-string 512)))
                      (out-buffers (allocate-vector acclen (make-string 1024)))
                      (n (socket-accept-many serv socks
                            :inbufs in-buffers
                            :outbufs out-buffers)))
                  (let liip ((i 0))
                     (if (=fx i n)
                         (loop (+fx id i))
                         (let ((sock (vector-ref socks i))
                               (nid (+fx id i)))
                            ;; tune the socket
                            (tune-socket! sock)
                            ;; process the request
                            (spawn scd stage-request nid sock timeout 'connect)
                            (liip (+fx i 1)))))))))))

;*---------------------------------------------------------------------*/
;*    http-run-server ::pool-scheduler ...                             */
;*---------------------------------------------------------------------*/
(define-method (http-run-server scd::pool-scheduler serv::socket
                  #!key
                  (wait::bool #f)
                  (event-loop #f)
                  (blacklist::pair-nil '()))
   
   (define dummybuf (make-string 512))
   (define idmutex (make-spinlock "pool-scheduler"))
   (define idcount 0)
   (define nbthreads (with-access::pool-scheduler scd (nfree) nfree))
   (define table (blacklist-table blacklist))
   (define timeout (with-access::pool-scheduler scd (accept-timeout) accept-timeout))
   
   (define (get-next-id)
      (if (=fx (trace-level) 0)
	  0
	  (synchronize idmutex
	     (let ((v (+fx idcount 1)))
		(set! idcount v)
		v))))

   (define (scheduler-load-add! scd inc)
      (with-access::pool-scheduler scd (mutex naccept)
	 (synchronize mutex
	    (set! naccept (+fx naccept inc)))))

   (define (accept-error-handler e scd)
      (scheduler-load-add! scd -1)
      (exception-notify e)
      #unspecified)
   
   (define (connect-stage scd::pool-scheduler thread)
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
                        (if (socket-blacklist? sock table)
                            (begin
                               (notify-reject sock)
                               (socket-shutdown sock)
                               (loop))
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
                               (loop))))))))
         (connect-stage scd thread)))

   (with-trace 'http "http-run-server"
      (trace-item "scd=" scd)
      (when (<fx nbthreads 6)
         (error "hop" "scheduler-accept requires at least 4 threads" nbthreads))
      (when event-loop (event-loop-inc! event-loop))
      (tune-socket! serv)
      (with-access::scheduler scd (onready)
         (when (procedure? onready)
            (if event-loop
                (event-loop-exec event-loop onready scd)
                (onready scd))))
      (let loop ((i nbthreads))
         (if (<=fx i 1)
             (let ((th (spawn scd connect-stage)))
                (when wait
                   (thread-join! th)
                   (when event-loop (event-loop-dec! event-loop)))
                th)
             (begin
                (spawn scd connect-stage)
                (loop (-fx i 1)))))))

;*---------------------------------------------------------------------*/
;*    http-run-server ...                                              */
;*---------------------------------------------------------------------*/
(define-method (http-run-server scd::nothread-scheduler serv::socket
                  #!key
                  (wait::bool #f)
                  (event-loop #f)
                  (blacklist::pair-nil '()))
   (with-trace 'http "http-run-server"
      (trace-item "scd=" scd)
      (letrec* ((table (blacklist-table blacklist))
                (timeout (with-access::scheduler scd (accept-timeout) accept-timeout))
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
                                             (if (socket-blacklist? s table)
                                                 (begin
                                                    ;; notify and close
                                                    (notify-reject s)
                                                    (socket-shutdown s)
                                                    (loop id))
                                                 (begin
                                                    ;; tune the socket
                                                    (tune-socket! s)
                                                    ;; process the request
                                                    (spawn scd stage-request id s
                                                       timeout 'connect)
                                                    (loop (+fx id 1))))))))
                                 (loop))))))
         (tune-socket! serv)
         (with-access::scheduler scd (onready)
            (when (procedure? onready)
               (if event-loop
                   (event-loop-exec event-loop onready scd)
                   (onready scd))))
         (if wait
             (thread-join! (thread-start-joinable! thread))
             (thread-start! thread)))))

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

