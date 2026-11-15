;*=====================================================================*/
;*    .../bigloo/5.0.x/api/http/src/Llib/scheduler_pool.scm            */
;*    -------------------------------------------------------------    */
;*    Author      :  Manuel Serrano                                    */
;*    Creation    :  Tue Feb 26 07:03:15 2008                          */
;*    Last change :  Sun Nov 15 09:15:05 2026 (serrano)                */
;*    Copyright   :  2008-26 Manuel Serrano                            */
;*    -------------------------------------------------------------    */
;*    Pool scheduler                                                   */
;*    -------------------------------------------------------------    */
;*    The characteristics of this scheduler are:                       */
;*      - an accept is handled by a single thread extracted from the   */
;*        pool.                                                        */
;*      - on completion the thread is stored in the pool.              */
;*      - on heavy load the new request waits for an old request to    */
;*        complete.                                                    */
;*    This scheduler is a little bit more complex and smarter than     */
;*    the one-to-one scheduler but it cannot handle more than SIZE     */
;*    simultaneous requests.                                           */
;*=====================================================================*/

;*---------------------------------------------------------------------*/
;*    The module                                                       */
;*---------------------------------------------------------------------*/
(module __http_scheduler-pool

   (library pthread)
   
   (import  __http_scheduler)

   (export  (class &stack-overflow::&error)
   
            (class http-pool-scheduler::http-row-scheduler
	       (mutex::mutex read-only (default (make-mutex)))
	       (condv::condvar read-only (default (make-condition-variable)))
	       (nfree::int (default 0))
	       (free::pair-nil (default '()))
	       (naccept::int (default 0)))))

;*---------------------------------------------------------------------*/
;*    scheduler-init! ::http-pool-scheduler ...                        */
;*---------------------------------------------------------------------*/
(define-method (scheduler-init! scd::http-pool-scheduler)
   (with-access::http-pool-scheduler scd (size free nfree)
      (let ((sz (if (<=fx size 0) 6 size)))
         (set! free (map! (lambda (i)
                             (make-pool-thread scd (=fx i sz)))
                       (iota sz 1)))
         (set! nfree sz)
         scd)))

;*---------------------------------------------------------------------*/
;*    scheduler-load ::http-pool-scheduler ...                         */
;*---------------------------------------------------------------------*/
(define-method (scheduler-load scd::http-pool-scheduler)
   (with-access::http-pool-scheduler scd (naccept size mutex)
      (/fx (*fx 100 (-fx size naccept)) (if (<=fx size 0) 4 size))))

;*---------------------------------------------------------------------*/
;*    spawn ::http-pool-scheduler ...                                  */
;*---------------------------------------------------------------------*/
(define-method (spawn scd::http-pool-scheduler p . args)
   (with-access::http-pool-scheduler scd ((smutex mutex) condv free nfree)
      (let ((thread #f))
	 (synchronize smutex
	    (let loop ()
	       (unless (pair? free)
		  ;; we have to wait for a thread to complete
		  (condition-variable-wait! condv smutex)
		  (loop)))
	    (set! thread (car free))
	    (with-access::scdthread thread (userdata)
	       (set! userdata free)
	       (set! free (cdr free))
	       (set! nfree (-fx nfree 1))))
	 (with-access::scdthread thread (proc mutex condv)
	    (set! proc (lambda (s t) (apply p s t args)))
	    (synchronize mutex
	       (condition-variable-signal! condv))
	    thread))))

;*---------------------------------------------------------------------*/
;*    spawn5 ::http-pool-scheduler ...                                 */
;*---------------------------------------------------------------------*/
(define-method (spawn5 scd::http-pool-scheduler p a0 a1 a2 a3 a4)
   (with-access::http-pool-scheduler scd ((smutex mutex) condv free nfree)
      (let ((thread #f))
	 (synchronize smutex
	    (let loop ()
	       (unless (pair? free)
		  ;; we have to wait for a thread to complete
		  (condition-variable-wait! condv smutex)
		  (loop)))
	    (set! thread (car free))
	    (with-access::scdthread thread (userdata)
	       (set! userdata free)
	       (set! free (cdr free))
	       (set! nfree (-fx nfree 1))))
	 (with-access::scdthread thread (proc mutex condv)
	    (set! proc (lambda (s t) (p s t a0 a1 a2 a3 a4)))
	    (synchronize mutex
	       (condition-variable-signal! condv))
	    thread))))

;*---------------------------------------------------------------------*/
;*    pool-thread-body ...                                             */
;*---------------------------------------------------------------------*/
(define (pool-thread-body t)
   (with-access::scdthread t (proc userdata mutex condv scheduler)
      (signal sigsegv
	 (lambda (n)
	    (raise
	       (instantiate::&stack-overflow
		  (proc "hop")
		  (msg "Stack overflow")
		  (obj #f)))))
      (synchronize mutex
	 (let loop ()
	    (condition-variable-wait! condv mutex)
	    ;; complete the demanded task
	    (with-handler
	       (make-scheduler-error-handler t)
	       (proc scheduler t))
	    ;; go back to the free pool
	    (with-access::http-pool-scheduler scheduler ((smutex mutex)
                                                         (scondv condv)
                                                         free nfree abort)
	       (synchronize smutex
		  (set-cdr! userdata free)
		  (set! free userdata)
		  (set! nfree (+fx nfree 1))
		  (condition-variable-signal! scondv))
               (unless (>fx abort 0)
                  (loop)))))))
   
;*---------------------------------------------------------------------*/
;*    make-pool-thread ...                                             */
;*---------------------------------------------------------------------*/
(define (make-pool-thread scd joinable::bool)
   (letrec ((t (instantiate::scdthread
		  (name (gensym 'pool-scheduler))
		  (scheduler scd)
		  (body (lambda () (pool-thread-body t))))))
      (if joinable
          (thread-start-joinable! t)
          (thread-start! t))
      t))
		   
		   
