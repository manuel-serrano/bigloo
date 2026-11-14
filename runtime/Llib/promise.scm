;*=====================================================================*/
;*    serrano/prgm/project/bigloo/5.0.x/runtime/Llib/promise.scm       */
;*    -------------------------------------------------------------    */
;*    Author      :  Manuel Serrano                                    */
;*    Creation    :  Fri Oct  8 05:19:50 2004                          */
;*    Last change :  Sat Nov 14 06:13:03 2026 (serrano)                */
;*    Copyright   :  2004-26 Manuel Serrano                            */
;*    -------------------------------------------------------------    */
;*    JavaScript like promise for Bigloo.                              */
;*=====================================================================*/

;*---------------------------------------------------------------------*/
;*    The module                                                       */
;*---------------------------------------------------------------------*/
(module __promise
   
   (import  __error
	    __object)
   
   (use     __type
	    __bigloo
	    __tvector
	    __bexit
	    __bignum
	    __structure
	    __date
	    __os
	    __bit
	    __thread
	    __trace
	    __param

	    __r4_numbers_6_5
	    __r4_numbers_6_5_fixnum
	    __r4_numbers_6_5_flonum
	    __r4_numbers_6_5_flonum_dtoa
	    __r4_booleans_6_1
	    __r4_symbols_6_4
	    __r4_vectors_6_8
	    __r4_control_features_6_9
	    __r4_pairs_and_lists_6_3
	    __r4_characters_6_6
	    __r4_equivalence_6_2 
	    __r4_strings_6_7
	    __r4_ports_6_10_1
	    __r4_output_6_10_3

	    __r5_control_features_6_4
	    
	    __foreign
	    __evenv)

   (export  (class promise
               (promise-init!)
	       (state::symbol (default 'pending))
	       (val::obj (default #unspecified))
	       (thens::pair-nil (default '()))
	       (catches::pair-nil (default '()))
	       (name (default #f))
	       (resolver (default #f))
	       (rejecter (default #f))
               (evloop::event-loop read-only))
      
            (class event-loop
               (event-loop-init!)
               (onready read-only (default #f))
               (mutex::mutex read-only (default (make-mutex)))
               (condv::condvar read-only (default (make-condition-variable)))
               (retmutex::mutex read-only (default (make-mutex)))
               (retcondv::condvar read-only (default (make-condition-variable)))
               (count::long (default 0))
               (queue::pair (default (list 'head)))
               (endqueue::pair (default (list 'end))))
            
	    (make-promise::promise ::procedure
               #!key (event-loop::event-loop (default-event-loop)))
	    (make-thread-promise::promise ::procedure
               #!key (event-loop::event-loop (default-event-loop)) pool)
	    (then ::promise ::procedure)
	    (then* ::promise ::procedure . rest)
	    (catch ::promise ::procedure)
	    (make-promise-resolved::promise ::obj
               #!key (event-loop::event-loop (default-event-loop)))
	    (make-promise-rejected::promise ::obj
               #!key (event-loop::event-loop (default-event-loop)))
            (make-promise-all::promise ::vector
               #!key (event-loop::event-loop (default-event-loop)))
            (make-promise-any::promise ::vector
               #!key (event-loop::event-loop (default-event-loop)))
            (make-promise-race::promise ::vector
               #!key (event-loop::event-loop (default-event-loop)))
   
            (default-event-loop::event-loop)
            (generic event-loop-init! ::event-loop)
            (event-loop-inc! ::event-loop)
            (event-loop-dec! ::event-loop)
            (generic event-loop-run ::event-loop)
            (generic event-loop-abort ::event-loop)
            (generic event-loop-exec ::event-loop ::procedure ::obj)
            (generic event-loop-exec/dec! ::event-loop ::procedure ::obj)
            (generic event-loop-call ::event-loop ::procedure ::obj)))

;*---------------------------------------------------------------------*/
;*    *promise-mutex* ...                                              */
;*---------------------------------------------------------------------*/
(define *event-loop-mutex* (make-mutex "event-loop"))
(define *default-event-loop* #f)

;*---------------------------------------------------------------------*/
;*    promise-init! ...                                                */
;*---------------------------------------------------------------------*/
(define (promise-init! o::promise)
   o)

;*---------------------------------------------------------------------*/
;*    make-promise ...                                                 */
;*---------------------------------------------------------------------*/
(define (make-promise::promise executor::procedure
           #!key (event-loop::event-loop (default-event-loop)))
   (let ((o (instantiate::promise
               (evloop event-loop))))
      (with-access::promise o (state resolver rejecter thens catches name)
	 (set! state 'pending)
	 (set! thens '())
	 (set! catches '())
	 (bind-values (res rej)
	    (create-resolving-functions o)
	    (set! resolver res)
	    (set! rejecter rej)
	    (with-handler
	       (lambda (e)
		  (rej e)
                  (event-loop-dec! event-loop)
		  o)
	       (begin
                  (event-loop-inc! event-loop)
		  (executor res rej)
                  (event-loop-dec! event-loop)
		  o))))))

;*---------------------------------------------------------------------*/
;*    make-thread-promise ...                                          */
;*---------------------------------------------------------------------*/
(define (make-thread-promise::promise executor::procedure
           #!key (event-loop::event-loop (default-event-loop)) pool)
   (make-promise
      (lambda (res rej)
	 (let ((proc (lambda () (executor res rej))))
	    (if (isa? pool thread-pool)
		(thread-pool-run! pool proc)
		(thread-start! (make-thread proc)))))
      :event-loop event-loop))

;*---------------------------------------------------------------------*/
;*    create-resolving-functions ...                                   */
;*---------------------------------------------------------------------*/
(define (create-resolving-functions o::promise)
   (let* ((resolved #f)
	  (resolver (lambda (resolution)
                       (unless resolved
                          (set! resolved #t)
                          (promise-resolve o resolution))))
	  (rejecter (lambda (reason)
                       (unless resolved
                          (set! resolved #t)
                          (promise-reject o reason)))))
      (values resolver rejecter)))

;*---------------------------------------------------------------------*/
;*    promise-react ...                                                */
;*---------------------------------------------------------------------*/
(define (promise-react reaction arg)
   (let ((promise (car reaction))
	 (handler (cdr reaction)))
      (with-access::promise promise (resolver)
	 (cond
	    ((eq? handler 'identity)
	     (if (procedure? resolver)
		 (resolver arg)
		 arg))
	    ((eq? handler 'thrower)
	     (promise-reject promise arg))
	    (else
	     (with-handler
		(lambda (e)
		   (promise-reject promise e))
		(let ((hresult (handler arg)))
		   (promise-resolve promise hresult))))))))

;*---------------------------------------------------------------------*/
;*    trigger-reactions ...                                            */
;*---------------------------------------------------------------------*/
(define (trigger-reactions o::promise reactions::pair-nil arg)
   (if (pair? reactions)
       (for-each (lambda (reaction)
                    (promise-react reaction arg))
          (reverse! reactions))
       (with-access::promise o (evloop)
          (event-loop-dec! evloop)))
   #unspecified)

;*---------------------------------------------------------------------*/
;*    fullfill ...                                                     */
;*---------------------------------------------------------------------*/
(define (fullfill o::promise result)
   (with-trace 'promise "fullfill"
      (trace-item "o=" o)
      (trace-item "result=" result)
      (with-access::promise o (state val thens catches)
         (let ((reactions thens))
            (trace-item "reactions=" reactions)
            (set! val result)
            (set! thens '())
            (set! catches '())
            (set! state 'fullfilled)
            (trigger-reactions o reactions result)))))
   
;*---------------------------------------------------------------------*/
;*    promise-resolve ...                                              */
;*---------------------------------------------------------------------*/
(define (promise-resolve o::promise resolution)
   
   (define (promise-resolve-thenable o::promise thenable::promise)
      (bind-values (res rej)
	 (create-resolving-functions o)
	 (with-handler rej
	    (promise-then-catch o res rej thenable))))

   (with-trace 'promise "promise-resolve"
      (trace-item "o=" o)
      (trace-item "resolution=" resolution)
      (cond
         ((eq? o resolution)
          (reject o
             (instantiate::&error
                (proc "promise")
                (msg "self resolution error")
                (obj o))))
         ((isa? resolution promise)
          (with-access::promise o (evloop)
             (event-loop-exec evloop
                (lambda (o)
                   (promise-resolve-thenable o resolution))
                o)))
         (else
          (fullfill o resolution)))))

;*---------------------------------------------------------------------*/
;*    reject ...                                                       */
;*---------------------------------------------------------------------*/
(define (reject o::promise reason)
   (with-access::promise o (state val thens catches)
      (let ((reactions catches))
         (set! val reason) 
         (set! thens '())
         (set! catches '())
         (set! state 'rejected)
         (if (null? reactions)
             (begin
                (when (isa? reason &exception)
                   (exception-notify reason))
                reason)
             (trigger-reactions o reactions reason)))))

;*---------------------------------------------------------------------*/
;*    promise-reject ...                                               */
;*---------------------------------------------------------------------*/
(define (promise-reject o::promise reason)
   (with-trace 'promise "promise-reject"
      (trace-item "o=" o)
      (trace-item "reason=" reason)
      (with-access::promise o (state evloop)
         (when (eq? state 'pending)
            (reject o reason)))))

;*---------------------------------------------------------------------*/
;*    make-promise-resolved ...                                        */
;*---------------------------------------------------------------------*/
(define (make-promise-resolved::promise val
           #!key (event-loop::event-loop (default-event-loop)))
   (if (isa? val promise)
       val
       (let ((promise (instantiate::promise
                         (name "resolved")
                         (evloop event-loop))))
	  (promise-resolve promise val)
	  promise)))

;*---------------------------------------------------------------------*/
;*    make-promise-rejected ...                                        */
;*---------------------------------------------------------------------*/
(define (make-promise-rejected::promise val
           #!key (event-loop::event-loop (default-event-loop)))
   (let ((promise (instantiate::promise
                     (name "rejected")
                     (evloop event-loop))))
      (promise-reject promise val)
      promise))

;*---------------------------------------------------------------------*/
;*    make-promise-all ...                                             */
;*---------------------------------------------------------------------*/
(define (make-promise-all::promise vec::vector
           #!key (event-loop::event-loop (default-event-loop)))
   (let ((o (instantiate::promise (evloop event-loop)))
         (cnt (vector-length vec)))
      (if (=fx cnt 0)
          (begin
             (promise-resolve o '#())
             o)
          (let ((res (make-vector cnt)))
             (vector-for-each3
                (lambda (p i vec)
                   (if (isa? p promise)
                       (with-access::promise p (state val)
                          (case state
                             ((pending)
                              (promise-then-catch p
                                 (lambda (result)
                                    (vector-set! res i result)
                                    (set! cnt (-fx cnt 1))
                                    (when (=fx cnt 0)
                                       (promise-resolve o res)))
                                 (lambda (reason)
                                    (promise-reject o reason))
                                 o))
                             ((fullfilled)
                              (set! cnt (-fx cnt 1))
                              (vector-set! res i val)
                              (when (=fx cnt 0)
                                 (promise-resolve o res)))
                             (else
                              (promise-reject o val))))
                       (begin
                          (vector-set! res i p)
                          (set! cnt (-fx cnt 1))
                          (when (=fx cnt 0)
                             (promise-resolve o res)))))
                vec)
             o))))
   
;*---------------------------------------------------------------------*/
;*    make-promise-any ...                                             */
;*---------------------------------------------------------------------*/
(define (make-promise-any::promise vec::vector
           #!key (event-loop::event-loop (default-event-loop)))
   (let ((o (instantiate::promise (evloop event-loop)))
         (cnt (vector-length vec)))
      (if (=fx cnt 0)
          (begin
             (promise-reject o '#())
             o)
          (let ((res (make-vector cnt)))
             (vector-for-each3
                (lambda (p i vec)
                   (if (isa? p promise)
                       (with-access::promise p (state val)
                          (case state
                             ((pending)
                              (promise-then-catch p
                                 (lambda (result)
                                    (promise-resolve o result))
                                 (lambda (reason)
                                    (vector-set! res i reason)
                                    (set! cnt (-fx cnt 1))
                                    (when (=fx cnt 0)
                                       (promise-reject o reason)))
                                 o))
                             ((fullfilled)
                              (promise-resolve o val))
                             (else
                              (vector-set! res i val)
                              (set! cnt (-fx cnt 1))
                              (when (=fx cnt 0)
                                 (promise-reject o res)))))
                       (begin
                          (promise-resolve o p))))
                vec)
             o))))
   
;*---------------------------------------------------------------------*/
;*    make-promise-race ...                                            */
;*---------------------------------------------------------------------*/
(define (make-promise-race::promise vec::vector
           #!key (event-loop::event-loop (default-event-loop)))
   (let ((o (instantiate::promise (evloop event-loop))))
      (if (=fx (vector-length vec) 0)
          (begin
             (promise-reject o #f)
             o)
          (begin
             (vector-for-each3
                (lambda (p i vec)
                   (if (isa? p promise)
                       (with-access::promise p (state val)
                          (case state
                             ((pending)
                              (promise-then-catch p
                                 (lambda (result)
                                    (promise-resolve o result))
                                 (lambda (reason)
                                    (promise-reject o reason))
                                 o))
                             ((fullfilled)
                              (promise-resolve o val))
                             (else
                              (promise-reject o val))))
                       (begin
                          (promise-resolve o p))))
                vec)
             o))))
   
;*---------------------------------------------------------------------*/
;*    promise-then-catch ...                                           */
;*---------------------------------------------------------------------*/
(define (promise-then-catch::promise o::promise proc fail no::promise)
   (with-access::promise o (thens catches state val)
      (let ((fullfill (cons no (if (procedure? proc) proc 'identity)))
	    (reject (cons no (if (procedure? fail) fail 'thrower))))
	 (case state
	    ((pending)
	     (set! thens (cons fullfill thens))
	     (set! catches (cons reject catches)))
	    ((fullfilled)
             (with-access::promise o (evloop)
                (event-loop-exec evloop
                   (lambda (o)
                      (promise-react fullfill val))
                   o)))
	    ((rejected)
             (with-access::promise o (evloop)
                (event-loop-exec evloop
                   (lambda (o)
                      (promise-react reject val))
                   o))))
	 no)))

;*---------------------------------------------------------------------*/
;*    then ...                                                         */
;*---------------------------------------------------------------------*/
(define (then o::promise proc::procedure)
   (with-trace 'promise "then"
      (trace-item "o=" o)
      (with-access::promise o (evloop)
         (with-access::event-loop evloop (count queue)
            (trace-item "count=" count)
            (trace-item "q.len=" (length (cdr queue))))
         (promise-then-catch o proc #f
            (instantiate::promise (evloop evloop))))))

;*---------------------------------------------------------------------*/
;*    then* ...                                                        */
;*---------------------------------------------------------------------*/
(define (then* o::promise proc::procedure . rest)
   (let loop ((rest rest)
	      (p (then o proc)))
      (if (null? rest)
	  p
	  (loop (cdr rest) (then p (car rest))))))
   
;*---------------------------------------------------------------------*/
;*    catch ...                                                        */
;*---------------------------------------------------------------------*/
(define (catch o::promise proc::procedure)
   (with-access::promise o (evloop)
      (promise-then-catch o #f proc
         (instantiate::promise (evloop evloop)))))

;*---------------------------------------------------------------------*/
;*    default-event-loop ...                                           */
;*---------------------------------------------------------------------*/
(define (default-event-loop::event-loop)
   (synchronize *event-loop-mutex*
      (unless *default-event-loop*
         (let ((el (instantiate::event-loop)))
            (register-exit-function!
               (lambda (x)
                  (with-access::event-loop el (mutex count queue)
                     (when (or (>fx count 0) (pair? (cdr queue)))
                        (event-loop-run el)))))
            (set! *default-event-loop* el)))
      *default-event-loop*))
   
;*---------------------------------------------------------------------*/
;*    event-loop-init! ::event-loop ...                                */
;*---------------------------------------------------------------------*/
(define-generic (event-loop-init! el::event-loop)
   (with-access::event-loop el (endqueue queue onready)
      (set! endqueue queue)
      (cond
         ((procedure? onready)
          (if (correct-arity? onready 1)
              (set-cdr! endqueue (cons (cons onready el) '()))
              (error el "Illegal onready procedure arity" onready)))
         (onready
          (unless (correct-arity? onready 1)
             (error el "Illegal onready value" onready))))))

;*---------------------------------------------------------------------*/
;*    event-loop-run ::event-loop ...                                  */
;*---------------------------------------------------------------------*/
(define-generic (event-loop-run el::event-loop)
   (with-trace 'promise "event-loop-run"
      (with-access::event-loop el (mutex condv count queue endqueue onready)
         (let loop ()
            (with-trace 'promise "event-loop-run.loop"
               (trace-item "count=" count)
               (trace-item "q.len=" (length (cdr queue)))
               (let ((act (synchronize mutex
                             (let liip ()
                                (cond
                                   ((pair? (cdr queue))
                                    (let ((act (cadr queue)))
                                       (set-cdr! queue (cddr queue))
                                       (when (null? (cdr queue))
                                          (set! endqueue queue))
                                       act))
                                   ((> count 0)
                                    (condition-variable-wait! condv mutex)
                                    (liip))
                                   (else
                                    ;; a dummy function, for the loop ending
                                    (cons negfx 0)))))))
                  (let ((v ((car act) (cdr act))))
                     (when (epair? act)
                        (with-access::event-loop el (retmutex retcondv)
                           (synchronize retmutex
                              (cell-set! (cer act) v)
                              (condition-variable-broadcast! retcondv)))))
                  (when (> count 0)
                     (loop))))))))

;*---------------------------------------------------------------------*/
;*    event-loop-inc! ...                                              */
;*---------------------------------------------------------------------*/
(define (event-loop-inc! el::event-loop)
   (with-access::event-loop el (mutex count)
      (synchronize mutex
         (set! count (+fx count 1)))))

;*---------------------------------------------------------------------*/
;*    event-loop-dec! ...                                              */
;*---------------------------------------------------------------------*/
(define (event-loop-dec! el::event-loop)
   (with-access::event-loop el (mutex condv count queue endqueue)
      (synchronize mutex
         (set! count (-fx count 1))
         (when (=fx count 0)
            ;; reset the queue
            (set-cdr! queue '())
            (set-cdr! endqueue '())
            ;; loop one more time
            (condition-variable-broadcast! condv)))))

;*---------------------------------------------------------------------*/
;*    event-loop-abort ::event-loop ...                                */
;*---------------------------------------------------------------------*/
(define-generic (event-loop-abort el::event-loop)
   (with-access::event-loop el (mutex condv count queue endqueue)
      (synchronize mutex
         ;; reset the count
         (set! count 0)
         ;; reset the queue
         (set-cdr! queue '())
         (set-cdr! endqueue '())
         ;; loop one more time
         (condition-variable-broadcast! condv)
         ;; return the loop itself
         el)))

;*---------------------------------------------------------------------*/
;*    event-loop-exec ::event-loop ...                                 */
;*---------------------------------------------------------------------*/
(define-generic (event-loop-exec el::event-loop proc::procedure arg::obj)
   (with-trace 'promise "event-loop-exec"
      (with-access::event-loop el (mutex condv queue endqueue count)
         (synchronize mutex
            (trace-item "count=" count)
            (trace-item "q.len=" (length (cdr queue)))
            (set-cdr! endqueue (cons (cons proc arg) '()))
            (condition-variable-broadcast! condv)))))

;*---------------------------------------------------------------------*/
;*    event-loop-exec/dec! ::event-loop ...                            */
;*---------------------------------------------------------------------*/
(define-generic (event-loop-exec/dec! el::event-loop proc::procedure arg::obj)
   (with-trace 'promise "event-loop-exec/dec!"
      (with-access::event-loop el (mutex condv queue endqueue count)
         (synchronize mutex
            (trace-item "count=" count)
            (trace-item "q.len=" (length (cdr queue)))
            (set! count (-fx count 1))
            (set-cdr! endqueue (cons (cons proc arg) '()))
            (condition-variable-broadcast! condv)))))

;*---------------------------------------------------------------------*/
;*    novalue ...                                                      */
;*---------------------------------------------------------------------*/
(define novalue (cons 1 2))

;*---------------------------------------------------------------------*/
;*    event-loop-call ::event-loop ...                                 */
;*---------------------------------------------------------------------*/
(define-generic (event-loop-call el::event-loop proc::procedure arg::obj)
   (with-access::event-loop el (mutex condv endqueue retcondv retmutex)
      (let ((cell (make-cell novalue)))
         (with-trace 'promise "event-loop-call"
            (synchronize retmutex
               (synchronize mutex
                  (set-cdr! endqueue (cons (econs proc arg cell) '()))
                  (condition-variable-broadcast! condv))
               (let loop ()
                  (condition-variable-wait! retcondv retmutex)
                  (let ((v (cell-ref cell)))
                     (if (eq? v novalue)
                         (loop)
                         v))))))))
