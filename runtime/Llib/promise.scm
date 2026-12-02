;*=====================================================================*/
;*    serrano/prgm/project/bigloo/5.0.x/runtime/Llib/promise.scm       */
;*    -------------------------------------------------------------    */
;*    Author      :  Manuel Serrano                                    */
;*    Creation    :  Fri Oct  8 05:19:50 2004                          */
;*    Last change :  Wed Dec  2 08:09:12 2026 (serrano)                */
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

   (export  (class Promise
               (promise-init!)
	       (state::symbol (default 'pending))
	       (val::obj (default #unspecified))
	       (thens::pair-nil (default '()))
	       (catches::pair-nil (default '()))
	       (name (default #f))
	       (resolver (default #f))
	       (rejecter (default #f))
               (evloop::EventLoop read-only))
      
            (class EventLoop
               (event-loop-init!)
               (onready read-only (default #f))
               (mutex::mutex read-only (default (make-mutex)))
               (condv::condvar read-only (default (make-condition-variable)))
               (retmutex::mutex read-only (default (make-mutex)))
               (retcondv::condvar read-only (default (make-condition-variable)))
               (count::long (default 0))
               (queue::pair (default (list 'head)))
               (endqueue::pair (default (list 'end))))
            
	    (make-promise::Promise ::procedure
               #!key (event-loop::EventLoop (default-event-loop)))
	    (make-thread-promise::Promise ::procedure
               #!key (event-loop::EventLoop (default-event-loop)) pool)
	    (then ::Promise ::procedure)
	    (then* ::Promise ::procedure . rest)
	    (catch ::Promise ::procedure)
	    (make-promise-resolved::Promise ::obj
               #!key (event-loop::EventLoop (default-event-loop)))
	    (make-promise-rejected::Promise ::obj
               #!key (event-loop::EventLoop (default-event-loop)))
            (make-promise-all::Promise ::vector
               #!key (event-loop::EventLoop (default-event-loop)))
            (make-promise-any::Promise ::vector
               #!key (event-loop::EventLoop (default-event-loop)))
            (make-promise-race::Promise ::vector
               #!key (event-loop::EventLoop (default-event-loop)))
   
            (default-event-loop::EventLoop)
            (generic event-loop-init! ::EventLoop)
            (event-loop-inc! ::EventLoop)
            (event-loop-dec! ::EventLoop)
            (generic event-loop-run ::EventLoop)
            (generic event-loop-abort ::EventLoop)
            (generic event-loop-exec ::EventLoop ::procedure ::obj)
            (generic event-loop-exec/dec! ::EventLoop ::procedure ::obj)
            (generic event-loop-call ::EventLoop ::procedure ::obj)))

;*---------------------------------------------------------------------*/
;*    *promise-mutex* ...                                              */
;*---------------------------------------------------------------------*/
(define *event-loop-mutex* (make-mutex "event-loop"))
(define *default-event-loop* #f)

;*---------------------------------------------------------------------*/
;*    promise-init! ...                                                */
;*---------------------------------------------------------------------*/
(define (promise-init! o::Promise)
   o)

;*---------------------------------------------------------------------*/
;*    make-promise ...                                                 */
;*---------------------------------------------------------------------*/
(define (make-promise::Promise executor::procedure
           #!key (event-loop::EventLoop (default-event-loop)))
   (let ((o (instantiate::Promise
               (evloop event-loop))))
      (with-access::Promise o (state resolver rejecter thens catches name)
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
(define (make-thread-promise::Promise executor::procedure
           #!key (event-loop::EventLoop (default-event-loop)) pool)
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
(define (create-resolving-functions o::Promise)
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
      (with-access::Promise promise (resolver)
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
(define (trigger-reactions o::Promise reactions::pair-nil arg)
   (if (pair? reactions)
       (for-each (lambda (reaction)
                    (promise-react reaction arg))
          (reverse! reactions))
       (with-access::Promise o (evloop)
          (event-loop-dec! evloop)))
   #unspecified)

;*---------------------------------------------------------------------*/
;*    fullfill ...                                                     */
;*---------------------------------------------------------------------*/
(define (fullfill o::Promise result)
   (with-trace 'promise "fullfill"
      (trace-item "o=" o)
      (trace-item "result=" result)
      (with-access::Promise o (state val thens catches)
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
(define (promise-resolve o::Promise resolution)
   
   (define (promise-resolve-thenable o::Promise thenable::Promise)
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
         ((isa? resolution Promise)
          (with-access::Promise o (evloop)
             (event-loop-exec evloop
                (lambda (o)
                   (promise-resolve-thenable o resolution))
                o)))
         (else
          (fullfill o resolution)))))

;*---------------------------------------------------------------------*/
;*    reject ...                                                       */
;*---------------------------------------------------------------------*/
(define (reject o::Promise reason)
   (with-access::Promise o (state val thens catches)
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
(define (promise-reject o::Promise reason)
   (with-trace 'promise "promise-reject"
      (trace-item "o=" o)
      (trace-item "reason=" reason)
      (with-access::Promise o (state evloop)
         (when (eq? state 'pending)
            (reject o reason)))))

;*---------------------------------------------------------------------*/
;*    make-promise-resolved ...                                        */
;*---------------------------------------------------------------------*/
(define (make-promise-resolved::Promise val
           #!key (event-loop::EventLoop (default-event-loop)))
   (if (isa? val Promise)
       val
       (let ((promise (instantiate::Promise
                         (name "resolved")
                         (evloop event-loop))))
	  (promise-resolve promise val)
	  promise)))

;*---------------------------------------------------------------------*/
;*    make-promise-rejected ...                                        */
;*---------------------------------------------------------------------*/
(define (make-promise-rejected::Promise val
           #!key (event-loop::EventLoop (default-event-loop)))
   (let ((promise (instantiate::Promise
                     (name "rejected")
                     (evloop event-loop))))
      (promise-reject promise val)
      promise))

;*---------------------------------------------------------------------*/
;*    make-promise-all ...                                             */
;*---------------------------------------------------------------------*/
(define (make-promise-all::Promise vec::vector
           #!key (event-loop::EventLoop (default-event-loop)))
   (let ((o (instantiate::Promise (evloop event-loop)))
         (cnt (vector-length vec)))
      (if (=fx cnt 0)
          (begin
             (promise-resolve o '#())
             o)
          (let ((res (make-vector cnt)))
             (vector-for-each3
                (lambda (p i vec)
                   (if (isa? p Promise)
                       (with-access::Promise p (state val)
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
(define (make-promise-any::Promise vec::vector
           #!key (event-loop::EventLoop (default-event-loop)))
   (let ((o (instantiate::Promise (evloop event-loop)))
         (cnt (vector-length vec)))
      (if (=fx cnt 0)
          (begin
             (promise-reject o '#())
             o)
          (let ((res (make-vector cnt)))
             (vector-for-each3
                (lambda (p i vec)
                   (if (isa? p Promise)
                       (with-access::Promise p (state val)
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
(define (make-promise-race::Promise vec::vector
           #!key (event-loop::EventLoop (default-event-loop)))
   (let ((o (instantiate::Promise (evloop event-loop))))
      (if (=fx (vector-length vec) 0)
          (begin
             (promise-reject o #f)
             o)
          (begin
             (vector-for-each3
                (lambda (p i vec)
                   (if (isa? p Promise)
                       (with-access::Promise p (state val)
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
(define (promise-then-catch::Promise o::Promise proc fail no::Promise)
   (with-access::Promise o (thens catches state val)
      (let ((fullfill (cons no (if (procedure? proc) proc 'identity)))
	    (reject (cons no (if (procedure? fail) fail 'thrower))))
	 (case state
	    ((pending)
	     (set! thens (cons fullfill thens))
	     (set! catches (cons reject catches)))
	    ((fullfilled)
             (with-access::Promise o (evloop)
                (event-loop-exec evloop
                   (lambda (o)
                      (promise-react fullfill val))
                   o)))
	    ((rejected)
             (with-access::Promise o (evloop)
                (event-loop-exec evloop
                   (lambda (o)
                      (promise-react reject val))
                   o))))
	 no)))

;*---------------------------------------------------------------------*/
;*    then ...                                                         */
;*---------------------------------------------------------------------*/
(define (then o::Promise proc::procedure)
   (with-trace 'promise "then"
      (trace-item "o=" o)
      (with-access::Promise o (evloop)
         (with-access::EventLoop evloop (count queue)
            (trace-item "count=" count)
            (trace-item "q.len=" (length (cdr queue))))
         (promise-then-catch o proc #f
            (instantiate::Promise (evloop evloop))))))

;*---------------------------------------------------------------------*/
;*    then* ...                                                        */
;*---------------------------------------------------------------------*/
(define (then* o::Promise proc::procedure . rest)
   (let loop ((rest rest)
	      (p (then o proc)))
      (if (null? rest)
	  p
	  (loop (cdr rest) (then p (car rest))))))
   
;*---------------------------------------------------------------------*/
;*    catch ...                                                        */
;*---------------------------------------------------------------------*/
(define (catch o::Promise proc::procedure)
   (with-access::Promise o (evloop)
      (promise-then-catch o #f proc
         (instantiate::Promise (evloop evloop)))))

;*---------------------------------------------------------------------*/
;*    default-event-loop ...                                           */
;*---------------------------------------------------------------------*/
(define (default-event-loop::EventLoop)
   (synchronize *event-loop-mutex*
      (unless *default-event-loop*
         (let ((el (instantiate::EventLoop)))
            (register-exit-function!
               (lambda (x)
                  (with-access::EventLoop el (mutex count queue)
                     (when (or (>fx count 0) (pair? (cdr queue)))
                        (event-loop-run el)))))
            (set! *default-event-loop* el)))
      *default-event-loop*))
   
;*---------------------------------------------------------------------*/
;*    event-loop-init! ::EventLoop ...                                 */
;*---------------------------------------------------------------------*/
(define-generic (event-loop-init! el::EventLoop)
   (with-access::EventLoop el (endqueue queue onready)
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
;*    event-loop-run ::EventLoop ...                                   */
;*---------------------------------------------------------------------*/
(define-generic (event-loop-run el::EventLoop)
   (with-trace 'promise "event-loop-run"
      (with-access::EventLoop el (mutex condv count queue endqueue onready)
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
                        (with-access::EventLoop el (retmutex retcondv)
                           (synchronize retmutex
                              (cell-set! (cer act) v)
                              (condition-variable-broadcast! retcondv)))))
                  (when (> count 0)
                     (loop))))))))

;*---------------------------------------------------------------------*/
;*    event-loop-inc! ...                                              */
;*---------------------------------------------------------------------*/
(define (event-loop-inc! el::EventLoop)
   (with-access::EventLoop el (mutex count)
      (synchronize mutex
         (set! count (+fx count 1)))))

;*---------------------------------------------------------------------*/
;*    event-loop-dec! ...                                              */
;*---------------------------------------------------------------------*/
(define (event-loop-dec! el::EventLoop)
   (with-access::EventLoop el (mutex condv count queue endqueue)
      (synchronize mutex
         (set! count (-fx count 1))
         (when (=fx count 0)
            ;; reset the queue
            (set-cdr! queue '())
            (set-cdr! endqueue '())
            ;; loop one more time
            (condition-variable-broadcast! condv)))))

;*---------------------------------------------------------------------*/
;*    event-loop-abort ::EventLoop ...                                 */
;*---------------------------------------------------------------------*/
(define-generic (event-loop-abort el::EventLoop)
   (with-access::EventLoop el (mutex condv count queue endqueue)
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
;*    event-loop-exec ::EventLoop ...                                  */
;*---------------------------------------------------------------------*/
(define-generic (event-loop-exec el::EventLoop proc::procedure arg::obj)
   (with-trace 'promise "event-loop-exec"
      (with-access::EventLoop el (mutex condv queue endqueue count)
         (synchronize mutex
            (trace-item "count=" count)
            (trace-item "q.len=" (length (cdr queue)))
            (set-cdr! endqueue (cons (cons proc arg) '()))
            (condition-variable-broadcast! condv)))))

;*---------------------------------------------------------------------*/
;*    event-loop-exec/dec! ::EventLoop ...                             */
;*---------------------------------------------------------------------*/
(define-generic (event-loop-exec/dec! el::EventLoop proc::procedure arg::obj)
   (with-trace 'promise "event-loop-exec/dec!"
      (with-access::EventLoop el (mutex condv queue endqueue count)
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
;*    event-loop-call ::EventLoop ...                                  */
;*---------------------------------------------------------------------*/
(define-generic (event-loop-call el::EventLoop proc::procedure arg::obj)
   (with-access::EventLoop el (mutex condv endqueue retcondv retmutex)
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
