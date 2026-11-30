;*=====================================================================*/
;*    serrano/prgm/project/bigloo/5.0.x/runtime/Eval/expanders.scm     */
;*    -------------------------------------------------------------    */
;*    Author      :  Manuel Serrano                                    */
;*    Creation    :  Thu Nov  3 09:58:05 1994                          */
;*    Last change :  Mon Nov 30 07:35:47 2026 (serrano)                */
;*    Copyright   :  2002-26 Manuel Serrano                            */
;*    -------------------------------------------------------------    */
;*    Expanders installation.                                          */
;*=====================================================================*/
 
;*---------------------------------------------------------------------*/
;*    The module                                                       */
;*---------------------------------------------------------------------*/
(module __install_expanders
   
   (import  __error
	    __macro
	    __expander_quote
	    __expander_let
	    __expander_bool
	    __expander_case
	    __expander_define
	    __expander_do
	    __expander_try
	    __expander_struct
	    __expander_record
	    __expander_srfi0
	    __expander_args
	    __expander_trace
	    __eval
	    __progn
	    __lalr_expand
	    __rgc_expand
	    __match_expand
	    __param
	    __object
	    __thread
	    __bexit
	    __bignum
	    __expand
	    __evmodule
	    __evobject
	    __promise
	    __generator
	    __async

	    __r5_macro_4_3_syntax)
   
   (use     __type
	    __bigloo
	    __tvector
	    __structure
	    __tvector
	    __os
	    __rgc
	    __bit
	    
	    __r4_numbers_6_5
	    __r4_numbers_6_5_fixnum
	    __r4_numbers_6_5_flonum
	    __r4_numbers_6_5_flonum_dtoa
	    __r4_characters_6_6
	    __r4_equivalence_6_2
	    __r4_booleans_6_1
	    __r4_symbols_6_4
	    __r4_strings_6_7
	    __r4_pairs_and_lists_6_3
	    __r4_input_6_10_2
	    __r4_control_features_6_9
	    __r4_vectors_6_8
	    __r4_ports_6_10_1
	    __r4_output_6_10_3
	    __r5_control_features_6_4
	    
	    __evenv)
   
   (export  (install-all-expanders!)))

;*---------------------------------------------------------------------*/
;*    expand-test ...                                                  */
;*---------------------------------------------------------------------*/
(define (expand-test x e)
   (if *nil*
       (e x e)
       `((lambda (test-aux-for-nil)
	    (if test-aux-for-nil
		(if (null? test-aux-for-nil)
		    #f
		    #t)
		#f))
	 ,(e x e)))) 

;*---------------------------------------------------------------------*/
;*    expand-error ...                                                 */
;*---------------------------------------------------------------------*/
(define (expand-error p m x)
   (let ((loc (when (epair? x) (cer x))))
      (if (and (pair? loc) (pair? (cdr loc)) (pair? (cddr loc)))
	  (error/location p m x (cadr loc) (caddr loc))
	  (error p m x))))

;*---------------------------------------------------------------------*/
;*    *expanders-installed-p* ...                                      */
;*---------------------------------------------------------------------*/
(define *expanders-installed-p* #f)

;*---------------------------------------------------------------------*/
;*    install-all-expanders! ...                                       */
;*---------------------------------------------------------------------*/
(define (install-all-expanders!)
   (unless *expanders-installed-p*
      (set! *expanders-installed-p* #t)
      (%install-all-expanders!)))

;*---------------------------------------------------------------------*/
;*    %install-all-expanders! ...                                      */
;*    -------------------------------------------------------------    */
;*    !!! WARNING !!! WARNING !!! WARNING !!! WARNING !!! WARNING !!!  */
;*    -------------------------------------------------------------    */
;*    It is mandatory to define the closure associated to expanders    */
;*    in *this* module in order to avoid module initialization         */
;*    order problems.                                                  */
;*---------------------------------------------------------------------*/
(define (%install-all-expanders!)
   
;*---------------------------------------------------------------------*/
;*    Expanders shared by the compiler and the interpreter             */
;*---------------------------------------------------------------------*/
   ;; quote
   (install-module4-expander 'quote
      (lambda (x e) (expand-quote x e)))

   ;; @
   (install-module4-expander '@
      (lambda (x e)
	 (match-case x
	    ((@ (? symbol?) (? symbol?))
	     x)
	    (else
	     (expand-error "@" "Illegal form" x)))))
   ;; ->
   (install-module4-expander '->
      (lambda (x e)
	 (match-case x
	    ((?- ?v . ?rest)
	     (if (every symbol? rest)
		 (let ((nv (e v e)))
		    (match-case nv
		       ((-> . ?mv)
			(evepairify `(-> ,@mv ,@rest) x))
		       (else
			(set-car! (cdr x) nv)
			x)))
		 (expand-error "->" "Illegal form" x)))
	    (else
	     (expand-error "->" "Illegal form" x)))))
   ;; quasiquote
   (install-module4-expander 'quasiquote
      (lambda (x e) (e (quasiquotation 1 x) e)))
   
   ;; module
   (install-module4-expander 'module (lambda (x e) x))
   
   ;; define-macro  
   (install-module4-expander 'define-macro
      (lambda (x e)
	 (expand-define-macro x e)))
   
   ;; define-hygiene-macro  
   (install-module4-expander 'define-hygiene-macro
      (lambda (x e)
	 (expand-define-hygiene-macro x e)))
   
   ;; define-expander
   (install-module4-expander 'define-expander
      (lambda (x e)
	 (expand-define-expander x e)))
   
   ;; cond
   (install-module4-expander 'cond
      (lambda (x e) (e (expand-cond x) e)))
   
   ;; do
   (install-module4-expander 'do
      (lambda (x e) (expand-do x e)))
   
   ;; try
   (install-module4-expander 'try
      (lambda (x e) (expand-try x e)))
   
   ;; match-case
   (install-module4-expander 'match-case
      (lambda (x e) (e (expand-match-case x) e)))
   
   ;; match-lambda
   (install-module4-expander 'match-lambda
      (lambda (x e)
	 (e (expand-match-lambda x) e)))
   
   ;; define-pattern
   (install-module4-expander 'define-pattern
      (lambda (x e)
	 (e (expand-define-pattern x) e)))
   
   ;; delay
   (install-module4-expander 'delay
      (lambda (x e)
	 (match-case x
	    ((?- ?exp)
	     `(make-delay-promise (lambda () ,(e exp e))))
	    (else
	     (expand-error "delay" "Illegal form" x)))))
   
   ;; regular-grammar
   (install-module4-expander 'regular-grammar
      expand-regular-grammar)
   
   ;; string-case
   (install-module4-expander 'string-case
      expand-string-case)
   
   ;; lalr-grammar
   (install-module4-expander 'lalr-grammar
      expand-lalr-grammar)
   
   ;; begin
   (install-module4-expander 'begin
      expand-begin)
   
   ;; failure
   (install-module4-expander 'failure
      (lambda (x e)
	 (match-case x
	    ((?- ?proc ?msg ?obj)
	     `(failure ,(e proc e)
		 ,(e msg e)
		 ,(e obj e)))
	    (else
	     (expand-error "failure" "Illegal `failure' form" x)))))
   
   ;; receive
   (install-module4-expander 'receive
      (lambda (x e)
	 (match-case x
	    ((?- ?vars ?call . ?exprs)
	     (e `(bind-values  ,vars ,call ,@exprs) e))
	    (else
	     (expand-error "receive" "Illegal form" x)))))
   
   ;; when
   (install-module4-expander 'when
      (lambda (x e)
	 (match-case x
	    ((?- ?si . ?body)
	     (e `(if ,si
		     (begin ,@body)
		     #f)
		e))
	    (else
	     (expand-error "when" "Illegal form" x)))))
   
   ;; unless
   (install-module4-expander 'unless
      (lambda (x e)
	 (match-case x
	    ((?- ?si . ?body)
	     (e `(if ,si
		     #f
		     (begin ,@body))
		e))
	    (else
	     (expand-error "unless" "Illegal form" x)))))
   ;; define-record-type
   (install-module4-expander 'define-record-type
      expand-define-record-type)
   
   ;; args-parse
   (install-module4-expander 'args-parse
      expand-args-parse)
   
   ;; tprint
   (install-module4-expander 'tprint
      expand-tprint)
   
   ;; and-let*
   (install-module4-expander 'and-let*
      expand-and-let*)
   
   ;; define-syntax
   (install-module4-expander 'define-syntax
      expand-define-syntax)
   (install-module4-expander 'letrec-syntax
      expand-letrec-syntax)
   (install-module4-expander 'let-syntax
      expand-let-syntax)

   ;; lambda*
   (install-module4-expander 'lambda*
      expand-lambda*)

   ;; async
   (install-module4-expander 'async
      expand-async)
   (install-module4-expander 'define-async
      expand-define-async)

;*---------------------------------------------------------------------*/
;*    Compiler macros                                                  */
;*---------------------------------------------------------------------*/
   ;; trace
   (install-compiler-expander 'when-trace
      (make-expand-when-trace 'compiler))
   (install-compiler-expander 'with-trace
      (make-expand-with-trace 'compiler))
   (install-compiler-expander 'trace-item
      (make-expand-trace-item 'compiler))

;*---------------------------------------------------------------------*/
;*    Interpreter macros                                               */
;*---------------------------------------------------------------------*/
   ;; #meta
   (install-eval-expander '|#meta|
      (lambda (x e)
	 (match-case x
	    ((?- (? list?) . ?body)
	     (evepairify
		`(begin ,@(map (lambda (x) (e x e)) body))
		x))
	    (else
	     (expand-error "#meta" "Illegal form" x)))))
   
   ;; bind-exit
   (install-eval-expander 'bind-exit
      (lambda (x e)
	 
	 (define (find-in-body k body)
	    (cond
	       ((eq? body k)
		#t)
	       ((pair? body)
		(unless (eq? (car body) 'quote)
		   (or (find-in-body k (car body))
		       (find-in-body k (cdr body)))))
	       (else #f)))
	 
	 (match-case x
	    ((?- (?exit) . (and ?body (not ())))
	     (evepairify
		(if (find-in-body exit body)
		    `(bind-exit (,exit)
			,(e (expand-progn body) e))
		    (e `(begin ,@body) e))
		x))
	    ((?- :env ?env (?exit) ?body)
	     (evepairify
		(if (find-in-body exit body)
		    `(bind-exit (,exit)
			,(e (expand-progn body) e))
		    (e `(begin ,@body) e))
		x))
	    ((?- :env ?env (?exit) ?body ?onexit)
	     (evepairify
		(let ((exit2 (gensym 'exit))
		      (flag (gensym 'flag))
		      (val (gensym 'val)))
		   (e `(let ((,flag #f))
			  (let ((,val (bind-exit (,exit2)
					 (let ((,exit (lambda (v)
							 (set! ,flag #t)
							 (,exit2 v))))
					    ,body))))
			     (if ,flag
				 ,onexit
				 ,val)))
		      e))
		x))
	    (else
	     (expand-error "bind-exit" "Illegal form" x)))))
   
   ;; unwind-protect
   (install-eval-expander 'unwind-protect
      (lambda (x e)
	 (match-case x
	    ((?- ?body . ?exp)
	     (evepairify
		`(unwind-protect
		    ,(e body e)
		    ,@(map (lambda (x) (e x e)) exp))
		x))
	    (else
	     (expand-error "unwind-protect" "Illegal form" x)))))
   
   ;; with-handler
   (install-eval-expander 'with-handler
      (lambda (x e)
	 (match-case x
	    ((?- ?handler . ?body)
	     (let ((exn (gensym 'exn)))
		(evepairify
		   `(with-handler
		       ,(e `(lambda (,exn)
			       (sigsetmask 0)
			       (,handler ,exn))
			   e)
		       ,@(map (lambda (x) (e x e))
			    body))
		   x)))
	    (else
	     (expand-error "with-handler" "Illegal form" x)))))
   
   ;; multiple-value-bind
   (install-eval-expander 'multiple-value-bind
      (lambda (x e)
	 (match-case x
	    ((?- ?vars ?call . ?exprs)
	     (when (epair? x)
		(warning/loc (cer x)
		   "\"multiple-value-bind\" as been renamed \"bind-values\" in version 5."))
	     (let ((nx `(call-with-values
			   (lambda () ,call)
			   (lambda ,vars ,@exprs))))
		(e (evepairify nx x) e)))
	    (else
	     (expand-error "multiple-value-bind" "Illegal form" x)))))

   ;; bind-values
   (install-eval-expander 'bind-values
      (lambda (x e)
	 (match-case x
	    ((?- ?vars ?call . ?exprs)
	     (let ((nx `(call-with-values
			   (lambda () ,call)
			   (lambda ,vars ,@exprs))))
		(e (evepairify-deep nx x) e)))
	    (else
	     (expand-error "bind-values" "Illegal form" x)))))
   ;; if
   (install-eval-expander 'if expand-if)
   
   ;; lambda
   (install-eval-expander 'lambda expand-eval-lambda)
   
   ;; let
   (install-eval-expander 'let expand-eval-let)
   (install-eval-expander '$let expand-eval-$let)
   
   ;; let*
   (install-eval-expander 'let* expand-eval-let*)
   
   ;; letrec
   (install-eval-expander 'letrec expand-eval-letrec)
   
   ;; letrec
   (install-eval-expander 'letrec* expand-eval-letrec*)
   
   ;; labels
   (install-eval-expander 'labels expand-eval-labels)
   
   ;; define
   (install-eval-expander 'define expand-eval-define)
   
   ;; define-inline
   (install-eval-expander 'define-inline expand-eval-define-inline)
   
   ;; define-generic
   (install-eval-expander 'define-generic expand-eval-define-generic)
   
   ;; define-generic
   (install-eval-expander 'define-method expand-eval-define-method)
   
   ;; define-struct
   (install-eval-expander 'define-struct expand-eval-define-struct)
   
   ;; case
   (install-eval-expander 'case expand-eval-case)
   
   ;; cond-expand
   (install-eval-expander 'cond-expand expand-eval-cond-expand)
   
   ;; profile
   (install-eval-expander 'profile
      (lambda (x e)
	 (match-case x
	    ((?- (and (? symbol?) ?lbl) . ?exprs)
	     (let* ((la  `(lambda () ,@exprs))
		    (lam (if (epair? x)
			     (econs (car la)
				(cdr la)
				(cer x))
			     la))
		    (val (let ((sym (gensym 'value)))
			    sym))
		    (aux `(let ((,lbl ,lam))
			     (GC-profile-push
				,(symbol->string lbl)
				,lbl)
			     (let ((,val (,lbl)))
				(GC-profile-pop)
				,val)))
		    (res (if (epair? x)
			     (econs (car aux)
				(cdr aux)
				(cer x))
			     aux)))
		(e aux e)))
	    (else
	     (expand-error "profile" "Illegal form" x)))))
   
   ;; instantiate
   (install-eval-expander 'instantiate
      (lambda (x e)
	 (match-case x
	    ((?id . ?-)
	     (expand-error id "Unknown class" x)))))

   ;; $class-allocate
   (install-eval-expander '$class-allocate
      (lambda (x e)
	 (match-case x
	    ((?- ?klass . ?args)
	     (let* ((n (gensym 'new))
		    (f (gensym 'fields))
		    (nx `(let* ((,n ((class-allocator ,klass)))
				(,f (class-all-fields ,klass)))
			    ,@(map (lambda (a i)
				      `((class-field-mutator (vector-ref ,f ,i)) ,n ,a))
				 args (iota (length args)))
			    ,n)))
		(e nx e)))
	    (else
	     (expand-error '$class-allocate "not implemented" x)))))
   
   ;; with-access
   (install-eval-expander 'with-access
      (lambda (x e)
	 (match-case x
	    ((?id . ?-)
	     (expand-error id "Unknown class" x)))))

   ;; co-instantiate
   (install-eval-expander 'co-instantiate eval-co-instantiate-expander)
   
   ;; classes
   (install-eval-expander 'define-class define-class-expander)
   (install-eval-expander 'define-abstract-class define-class-expander)
   (install-eval-expander 'define-final-class define-class-expander)

   ;; trace
   (install-eval-expander 'when-trace (make-expand-when-trace 'eval))
   (install-eval-expander 'with-trace (make-expand-with-trace 'eval))
   (install-eval-expander 'trace-item (make-expand-trace-item 'eval)))

;*---------------------------------------------------------------------*/
;*    expand-if ...                                                    */
;*---------------------------------------------------------------------*/
(define (expand-if x e)
   
   (define (make-if test then else)
      (match-case test
	 (((kwote not) ?test)
	  `(if ,test ,else ,then))
	 (else
	  `(if ,test ,then ,else))))
   
   (match-case x
      ((if ?si ?alors ?sinon)
       (let ((nx (make-if (expand-test si e) (e alors e) (e sinon e))))
	  (evepairify-deep nx x)))
      ((if ?si ?alors)
       (let ((nx (make-if (expand-test si e) (e alors e) #f)))
	  (evepairify-deep nx x)))
      (else
       (expand-error "if" "Illegal form" x))))

;*---------------------------------------------------------------------*/
;*    expand-tprint ...                                                */
;*---------------------------------------------------------------------*/
(define (expand-tprint x e)
   (set-car! x '(@ tprint __r4_output_6_10_3))
   (e (if (epair? x)
	  (match-case (cer x)
	     ((at ?name ?pos)
	      (set-cdr! x
			(cons* '(current-error-port)
			       (relative-file-name name (pwd))
			       ","
			       (file-position->line pos name)
			       ":"
			       (cdr x)))
	      x)
	     (else
	      (set-cdr! x (cons '(current-error-port) (cdr x)))
	      x))
	  (begin
	     (set-cdr! x (cons '(current-error-port) (cdr x)))
	     x))
      e))

;*---------------------------------------------------------------------*/
;*    expand-begin ...                                                 */
;*---------------------------------------------------------------------*/
(define (expand-begin x e)
   (match-case x
      ((?- . ?body)
       (if (not (list? body))
	   (expand-error "begin" "Illegal form" x)
	   (expand-progn (map (lambda (x) (e x e)) body))))
      (else
       (expand-error "begin" "Illegal form" x))))

;*---------------------------------------------------------------------*/
;*    expand-and-let* ...                                              */
;*---------------------------------------------------------------------*/
(define (expand-and-let* x e)
   (match-case x
      ((?- ?claws . ?body)
       (let* ((new-vars '()) (result (cons 'and '())) (growth-point result))
	  (define (andjoin! clause)
	     (let ((prev-point growth-point) (clause-cell (cons clause '())))
		(set-cdr! growth-point clause-cell)
		(set! growth-point clause-cell)))
	  (if (not (list? claws))
	      (expand-error #f "bindings must be a list" claws))
	  (for-each
	   (lambda (claw)
	      (cond
		 ((symbol? claw)
		  ;; BOUND-VARIABLE form
		  (andjoin! claw))
		 ((and (pair? claw) (null? (cdr claw)))
		  ;; (EXPRESSION) form
		  (andjoin! (car claw)))
		 ;; (VARIABLE EXPRESSION) form
		 ((and (pair? claw) (symbol? (car claw))
		       (pair? (cdr claw)) (null? (cddr claw)))
		  (let* ((var (car claw)) (var-cell (cons var '())))
		     (if (memq var new-vars)
			 (expand-error "let"
				       "duplicate variable in the bindings"
				       var))
		     (set! new-vars (cons var new-vars))
		     (set-cdr! growth-point `((let (,claw) (and . ,var-cell))))
		     (set! growth-point var-cell)))
		 (else
		  (expand-error "let" "ill-formed binding" claw))))
	   claws)
	  (if (not (null? body)) (andjoin! `(begin ,@body)))
	  (evepairify (e result e) x)))
      (else
       (expand-error "let" "Illegal `and-let*' form" x))))

;*---------------------------------------------------------------------*/
;*    Force the install of the expanders                               */
;*    -------------------------------------------------------------    */
;*    This initialization is required for module initialization order. */
;*    This module must be initialized before evprimop.scm (otherwise   */
;*    classes instantiate:: and with-access:: are not operational).    */
;*---------------------------------------------------------------------*/
(install-all-expanders!)
