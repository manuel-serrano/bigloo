;*=====================================================================*/
;*    serrano/prgm/project/bigloo/5.0.x/runtime/Eval/evmodule.scm      */
;*    -------------------------------------------------------------    */
;*    Author      :  Manuel Serrano                                    */
;*    Creation    :  Tue Jan 17 09:40:04 2006                          */
;*    Last change :  Tue Nov 17 15:00:27 2026 (serrano)                */
;*    Copyright   :  2006-26 Manuel Serrano                            */
;*    -------------------------------------------------------------    */
;*    Eval module management                                           */
;*=====================================================================*/

;*---------------------------------------------------------------------*/
;*    The module                                                       */
;*---------------------------------------------------------------------*/
(module __evmodule

   (include "Llib/class.sch")
   
   (import  __type
	    __error
	    __bigloo
	    __module
	    __tvector
	    __structure
	    __tvector
	    __bexit
	    __bignum
	    __os
	    __bit
	    __param
	    __object
	    __hash
	    __reader
	    __expand
	    __trace
	    __module5
	    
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
	    __r4_control_features_6_9
	    __r4_vectors_6_8
	    __r4_ports_6_10_1
	    __r4_output_6_10_3
	    
	    __r5_control_features_6_4
	    
	    __progn
	    __thread
	    
	    __eval
	    __evenv
	    __evobject)

   (use     __macro)

   (extern  (macro $eval-module-set!::obj (::obj) "BGL_MODULE_SET")
	    (macro $eval-module::obj () "BGL_MODULE"))

   (java    (class foreign
	       (method static $eval-module-set!::obj (::obj) "BGL_MODULE_SET")
	       (method static $eval-module::obj () "BGL_MODULE")))

   (export  evmodule-uninitialized
	    (evmodule?::bool ::obj)
	    (evmodule-name::symbol ::obj)
	    (evmodule-path::obj ::obj)
	    (evmodule-find-global ::obj ::symbol)
	    (evmodule-bind-global! ::obj ::symbol ::obj ::obj)
	    (evmodule-macro-table ::obj)
	    (evmodule-extension ::obj)
	    (evmodule-extension-set! ::obj ::obj)
	    (evmodule5 ::pair-nil ::pair-nil ::obj)
	    (evmodule ::pair-nil ::obj)
	    (evmodule-comp! ::symbol ::pair ::obj . bindings)
	    (evmodule-check-unbound mod loc)
	    (eval-find-module ::symbol)
	    (eval-module)
	    (eval-module-set! ::obj)
	    (evmodule-static-class ::pair-nil)
	    (define-class-expander ::pair ::procedure)
	    (call-with-eval-module ::obj ::procedure))

   (option  (set! *unsafe-type* #f)))

;*---------------------------------------------------------------------*/
;*    *modules-mutex* ...                                              */
;*---------------------------------------------------------------------*/
(define *modules-mutex* (make-mutex "modules"))
(define *loadq-mutex* (make-mutex "loadq"))

;*---------------------------------------------------------------------*/
;*    evmodule-uninitialized ...                                       */
;*---------------------------------------------------------------------*/
(define evmodule-uninitialized
   '|#uninitialized|)

;*---------------------------------------------------------------------*/
;*    untype-ident ...                                                 */
;*---------------------------------------------------------------------*/
(define (untype-ident id)
   (if (not (symbol? id))
       id
       (let* ((string (symbol->string id))
	      (len    (string-length string)))
	  (let loop ((walker  0))
	     (cond
		((=fx walker len)
		 id)
		((and (char=? (string-ref string walker) #\:)
		      (<fx walker (-fx len 1))
		      (char=? (string-ref string (+fx walker 1)) #\:))
		 (string->symbol (substring string 0 walker)))
		(else
		 (loop (+fx walker 1))))))))

;*---------------------------------------------------------------------*/
;*    *modules-table* ...                                              */
;*---------------------------------------------------------------------*/
(define *modules-table* '())

;*---------------------------------------------------------------------*/
;*    %evmodule ...                                                    */
;*---------------------------------------------------------------------*/
(define-struct %evmodule key id path env exports macros extension mod)

;*---------------------------------------------------------------------*/
;*    evmodule? ...                                                    */
;*---------------------------------------------------------------------*/
(define (evmodule? obj)
   (and (%evmodule? obj) (eq? (%evmodule-key obj) make-%evmodule)))

;*---------------------------------------------------------------------*/
;*    evmodule-name ...                                                */
;*---------------------------------------------------------------------*/
(define (evmodule-name mod)
   (if (evmodule? mod)
       (%evmodule-id mod)
       (bigloo-type-error "evmodule-name" 'module mod)))

;*---------------------------------------------------------------------*/
;*    evmodule-path ...                                                */
;*---------------------------------------------------------------------*/
(define (evmodule-path mod)
   (if (evmodule? mod)
       (%evmodule-path mod)
       (bigloo-type-error "evmodule-path" 'module mod)))

;*---------------------------------------------------------------------*/
;*    evmodule-macro-table ...                                         */
;*---------------------------------------------------------------------*/
(define (evmodule-macro-table mod)
   (if (evmodule? mod)
       (%evmodule-macros mod)
       (bigloo-type-error "evmodule-macro-table" 'module mod)))

;*---------------------------------------------------------------------*/
;*    evmodule-extension ...                                           */
;*---------------------------------------------------------------------*/
(define (evmodule-extension mod)
   (if (evmodule? mod)
       (%evmodule-extension mod)
       (bigloo-type-error "evmodule-extension" 'module mod)))

;*---------------------------------------------------------------------*/
;*    evmodule-extension-set! ...                                      */
;*---------------------------------------------------------------------*/
(define (evmodule-extension-set! mod ext)
   (%evmodule-extension-set! mod ext))

;*---------------------------------------------------------------------*/
;*    make-evmodule ...                                                */
;*---------------------------------------------------------------------*/
(define (make-evmodule id path loc)
   (with-trace 'module5 "make-evmodule"
      (trace-item "id=" id)
      (trace-item "path=" path)
      (synchronize *modules-mutex*
	 (let* ((env (create-hashtable :size 100 :eqtest eq?))
		(mactable (create-hashtable :size 64))
		(mod (%evmodule make-%evmodule id path env '() mactable '() #unspecified)))
	    (if (not (hashtable? *modules-table*))
		(begin
		   (set! *modules-table* (create-hashtable :size 256))
		   (hashtable-put! *modules-table* id mod))
		(let ((old (hashtable-get *modules-table* id)))
		   (if old
		       (begin
			  (hashtable-update! *modules-table* id
			     (lambda (v) mod) mod)
			  (unless (string=? (%evmodule-path old) path)
			     (let ((msg (string-append "Module redefinition `"
					   (symbol->string id)
					   "'. Previous \""
					   (%evmodule-path old)
					   "\", new (ignored) \""
					   path "\"")))
				(warning/loc loc msg))))
		       (hashtable-put! *modules-table* id mod))))
	    mod))))

;*---------------------------------------------------------------------*/
;*    eval-module ...                                                  */
;*---------------------------------------------------------------------*/
(define (eval-module)
   ($eval-module))

;*---------------------------------------------------------------------*/
;*    eval-module-set! ...                                             */
;*---------------------------------------------------------------------*/
(define (eval-module-set! mod)
   (if (or (evmodule? mod)
	   (eq? mod (interaction-environment))
	   (eq? mod #unspecified))
       ($eval-module-set! mod)
       (error "eval-module-set!" "Illegal module" mod)))

;*---------------------------------------------------------------------*/
;*    eval-find-module ...                                             */
;*---------------------------------------------------------------------*/
(define (eval-find-module id)
   (when (hashtable? *modules-table*)
      (hashtable-get *modules-table* id)))

;*---------------------------------------------------------------------*/
;*    evalias? ...                                                     */
;*---------------------------------------------------------------------*/
(define (evalias? v)
   (and (eval-global? v) (=fx (eval-global-tag v) 6)))

;*---------------------------------------------------------------------*/
;*    evalias-module ...                                               */
;*---------------------------------------------------------------------*/
(define (evalias-module v)
   (cond
      ((evmodule? (eval-global-module v))
       (eval-global-module v))
      ((symbol? (eval-global-module v))
       (let ((m (eval-find-module (eval-global-module v))))
	  (eval-global-module-set! v m)
	  m))
      (else
       #f)))

;*---------------------------------------------------------------------*/
;*    evmodule-find-global ...                                         */
;*---------------------------------------------------------------------*/
(define (evmodule-find-global mod id)
   (if (evmodule? mod)
       (let ((v (hashtable-get (%evmodule-env mod) id)))
	  (if (evalias? v)
	      (evmodule-find-global (evalias-module v) (eval-global-value v))
	      (or v (eval-lookup id))))
       (eval-lookup id)))

;*---------------------------------------------------------------------*/
;*    evmodule-bind-global ...                                         */
;*---------------------------------------------------------------------*/
(define (evmodule-bind-global! mod id var loc)
   (when (get-eval-expander id)
      (warning-notify
	 (instantiate::&eval-warning
	    (fname id)
	    (stack (get-trace-stack))
	    (args (list (string-append "Variable `" (symbol->string id)
			   "' hidden by an expander."))))))
   (if (evmodule? mod)
       (hashtable-put! (%evmodule-env mod) id var)
       (bind-eval-global! id var)))

;*---------------------------------------------------------------------*/
;*    for-each/loc ...                                                 */
;*---------------------------------------------------------------------*/
(define (for-each/loc loc proc l)
   (let loop ((l l)
	      (loc (or (get-source-location l) loc)))
      (when (pair? l)
	 (proc loc (car l))
	 (loop (cdr l) (or (get-source-location (cdr l)) loc)))))
   
;*---------------------------------------------------------------------*/
;*    evmodule-library ...                                             */
;*---------------------------------------------------------------------*/
(define (evmodule-library clause loc)
   (if (not (and (list? clause) (every symbol? clause)))
       (error/source-location "eval" "Illegal `library' clause" clause  loc)
       (for-each/loc loc
		     (lambda (loc s)
			(eval/loc loc `(library-load ',s)))
		     (cdr clause))))

;*---------------------------------------------------------------------*/
;*    evmodule-option ...                                              */
;*---------------------------------------------------------------------*/
(define (evmodule-option clause loc)
   (match-case clause
      ((option . ?exp)
       (let ((loc (or (get-source-location clause) loc)))
	  (for-each (lambda (e) (eval/loc loc e)) exp)))
      (else
       (error/source-location "eval" "Illegal `option' clause" clause  loc))))

;*---------------------------------------------------------------------*/
;*    mark-global! ...                                                 */
;*---------------------------------------------------------------------*/
(define (mark-global! id mod tag loc)
   (let ((v (evmodule-find-global mod id)))
      (if (eval-global? v)
	  (begin
	     (eval-global-tag-set! v tag)
	     id)
	  (error/source-location "eval" "variable unbound" id  loc))))

;*---------------------------------------------------------------------*/
;*    mark-global-uninitialized! ...                                   */
;*---------------------------------------------------------------------*/
(define (mark-global-uninitialized! id mod loc)
   (mark-global! id mod 3 loc))

;*---------------------------------------------------------------------*/
;*    mark-global-readonly! ...                                        */
;*---------------------------------------------------------------------*/
(define (mark-global-readonly! id mod loc)
   (mark-global! id mod 4 loc))

;*---------------------------------------------------------------------*/
;*    bind-global! ...                                                 */
;*---------------------------------------------------------------------*/
(define (bind-global! id mod loc)
   (let ((g (make-eval-global id mod loc)))
      (evmodule-bind-global! mod id g loc)
      g))
   
;*---------------------------------------------------------------------*/
;*    evmodule-static ...                                              */
;*---------------------------------------------------------------------*/
(define (evmodule-static mod clause loc classp)
   (define (evmodule-static-clause loc s)
      (match-case s
	 ((? symbol?)
	  (unless classp
	     (let ((id (untype-ident s)))
		(bind-global! id mod loc)
		(mark-global-uninitialized! id mod loc))))
	 ((class (and ?cla (? symbol?)) . ?clauses)
	  (when classp
	     (eval-class cla #f clauses s mod)))
	 ((final-class (and ?cla (? symbol?)) . ?clauses)
	  (when classp
	     (eval-class cla #f clauses s mod)))
	 ((abstract-class (and ?cla (? symbol?)) . ?clauses)
	  (when classp
	     (eval-class cla #t clauses s mod)))
	 ((wide-class (and ?cla (? symbol?)) . ?clauses)
	  (when classp
	     (error/source-location
	      "eval"
	      "Wide classes are not supported within eval"
	      clause 
	      loc)))
	 (((or inline generic) (and (? symbol?) ?s) . ?-)
	  (unless classp
	     (let ((id (untype-ident s)))
		(eval/loc loc `(define ,id ',evmodule-uninitialized) mod)
		(mark-global-readonly! id mod loc))))
	 (((and (? symbol?) ?s) . ?-)
	  (unless classp
	     (let ((id (untype-ident s)))
		(bind-global! id mod loc)
		(mark-global-readonly! id mod loc))))
	 (else
	  (error/source-location
	   "eval" "Illegal `static' clause" clause 
	   loc))))
   (if (not (list? clause))
       (error/source-location "eval" "Illegal `static' clause" clause  loc)
       (for-each/loc loc evmodule-static-clause (cdr clause))))

;*---------------------------------------------------------------------*/
;*    evmodule-export! ...                                             */
;*---------------------------------------------------------------------*/
(define (evmodule-export! mod id m)
   (%evmodule-exports-set! mod (cons (cons id m) (%evmodule-exports mod))))

;*---------------------------------------------------------------------*/
;*    eval/loc ...                                                     */
;*---------------------------------------------------------------------*/
(define (eval/loc loc exp #!optional env)
   (let ((exp (if loc
		  (econs (car exp) (cdr exp) loc)
		  exp)))
      (eval exp env)))

;*---------------------------------------------------------------------*/
;*    evmodule-export ...                                              */
;*---------------------------------------------------------------------*/
(define (evmodule-export mod clause loc classp)
   (define (evmodule-export-clause loc s)
      (match-case s
	 ((? symbol?)
	  (unless classp
	     (let ((id (untype-ident s)))
		(bind-global! id mod loc)
		(evmodule-export! mod id mod)
		(mark-global-uninitialized! id mod loc))))
	 ((class (and ?cla (? symbol?)) . ?clauses)
	  (when classp
	     (let ((idents (eval-class cla #f clauses s mod)))
		(for-each (lambda (i) (evmodule-export! mod i mod)) idents))))
	 ((final-class (and ?cla (? symbol?)) . ?clauses)
	  (when classp
	     (let ((idents (eval-class cla #f clauses s mod)))
		(for-each (lambda (i) (evmodule-export! mod i mod)) idents))))
	 ((abstract-class (and ?cla (? symbol?)) . ?clauses)
	  (when classp
	     (let ((idents (eval-class cla #t clauses s mod)))
		(for-each (lambda (i) (evmodule-export! mod i mod)) idents))))
	 ((wide-class (and ?cla (? symbol?)) . ?clauses)
	  (when classp
	     (error/source-location
	      "eval"
	      "Wide classes are not supported within eval"
	      clause 
	      loc)))
	 (((or inline generic) (and (? symbol?) ?s) . ?-)
	  (unless classp
	     (let ((id (untype-ident s)))
		(evmodule-export! mod id mod)
		(eval/loc loc `(define ,id ',evmodule-uninitialized) mod)
		(mark-global-readonly! id mod loc))))
	 ((macro . ?-)
	  #unspecified)
	 ((syntax . ?-)
	  #unspecified)
	 ((expander ?-)
	  #unspecified)
	 (((and (? symbol?) ?s) . ?-)
	  (unless classp
	     (let ((id (untype-ident s)))
		(bind-global! id mod loc)
		(evmodule-export! mod id mod)
		(mark-global-readonly! id mod loc))))
	 (else
	  (error/source-location
	   "eval" "Illegal `export' clause" clause 
	   loc))))
   (if (not (list? clause))
       (error/source-location "eval" "Illegal `export' clause" clause  loc)
       (for-each/loc loc evmodule-export-clause (cdr clause))))

;*---------------------------------------------------------------------*/
;*    evmodule-import-binding! ...                                     */
;*---------------------------------------------------------------------*/
(define (evmodule-import-binding! to-mod to-ident from-mod from-ident loc)
   (let ((var (evmodule-find-global from-mod from-ident)))
      (if (not var)
	  (begin
	     (tprint "ERROR: " (hashtable-key-list (%evmodule-env from-mod)))
	     (error/source-location "eval"
		(string-append
		   "Cannot find imported variable from module `"
		   (symbol->string (evmodule-name to-mod))
		   "'")
		`(@ ,from-ident ,(evmodule-name from-mod))  loc))
	  (evmodule-bind-global! to-mod to-ident var loc))))

;*---------------------------------------------------------------------*/
;*    evmodule-check-unbound ...                                       */
;*    -------------------------------------------------------------    */
;*    Raise an error if a module contains un unbound variable.         */
;*---------------------------------------------------------------------*/
(define (evmodule-check-unbound mod loc)
   
   (define (unbound-error v)
      (error/source-location
	 (evmodule-name mod)
	 "Unbound variable" (eval-global-name v)  (or (eval-global-loc v) loc)))
   
   (let ((l '()))
      
      (define (global-check-unbound k g)
	 (unless (evalias? g)
	    (let ((tag (eval-global-tag g)))
	       (when (and (eq? (eval-global-module g) mod)
			  (or (=fx tag 3) (=fx tag 4)))
		  (set! l (cons g l))))))
      
      (hashtable-for-each (%evmodule-env mod) global-check-unbound)
      (when (pair? l)
	 (for-each (lambda (v)
		      (with-handler
			 (lambda (e)
			    (error-notify e)
			    (newline (current-error-port))
			    #f)
			 (unbound-error v)))
	    l)
	 (let ((len (length l)))
	    (error/source-location
	       (evmodule-name mod)
	       (format "~a unbound variable~a" len (if (> len 1) "s" ""))
	       (format "~l" (map eval-global-name l))  #f)))))
	  
;*---------------------------------------------------------------------*/
;*    evmodule-load ...                                                */
;*---------------------------------------------------------------------*/
(define (evmodule-load mod ident paths loc)
   
   (define (user-load-module)
      (let ((proc (bigloo-load-module)))
	 (when (procedure? proc)
	    (cond
	       ((correct-arity? proc 2)
		proc)
	       ((correct-arity? proc 1)
		(lambda (path _) (proc path)))
	       (else
		(error "evmodule-load"
		   "incorect user module loader" proc))))))

   (with-trace 'module5 "evmodule-load"
      (trace-item "ident=" ident)

      (let ((load (or (user-load-module) evmodule-loadq)))
	 (for-each (lambda (p) (load p mod)) paths))
   
      (let ((m (eval-find-module ident)))
	 (if (evmodule? m)
	     (begin
		(evmodule-check-unbound m loc)
		m)
	     (error/source-location "eval"
		(format "~a:cannot find module \"~a\""
		   (evmodule-name mod) ident)
		(if (pair? (cdr paths))
		    paths
		    (car paths))  loc)))))

;*---------------------------------------------------------------------*/
;*    *loading-list* ...                                               */
;*---------------------------------------------------------------------*/
(define *loading-list* '())

;*---------------------------------------------------------------------*/
;*    evmodule-loadq ...                                               */
;*---------------------------------------------------------------------*/
(define (evmodule-loadq file mod)
   (let* ((path (file-name-unix-canonicalize file))
	  (cv (make-condition-variable (gensym 'loadq)))
	  (cell (cons path cv)))
      (let loop ()
	 (synchronize *loadq-mutex*
	    (let ((c (assoc path *loading-list*)))
	       ;; is the path currently being loaded
	       (if (pair? c)
		   ;; yes it is
		   (begin
		      ;; wait for the load to complete
		      (condition-variable-wait! (cdr c) *loadq-mutex*)
		      (loop))
		   ;; not it is not
		   (set! *loading-list* (cons cell *loading-list*))))))
      (unwind-protect
	 (loadq path)
	 (synchronize *loadq-mutex*
	    (set! *loading-list* (remq! cell *loading-list*))
	    (condition-variable-signal! cv)))))

;*---------------------------------------------------------------------*/
;*    evmodule-import! ...                                             */
;*---------------------------------------------------------------------*/
(define (evmodule-import! mod ident path set abase loc)
   
   (define (import-error mod msg obj)
      (error/source-location (format "eval:~a" (evmodule-name mod)) msg obj  loc))
   
   (define (import-module mod2)
      ;; bind imported the macros
      (let ((t (%evmodule-macros mod)))
	 (hashtable-for-each (%evmodule-macros mod2)
			     (lambda (k v)
				(hashtable-put! t k v))))
      ;; bind variables
      (for-each (lambda (b)
		   (when (or (null? set) (memq (car b) set))
		      (evmodule-import-binding! mod (car b) mod2 (car b) loc)))
		(%evmodule-exports mod2)))

   (define (load-module)
      (unwind-protect
	 (import-module (evmodule-load mod ident path loc))
	 ($eval-module-set! mod)))
   
   (let ((mod2 (eval-find-module ident)))
      (cond
	 ((evmodule? mod2)
	  (import-module mod2))
	 ((not (pair? path))
	  (import-error mod
	   (format "Cannot find imported module in base \"~a\"" abase)
	   ident))
	 (else
	  (if (>fx (bigloo-debug-module) 0)
	      (%with-trace 'module ident
		 (lambda ()
		    (trace-item "path=" path)
		    (load-module)))
	      (load-module))))))

;*---------------------------------------------------------------------*/
;*    location-dir ...                                                 */
;*---------------------------------------------------------------------*/
(define (location-dir loc)
   (match-case loc
      ((at ?fname . ?-) (dirname fname))
      (else #f)))

;*---------------------------------------------------------------------*/
;*    evmodule-import ...                                              */
;*---------------------------------------------------------------------*/
(define (evmodule-import mod clause loc)
   
   (define (import-error arg)
      (error/source-location "eval" "Illegal `import' clause" arg  loc))
   
   (define (find-module-files clause)
      (cond
	 ((null? clause) '())
	 ((string? (car clause)) clause)
	 (else (find-module-files (cdr clause)))))

   (define (find-module-imports clause)
      (let ((l (find-tail symbol? clause)))
	 (let loop ((lst clause)
		    (res '()))
	    (if (eq? lst l)
		res
		(if (alias-pair? (car lst))
		    (loop (cdr lst) (cons (cadr (car lst)) res))
		    (loop (cdr lst) (cons (car lst) res)))))))

   (define (find-module-aliases clause)
      (let ((l (find-tail symbol? clause)))
	 (let loop ((lst clause)
		    (res '()))
	    (if (eq? lst l)
		res
		(if (alias-pair? (car lst))
		    (loop (cdr lst) (cons (car lst) res))
		    (loop (cdr lst) res))))))

   (define (import-clause s)
      (let ((loc (or (get-source-location s) loc))
	    (abase (location-dir loc)))
	 (cond
	    ((symbol? s)
	     (let ((path ((bigloo-module-resolver) s '() abase)))
		(evmodule-import! mod s path '() abase loc)))
	    ((or (not (pair? s))
		 (not (list? s))
		 (not (or (symbol? (car s)) (alias-pair? (car s)))))
	     (import-error s))
	    (else
	     (let ((files (find-module-files s))
		   (imod (find symbol? s))
		   (imports (find-module-imports s))
		   (aliases (find-module-aliases s))
		   (dir (or (location-dir loc) (pwd))))
		(let ((path ((bigloo-module-resolver) imod files dir)))
		   (for-each (lambda (ap)
				(bind-alias! mod imod
				   (car ap)
				   (cadr ap)
				   (or (get-source-location ap) loc)))
		      aliases)
		   (evmodule-import! mod imod path imports abase loc)))))))
   
   (if (not (list? clause))
       (import-error clause)
       (for-each import-clause (cdr clause))))

;*---------------------------------------------------------------------*/
;*    bind-alias! ...                                                  */
;*---------------------------------------------------------------------*/
(define (bind-alias! mod imodname alias orig loc)
   (let ((a (make-eval-global alias imodname loc)))
      (eval-global-tag-set! a 6)
      (set-eval-global-value! a orig)
      (evmodule-bind-global! mod alias a loc)))

;*---------------------------------------------------------------------*/
;*    alias-pair? ...                                                  */
;*---------------------------------------------------------------------*/
(define (alias-pair? v)
   (match-case v
      (((? symbol?) (? symbol?)) #t)
      (else #f)))
   
;*---------------------------------------------------------------------*/
;*    evmodule-from! ...                                               */
;*---------------------------------------------------------------------*/
(define (evmodule-from! mod ident path set loc)
   (define (from-error msg obj)
      (error/source-location "eval" msg obj  loc))
   (define (from-module mod2)
      (let* ((ex (if (pair? set)
		     (filter (lambda (b) (memq (car b) set))
			(%evmodule-exports mod2))
		     (%evmodule-exports mod2)))
	     (nx (append ex (%evmodule-exports mod))))
	 (for-each (lambda (b)
		      (bind-alias! mod mod2 (car b) (car b) loc))
	    ex)
	 (%evmodule-exports-set! mod nx)))
   (let ((mod2 (eval-find-module ident)))
      (cond
	 ((evmodule? mod2)
	  (from-module mod2))
	 ((not (pair? path))
	  (from-error "Cannot find module" ident))
	 (else
	  (when (>fx (bigloo-debug-module) 0)
	     (fprint (current-error-port)
		     "*** loading module `" ident "' [" path "]..."))
	  (unwind-protect
	     (from-module (evmodule-load mod ident path loc))
	     ($eval-module-set! mod))))))

;*---------------------------------------------------------------------*/
;*    evmodule-from ...                                                */
;*---------------------------------------------------------------------*/
(define (evmodule-from mod clause loc)
   
   (define (from-error arg)
      (error/source-location "eval" "Illegal `from' clause" arg  loc))
   
   (define (from-clause s)
      (let ((loc (or (get-source-location s) loc))
	    (abase (location-dir loc)))
	 (cond
	    ((symbol? s)
	     (let ((path ((bigloo-module-resolver) s '() abase)))
		(evmodule-from! mod s path '() loc)))
	    ((or (not (pair? s)) (not (list? s)) (not (symbol? (car s))))
	     (from-error s))
	    (else
	     (let ((path ((bigloo-module-resolver) (car s) (cdr s) (pwd))))
		(evmodule-from! mod (car s) path '() loc))))))
   
   (if (not (list? clause))
       (from-error clause)
       (for-each from-clause (cdr clause))))

;*---------------------------------------------------------------------*/
;*    evmodule-include ...                                             */
;*---------------------------------------------------------------------*/
(define (evmodule-include mod clauses loc)

   (define (evmodule-include-file! file path)
      (let ((ffile (find-file/path file path)))
	 (if (string? ffile)
	     (call-with-input-file ffile
		(lambda (p)
		   (let ((e0 (read p)))
		      (if (and (pair? e0) (eq? (car e0) 'directives))
			  (values (cdr e0) (port->list read p))
			  (values '() (cons e0 (port->list read p)))))))
	     (error/source-location "eval"
			      (format "Cannot find include file ~s" file)
			      path  loc))))
   
   (define (evmodule-include-files! files path)
      (let loop ((files files)
		 (iclauses '())
		 (iexprs '()))
	 (if (null? files)
	     (values iclauses iexprs)
	     (bind-values (ic ie)
		(evmodule-include-file! (car files) path)
		(loop (cdr files) (append iclauses ic) (append iexprs ie))))))
   
   (let ((path (if (string? (%evmodule-path mod))
		   (cons (dirname (%evmodule-path mod)) *load-path*)
		   *load-path*)))
      (let loop ((clauses clauses)
		 (iclauses '())
		 (iexprs '()))
	 (cond
	    ((null? clauses)
	     (values iclauses iexprs))
	    ((not (pair? (car clauses)))
	     (error/source-location "eval" "Illegal module clause" (car clauses)  loc))
	    ((eq? (caar clauses) 'include)
	     (bind-values (ic ie)
		(evmodule-include-files! (cdar clauses) path)
		(bind-values (ic2 ie2)
		   (evmodule-include mod ic loc)
		   (loop (cdr clauses)
			 (append iclauses ic2)
			 (append iexprs ie2 ie)))))
	    (else
	     (loop (cdr clauses)
		   (append iclauses (list (car clauses)))
		   iexprs))))))

;*---------------------------------------------------------------------*/
;*    evmodule-step1 ...                                               */
;*---------------------------------------------------------------------*/
(define (evmodule-step1 mod clauses loc)
   (for-each (lambda (clause)
		($eval-module-set! mod)
		(let ((loc (or (get-source-location clause) loc)))
		   (case (car clause)
		      ((library)
		       (evmodule-library clause loc))
		      ((static)
		       (evmodule-static mod clause loc #f))
		      ((export)
		       (evmodule-export mod clause loc #f))
		      ((load)
		       (evmodule-import mod clause loc))
		      ((option)
		       (evmodule-option clause loc)))))
      clauses))

;*---------------------------------------------------------------------*/
;*    evmodule-step2 ...                                               */
;*---------------------------------------------------------------------*/
(define (evmodule-step2 mod clauses loc)
   (for-each (lambda (clause)
		($eval-module-set! mod)
		(let ((loc (or (get-source-location clause) loc)))
		   (case (car clause)
		      ((import use with)
		       (evmodule-import mod clause loc))
		      ((from)
		       (evmodule-from mod clause loc)))))
	     clauses))

;*---------------------------------------------------------------------*/
;*    evmodule-step3 ...                                               */
;*---------------------------------------------------------------------*/
(define (evmodule-step3 mod clauses loc)
   (for-each (lambda (clause)
		($eval-module-set! mod)
		(let ((loc (or (get-source-location clause) loc)))
		   (case (car clause)
		      ((static)
		       (evmodule-static mod clause loc #t))
		      ((export)
		       (evmodule-export mod clause loc #t)))))
	     clauses))

;*---------------------------------------------------------------------*/
;*    evmodule-cond-expand ...                                         */
;*---------------------------------------------------------------------*/
(define (evmodule-cond-expand mod clauses loc)
   
   (define (evmodule-cond-expand-clause c0)
      (let loop ((c c0))
	 (cond
	    ((not (and (pair? c) (list? c) (symbol? (car c))))
	     (let ((loc (or (get-source-location c) loc)))
		(error/source-location "eval" "Illegal module clause" c0  loc)))
	    ((eq? (car c) 'cond-expand)
	     (let ((nc (expand-once c)))
		(cond
		   ((pair? nc)
		    (if (eq? (car nc) 'begin)
			(append-map loop (cdr nc))
			(loop nc)))
		   ((eq? nc #unspecified)
		    '())
		   (else
		    (list nc)))))
	    (else
	     (list c)))))
   
   (append-map evmodule-cond-expand-clause clauses))

;*---------------------------------------------------------------------*/
;*    evmodule-module5 ...                                             */
;*---------------------------------------------------------------------*/
(define (evmodule-module5 evmod expr path loc)
   
   (define (eval/module body evmod)
      (with-trace 'module5 "eval/module"
	 (trace-item "evmod=" (%evmodule-id evmod))
	 (let ((old (eval-module)))
	    (unwind-protect
	       (begin
		  (eval-module-set! evmod)
		  (for-each (lambda (e)
			       (trace-item "eval " e)
			       (eval e))
		     body))
	       (eval-module-set! old)))))
   
   (define (module5-option mod x)
      (for-each eval (cdr x)))

   (define (module5->evmodule! mod loc)
      (with-trace 'module5 "module5->evmodule"
	 (with-access::BglModule mod (id path body heap)
	    (trace-item "id=" id)
	    (trace-item "path=" path)
	    (let ((evm (eval-find-module id)))
	       (trace-item "evm=" (typeof evm))
	       (if (evmodule? evm)
		   evm
		   (begin
                      (cond
                         ((and (string? heap) (module5-find-lib-by-heap heap))
                          =>
                          (lambda (lib)
                             (module5-parse `((module ,(gensym (%evmodule-id evmod)) (library ,lib)))
                                path :lib-path (list (dirname heap)))
                             (eval/loc loc `(library-load ',lib))))
                         ((file-exists? path)
                          (evmodule-loadq path #unspecified)
                          (let ((evm (eval-find-module id)))
                             (if (not evm)
                                 (error/source-location id
                                    "Eval did not produce a legal module" path loc)
                                 (begin
                                    (%evmodule-mod-set! evm mod)
                                    (module5-expand-and-resolve! mod (lambda (xenv mod) xenv))
                                    (module5-imports! mod loc evm)))))
                         (else
                          (error/source-location id
                             "Cannot find module source" path loc)))))))))
   
   (define (module5-inits! mod::BglModule loc)
      (with-trace 'module5 "module5-inits!"
	 (with-access::BglModule mod (id inits)
	    (trace-item "id=" id)
	    (for-each (lambda (i) (module5->evmodule! i loc)) inits))))

   (define (eval-find-module5 mid loc)
      (let ((mod5 (module5-find-module-by-id mid)))
         (when (isa? mod5 BglModule)
            (module5->evmodule! mod5 loc)
            #t)))
         
   (define (module5-imports! mod::BglModule loc evmod)
      (with-trace 'module5 "module5-imports!"
	 (with-access::BglModule mod (id imports)
	    (hashtable-for-each imports
	       (lambda (key decl)
		  (with-access::Decl decl (def alias id (imod mod))
		     (with-access::BglModule imod ((mid id))
			(let ((ievmod (eval-find-module mid)))
			   (cond
                              ((evmodule? ievmod)
			       (let ((var (evmodule-find-global ievmod id)))
				  (trace-item "import alias=" alias " id=" id " mid=" mid " " (hashtable-key-list (%evmodule-env ievmod)))
				  (if var
				      (evmodule-bind-global! evmod alias var loc)
				      (error/source-location "eval"
					 "Cannot find variable" id  loc))))
                              ((eval-find-module5 mid loc)
                               #unspecified)
                              (else
			       (error/source-location "eval" "Cannot find module5" mid  loc)))))))))))


   (with-trace 'module5 "evmodule-module5"
      (trace-item "path=" path)
      (trace-item "expr=" expr)
      (let* ((path (match-case loc
		      ((at ?file ?-) file)
		      (else (make-file-name (pwd) "__dummy__.bgl"))))
	     (mod (or (module5-find-module-by-path path)
		      (module5-parse expr path
			 :plugins `((option ,module5-option))
			 :lib-path (module5-lib-path)
			 :cache-dir #f))))
	 (%evmodule-mod-set! evmod mod)
	 (module5-expand-and-resolve! mod (lambda (xenv mod) xenv))
	 (module5-inits! mod loc)
	 (module5-imports! mod loc evmod)
	 (with-access::BglModule mod (body main classes id)
	    (for-each (lambda (ci)
			 (match-case (class-info-registration ci)
			    ((?register (quote ?name) ?module
				?super ?hash
				?creator ?allocator ?ctor ?nil
				?shrink ?props ?virtual)
                             (when (eq? (class-info-mod ci) mod)
                                (eval/module
                                   (list `(define ,(class-info-id ci)
                                             ,(eval-register-class name module
                                                 (when super (find-class super))
                                                 hash ctor
                                                 (append (class-info-properties ci)
                                                    (class-info-vproperties ci)))))
                                   evmod)))
			    (?x
			     (error "patch-calss-eval-registration" "bad form" x))))
	       (sort (lambda (k1 k2)
			(<=fx (class-info-depth k1) (class-info-depth k2)))
		  (hashtable->list classes)))
	    (eval/module body evmod)
	    (when main
	       (eval/module (list `(,main (command-line))) evmod))))))

;*---------------------------------------------------------------------*/
;*    evmodule-module4 ...                                             */
;*---------------------------------------------------------------------*/
(define (evmodule-module4 mod clauses loc)
   ;; check the syntax and resolve the cond-expand clauses
   (let ((mclauses (evmodule-cond-expand mod clauses loc)))
      (bind-values (iclauses iexprs)
	 (evmodule-include mod mclauses loc)
	 ;; Step1: evaluate export clauses (and static for coherency).
	 ;; During that step, classes are not evaluated.
	 ;; Also process include directives clauses.
	 (evmodule-step1 mod iclauses loc)
	 ;; Step2: evaluate import and from clauses.
	 (evmodule-step2 mod iclauses loc)
	 ;; step3: evaluate classes and build the module body (with includes).
	 (evmodule-step3 mod iclauses loc)
	 ;; returns the include expressions
	 `(begin ,@iexprs))))

;*---------------------------------------------------------------------*/
;*    evmodule5 ...                                                    */
;*    -------------------------------------------------------------    */
;*    Evaluate a module5 form                                          */
;*---------------------------------------------------------------------*/
(define (evmodule5 exp body loc)
   (let* ((loc (or (get-source-location exp) loc))
	  (hdl (bigloo-module-extension-handler)))
      (match-case exp
	 ((module (and (? symbol?) ?name) . ?clauses)
	  (if (not (list? clauses))
	      (error/source-location "eval"
		 "Illegal module clauses" clauses loc)
	      (let* ((path (or (evcompile-loc-filename loc) "."))
		     (evmod (make-evmodule name path loc)))
		 (when (procedure? hdl)
		    (evmodule-extension-set! evmod (hdl exp)))
		 (unwind-protect
		    (evmodule-module5 evmod (cons exp body) path loc)
		    ($eval-module-set! evmod)))))
	 (else
	  (error/source-location "eval" "Illegal module expression" exp  loc)))))

;*---------------------------------------------------------------------*/
;*    evmodule ...                                                     */
;*    -------------------------------------------------------------    */
;*    Evaluate a module form                                           */
;*---------------------------------------------------------------------*/
(define (evmodule exp loc)
   (let* ((loc (or (get-source-location exp) loc))
	  (hdl (bigloo-module-extension-handler)))
      (match-case exp
	 ((module (and (? symbol?) ?name) :version 5 . ?clauses)
	  (error "evmodule" "should not be here" exp))
	 ((module (and (? symbol?) ?name) . ?clauses)
	  (if (not (list? clauses))
	      (error/source-location "eval"
		 "Illegal module clauses" clauses loc)
	      (let* ((path (or (evcompile-loc-filename loc) "."))
		     (mod (make-evmodule name path loc)))
		 (module-load-access-file (dirname path))
		 (when (procedure? hdl)
		    (evmodule-extension-set! mod (hdl exp)))
		 (unwind-protect
		    (evmodule-module4 mod clauses loc)
		    ($eval-module-set! mod)))))
	 (else
	  (error/source-location "eval" "Illegal module expression" exp  loc)))))

;*---------------------------------------------------------------------*/
;*    evcompile-loc-filename ...                                       */
;*---------------------------------------------------------------------*/
(define (evcompile-loc-filename loc)
   (match-case loc
      ((at ?fname ?loc) fname)
      (else #f)))

;*---------------------------------------------------------------------*/
;*    evmodule-comp! ...                                               */
;*---------------------------------------------------------------------*/
(define (evmodule-comp! id path loc . exports)
   (let ((mod (make-evmodule id path loc)))
      (for-each (lambda (g)
		   (let ((id (eval-global-name g))
			 (val (eval-global-value g)))
		      (when (class? val)
			 (eval-expand-instantiate val)
			 (eval-expand-duplicate val)
			 (eval-expand-with-access val))
		      (evmodule-export! mod id g)
		      (evmodule-bind-global! mod id g loc)))
	 exports)
      #f))

;*---------------------------------------------------------------------*/
;*    evmodule-static-class ...                                        */
;*---------------------------------------------------------------------*/
(define (evmodule-static-class x)
   (let* ((mod (eval-module))
	  (rest (cdr x))
	  (clause (case (car x)
		     ((define-class)
		      (evepairify `(static (class ,@rest)) x))
		     ((define-final-class)
		      (evepairify `(static (final-class ,@rest)) x))
		     ((define-abstract-class)
		      (evepairify `(static (abstract-class ,@rest)) x)))))
      (evmodule-static mod clause (get-source-location x) #t)))

;*---------------------------------------------------------------------*/
;*    define-class-expander ...                                        */
;*---------------------------------------------------------------------*/
(define (define-class-expander x e)
   (if *module5-env*
       (module5-define-class-expander *module5-env* x e)
       (module4-define-class-expander x e)))

;*---------------------------------------------------------------------*/
;*    module5-define-class-expander ...                                */
;*---------------------------------------------------------------------*/
(define (module5-define-class-expander env x e)
   (hashtable-put! env (symbol->string! (untype-ident (cadr x))) (cons x #f))
   (module4-define-class-expander x e))
   
;*---------------------------------------------------------------------*/
;*    module4-define-class-expander ...                                */
;*---------------------------------------------------------------------*/
(define (module4-define-class-expander x e)
   (e (evmodule-static-class x) e))

;*---------------------------------------------------------------------*/
;*    call-with-eval-module ...                                        */
;*---------------------------------------------------------------------*/
(define (call-with-eval-module newm proc)
   (let ((oldm (eval-module)))
      (eval-module-set! newm)
      (unwind-protect
	 (proc)
	 (eval-module-set! oldm))))
