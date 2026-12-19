;*=====================================================================*/
;*    .../prgm/project/bigloo/5.0.x/comptime/BackEnd/c_proto.scm       */
;*    -------------------------------------------------------------    */
;*    Author      :  Manuel Serrano                                    */
;*    Creation    :  Tue Jul  2 09:57:04 1996                          */
;*    Last change :  Sat Dec 19 15:15:21 2026 (serrano)                */
;*    Copyright   :  1996-2026 Manuel Serrano, see LICENSE file        */
;*    -------------------------------------------------------------    */
;*    The emission of prototypes                                       */
;*=====================================================================*/

;*---------------------------------------------------------------------*/
;*    The module                                                       */
;*---------------------------------------------------------------------*/
(module backend_c_prototype
   (include "Tvector/tvector.sch"
	    "Tools/fprint.sch")
   (import  tools_error
	    tools_shape
	    engine_param
	    module_module
	    type_type
	    type_cache
	    type_tools
	    type_env
            type_array
	    object_class
	    object_slots
	    ast_var
	    ast_node
	    ast_env
	    ast_ident
	    ast_pragma
	    tvector_tvector
	    tvector_cnst
	    cnst_alloc
	    cgen_cop
	    backend_c_emit
	    backend_cplib
	    cgen_emit-cop
	    cnst_node) 
   (export  (require-prototype?::bool ::global)
	    (emit-prototypes)
	    (emit-cnsts)
	    (emit-cnsts-bindings)
	    (emit-class-types ::pair-nil ::output-port)
            (emit-array-types ::pair-nil ::output-port)))

;*---------------------------------------------------------------------*/
;*    require-prototype? ...                                           */
;*---------------------------------------------------------------------*/
(define (require-prototype? global)
   (and (or (eq? (global-module global) *module*)
	    (not (eq? (global-import global) 'static)))
	(or (and (eq? (global-module global) *module*)
		 (or (eq? (global-import global) 'export)
		     (>fx (global-occurrence global) 0)
		     (eq? (global-removable global) 'never)))
	    (and (global-imported? global)
		 (or (>fx (global-occurrence global) 0)
		     (eq? (global-removable global) 'never))))))

;*---------------------------------------------------------------------*/
;*    emit-prototypes ...                                              */
;*---------------------------------------------------------------------*/
(define (emit-prototypes)
   ;; set the proper name for bigloo-initialized! that is used
   ;; when a main is produced
   (let ((init (find-global (get-genv) 'bigloo-initialized! '__param)))
      (when init (set-variable-name! init)))
   ;; first, we print the prototype of non procedures
   (for-each-global! (get-genv)
      (lambda (global)
	 (when (and (require-prototype? global)
		    (not (scnst? (global-value global))))
	    (emit-prototype (global-value global) global))))
   ;; cnst-table never appears explicitly but it is used
   ;; by a bunch of C macros (this variable cannot appears because
   ;; it has a strange name).
   (let ((cnst-init (get-cnst-table)))
      (emit-prototype (global-value cnst-init) cnst-init))
   ;; emit the static pragmas
   (let ((pragmas (get-static-pragmas)))
      (when (pair? pragmas)
	 (for-each (lambda (p::pragma)
		      (emit-cop (instantiate::cpragma
				   (type *_*)
				   (format (pragma-format p))
				   (args (pragma-expr* p))
				   (loc (pragma-loc p)))))
	    pragmas)
	 (newline *c-port*)))
   ;; emit the type declarations for the typed vectors
   (emit-tvector-types *c-port*)
   ;; we are done now for prototypes.
   (newline *c-port*))

;*---------------------------------------------------------------------*/
;*    *constant-bindings* ...                                          */
;*---------------------------------------------------------------------*/
(define *constant-bindings* '())

;*---------------------------------------------------------------------*/
;*    add-constant-binding! ...                                        */
;*---------------------------------------------------------------------*/
(define (add-constant-binding! binder var tmp)
   (set! *constant-bindings*
      (cons (format "~a(~a, ~a);" binder var tmp) *constant-bindings*)))

;*---------------------------------------------------------------------*/
;*    emit-cnsts ...                                                   */
;*---------------------------------------------------------------------*/
(define (emit-cnsts)
   (for-each-global! (get-genv)
    (lambda (global)
       (if (and (require-prototype? global)
		(scnst? (global-value global)))
	   (emit-cnst (global-value global) global))))
   (newline *c-port*))

;*---------------------------------------------------------------------*/
;*    emit-cnsts-bindings ...                                          */
;*---------------------------------------------------------------------*/
(define (emit-cnsts-bindings)
   (display "/* contant bindings */\n" *c-port*)
   (fprintf *c-port* "static void bgl_constant_bindings() {\n~(\n)\n}\n\n"
      *constant-bindings*)
   #unspecified)

;*---------------------------------------------------------------------*/
;*    emit-prototype ...                                               */
;*---------------------------------------------------------------------*/
(define-generic (emit-prototype value::value variable::variable))

;*---------------------------------------------------------------------*/
;*    emit-prototype ::svar ...                                        */
;*---------------------------------------------------------------------*/
(define-method (emit-prototype value::svar variable)
   (emit-prototype/svar/scnst value variable))

;*---------------------------------------------------------------------*/
;*    emit-prototype ::scnst ...                                       */
;*---------------------------------------------------------------------*/
(define-method (emit-prototype value::scnst variable)
   (emit-prototype/svar/scnst value variable))

;*---------------------------------------------------------------------*/
;*    emit-prototype/svar/scnst ...                                    */
;*---------------------------------------------------------------------*/
(define (emit-prototype/svar/scnst value variable)
   (with-access::variable variable (type id name pragma)
      
      (set-variable-name! variable)
      (cond
	 ((eq? (global-import variable) 'static)
	  (fprint *c-port*
	     (if (memq 'thread-local (global-pragma variable))
		 "static BGL_THREAD_DECL"
		 "static")
	     #\space
	     (make-typed-declaration type name)
	     (type-null-value type)))
	 ((eq? (global-import variable) 'export)
	  (fprint *c-port*
	     (if (memq 'thread-local (global-pragma variable))
		 "BGL_THREAD_DECL "
		 "BGL_EXPORTED_DEF ")
	     (make-typed-declaration type name)
	     (type-null-value type)))
	 (else
	  (fprint *c-port*
	     (get-c-scope variable)
	     #\space
	     (make-typed-declaration type name)
	     ";")))))

;*---------------------------------------------------------------------*/
;*    type-null-value ...                                              */
;*---------------------------------------------------------------------*/
(define (type-null-value t::type)
   
   (define (obj-null-value t)
      (with-access::type t (null)
	 (if (isa? null global)
	     (string-append " = " (variable-name null) ";")
	     " = BUNSPEC;")))

   (define (array-null-value t)
      (with-access::type t (null)
	 (if (isa? null global)
	     (string-append " = " (variable-name null) ";")
	     " = 0L;")))

   (define (foreign-null-value t::type)
      (with-access::type t (null)
	 (if (isa? null global)
	     (string-append " = " (variable-name null) ";")
	     ";")))

   (cond
      ((isa? t tarray) (array-null-value t))
      ((sub-type? t *obj*) (obj-null-value t))
      (else (foreign-null-value t))))

;*---------------------------------------------------------------------*/
;*    emit-prototype ::sfun ...                                        */
;*---------------------------------------------------------------------*/
(define-method (emit-prototype value::sfun variable)
   (with-access::variable variable (type id name)
      (set-variable-name! variable)
      (fprint *c-port*
	 (get-c-scope variable)
	 #\space
	 (make-typed-declaration
	    type
	    (string-append
	       name
	       (let ((args (sfun-args value)))
		  (if (and (pair? args) (type? (car args)))
		      (emit-prototype-formal-types args)
		      (emit-prototype-formals args)))))
	 ";")))

;*---------------------------------------------------------------------*/
;*    emit-prototype-formal-types ...                                  */
;*---------------------------------------------------------------------*/
(define (emit-prototype-formal-types types)
   (if (null? types)
       "(void)"
       (string-append
	"("
	(let loop ((types types))
	   (if (null? (cdr types))
	       (string-append (type-name-sans-$ (car types)) ")")
	       (string-append
		(type-name-sans-$ (car types)) ", "
		(loop (cdr types))))))))

;*---------------------------------------------------------------------*/
;*    emit-prototype-formals ...                                       */
;*---------------------------------------------------------------------*/
(define (emit-prototype-formals args)
   (if (null? args)
       "(void)"
       (string-append
	  "("
	  (let loop ((args args))
	     (if (null? (cdr args))
		 (with-access::local (car args) (type)
		    (string-append (type-name-sans-$ type) ")"))
		 (with-access::local (car args) (type)
		    (string-append (type-name-sans-$ type) ", "
				   (loop (cdr args)))))))))

;*---------------------------------------------------------------------*/
;*    emit-prototype ::cfun ...                                        */
;*---------------------------------------------------------------------*/
(define-method (emit-prototype value::cfun variable)
   (unless (cfun-macro? value)
      (with-access::global variable (id type name library)
	 (let* ((arity (cfun-arity value))
		(targs (cfun-args-type value)))
	    (fprint *c-port*
	       (if library "BGL_IMPORT " "extern ")
	       (make-typed-declaration
		  type
		  (string-append
		     name
		     "("
		     (cond
			((null? targs) "void)")
			((<=fx arity -1)
			 (string-append (type-name-sans-$ (car targs))
			    ", ...)"))
			(else
			 (let loop ((targs targs))
			    (if (null? (cdr targs))
				(if (<fx arity 0)
				    "...)"
				    (string-append
				       (type-name-sans-$ (car targs))
				       ")"))
				(string-append
				   (type-name-sans-$ (car targs)) ", "
				   (loop (cdr targs)))))))))
	       ";")))))

;*---------------------------------------------------------------------*/
;*    emit-prototype ::cvar ...                                        */
;*---------------------------------------------------------------------*/
(define-method (emit-prototype value::cvar variable)
   (if (not (cvar-macro? value))
       (with-access::global variable (type name library)
	  (fprint *c-port*
		  (if library "BGL_IMPORT " "extern ")
		  (make-typed-declaration type name) #\;))))

;*---------------------------------------------------------------------*/
;*    emit-cnst ...                                                    */
;*---------------------------------------------------------------------*/
(define (emit-cnst value::scnst variable::global)
   (with-access::scnst value (class node)
      (case class
	 ((sstring)
	  (emit-cnst-string node variable))
	 ((sreal)
	  (emit-cnst-real node variable))
	 ((selong)
	  (emit-cnst-elong node variable))
	 ((sllong)
	  (emit-cnst-llong node variable))
	 ((sint32)
	  (emit-cnst-int32 node variable))
	 ((suint32)
	  (emit-cnst-uint32 node variable))
	 ((sint64)
	  (emit-cnst-int64 node variable))
	 ((suint64)
	  (emit-cnst-uint64 node variable))
	 ((sfun)
	  (emit-cnst-sfun node variable))
	 ((sgfun)
	  (emit-cnst-sgfun node variable))
	 ((selfun)
	  (emit-cnst-selfun node variable))
	 ((slfun)
	  (emit-cnst-slfun node variable))
	 ((stvector)
	  (emit-cnst-stvector node variable))
	 (else
	  (internal-error "backend:emit-cnst"
	     (format "Unknown cnst class \"~a\"" class)
	     (shape node))))))

;*---------------------------------------------------------------------*/
;*    emit-cnst-string ...                                             */
;*---------------------------------------------------------------------*/
(define (emit-cnst-string ostr global)
   (set-variable-name! global)
   (if (and (> (string-length ostr) *max-c-token-length*)
            *c-split-string*)
       ;; weak C compiler (e.g., VisualC++) ...
       (let ((aux (id->name (gensym (global-name global)))))
	  (add-constant-binding! "BGL_BIND_STRING" (global-name global) aux)
	  (fprint *c-port*
	     "BGL_DEFINE_STRING_START("
	     (global-name global)
	     ", "
	     aux
	     ", "
	     (string-length ostr)
	     "), ")
	  (display "{" *c-port*)
	  (let ((rlen (string-length ostr)))
	     (let laap ((i 0))
		(if (=fx i rlen)
		    (fprint *c-port*
		       "0 } \n"
		       "BGL_DEFINE_STRING_STOP("
		       (global-name global)
		       ", "
		       aux
		       ");")
		    (begin
		       (display (char->integer (string-ref ostr i)) *c-port*)
		       (display "," *c-port*)
		       (laap (+fx i 1)))))))
       (let ((str (string-for-read ostr))
	     (aux (id->name (gensym (global-name global)))))
	  (add-constant-binding! "BGL_BIND_STRING" (global-name global) aux)
	  ;; regular C compilers
	  (fprin *c-port*
	     "BGL_DEFINE_STRING("
	     (global-name global)
	     ", "
	     aux
	     ", \"")
	  (let loop ((read 0)
		     (rlen (string-length str)))
	     (cond
		((<=fx rlen *max-c-token-length*)
		 (display (untrigraph (substring str read (+fx read rlen)))
		    *c-port*)
		 (fprint *c-port* "\", " (string-length ostr) " );"))
		(else
		 (let laap ((offset (+fx read *max-c-token-length*)))
		    (cond
		       ((>=fx (+fx read 3) offset)
			(internal-error "emit-cnst-string"
			   "Can't emit string" ostr))
		       ((char=? (string-ref str (-fx offset 1)) #\\)
			(laap (-fx offset 1)))
		       ((and (char=? (string-ref str (-fx offset 2)) #\\)
			     (char-numeric? (string-ref str (-fx offset 1))))
			(laap (-fx offset 2)))
		       ((and (char=? (string-ref str (-fx offset 3)) #\\)
			     (char-numeric? (string-ref str (-fx offset 2)))
			     (char-numeric? (string-ref str (-fx offset 1))))
			(laap (-fx offset 3)))
		       (else
			(fprin *c-port* (substring str read offset)
			   "\"\n\"")
			(loop offset
			   (-fx rlen (-fx offset read))))))))))))

;*---------------------------------------------------------------------*/
;*    emit-cnst-real ...                                               */
;*---------------------------------------------------------------------*/
(define (emit-cnst-real real global)
   (set-variable-name! global)
   (cond
      ((nanfl? real)
       (fprint *c-port* "#define " (global-name global) " bigloo_nan"))
      ((and (infinitefl? real) (>fl real 0.0))
       (fprint *c-port* "#define " (global-name global) " bigloo_infinity"))
      ((infinitefl? real)
       (fprint *c-port* "#define " (global-name global) " bigloo_minfinity"))
      (else
       (let ((tmp (id->name (gensym (global-name global)))))
	  (add-constant-binding! "BGL_BIND_REAL" (global-name global) tmp)
	  (fprint *c-port* "BGL_DEFINE_REAL("
	     (global-name global) ", " tmp ", " real ");")))))

;*---------------------------------------------------------------------*/
;*    emit-cnst-elong ...                                              */
;*---------------------------------------------------------------------*/
(define (emit-cnst-elong elong global)
   (set-variable-name! global)
   (let ((tmp (id->name (gensym (global-name global)))))
      (add-constant-binding! "BGL_BIND_ELONG" (global-name global) tmp)
      (fprint *c-port* "BGL_DEFINE_ELONG("
	 (global-name global) ", " tmp ", " (elong->string elong) ");")))

;*---------------------------------------------------------------------*/
;*    emit-cnst-llong ...                                              */
;*---------------------------------------------------------------------*/
(define (emit-cnst-llong llong global)
   (set-variable-name! global)
   (let ((tmp (id->name (gensym (global-name global)))))
      (add-constant-binding! "BGL_BIND_LLONG" (global-name global) tmp)
      (fprint *c-port* "BGL_DEFINE_LLONG("
	 (global-name global) ", " tmp ", " (llong->c-iso llong) ");")))

;*---------------------------------------------------------------------*/
;*    emit-cnst-int32 ...                                              */
;*---------------------------------------------------------------------*/
(define (emit-cnst-int32 int32 global)
   (set-variable-name! global)
   (let ((tmp (id->name (gensym (global-name global)))))
      (add-constant-binding! "BGL_BIND_INT32" (global-name global) tmp)
      (fprint *c-port* "BGL_DEFINE_INT32("
	 (global-name global) ", " tmp ", " int32 ");")))

;*---------------------------------------------------------------------*/
;*    emit-cnst-uint32 ...                                             */
;*---------------------------------------------------------------------*/
(define (emit-cnst-uint32 uint32 global)
   (set-variable-name! global)
   (let ((tmp (id->name (gensym (global-name global)))))
      (add-constant-binding! "BGL_BIND_UINT32" (global-name global) tmp)
      (fprint *c-port* "BGL_DEFINE_UINT32("
	 (global-name global) ", " tmp ", " uint32 ");")))

;*---------------------------------------------------------------------*/
;*    emit-cnst-int64 ...                                              */
;*---------------------------------------------------------------------*/
(define (emit-cnst-int64 int64 global)
   (set-variable-name! global)
   (let ((tmp (id->name (gensym (global-name global)))))
      (add-constant-binding! "BGL_BIND_INT64" (global-name global) tmp)
      (fprint *c-port* "BGL_DEFINE_INT64("
	 (global-name global) ", " tmp ", " int64 ");")))

;*---------------------------------------------------------------------*/
;*    emit-cnst-uint64 ...                                             */
;*---------------------------------------------------------------------*/
(define (emit-cnst-uint64 uint64 global)
   (set-variable-name! global)
   (let ((tmp (id->name (gensym (global-name global)))))
      (add-constant-binding! "BGL_BIND_UINT64" (global-name global) tmp)
      (fprint *c-port* "BGL_DEFINE_UINT64("
	 (global-name global) ", " tmp ", " uint64 ");")))

;*---------------------------------------------------------------------*/
;*    emit-cnst-sfun ...                                               */
;*---------------------------------------------------------------------*/
(define (emit-cnst-sfun sfun global)
   (emit-cnst-sfun/sgfun sfun global "PROCEDURE"))

;*---------------------------------------------------------------------*/
;*    emit-cnst-sgfun ...                                              */
;*---------------------------------------------------------------------*/
(define (emit-cnst-sgfun sgfun global)
   (emit-cnst-sfun/sgfun sgfun global "GENERIC"))

;*---------------------------------------------------------------------*/
;*    emit-cnst-sfun/sgfun ...                                         */
;*---------------------------------------------------------------------*/
(define (emit-cnst-sfun/sgfun fun global kind)
   (if (eq? (global-import global) 'import)
       (emit-prototype (global-value global) global)
       (let* ((actuals (app-args fun))
	      (entry (car actuals))
	      (arity (get-node-atom-value (cadr actuals)))
	      (vname (set-variable-name! global))
	      (name (set-variable-name! (var-variable entry)))
	      (tmp (id->name (gensym name))))
	  (add-constant-binding! "BGL_BIND_PROCEDURE" vname tmp)
	  (cond
	     ((and (var? entry)
		   (global? (var-variable entry))
		   (or
		    (global-optional? (sfun-the-closure-global (global-value (var-variable entry))))
		    (global-key? (sfun-the-closure-global (global-value (var-variable entry))))))
	      (fprint *c-port*
		      (if (eq? (global-import global) 'static)
			  (string-append "DEFINE_STATIC_BGL_" kind "(")
			  (string-append "DEFINE_EXPORT_BGL_" kind "("))
		      vname
		      ", "
		      tmp
		      ", opt_generic_entry"
		      ", "
		      name
		      ", BFALSE, "
		      ;; arity check is implemented in the function body
		      -1
		      ");"))
	     ((>=fx arity 0)
	      (fprint *c-port*
		      (if (eq? (global-import global) 'static)
			  (string-append "DEFINE_STATIC_BGL_" kind "(")
			  (string-append "DEFINE_EXPORT_BGL_" kind "("))
		      vname
		      ", "
		      tmp
		      ", "
		      name
		      ", 0L, BUNSPEC, "
		      arity
		      ");"))
	     (else
	      (fprint *c-port*
		      (if (eq? (global-import global) 'static)
			  (string-append "DEFINE_STATIC_BGL_" kind "(")
			  (string-append "DEFINE_EXPORT_BGL_" kind "("))
		      vname
		      ", "
		      tmp
		      (if (and (var? entry)
			       (fun-va-stackable? (var-variable entry)))
			  ", bgl_va_stack_entry"
			  ", va_generic_entry")
		      ", "
		      name
		      ", BUNSPEC, "
		      arity
		      ");"))))))

;*---------------------------------------------------------------------*/
;*    fun-va-stackable? ...                                            */
;*---------------------------------------------------------------------*/
(define (fun-va-stackable? var)
   (let ((fun (variable-value var)))
      (when (sfun? fun)
	 (with-access::sfun fun (args-noescape args-name)
	    (or (eq? args-noescape '*)
		(and (pair? args-noescape)
		     ;; add 1 the environment
		     (memq (-fx (length args-name) (+fx 1 1))
			args-noescape)))))))

;*---------------------------------------------------------------------*/
;*    emit-cnst-selfun ...                                             */
;*---------------------------------------------------------------------*/
(define (emit-cnst-selfun fun global)
   (let ((vname (set-variable-name! global)))
      (fprint *c-port* "static obj_t " vname ";")))
   
;*---------------------------------------------------------------------*/
;*    emit-cnst-slfun ...                                              */
;*---------------------------------------------------------------------*/
(define (emit-cnst-slfun fun global)
   (let* ((actuals (app-args fun))
	  (entry   (car actuals))
	  (vname (set-variable-name! global))
	  (name (set-variable-name! (var-variable entry)))
	  (aux (id->name (gensym name))))
      (add-constant-binding! "BGL_BIND_L_PROCEDURE" vname aux)
      (fprint *c-port* "BGL_DEFINE_L_PROCEDURE("
	 vname ", " aux ", " name ");")))
   
;*---------------------------------------------------------------------*/
;*    emit-cnst-stvector ...                                           */
;*---------------------------------------------------------------------*/
(define (emit-cnst-stvector tvec global)
   (let* ((vec   (a-tvector-vector tvec))
	  (itype (tvec-item-type (a-tvector-type tvec)))
	  (c-vec (tvector->c-vector tvec)))
      (set-variable-name! global)
      (let ((aux (id->name (gensym (global-name global)))))
	 (add-constant-binding! "BGL_BIND_TVECTOR" (global-name global) aux)
	 (fprint *c-port* "DEFINE_TVECTOR_START("
	    aux ", " (vector-length vec) ", "
	    (string-sans-$ (type-name itype))
	    ") " c-vec " DEFINE_TVECTOR_STOP(" (global-name global)
	    ", " aux ");"))))

;*---------------------------------------------------------------------*/
;*    get-c-scope ...                                                  */
;*---------------------------------------------------------------------*/
(define-generic (get-c-scope::bstring variable::variable))

;*---------------------------------------------------------------------*/
;*    get-c-scope ::global ...                                         */
;*---------------------------------------------------------------------*/
(define-method (get-c-scope variable::global)
   (with-access::global variable (import library id pragma)
      (let ((scope (case import
		      ((static) "static")
		      ((import) (if library "BGL_IMPORT" "extern"))
		      ((export) "BGL_EXPORTED_DECL")
		      (else (internal-error "get-c-scope"
			       "Unknown importation" import)))))
	 (if (memq 'thread-local (global-pragma variable))
	     (string-append scope " BGL_THREAD_DECL")
	     scope))))

;*---------------------------------------------------------------------*/
;*    get-c-scope ::local ...                                          */
;*---------------------------------------------------------------------*/
(define-method (get-c-scope variable::local)
   "static")

;*---------------------------------------------------------------------*/
;*    emit-class-types ...                                             */
;*---------------------------------------------------------------------*/
(define (emit-class-types class-list oport)
   
   (define (emit-slot slot)
      (with-access::slot slot (type virtual-num name)
	 (let ((cname (cross-name (slot-type slot))))
	    (cond
	       ((>=fx virtual-num 0)
		#unspecified)
	       (else
		(fprint oport "   " cname " " name ";"))))))
   
   (define (emit-plain-class class)
      (fprint oport "typedef " (type-size class) " {")
      (fprint oport "   header_t header;")
      (fprint oport "   obj_t widening;")
      (for-each emit-slot (tclass-slots class))
      (fprint oport "} *" (type-class-name class) ";\n"))

   (define (emit-wide-class class)
      (fprint oport "typedef " (type-size (tclass-wide-type class)) " {")
      (when (null? (tclass-slots class))
	 ;; this is an empty object (with no fields)
	 ;; and some ISO C compilers (is it in the
	 ;; definition ?) does not support empty
	 ;; types. Hence, we generate a dummy field
	 ;; as small as possible.
	 (fprint oport "   char dummy;"))
      (for-each (lambda (s)
		   (when (eq? (slot-class-owner s) class)
		      (emit-slot s)))
	 (tclass-slots class))
      (fprint oport "} *"
	 (type-name (tclass-wide-type class))
	 ";\n"))

   (when (pair? class-list)
      (fprint oport #\Newline "/* object type definitions */")
      (for-each (lambda (class)
		   (unless (eq? class (get-object-type))
		      (if (wide-class? class)
			  (emit-wide-class class)
			  (emit-plain-class class))))
	 (reverse! class-list))
      (newline oport)))

;*---------------------------------------------------------------------*/
;*    emit-array-types ...                                             */
;*---------------------------------------------------------------------*/
(define (emit-array-types array-list oport)
   
   (define (emit-array-type ty)
      ;; see bgl_array in runtine/Include/bigloo_vector.h
      (with-access::tarray ty (item)
         (fprint oport "typedef " (type-size ty) " {")
         (fprint oport "   header_t header;")
         (fprint oport "   struct bgl_array_type *atype;")
         (fprint oport "#if BGL_VECTOR_LENGTH_FIELDP")
         (fprint oport "   unsigned long length;")
         (fprint oport "#endif")
         (fprint oport "   " (cross-name item) " el0;")
         (fprint oport "} *" (type-name ty) ";\n")))
   
   (when (pair? array-list)
      (fprint oport #\Newline "/* array type definitions */")
      (for-each emit-array-type (reverse array-list))
      (newline oport)))

;*---------------------------------------------------------------------*/
;*    cross-name ...                                                   */
;*    -------------------------------------------------------------    */
;*    This function return the typedef name for non class objects      */
;*    and the `struct ??? *' name for classes. We need this function   */
;*    because C does not support cross typedefed references.           */
;*---------------------------------------------------------------------*/
(define (cross-name type)
   (if (tclass? type)
       (string-append (type-size type) " *")
       (type-name type)))
