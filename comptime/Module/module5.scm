;*=====================================================================*/
;*    .../prgm/project/bigloo/5.0.x/comptime/Module/module5.scm        */
;*    -------------------------------------------------------------    */
;*    Author      :  manuel serrano                                    */
;*    Creation    :  Fri Sep 12 17:14:08 2025                          */
;*    Last change :  Fri Dec 18 17:30:30 2026 (serrano)                */
;*    Copyright   :  2025-26 manuel serrano                            */
;*    -------------------------------------------------------------    */
;*    Compilation of a Module5 clause.                                 */
;*=====================================================================*/

;*---------------------------------------------------------------------*/
;*    The module                                                       */
;*---------------------------------------------------------------------*/
(module module_module5
   
   (include "Ast/unit.sch"
	    "Engine/pass.sch")
   
   (import engine_param
	   tools_error
	   tools_shape
 	   tools_location
	   tools_misc
	   read_jvm
	   backend_backend
	   module_module
	   module_class
	   module_checksum
	   module_pragma
	   module_foreign
	   module_java
	   module_type
	   module_eval
	   module_extern5
	   heap_restore
	   expand_eps
           expand_lambda
	   expand_object
	   expand_assert
	   ast_node
	   ast_var
	   ast_env
	   ast_glo-decl
	   ast_ident
	   ast_toplevel
	   ast_build
	   ast_sexp
	   ast_private
	   ast_walk
	   type_type
	   type_env
	   type_cache
           type_array
           type_array
	   object_class
	   object_slots
	   object_coercion
	   foreign_jtype)

   (export (module5-expand ::pair-nil)
	   (module5-import-def ::BglModule ::Decl)
	   (module5-ast! ::BglModule ::obj ::symbol)
	   (module5-module-qualified-name-set! ::BglModule)
	   (module5-main ::BglModule ::obj)
	   (module5-imported-unit ::BglModule ::procedure ::obj)
	   (module5-object-unit ::BglModule)
           (module5-array-unit ::BglModule)
	   (module5-imported-inline mod::BglModule ::obj)
	   (module5-resolve-pragma! ::BglModule ::obj)
	   (module5-heap4-modules::pair-nil)
	   (module5-init-xenv! xenv ::BglModule)))

;*---------------------------------------------------------------------*/
;*    module5-expand ...                                               */
;*---------------------------------------------------------------------*/
(define (module5-expand x)
   (expand-compile-cond-expand x (lambda (x e) x)))

;*---------------------------------------------------------------------*/
;*    module5-import-def ...                                           */
;*---------------------------------------------------------------------*/
(define (module5-import-def mod::BglModule decl::Decl)
   (with-access::Decl decl ((dmod mod) def xid id expr)
      (if (eq? mod dmod)
	  def
	  (module5-get-export-def dmod (or xid id) expr))))

;*---------------------------------------------------------------------*/
;*    module5-ast! ...                                                 */
;*---------------------------------------------------------------------*/
(define (module5-ast! mod::BglModule env mode::symbol)
   
   (define unsorted-classes '())

   (define (procedure-args-sans-def src id mid)
      (match-case src
	 ((define (?- . ?args) . ?-) args)
	 ((define-inline (?- . ?args) . ?-) args)
	 ((define-method (?- . ?args) . ?-) args)
	 ((define-generic (?- . ?args) . ?-) args)
	 ((define (and (? symbol?)) (lambda ?args . ?-)) args)
	 (else (error mid (format "Illegal procedure expression \"~a\"" id) src))))

   (define (type-arg farg::symbol carg::symbol def::Def)
      (bind-values (_ ctype)
	 (parse-ident carg)
	 (if (string? ctype)
	     (bind-values (fid _)
		(parse-ident farg)
		(string->symbol (format "~a::~a" fid ctype)))
	     farg)))
   
   (define (procedure-args src id mid def::Def)
      (with-trace 'module_module5 "module5-ast!.procedure-args"
	 (let ((dfargs (procedure-args-sans-def src id mid)))
	    (trace-item "src=" src)
	    (trace-item "dfargs=" dfargs)
	    (if (isa? (-> def decl) Decl)
		(with-access::Decl (-> def decl) (expr (amod mod))
		   (trace-item "expr=" expr)
		   (trace-item "amod.version=" (-> amod version))
		   (if (and (=fx (-> amod version) 4) (pair? expr))
		       ;; Module4 function declaration is split over the
		       ;; module declaration and definition. The arguments
		       ;; types of the declaration have to be propagated
		       ;; to the definition
		       (let ((dcargs (match-case expr
					((inline ?- . ?args) args)
					((generic ?- . ?args) args)
					((define-inline (?- . ?args) . ?-) args)
					((?- . ?args) args))))
			  (let loop ((dfargs dfargs)
				     (dcargs dcargs)
				     (args '()))
			     ;; this assumes that dfargs and dcargs
			     ;; compatibility has already been checked
			     (cond
				((null? dfargs)
				 (reverse! args))
				((symbol? dfargs)
				 (if (null? args)
				     (type-arg dfargs dcargs def)
				     (let ((args (reverse args)))
					(set-cdr! (last-pair args) (type-arg dfargs dcargs def))
					args)))
				((symbol? (car dfargs))
				 (loop (cdr dfargs) (cdr dcargs)
				    (cons (type-arg (car dfargs) (car dcargs) def)
				       args)))
				((pair? (car dfargs))
				 (loop (cdr dfargs) (cdr dcargs)
				    (cons (list (type-arg (caar dfargs) (caar dcargs) def) (cadar dfargs))
				       args)))
				((memq (car dfargs) '(#!optional #!key #!rest))
				 (loop (cdr dfargs) (cdr dcargs) (cons (car dfargs) args)))
				(else
				 (error "procedure-args" "Illegal argument list" dfargs)))))
		       dfargs))
		dfargs))))
   
   (define (import-kind src ronly)
      (if (not ronly)
	  'variable
	  (match-case src
	     ((define (?- . ?args) . ?-) 'procedure)
	     ((define-inline (?- . ?args) . ?-) 'inline)
	     ((define-generic (?- . ?args) . ?-) 'generic)
	     ((define (and (? symbol?)) (lambda ?args . ?-)) 'procedure)
	     ((define-macro (?- . ?args) . ?-) 'macro)
	     ((define-expander (?- . ?args) . ?-) 'expander)
	     ((define-class . ?-) 'class)
	     ((define-array . ?-) 'array)
	     (else 'variable))))
   
   (define (make-class-slot p i ty expr)
      (let ((virtual (assq 'vindex p)))
	 (if (and (pair? virtual) (>=fx (cdr virtual) 0))
	     (make-class-virtual-slot p i ty expr)
	     (make-class-direct-slot p i ty expr))))
   
   (define (make-class-virtual-slot p i ty expr)
      (let ((id (cdr (assq 'id p))))
	 (instantiate::slot
	    (id id)
	    (index i)
	    (name (id->name id))
	    (src (cdr (assq 'expr p)))
	    (class-owner ty)
	    (user-info (cdr (assq 'info p)))
	    (virtual-num (cdr (assq 'vindex p)))
	    (getter (cdr (assq 'get p)))
	    (setter (cdr (assq 'set p)))
	    (type (find-type/expr (cdr (assq 'type p)) expr)))))
   
   (define (make-class-direct-slot p i ty expr)
      (let ((id (cdr (assq 'id p))))
	 (instantiate::slot
	    (id id)
	    (index i)
	    (name (id->name id))
	    (src (cdr (assq 'expr p)))
	    (class-owner ty)
	    (user-info (cdr (assq 'info p)))
	    (type (find-type/expr (cdr (assq 'type p)) expr)))))
   
   (define (type-class-module id expr)
      (let ((old (find-type/expr id expr)))
	 (when (isa? old tclass)
	    (with-access::tclass old (holder)
	       (global-module holder)))))
   
   (define (declare-class-definition! kind id alias scope src def::KDef)
      (with-trace 'module_module5 "declare-class-definition!"
	 (with-access::KDef def (expr id decl super ctor kkind properties)
	    (trace-item "id=" id " alias=" alias)
	    (when (isa? decl Decl)
	       (with-access::Decl decl ((dmod mod) (dscope scope))
		  (with-access::BglModule dmod ((mid id))
		     (unless (find-global/module env id mid)
			(let* ((alias (if (and (eq? dscope 'static) (not (eq? dmod mod)))
                                          ;; static classes must be imported as regular exported
                                          ;; classes but they must be invisible in the client
                                          (gensym (symbol-append '| hidden | id))
                                          alias))
                              (var (declare-global-svar! env id alias mid scope expr expr)))
			   (global-type-set! var (find-type/expr 'class expr))
			   (global-set-read-only! var)
			   (def-library-set! def var)
			   (cond
			      ((not (type-exists? id))
			       (let* ((sup (and super (find-type/expr super expr)))
				      (ty (declare-class-type! id sup
					     ctor var
					     (when (eq? kkind 'define-wide-class)
						'widening)
					     (eq? kkind 'define-final-class)
					     (eq? kkind 'define-abstract-class)
					     src)))
				  (gen-class-coercions! ty)
				  ty))
			      ((not (eq? (type-class-module id expr) mid))
			       (error mid
				  (format "Illegal type redefinition \"~a\"" id)
				  src))
			      (else
			       #f))))))))))
   
   (define (declare-class-slots! id alias src def::KDef ty::tclass)
      (with-access::KDef def (properties)
	 (let* ((sup (tclass-its-super ty))
		(sslots (if sup (tclass-slots sup) '()))
		(nslots (map (lambda (p i)
				(make-class-slot p i ty src))
			   properties
			   (iota (length properties) (length sslots)))))
	    (tclass-slots-set! ty (append sslots nslots)))))
   
   (define (make-typed-ident id type)
      (if (string? type)
	  (string->symbol (format "~a::~a" id type))
	  id))

   (define (global-attributes-set! g::global decl::Decl)

      (define (assq* key l)
	 (let loop ((l l))
	    (cond
	       ((null? l) #f)
	       ((not (pair? (car l))) (loop (cdr l)))
	       ((eq? (caar l) key) (car l))
	       (else (loop (cdr l))))))
      
      (with-access::Decl decl (attributes id)
	 (let ((p (assq* 'pragma attributes)))
	    (when (pair? p)
	       (global-pragma-set! g (append (global-pragma g) (cadr p)))))
	 (let ((r (assq* 'removable attributes)))
	    (when (pair? r)
	       (global-removable-set! g (cadr r))))))
   
   (define (declare-definition! kind id type alias mid scope expr def::Def)
      (with-trace 'module_module5 "declare-definition!"
	 (trace-item "id=" id)
	 (trace-item "kind=" kind)
	 (case kind
	    ((variable)
	     (def-library-set! def
		(declare-global-svar! env (make-typed-ident id type) alias
		   mid scope expr expr)))
	    ((procedure)
	     (let ((g (def-library-set! def
			 (declare-global-sfun! env
			    (make-typed-ident id type) alias
			    (procedure-args expr id mid def)
			    mid scope 'sfun expr expr))))
		(with-access::Def def (decl)
		   (when (isa? decl Decl)
		      (global-attributes-set! g decl))
		   g)))
	    ((inline)
	     (let ((g (def-library-set! def
			 (declare-global-sfun! env
			    (make-typed-ident id type) alias
			    (procedure-args expr id mid def)
			    mid scope 'sifun expr expr))))
		(with-access::Def def (decl)
		   (when (isa? decl Decl)
		      (global-attributes-set! g decl))
		   g)))
	    ((generic)
 	     (let ((g (def-library-set! def
			 (declare-global-sfun! env
			    (make-typed-ident id type) alias
			    (procedure-args expr id mid def)
			    mid scope 'sgfun expr expr))))
		(with-access::Def def (decl)
		   (when (isa? decl Decl)
		      (global-attributes-set! g decl))
		   g)))
	    ((macro)
	     (with-access::Def def (expr)
		(add-macro-definition! expr id)))
	    ((expander)
	     (with-access::Def def (expr)
		(add-macro-definition! expr id)))
	    ((c-function)
	     (with-access::CDef def (name type infix args macro module decl)
		(let ((g (declare-global-cfun! env id alias module name
			    type args infix macro expr expr)))
		   (when (isa? decl Decl)
		      (global-attributes-set! g decl))
		   g)))
	    ((c-variable)
	     (with-access::CDef def (name type macro module decl)
		(let ((g (declare-global-cvar! env id alias module name
			    type macro expr expr)))
		   (when (isa? decl Decl)
		      (global-attributes-set! g decl))
		   g)))
	    ((jvm-method)
	     (with-access::CDef def (name type modifiers args module decl)
		(let ((g (declare-global-cfun! env id alias module name
			    type args #f #f expr expr)))
		   (when (isa? decl Decl)
		      (global-attributes-set! g decl))
		   (cfun-method-set! (global-value g) modifiers)
		   g)))
	    ((jvm-variable)
	     (with-access::CDef def (name type macro module decl)
		(let ((g (declare-global-cvar! env id alias module name
			    type macro expr expr)))
		   (when (isa? decl Decl)
		      (global-attributes-set! g decl))
		   g)))
	    ((jvm-array)
	     ;; ignore
	     #unspecified)
	    ((c-type)
	     ;; already processed so ignore
	     #unspecified)
	    ((class)
	     ;; postponed classes, do nothing
	     #unspecified)
            ((array)
             ;; don't know yet
             (with-access::ADef def (id item)
                (tprint "MODULE5-AST! array: " id " " item)
                #unspecified))
	    (else
	     (error "module5-ast"
		(format "Unsupported definition kind \"~a\"" kind)
		id)))))
   
   (define (def-scope def::Def)
      (with-access::Def def (decl)
	 (if (isa? decl Decl)
	     (with-access::Decl decl ((imod mod) scope)
		(if (eq? imod mod)
		    scope
		    'import))
	     'static)))
   
   (define (def-alias def::Def)
      (with-access::Def def (decl)
	 (if (isa? decl Decl)
	     (with-access::Decl decl (alias) alias)
	     (with-access::Def def (id) id))))
   
   (define (def-mid def::Def)
      (with-access::Def def (decl)
	 (if (isa? decl Decl)
	     (with-access::Decl decl (mod)
		(with-access::BglModule mod (id) id))
	     (with-access::BglModule mod (id) id))))
   
   (define (split-local-definitions mid defs)
      (let ((types '())
	    (classes '())
            (arrays '())
	    (others '()))
	 (hashtable-for-each 
	    (lambda (k def)
	       (with-access::Def def (id type)
		  (let ((scope (def-scope def)))
		     (unless (eq? scope 'import)
			(let ((e (vector def mid id scope)))
			   (cond
                              ((isa? def ADef) (set! arrays (cons e arrays)))
			      ((isa? def KDef) (set! classes (cons e classes)))
			      ((isa? def TDef) (set! types (cons e types)))
			      (else (set! others (cons e others)))))))))
            defs)
	 (values types classes arrays others)))
   
   (define (split-imported-declarations mid decls)
      (let ((types '())
	    (classes '())
            (arrays '())
	    (others '()))
	 (hashtable-for-each 
	    (lambda (k decl)
	       (with-access::Decl decl (mod xid id alias def)
		  (with-access::BglModule mod ((dmid id))
		     (with-handler
			(lambda (e)
			   (tprint "SPLIT-IMPORTED-FAILED..." mid
			      " dmid=" dmid " k=" k
			      " id=" id " alias=" alias
			      " xid=" xid)
			   (raise e))
			(let* ((d (module5-get-export-def mod (or xid id)))
			       (e (vector d dmid alias 'import)))
			   (unless (isa? def Def)
			      ;; Sets the decl def so that module dump contains
			      ;; information about the imported declaration.
			      ;; This is used by bgl-mode.el to browse the source code.
			      (set! def d))
			   (cond
			      ((isa? d ADef) (set! arrays (cons d arrays)))
			      ((isa? d KDef) (set! classes (cons e classes)))
			      ((isa? d TDef) (set! types (cons e types)))
			      (else (set! others (cons e others)))))))))
            decls)
	 (values types classes arrays others)))
   
   (define (split-definitions mid defs decls)
      (with-trace 'module_module5 "module5-ast!.split-definitions"
	 (bind-values (deft defc defa defo)
	    (split-local-definitions mid defs)
	    (bind-values (declt declc decla declo)
	       (split-imported-declarations mid decls)
	       (values (append declt deft)
		  (append declc defc)
                  (append decla defa)
		  (append declo defo))))))
   
   (define (super-kdef k::KDef)
      (with-access::KDef k (super decl expr id)
	 (when (symbol? super)
	    (with-access::Decl decl (mod def scope)
	       (let ((d (module5-get-decl* mod super expr)))
		  (with-access::Decl d (def)
		     def))))))
   
   (define (same-kdef? kx ky)
      (with-access::KDef kx ((dx decl))
	 (with-access::KDef ky ((dy decl))
	    (with-access::Decl dx ((idx id) (modx mod))
	       (with-access::Decl dy ((idy id) (mody mod))
		  (and (eq? idx idy) (eq? modx mody)))))))
   
   (define (find-imported-classes classes)
      (let loop ((lclasses classes)
		 (iclasses '()))
	 (cond
	    ((null? lclasses)
	     ;; create iclasses for those that are not
	     ;; explicitly imported
	     (filter (lambda (ic)
			(not (find (lambda (c) (same-kdef? ic c)) classes)))
		iclasses))
	    (else
	     (let* ((c (car lclasses))
		    (s (super-kdef c)))
		(if (not s)
		    (loop (cdr lclasses) iclasses)
		    (with-access::KDef s (decl)
		       (with-access::Decl decl ((imod mod) id scope)
			  (cond
			     ((eq? mod imod)
			      (loop (cdr lclasses) iclasses))
			     ((memq s iclasses)
			      (loop (cdr lclasses) iclasses))
			     (else
			      (loop (cdr lclasses)
				 (cons s (append (find-imported-classes (list s)) iclasses)))))))))))))
   
   (define (def-library-set!::global d::Def g::global)
      ;; propagate library name from the module5 declaration to the
      ;; ast global variable
      (with-access::Def d (decl id)
	 (when (isa? decl Decl)
	    (with-access::Decl decl (mod)
	       (with-access::BglModule mod (heap)
		  (when (string? heap)
		     (let ((lib (string->symbol (prefix (basename heap)))))
			(global-library-set! g lib)))))))
      g)

   (define (find-jdef id types)
      (find (lambda (e) (eq? (vector-ref e 2) id)) types))
      
   (define (declare-jdef! t::JDef mod::BglModule types::pair-nil)
      (with-trace 'module_module5 "module5-ast!.declar-jdef!"
	 (with-access::JDef t (id name super package expr decl scope abstract?)
	    (with-access::Decl decl ((dmod mod) scope)
	       ;; Java class have already been associated to Bigloo types
	       ;; in the Java finalization stage (see Engine/compiler.scm)
	       (trace-item "id=" id)
	       (trace-item "name=" name)
	       (trace-item "super=" super)
	       (trace-item "mod=" (-> dmod id))
	       (trace-item "scope=" scope)
	       (trace-item "pckage=" package)
	       (unless (or (eq? dmod mod) (eq? scope 'static))
		  (unless (type-exists? id)
		     (unless (type-exists? super)
			(let ((e (find-jdef super types)))
			   (when e
			      (declare-jdef! (vector-ref e 0) mod types))))
		     (declare-java-class-type! id
			(find-type super) name package abstract? expr)))))))
   
   (define (declare-tdef! t::TDef)
      (with-trace 'module_module5 "module5-ast!.declar-tdef!"
	 (with-access::TDef t (id name decl kind)
	    (with-access::Decl decl ((dmod mod) scope)
	       (trace-item "kind=" kind)
	       (trace-item "mod=" (-> dmod id))
	       (trace-item "scope=" scope)
	       (unless (type-exists? id)
		  (declare-type! id name 'C))))))
   
   (with-trace 'module_module5 "module5-ast!"
      (with-access::BglModule mod (defs imports (mid id))
	 (trace-item "mid=" mid)

	 (bind-values (types classes arrays others)
	    (split-definitions mid defs imports)

	    ;; declare extern types
	    (for-each (lambda (e)
			 (let ((t::Def (vector-ref e 0)))
			    (trace-item "type=" (-> t id) " " (typeof t))
			    (if (isa? t JDef)
				(declare-jdef! t mod types)
				(declare-tdef! t))))
	       types)

	    ;; declare all classes
	    (let* ((iclasses (find-imported-classes
				(map (lambda (v) (vector-ref v 0))
				   classes)))
		   (ic (map (lambda (def::KDef)
			       (with-access::KDef def (decl id)
				  (with-access::Decl decl (mod)
				     (with-access::BglModule mod ((mid id))
					(vector def mid id 'import)))))
			  iclasses))
		   (cs (sort (lambda (ex ey)
				(with-access::KDef (vector-ref ex 0) ((dx depth))
				   (with-access::KDef (vector-ref ey 0) ((dy depth))
				      (<fx dx dy))))
			  (append ic classes)))
		   (ts (map (lambda (e)
			       (let ((def (vector-ref e 0))
				     (alias (vector-ref e 2))
				     (scope (vector-ref e 3)))
				  (with-access::KDef def (expr kind id depth)
				     (declare-class-definition! kind id alias
					scope expr def))))
			  cs)))
	       (when (eq? mode 'compile)
		  (for-each (lambda (e ty)
			       (when ty
				  (let ((def (vector-ref e 0))
					(alias (vector-ref e 2)))
				     (with-access::KDef def (expr kind id depth)
					(declare-class-slots! id alias expr def ty)))))
		     cs ts)))

            ;; declare arrays
            (for-each (lambda (e)
                         (let ((def (vector-ref e 0)))
                            (with-access::ADef def (id item expr decl)
                               (when item
                                  (with-access::Decl decl (scope)
                                     (let ((var (declare-global-svar! env id id mid scope expr expr)))
                                        (global-type-set! var (get-array-type-type))
                                        (global-set-read-only! var)))
                                  (declare-array-type! id (string->symbol item)
                                     expr mid)))))
               arrays)

	    ;; other declarations
	    (for-each (lambda (e)
			 (let ((def (vector-ref e 0))
			       (mid (vector-ref e 1))
			       (alias (vector-ref e 2))
			       (scope (vector-ref e 3)))
			    (with-access::Def def (expr kind id type decl)
			       (declare-definition! kind id type alias mid scope expr def))))
	       others)))))

;*---------------------------------------------------------------------*/
;*    module5-module-qualified-name-set! ...                           */
;*---------------------------------------------------------------------*/
(define (module5-module-qualified-name-set! mod::BglModule)
   (with-trace 'module_module5 "module5-module-qualified-name-set!"
      (trace-item "mod=" (-> mod id))
      (trace-item "qn=" (-> mod qualified-name))
      (trace-item "path=" (-> mod path))
      (when (symbol? (-> mod qualified-name))
	 (unless (string=? (dirname (-> mod path)) "/")
	    (jvm-qualified-name-set! (-> mod id) (-> mod qualified-name))))))

;*---------------------------------------------------------------------*/
;*    module5-main ...                                                 */
;*---------------------------------------------------------------------*/
(define (module5-main mod::BglModule env)
   (with-access::BglModule mod (main id)
      (when main
	 (let ((v (find-global/module env main id)))
	    (if v
		(with-access::global v (import value type)
		   (if (isa? value sfun)
		       (with-access::sfun value (args)
			  (cond
			     ((not (and (pair? args) (null? (cdr args))))
			      (error id "Main must be a function of one argument" main))
			     ((or (eq? (car args) *_*) (eq? (car args) *obj*))
			      (set! args (list *pair*)))
			     ((eq? (car args) *pair*)
			      #unspecified)
			     ((and (local? (car args))
				   (eq? (local-type (car args)) *pair*))
			      #unspecified)
			     (else
			      (error id "Main first argument must be ::pair" main)))
			  (set! import 'export)
			  v)
		       (error id "Main is not a function" main)))
		(error id "Cannot find main definition" main))))))

;*---------------------------------------------------------------------*/
;*    module5-imported-unit ...                                        */
;*---------------------------------------------------------------------*/
(define (module5-imported-unit mod::BglModule expand env)

   (define (init-module! imod::BglModule path)
      (with-trace 'module_module5 "init-module!"
	 (trace-item "id=" (-> imod id))
	 (with-access::BglModule imod (id checksum version expr)
	    (module5-expand-and-resolve! imod module5-init-xenv!
	       :heap-modules (module5-heap4-modules)
	       :default-package (default-jvm-package)
	       :qualified-names (jvm-qualified-names))
	    ;; See engine compiler
	    ;; (module5-module-package-set! imod)
	    (when (symbol? (-> imod qualified-name))
	       (jvm-qualified-name-set! id (-> imod qualified-name)))
	    (if (=fx version 5)
		(module5-checksum! imod)
		(set! checksum (module-checksum expr '())))
	    (let ((g (module5-declare-init! env
			(module-initialization-id id) id)))
	       (with-access::BglModule imod (heap)
		  (when (string? heap)
		     (let ((lib (string->symbol (prefix (basename heap)))))
			(global-library-set! g lib)))))
	    `((@ module-initialization ,id) ,checksum ,path))))

   (with-access::BglModule mod (inits path)
      (with-trace 'module_module5 "module5-imported-unit"
	 (trace-item "path=" path)
	 (let ((body (map (lambda (m) (init-module! m path)) inits)))
	    (unit 'imported-modules 12 body #f #f)))))

;*---------------------------------------------------------------------*/
;*    module5-declare-init! ...                                        */
;*---------------------------------------------------------------------*/
(define (module5-declare-init! env id::symbol mid::symbol)
   (unless (find-global/module env id mid)
      (declare-global-sfun! env id id
	 '(checksum::long path::string) mid 'import 'sfun #f #f)))

;*---------------------------------------------------------------------*/
;*    module5-object-unit ...                                          */
;*---------------------------------------------------------------------*/
(define (module5-object-unit mod::BglModule)
   (with-trace 'module_module5 "module5-object-unit"
      (with-access::BglModule mod (decls)
         (let* ((defs (sort (lambda (x y)
                               (with-access::KDef x ((xdepth depth))
                                  (with-access::KDef y ((ydepth depth))
                                     (<fx xdepth ydepth))))
                         (filter-map (lambda (xdecl)
                                        (when xdecl
                                           (with-access::Decl xdecl (def)
                                              def)))
                            (hashtable-map 
                               (lambda (k decl)
                                  (with-access::Decl decl ((dmod mod) def)
                                     (when (and (eq? dmod mod) (isa? def KDef))
                                        decl)))
                               decls))))
                (body (map (lambda (def)
                              (with-access::KDef def (id registration)
                                 (trace-item "KDef id=" id)
                                 `(define ,id ,registration)))
                         defs)))
            (when (pair? body)
               (unit 'object 19 body #f #f))))))

;*---------------------------------------------------------------------*/
;*    module5-array-unit ...                                           */
;*---------------------------------------------------------------------*/
(define (module5-array-unit mod::BglModule)
   (with-trace 'module_module5 "module5-array-unit"
      (with-access::BglModule mod (decls)
         (let* ((defs (filter-map (lambda (xdecl)
                                     (when xdecl
                                        (with-access::Decl xdecl (def)
                                           def)))
                         (hashtable-map 
                            (lambda (k decl)
                               (with-access::Decl decl ((dmod mod) def id)
                                  (when (and (eq? dmod mod) (isa? def ADef))
                                     (with-access::ADef def (item)
                                        ;; Java array are also instances of
                                        ;; the ADef class but the item
                                        ;; property is #f
                                        (when item decl)))))
                            decls)))
                (body (append-map
                         (lambda (def)
                            (with-access::ADef def (id item expr)
                               (trace-item "ADef id=" id)
                               
                               (generate-array-definitions id item expr)))
                         defs)))
            (when (pair? body)
               (unit 'array 18 body #f #f))))))

;*---------------------------------------------------------------------*/
;*    *module5-envs* ...                                               */
;*---------------------------------------------------------------------*/
(define *module5-envs* '())

;*---------------------------------------------------------------------*/
;*    module5-env ...                                                  */
;*---------------------------------------------------------------------*/
(define (module5-env mod::BglModule)
   (with-trace 'module_module5 "module5-env"
      (trace-item (-> mod id))
      (let ((e (assq mod *module5-envs*)))
	 (if (pair? e)
	     (values (cadr e) (cddr e))
	     (bind-values (env tenv)
		(restore-heap)
		(let ((allow *allow-type-redefinition*))
		   (set! *allow-type-redefinition* #t)
		   (unwind-protect
		      (begin
			 (module5-ast! mod env 'import-inline)
			 (set! *module5-envs*
			    (cons (cons mod (cons env tenv)) *module5-envs*))
			 (values env tenv))
		      (set! *allow-type-redefinition* allow))))))))
   
;*---------------------------------------------------------------------*/
;*    module5-imported-inline ...                                      */
;*    -------------------------------------------------------------    */
;*    Bind the imported inline in the current module environment       */
;*    but build the inline body in the imported module environment.    */
;*---------------------------------------------------------------------*/
(define (module5-imported-inline mod::BglModule env)
   (with-trace 'module_module5 "module5-imported-inline"
      (with-access::BglModule mod (imports)
	 (hashtable-for-each 
	    (lambda (k decl)
	       (with-access::Decl decl (xid id (imod mod) alias attributes)
		  (let ((def (module5-get-export-def imod (or xid id)))
			(g (find-global env alias)))
		     ;; MS 12may26, I'm not sure if this is correct to consider
		     ;; (eq? id alias) only for hiding identifiers
		     (when (and (isa? def Def) (or (not g) (not (eq? id alias))))
			(with-access::Def def (id kind expr decl)
			   (when (eq? kind 'inline)
			      (trace-item "inline def=" id)
			      (with-access::Decl decl ((imod mod))
				 (with-access::BglModule imod ((mid id))
				    (bind-values (genv tenv)
				       (module5-env imod)
				       (trace-item "inline id=" id "@" mid)
				       (trace-item "module=" (-> imod id)
					  " resolved=" (-> imod resolved))
				       (trace-item "body=" (-> imod body))
				       (trace-item "expr=" expr)
				       (trace-item "expr=" (compile-expand (comptime-expand expr)))
				       (let* ((loc (find-location expr))
                                              (eexpr (compile-expand (comptime-expand expr)))
					      (gi (car (toplevel->ast eexpr '() mid env loc)))
					      (gl (find-global/module env alias mid))
					      (fi (global-value gi))
					      (args (sfun-args fi))
					      (node (sexp->node (sfun-body fi)
						       (sfun-args fi) loc 'value env)))
					  ;; hide the function for the symbol resolution
					  (unless (eq? id alias)
					     (global-pragma-set! gi (cons 'hidden (global-pragma gi))))
					  ;; force concrete types for all arguments in order
					  ;; to preserve the semantics of imported external function
					  (for-each (lambda (a)
						       (when (eq? (local-type a) *_*)
							  (local-type-set! a *obj*)))
					     (sfun-args fi))
					  (sfun-body-set! fi node)
					  (global-value-set! gl fi)))))))))))
            imports))))

;*---------------------------------------------------------------------*/
;*    error/loc ...                                                    */
;*---------------------------------------------------------------------*/
(define (error/loc mod msg obj container)
   (let ((id (if (isa? mod BglModule)
		 (with-access::BglModule mod (id) id)
		 "module5")))
      (match-case (cond
		   ((epair? obj) (cer obj))
		   ((epair? container) (cer container))
		   (else #f))
	 ((at ?fname ?loc) (error/location id msg obj fname loc))
	 (else (error id msg obj)))))

;*---------------------------------------------------------------------*/
;*    parse-ident ...                                                  */
;*---------------------------------------------------------------------*/
(define (parse-ident id::symbol)
   (let* ((s (symbol->string id))
	  (l (string-length s)))
      (let loop ((i 0))
	 (cond
	    ((>=fx i (-fx l 2))
	     (values id #unspecified))
	    ((char=? (string-ref s i) #\:)
	     (if (char=? (string-ref s (+fx i 1)) #\:)
		 (values (string->symbol (substring s 0 i))
		    (substring s (+fx i 2)))
		 (loop (+fx i 1))))
	    (else
	     (loop (+fx i 1)))))))

;*---------------------------------------------------------------------*/
;*    module5-resolve-pragma! ...                                      */
;*---------------------------------------------------------------------*/
(define (module5-resolve-pragma! mod::BglModule env)
   '''(with-access::BglModule mod (decls (mid id) (mexpr expr))
      (hashtable-for-each 
	 (lambda (k d)
	    (with-access::Decl d ((dmod mod) id attributes scope def expr)
	       (when (and (eq? dmod mod) (pair? attributes))
		  (let* ((m (if (eq? scope 'extern) 'foreign mid))
			 (g (find-global/module env id m)))
		     (cond
			((isa? g global)
			 (for-each (lambda (p)
				      (set-global-pragma-property! g p p))
			    attributes))
			((isa? def JDef)
			 #unspecified)
			(else
			 (error/loc mod
			    (format "Cannot find global definition \"~a\"" id)
			    expr mexpr)))))))
         decls)))

;*---------------------------------------------------------------------*/
;*    *heap4-modules* ...                                              */
;*---------------------------------------------------------------------*/
(define *heap4-modules* #f)

;*---------------------------------------------------------------------*/
;*    module5-heap4-modules ...                                        */
;*    -------------------------------------------------------------    */
;*    Returns a list of dummy module5 that are as automatically        */
;*    imported by the compiled module.                                 */
;*---------------------------------------------------------------------*/
(define (module5-heap4-modules::pair-nil)
   (if *heap4-modules*
       *heap4-modules*
       (begin
	  (set! *heap4-modules* (heap4-modules))
	  *heap4-modules*)))

;*---------------------------------------------------------------------*/
;*    heap4-modules ...                                                */
;*    -------------------------------------------------------------    */
;*    This function takes no argument as it builds its module list     */
;*    from the global environment that has been built when loading     */
;*    the heap file.                                                   */
;*---------------------------------------------------------------------*/
(define (heap4-modules)
   
   (define mods '())
   
   (define (symbol->path id)
      (string-append "/" (symbol->string id)))
   
   (define (get-module::pair id::symbol)
      (let ((c (assq id mods)))
	 (if (pair? c)
	     (cdr c)
	     (let ((m (list `(module ,id))))
		(set! mods (cons (cons id m) mods))
		m))))
   
   (define (src->def src)
      (match-case src
	 ((class . ?rest) `(define-class ,@rest))
	 ((wide-class . ?rest) `(define-wide-class ,@rest))
	 ((abstract-class . ?rest) `(define-abstract-class ,@rest))
	 ((final-class . ?rest) `(define-final-class ,@rest))
	 (else (error "module5-from-heap4" "Illegal class source" src))))
   
   (define (module-export-class! m::pair t::tclass)
      (with-access::tclass t (src holder id its-super depth)
	 ;; super class
	 (when its-super
	    (with-access::tclass its-super (holder (sid id))
	       (with-access::global holder (module)
		  (let ((ms (get-module module)))
		     (unless (eq? m ms)
			(set-cdr! (last-pair (car m))
			   `((import ,(symbol->path module) ,sid))))))))
	 ;; new class
	 (set-cdr! (last-pair (car m)) `((export ,id)))
	 (set-cdr! (last-pair m) (list (src->def src)))))
   
   (for-each set-class-depth! (get-class-list))
      
   (for-each (lambda (t::tclass)
		(with-access::tclass t (holder)
		   (with-access::global holder (module)
		      (let ((m (get-module module)))
			 (module-export-class! m t)))))
      (sort (lambda (c1 c2)
	       (with-access::tclass c1 ((d1 depth))
		  (with-access::tclass c2 ((d2 depth))
		     (<fx d1 d2))))
	 (get-class-list)))

   (map (lambda (c)
	   (let ((mi (cdr c)))
	      (let ((m::BglModule (module5-parse mi (symbol->path (car c)))))
		 (module5-expand-and-resolve! m module5-init-xenv!
		    :default-package (default-jvm-package)
		    :qualified-names (jvm-qualified-names))
		 m)))
      (reverse mods)))

;*---------------------------------------------------------------------*/
;*    module5-init-xenv! ...                                           */
;*---------------------------------------------------------------------*/
(define (module5-init-xenv! xenv mod)

   (define (expand-args args e)
      (let loop ((as args))
	 (cond
	    ((null? as)
	     '())
	    ((symbol? as)
	     as)
	    ((not (pair? as))
	     (error/loc mod "Illegal argument" as args))
	    ((not (and (pair? (car as))
		       (pair? (cdr (car as)))
		       (null? (cddr (car as)))))
	     (if (epair? as)
		 (econs (car as) (loop (cdr as)) (cer as))
		 (cons (car as) (loop (cdr as)))))
	    (else
	     (if (epair? as)
		 (cons (list (car (car as)) (e (cadr (car as)) e))
		    (loop (cdr as)))
		 (econs (list (car (car as)) (e (cadr (car as)) e))
		    (loop (cdr as))
		    (cer as)))))))
       
   (define (define-expander x e)
      (match-case x
	 ((?def ?proto ?body)
          (localize x `(,def ,(expand-args proto e) ,(e body e))))
	 ((?def ?proto . ?body)
	  (localize x `(,def ,(expand-args proto e) ,@(map (lambda (x) (e x e)) body))))
	 (else
	  (error/loc mod "Illegal form" x x))))

   (define (let+-expand x e)
      (match-case x
	 ((?klet (and ?bs (? list?)) . ?body)
          (let* ((bdgs (map (lambda (b)
                               (match-case b
                                  ((?var ?val)
                                   (localize b `(,var ,(e val e))))
                                  ((? symbol?)
                                   (localize bs `(,b #unspecified)))
                                  (else
                                   (error/loc mod "Illegal let binding" b x))))
                          bs))
                 (ebdgs (map car bdgs)))
             (localize x
                `(,klet ,bdgs
                    ,@(map (lambda (b) (%with-lexical ebdgs b e #f)) body)))))
	 ((let (and (? symbol?) ?id) (and ?bs (? list?)) . ?body)
          (let* ((bdgs (map (lambda (b)
                               (match-case b
                                  ((?var ?val)
                                   (localize b `(,var ,(e val e))))
                                  (else
                                   (error/loc mod "Illegal let binding" b x))))
                          bs))
                 (ebdgs (cons id (map car bdgs))))
             (localize x
                `(let ,id ,bdgs
                      ,@(map (lambda (b) (%with-lexical ebdgs b e #f)) body)))))
	 (else
	  (error/loc mod "Illegal form" x x))))

   (define (lambda-expand x e)
      (expand-lambda x e))

   (define (case-expand x e)
      (match-case x
	 ((case ?args . ?rules)
	  (localize x
             `(case ,(e args e)
                 ,@(map (lambda (r)
                           (match-case r
                              ((?t . ?exprs)
                               (localize r
                                  (cons t (map (lambda (x) (e x e)) exprs))))
                              (else
                               (error/loc mod "Illegal form" r x))))
                    rules))))
	 (else
	  (error/loc mod "Illegal form" x x))))

   (define (identify-expand x e)
      x)

   (install-module5-expander xenv 'define #f define-expander)
   (install-module5-expander xenv 'define-inline #f define-expander)
   (install-module5-expander xenv 'define-generic #f define-expander)
   (install-module5-expander xenv 'define-method #f define-expander)
   (install-module5-expander xenv 'cond-expand #f expand-compile-cond-expand)
   (install-module5-expander xenv '$class-allocate #f expand-class-allocate)
   (install-module5-expander xenv 'assert #f expand-assert)

   (install-module5-expander xenv 'let #f let+-expand)
   (install-module5-expander xenv 'let* #f let+-expand)
   (install-module5-expander xenv 'letrec #f let+-expand)
   (install-module5-expander xenv 'letrec* #f let+-expand)
   
   (install-module5-expander xenv 'lambda #f lambda-expand)
   (install-module5-expander xenv 'case #f case-expand)
   
   xenv)

;*---------------------------------------------------------------------*/
;*    write-object ::BglModule ...                                     */
;*---------------------------------------------------------------------*/
(define-method (write-object mod::BglModule #!optional (port::output-port (current-output-port)))
   
   (define (loc expr)
      (if (epair? expr)
	  (cer expr)
	  `(at (-> mod path) 0)))
   
   (define (proto expr)
      (match-case expr
	 (((or define define-inline define-generic define-method) ?proto . ?-)
	  proto)
	 (((or define-class define-abstract-class define-final-class define-wide-class) ?k . ?-)
	  `(class ,k))
	 ((define-expander ?x ?-)
	  `(expander ,x))
	 ((define-macro ?x ?-)
	  `(macro ,x))
         ((define-array ?x ?-)
          `(array ,x))
	 (else
	  expr)))
   
   (with-access::BglModule mod (path id imports defs)
      (write
	 `(module ,id
	     (path ,path)
	     (imports ,@(hashtable-filter-map imports
			   (lambda (k d::Decl)
			      (with-access::Decl d (id def (dmod mod) alias)
				 (when (isa? def Def)
				    (with-access::Def def (expr)
				       (when (epair? expr)
					  `(,(symbol->string (or alias id)) ,(proto expr) ,(loc expr)))))))))
	     (defs ,@(hashtable-filter-map defs
			(lambda (k d::Def)
			   (with-access::Def d (id kind expr decl)
			      (if (isa? decl Decl)
				  (with-access::Decl decl ((dmod mod))
				     (when (eq? dmod mod)
					`(,(symbol->string id) ,(proto expr) ,(loc expr))))
				  `(,(symbol->string id) ,(proto expr) ,(loc expr))))))))
	 port)))

