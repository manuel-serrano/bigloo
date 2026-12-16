;*=====================================================================*/
;*    serrano/prgm/project/bigloo/5.0.x/comptime/Ast/private.scm       */
;*    -------------------------------------------------------------    */
;*    Author      :  Manuel Serrano                                    */
;*    Creation    :  Thu Jul 13 14:11:36 2000                          */
;*    Last change :  Wed Dec 16 16:20:23 2026 (serrano)                */
;*    Copyright   :  2000-26 Manuel Serrano                            */
;*    -------------------------------------------------------------    */
;*    Private constructino of the AST.                                 */
;*=====================================================================*/

;*---------------------------------------------------------------------*/
;*    The module                                                       */
;*---------------------------------------------------------------------*/
(module ast_private
   (import engine_param
	   ast_node
	   type_type
	   type_cache
	   type_env
           type_array
	   tools_shape
	   tools_error
	   object_class
	   object_slots
	   ast_sexp
	   ast_var)
   (export (private-node ::pair ::obj ::obj ::symbol ::obj)
	   (private-stamp::symbol)
	   (private-sexp?::bool ::pair)
	   (cast-sexp?::bool ::pair)
	   (cast-sexp-type::symbol ::pair)
	   (make-private-sexp::pair ::symbol ::symbol . objs)
	   (expand-meta ::pair ::procedure)))

;*---------------------------------------------------------------------*/
;*    *private-stamp* ...                                              */
;*    -------------------------------------------------------------    */
;*    This is a constant. It cannot be changed without bootstrapping   */
;*    because the heap refers to it.                                   */
;*---------------------------------------------------------------------*/
(define *private-stamp* '___bgl_private_stamp_mark)

;*---------------------------------------------------------------------*/
;*    private-stamp ...                                                */
;*---------------------------------------------------------------------*/
(define (private-stamp)
   *private-stamp*)

;*---------------------------------------------------------------------*/
;*    private-sexp? ...                                                */
;*---------------------------------------------------------------------*/
(define (private-sexp?::bool sexp)
   (eq? (car sexp) *private-stamp*))

;*---------------------------------------------------------------------*/
;*    cast-sexp? ...                                                   */
;*---------------------------------------------------------------------*/
(define (cast-sexp?::bool sexp)
   (when (private-sexp? sexp)
      (match-case sexp
	 ((?- cast ?- ?-) #t)
	 (else #f))))

;*---------------------------------------------------------------------*/
;*    cast-sexp-type ...                                               */
;*---------------------------------------------------------------------*/
(define (cast-sexp-type sexp)
   (match-case sexp
      ((?- cast ?type ?-) type)
      (else
       (error "cast-sexp-type" "Illegal cast sexp" sexp))))

;*---------------------------------------------------------------------*/
;*    private-node ...                                                 */
;*---------------------------------------------------------------------*/
(define (private-node sexp::pair stack loc site genv)
   
   (define (bigloodemangle f)
      (if (bigloo-mangled? f)
	  (bigloo-demangle f)
	  f ))

   (define (new-wide-instance type args-type expr*)
      (with-access::tclass type (wide-type its-super holder)
	 (with-access::tclass its-super (id slots)
	    (let ((len (length slots)))
	       (instantiate::new
		  (loc loc)
		  (type wide-type)
		  (args-type (drop args-type len))
		  (expr* expr*)
		  (side-effect #t)
		  (c-format ""))))))

   (define (new-instance type args-type expr*)
      (cond
	 ((isa? type tclass)
	  (with-access::tclass type (wide-type its-super holder)
	     (if (isa? wide-type wclass)
		 (with-access::tclass its-super (id slots)
		    (let* ((len (length slots))
			   (tmps (gensym 't))
			   (tmpw (gensym 'w))
			   (ns (instantiate::new
				  (loc loc)
				  (type its-super)
				  (args-type (take args-type len))
				  (expr* (take expr* len))
				  (side-effect #t)
				  (c-format "")))
			   (nw (instantiate::new
				  (loc loc)
				  (type wide-type)
				  (args-type (drop args-type len))
				  (expr* (drop expr* len))
				  (side-effect #t)
				  (c-format "")))
			   (nx `(let ((,tmps ,ns)
				      (,tmpw ,nw))
				   ((@ object-widening-set! __object) ,tmps ,tmpw)
				   ((@ object-class-num-set! __object)
				    ,tmps ((@ class-num __object)
					   (@ ,(global-id holder) ,(global-module holder))))
				   ,tmps)))
		       (sexp->node nx stack loc site genv)))
		 (instantiate::new
		    (loc loc)
		    (type type)
		    (args-type args-type)
		    (expr* expr*)
		    (side-effect #t)
		    (c-format "")))))
	 ((isa? type jclass)
	  (instantiate::new
		    (loc loc)
		    (type type)
		    (args-type args-type)
		    (expr* expr*)
		    (side-effect #t)
		    (c-format "")))))

   (with-trace 'ast_private "private-node"
      (trace-item "sexp=" sexp)
      (match-case sexp
	 ((?- getfield ?ftype ?otype ?field-ident ?field-name ?c-fmt ?obj)
	  (let ((tid (symbol-append otype '-
			(string->symbol
			   (bigloodemangle field-name))))
		(ftype (use-type! ftype loc))
		(otype (use-type! otype loc)))
	     (instantiate::getfield
		(loc loc)
		(type ftype)
		(otype otype)
		(fid field-ident)
		(fname field-name)
		(ftype ftype)
		(side-effect #f)
		(expr* (list (sexp->node obj stack loc 'value genv)))
		(effect (instantiate::feffect
			   (read (list tid))))
		(c-format c-fmt))))
	 ((?- setfield ?ftype ?otype ?field-ident ?field-name ?c-fmt . ?rest)
	  (let ((tid (symbol-append otype '-
			(string->symbol
			   (bigloodemangle field-name))))
		(otype (use-type! otype loc))
		(ftype (use-type! ftype loc)))
	     (instantiate::setfield
		(loc loc)
		(type *obj*)
		(otype otype)
		(fid field-ident)
		(fname field-name)
		(ftype ftype)
		(side-effect #t)
		(expr* (sexp*->node rest stack loc 'value genv))
		(effect (instantiate::feffect
			   (write (list tid))))
		(c-format c-fmt))))
	 ((?- new ?type)
	  (let ((ty (find-type/expr type sexp)))
	     (instantiate::new
		(loc loc)
		(type ty)
		(side-effect #t)
		(c-format ""))))
	 ((?- new/args ?type ?args)
	  (let ((ty (find-type/expr type sexp)))
	     (with-access::tclass ty (slots wide-type)
		(if (or (pair? slots) (null? slots))
		    (let ((args-type (filter-map (lambda (s)
						    (unless (>=fx (slot-virtual-num s) 0)
						       (slot-type s)))
					slots)))
		       (if (null? args)
			   (new-instance ty args-type '())
			   (new-instance ty args-type (sexp*->node args stack loc 'value genv))))
		    (error/loc "new" "Class definition is missing" type loc)))))
	 ((?- new/wide ?type ?args)
	  (let ((ty (find-type/expr type sexp)))
	     (with-access::tclass ty (slots wide-type)
		(if (or (pair? slots) (null? slots))
		    (let ((args-type (filter-map (lambda (s)
						    (unless (>=fx (slot-virtual-num s) 0)
						       (slot-type s)))
					slots)))
		       (if (null? args)
			   (new-wide-instance ty args-type '())
			   (new-wide-instance ty args-type (sexp*->node args stack loc 'value genv))))
		    (error/loc "new" "Class definition is missing" type loc)))))
	 ((?- new ?type (quote ?args-type) . ?rest)
	  (let* ((ty (find-type/expr type sexp))
		 (args-type (map (lambda (t) (use-type! t loc)) args-type)))
	     (if (null? rest)
		 (new-instance ty args-type '())
		 (new-instance ty args-type (sexp*->node rest stack loc 'value genv)))))
	 ((?- cast ?type ?exp)
	  (instantiate::cast
	     (loc loc)
	     (type (use-type! type loc))
	     (checked #f)
	     (arg (sexp->node exp stack loc site genv))))
	 ((?- cast-null ?type)
	  (instantiate::cast-null
	     (loc loc)
	     (type (use-type! type loc))
	     (c-format "")))
	 ((?- (or instanceof isa) ?type ?exp)
	  ;; isa to be removed
	  (instantiate::instanceof
	     (loc loc)
	     (type *bool*)
	     (class (use-type! type loc))
	     (expr* (list (sexp->node exp stack loc site genv)))
	     (effect (instantiate::feffect))
	     (c-format "")))
	 ((?- vlength ?vtype ?ftype ?otype (and (? string?) ?c-fmt) ?exp)
	  (let ((vtype (use-type! vtype loc))
		(otype (use-type! otype loc))
		(ftype (use-type! ftype loc)))
	     (instantiate::vlength
		(loc loc)
		(type otype)
		(vtype vtype)
		(ftype ftype)
		(c-format c-fmt)
		(expr* (list (sexp->node exp stack loc 'value genv)))
		(effect (instantiate::feffect)))))
	 ((?- (or vref vref-ur) ?vtype ?ftype ?otype (and (? string?) ?c-fmt) . ?rest)
	  (let ((ftype (use-type! ftype loc))
		(vtype (use-type! vtype loc))
		(otype (use-type! otype loc)))
	     (instantiate::vref
		(loc loc)
		(type ftype)
		(ftype ftype)
		(otype otype)
		(vtype vtype)
		(c-format c-fmt)
		(expr* (sexp*->node rest stack loc 'value genv))
		(unsafe (eq? (cadr sexp) 'vref-ur))
		(effect (instantiate::feffect
			   (read (list (type-id ftype))))))))
	 ((?- (or vset! vset-ur!) ?vtype ?ftype ?otype (and (? string?) ?c-fmt) . ?rest)
	  (let ((ftype (use-type! ftype loc))
		(vtype (use-type! vtype loc))
		(otype (use-type! otype loc)))
	     (instantiate::vset!
		(loc loc)
		(type *unspec*)
		(ftype ftype)
		(otype otype)
		(vtype vtype)
		(c-format c-fmt)
		(expr* (sexp*->node rest stack loc 'value genv))
		(unsafe (eq? (cadr sexp) 'vset-ur!))
		(effect (instantiate::feffect
			   (write (list (type-id ftype))))))))
	 ((?- valloc ?vtype ?ftype ?otype
	     (and (? string?) ?c-heap-fmt)
	     (and (? string?) ?c-stack-fmt)
	     (and (? boolean?) ?stack?) . ?rest)
	  (let ((ftype (use-type! ftype loc))
		(vtype (use-type! vtype loc))
		(otype (use-type! otype loc)))
	     (instantiate::valloc
		(loc loc)
		(type vtype)
		(ftype ftype)
		(otype otype)
		(c-format c-heap-fmt)
		(expr* (sexp*->node rest stack loc 'value genv)))))
	 ((?- unsafe ?type ?exp)
	  (instantiate::sequence
	     (loc loc)
	     (type (use-type! type loc))
	     (unsafe #t)
	     (nodes (list (sexp->node exp stack loc 'value genv)))))
	 ((?- meta ?type ?kwds ?body)
	  (instantiate::sequence
	     (loc loc)
	     (type (use-type! type loc))
	     (meta kwds)
	     (nodes (sexp*->node body stack loc 'value genv))))
         ((?- arith-op ?op . ?args)
          (instantiate::arith-op
	     (loc loc)
             (type *_*)
             (c-format "")
             (op op)
	     (expr* (sexp*->node args stack loc 'value genv))))
         ((?- new/array ?id ?size)
          (let ((ty (use-type! id loc)))
             (if (isa? ty tarray)
                 (with-access::tarray ty (item)
                    (instantiate::valloc
                       (loc loc)
                       (type ty)
                       (ftype item)
                       (otype *long*)
                       (c-format
                          (format "BGL_MAKE_ARRAY(~a, ~a, $2, $1)"
                             (type-name ty)
                             (type-name item)))
                       (expr* (list (sexp->node size stack loc 'value genv)
                                 (sexp->node id stack loc 'value genv)))))
                 (error "private-node"
                    (format "Type \"~a\" is not a tarray" id)
                    (shape ty)))))
	 (else
	  (error "private-node"
	     "Illegal private kind"
	     (if (pair? (cdr sexp)) (cadr sexp) sexp))))))

;*---------------------------------------------------------------------*/
;*    make-private-sexp ...                                            */
;*    -------------------------------------------------------------    */
;*    Build an private sexp. That is a sexp that can be processed by   */
;*    SEXP->NODE but that is not accessible from the user source code. */
;*    -------------------------------------------------------------    */
;*    The private stamp can't be gensymed because it has to traverse   */
;*    heap files.                                                      */
;*    -------------------------------------------------------------    */
;*    Private sexps block the macro-expansion (i.e., their arguments   */
;*    are never macro-expanded).                                       */
;*---------------------------------------------------------------------*/
(define (make-private-sexp::pair kind::symbol type-id::symbol . objs)
   (assert (kind) (memq kind '(getfield setfield new new/args
			       cast cast-null
			       instanceof
			       new-array vlength vref vset! valloc unsafe
			       vref-ur vset-ur! meta
                               arith-op new/array)))
   (cons* *private-stamp* kind type-id objs))

;*---------------------------------------------------------------------*/
;*    expand-meta ...                                                  */
;*---------------------------------------------------------------------*/
(define (expand-meta x e)
   (match-case x
      ((?- (and (? list?) ?keywords) . ?body)
       (make-private-sexp 'meta '_ keywords (map (lambda (x) (e x e)) body)))
      (else
       (error "meta" "bad syntax" x))))
       
