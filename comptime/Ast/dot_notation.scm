;*=====================================================================*/
;*    .../prgm/project/bigloo/5.0.x/comptime/Ast/dot_notation.scm      */
;*    -------------------------------------------------------------    */
;*    Author      :  Manuel Serrano                                    */
;*    Creation    :  Thu Nov  3 10:23:30 2011                          */
;*    Last change :  Fri Dec  4 14:33:43 2026 (serrano)                */
;*    Last change :  Sun Apr 12 18:55:04 2026 (serrano)                */
;*    Copyright   :  2011-26 Manuel Serrano                            */
;*    -------------------------------------------------------------    */
;*    dot notation for object access                                   */
;*=====================================================================*/

;*---------------------------------------------------------------------*/
;*    The module                                                       */
;*---------------------------------------------------------------------*/
(module ast_dotnotation
   
   (include "Tools/trace.sch"
      "Tools/location.sch")
   
   (import  tools_error
      tools_shape
      tools_progn
      tools_location
      tools_misc
      tools_dsssl
      type_type
      type_env
      type_cache
      type_typeof
      type_array
      object_class
      object_slots
      object_tools
      engine_param
      backend_backend
      ast_ident
      ast_env
      ast_var
      ast_node
      ast_build
      ast_pragma
      ast_labels
      ast_let
      ast_exit
      ast_app
      ast_apply
      ast_private
      effect_feffect
      ast_sexp)
   
   (export (field-access::pair ::symbol ::symbol #!optional write-allow)
      (dot-ref->node::node ::variable ::obj ::pair ::pair-nil ::obj ::symbol ::obj)
      (dot-set->node::node ::getfield ::obj stack loc site genv)
      
      (field-ref->node::node ::obj ::pair stack ::obj ::symbol ::obj)
      (field-set->node::node ::obj ::obj ::pair stack ::obj ::symbol ::obj)
      (field-call->node::obj ::obj ::symbol ::pair-nil ::pair stack ::obj ::symbol ::obj)
      
      (vector-ref->node::node ::obj ::pair stack ::obj ::symbol ::obj)
      (vector-set->node::node ::obj ::obj ::pair stack ::obj ::symbol ::obj)))

;*---------------------------------------------------------------------*/
;*    __bigloo__ ...                                                   */
;*---------------------------------------------------------------------*/
(define __bigloo__
   (string->symbol "#!bigloo"))
(define __bigloo_wallow__
   (string->symbol "#!bigloo_wallow"))

;*---------------------------------------------------------------------*/
;*    field-access ...                                                 */
;*---------------------------------------------------------------------*/
(define (field-access var field #!optional write-allow)
   `(-> ,(if write-allow __bigloo_wallow__ __bigloo__) ,var ,field))

;*---------------------------------------------------------------------*/
;*    source->field ...                                                */
;*---------------------------------------------------------------------*/
(define (source->field l)
   (if (or (eq? (car l) __bigloo__) (eq? (car l) __bigloo_wallow__))
       (cdr l)
       l))

;*---------------------------------------------------------------------*/
;*    pp-type-name ...                                                 */
;*---------------------------------------------------------------------*/
(define (pp-type-name ty::symbol)
   (if (eq? ty '_)
       'obj
       ty))

;*---------------------------------------------------------------------*/
;*    field-ref ...                                                    */
;*---------------------------------------------------------------------*/
(define (field-ref::node id node::node type::type slots::pair stack loc site genv)
   (let loop ((node node)
	      (klass type)
	      (slots slots))
      (cond
	 ((null? slots)
	  node)
	 ((not (or (tclass? klass) (jclass? klass) (wclass? klass)))
          (cond
             ((and (eq? klass *vector*) (eq? (car slots) 'length))
              (let* ((nx `((@ vector-length __r4_vectors_6_8) ,node))
                     (nx (econs (car nx) (cdr nx) loc)))
                 (sexp->node nx stack loc site genv)))
             ((and (eq? klass *bstring*) (eq? (car slots) 'length))
              (let* ((nx `((@ string-length __r4_strings_6_7) ,node))
                     (nx (econs (car nx) (cdr nx) loc)))
                 (sexp->node nx stack loc site genv)))
             (else
              (error-sexp->node
                 (format "Static type \"::~a\" is not a class"
                    (pp-type-name (type-id klass)))
                 id
                 (or (node-loc node) loc) genv))))
	 (else
	  (let ((slot (find-class-slot klass (car slots))))
	     (if (not slot)
		 (error-sexp->node
		    (format "Class \"~a\" has no field named \"~a\""
		       (type-id klass) (car slots) genv)
		    exp loc genv)
		 (let ((node (make-field-ref slot node stack loc site genv)))
		    (loop node (slot-type slot) (cdr slots)))))))))

;*---------------------------------------------------------------------*/
;*    dot-ref->node ...                                                */
;*---------------------------------------------------------------------*/
(define (dot-ref->node::node v::variable tname slots::pair stack loc site genv)
   (let ((ty (if (eq? tname #unspecified)
		 (variable-type v)
		 (use-type! (string->symbol tname) loc)))
	 (node (instantiate::ref
		  (loc loc)
		  (type *_*)
		  (variable v))))
      (field-ref (variable-id v) node ty slots stack loc site genv)))

;*---------------------------------------------------------------------*/
;*    dot-set->node ...                                                */
;*---------------------------------------------------------------------*/
(define (dot-set->node::node get::getfield val stack loc site genv)
   (with-access::getfield get (expr* fid ftype otype)
      (let ((slot (find-class-slot otype fid)))
	 (if (slot-read-only? slot)
	     (error-sexp->node
		(format "Field read-only \"~a\"" slot)
		exp loc genv)
	     (make-field-set! slot (car expr*) val stack loc site genv)))))
	  
;*---------------------------------------------------------------------*/
;*    field-ref->node ...                                              */
;*---------------------------------------------------------------------*/
(define (field-ref->node l exp stack loc site genv)
   
   (define (field-ref type node slots)
      (let loop ((node node)
		 (klass type)
		 (slots slots))
	 (cond
	    ((null? slots)
	     node)
	    ((not (or (tclass? klass) (jclass? klass) (wclass? klass)))
             (cond
                ((and (eq? klass *vector*) (eq? (car slots) 'length))
                 (let ((nx (localize exp
                              `((@ vector-length __r4_vectors_6_8) ,node))))
                    (sexp->node nx stack loc site genv)))
                ((and (eq? klass *bstring*) (eq? (car slots) 'length))
                 (let ((nx (localize exp
                              `((@ string-length __r4_strings_6_7) ,node))))
                    (sexp->node nx stack loc site genv)))
                (else
                 (error-sexp->node
                    (format "Static type (~a) is not a class"
                       (pp-type-name (type-id klass)))
                    exp
                    (or (node-loc node) loc) genv))))
	    (else
	     (let ((slot (find-class-slot klass (car slots))))
		(if (not slot)
		    (error-sexp->node
		       (format "Class \"~a\" has no field named \"~a\""
			  (type-id klass) (car slots) genv)
		       exp loc genv)
		    (let ((node (make-field-ref slot node stack loc site genv)))
		       (loop node (slot-type slot) (cdr slots)))))))))

   (with-trace 'ast_dotnotationn "field-ref->node"
      (trace-item "l=" l)
      (trace-item "exp=" exp)
      (let* ((l2 (source->field l))
	     (v (car l2))
	     (loc (find-location/loc l loc)))
	 (if (and (symbol? v) (typed-ident? v))
	     (let* ((tv (parse-id v loc))
		    (node (sexp->node (car tv) stack loc site genv)))
		(cond
		   ((var? node)
		    (field-ref (cdr tv) node (cdr l2)))
		   ((= *nb-error-on-pass* 0)
		    (error-sexp->node "Unbound variable" exp loc genv))
		   (else
		    node)))
	     (let ((node (sexp->node v stack loc site genv)))
		(cond
		   ((cast? node)
		    (with-access::cast node (arg type)
		       (if (var? arg)
			   (field-ref type node (cdr l2))
			   (error-sexp->node "Illegal -> (casted argument not a variable)" exp loc genv))))
		   ((var? node)
		    (with-access::variable (var-variable node) (type)
		       (field-ref type node (cdr l2))))
		   ((= *nb-error-on-pass* 0)
		    (error-sexp->node "Unbound variable" exp loc genv))
		   (else
		    node)))))))

;*---------------------------------------------------------------------*/
;*    field-set->node ...                                              */
;*---------------------------------------------------------------------*/
(define (field-set->node l val exp stack loc site genv)
   
   (define (field-set type node slots)
      (let loop ((node node)
		 (klass type)
		 (slots slots))
	 (if (not (or (tclass? klass) (jclass? klass) (wclass? klass)))
	     (error-sexp->node
		(format "Static type \"::~a\" is not a class"
		   (pp-type-name (type-id klass)))
		exp
		(or (node-loc node) loc) genv)
	     (let ((slot (find-class-slot klass (car slots))))
		(cond
		   ((not slot)
		    (error-sexp->node
		       (format "Class \"~a\" has no field \"~a\""
			  (type-id klass) (car slots))
		       exp loc genv))
		   ((null? (cdr slots))
		    (if (and (slot-read-only? slot)
			     (not (eq? (car l) __bigloo_wallow__)))
			(error-sexp->node
			   (format "Field read-only \"~a\"" slot)
			   exp
			   loc genv)
			(make-field-set! slot node val stack loc site genv)))
		   (else
		    (let ((node (make-field-ref slot node stack loc site genv)))
		       (loop node (slot-type slot) (cdr slots)))))))))

   (with-trace 'ast_dotnotationn "field-set->node"
      (trace-item "l=" l)
      (trace-item "val=" val)
      (trace-item "exp=" exp)
      (let* ((l2 (source->field l))
	     (v (car l2))
	     (loc (find-location/loc l loc))
	     (val (sexp->node val stack loc site genv)))
	 (if (and (symbol? v) (typed-ident? v))
	     (let* ((tv (parse-id v loc))
		    (node (sexp->node (car tv) stack loc site genv)))
		(cond
		   ((var? node)
		    (field-set (cdr tv) node (cdr l2)))
		   ((= *nb-error-on-pass* 0)
		    (error-sexp->node "Unbound variable" exp loc genv))
		   (else
		    node)))
	     (let ((node (sexp->node v stack loc site genv)))
		(cond
		   ((cast? node)
		    (with-access::cast node (arg type)
		       (if (var? arg)
			   (field-set type node (cdr l2))
			   (error-sexp->node "Illegal ->" exp loc genv))))
		   ((var? node)
		    (with-access::variable (var-variable node) (type)
		       (field-set type node (cdr l2))))
		   ((= *nb-error-on-pass* 0)
		    (error-sexp->node "Unbound variable" exp loc genv))
		   (else
		    node)))))))

;*---------------------------------------------------------------------*/
;*    make-field-ref ...                                               */
;*---------------------------------------------------------------------*/
(define (make-field-ref slot obj stack loc site genv)
   (if (slot-getter slot)
       (let* ((vnum (slot-virtual-num slot))
              (exp `((@ call-virtual-getter __object) ,obj ,vnum)))
          (sexp->node exp stack loc site genv))
       (let ((priv (make-class-ref (slot-class-owner slot) slot obj)))
          ;; instead of (SLOT-CLASS-OWNER SLOT), the class used to find
          ;; the slot (see find-class-lot in FIELD-REF->NODE) was used here
          (private-node priv stack loc site genv))))

;*---------------------------------------------------------------------*/
;*    make-field-set! ...                                              */
;*---------------------------------------------------------------------*/
(define (make-field-set! slot obj val stack loc site genv)
   (cond
      ((slot-setter slot)
       (let* ((vnum (slot-virtual-num slot))
              (exp `((@ call-virtual-setter __object) ,obj ,vnum ,val)))
          (sexp->node exp stack loc site genv)))
      (else
       (let ((priv (make-class-set! (slot-class-owner slot) slot obj val)))
          ;; see MAKE-FIELD-REF for the remark about (SLOT-CLASS-OWNER SLOT)
          (private-node priv stack loc site genv)))))

;*---------------------------------------------------------------------*/
;*    field-call->node ...                                             */
;*---------------------------------------------------------------------*/
(define (field-call->node e field args x stack loc site genv)
   
   (define (find-method ty::jclass field)
      (let ((id (string->symbol (format "~a.~a" (type-id ty) field))))
	 (with-access::jclass ty (methods its-super)
	    (or (find (lambda (m) (eq? m id)) methods)
		(and its-super (find-method its-super id))))))
   
   (let* ((ne (sexp->node e stack loc site genv))
	  (ty (get-type ne #t)))
      (cond
	 ((not (or (tclass? ty) (jclass? ty) (wclass? ty)))
	  (error-sexp->node
	     (format "Static type \"::~a\" is not a class"
		(pp-type-name (type-id ty)))
	     x loc genv))
	 ((jclass? ty)
	  (with-access::jclass ty (id)
	     (let ((m (find-method ty field)))
		(if m
		    (let ((nx (localize x `(,m ,ne ,@args))))
		       (sexp->node nx stack loc site genv))
		    (error-sexp->node
		       (format "Class ~a has no such virtual method \"~a\""
			  id field)
		       x loc genv)))))
	 (else
          (let ((f (gensym 'f)))
             (let ((nx (localize x `(let ((,f (-> ,ne ,field))) (,f ,@args)))))
                (sexp->node nx stack loc site genv)))))))

;*---------------------------------------------------------------------*/
;*    vector-ref->node ...                                             */
;*---------------------------------------------------------------------*/
(define (vector-ref->node l exp stack loc site genv)
   
   (define (vref type::tarray node indexes)
      (let loop ((node node)
		 (array type)
		 (indexes indexes))
	 (cond
	    ((null? indexes)
	     node)
            ((eq? array *vector*)
             (let* ((inode (sexp->node (car indexes) stack loc site genv))
                    (vnode (make-private-sexp 'vref (type-id array)
                              'obj 'long node inode)))
                (if (null? (cdr indexes))
                    vnode
                    (loop vnode 'obj (cdr indexes)))))
	    ((not (isa? array tarray))
             (error-sexp->node
                (format "Static type \"::~a\" is neither an array or a vector"
                   (pp-type-name (type-id array)))
                exp
                (or (node-loc node) loc) genv))
	    (else
             (with-access::tarray array (tyitem)
                (let* ((inode (sexp->node (car indexes) stack loc site genv))
                       (vnode (make-private-sexp 'vref (type-id array)
                                 (type-id tyitem) 'long node inode)))
                   (if (null? (cdr indexes))
                       vnode
                       (loop vnode tyitem (cdr indexes)))))))))

   (with-trace 'ast_dotnotationn "vref->node"
      (trace-item "l=" l)
      (trace-item "exp=" exp)
      (let* ((l2 (source->field l))
	     (v (car l2))
	     (loc (find-location/loc l loc)))
	 (if (and (symbol? v) (typed-ident? v))
	     (let* ((tv (parse-id v loc))
		    (node (sexp->node (car tv) stack loc site genv)))
		(cond
		   ((var? node)
		    (vref (cdr tv) node (cdr l2)))
		   ((= *nb-error-on-pass* 0)
		    (error-sexp->node "Unbound variable" exp loc genv))
		   (else
		    node)))
	     (let ((node (sexp->node v stack loc site genv)))
		(cond
		   ((cast? node)
		    (with-access::cast node (arg type)
		       (if (var? arg)
			   (vref type node (cdr l2))
			   (error-sexp->node "Illegal -> (casted argument not a variable)" exp loc genv))))
		   ((var? node)
		    (with-access::variable (var-variable node) (type)
		       (vref type node (cdr l2))))
		   ((= *nb-error-on-pass* 0)
		    (error-sexp->node "Unbound variable" exp loc genv))
		   (else
		    node)))))))

;*---------------------------------------------------------------------*/
;*    vector-set->node ...                                             */
;*---------------------------------------------------------------------*/
(define (vector-set->node l val exp stack loc site genv)
   
   (define (vset type node indexes)
      (let loop ((node node)
		 (array type)
		 (indexes indexes))
	 (cond
            ((not (or (eq? array *vector*) (isa? array tarray)))
	     (error-sexp->node
		(format "Static type \"::~a\" is neither an array or a vector"
		   (pp-type-name (type-id array)))
		exp
		(or (node-loc node) loc) genv))
            ((eq? array *vector*)
             (let ((inode (sexp->node (car indexes) stack loc site genv)))
                (if (null? (cdr indexes))
                    (make-private-sexp 'vset! (type-id array)
                       'obj 'long node inode val)
                    (let ((vnode (make-private-sexp 'verf (type-id array)
                                    'obj 'long node inode)))
                       (loop vnode 'obj (cdr indexes))))))
            (else
             (let ((inode (sexp->node (car indexes) stack loc site genv)))
                (if (null? (cdr indexes))
                    (make-private-sexp 'vset! (type-id array)
                       *obj* 'long node inode val)
                    (with-access::tarray array (tyitem)
                       (let ((vnode (make-private-sexp 'verf (type-id array)
                                       (type-id tyitem) 'long node inode)))
                          (loop vnode tyitem (cdr indexes))))))))))
   
   (with-trace 'ast_dotnotationn "vset->node"
      (trace-item "l=" l)
      (trace-item "val=" val)
      (trace-item "exp=" exp)
      (let* ((l2 (source->field l))
	     (v (car l2))
	     (loc (find-location/loc l loc))
	     (val (sexp->node val stack loc site genv)))
	 (if (and (symbol? v) (typed-ident? v))
	     (let* ((tv (parse-id v loc))
		    (node (sexp->node (car tv) stack loc site genv)))
		(cond
		   ((var? node)
		    (vset (cdr tv) node (cdr l2)))
		   ((= *nb-error-on-pass* 0)
		    (error-sexp->node "Unbound variable" exp loc genv))
		   (else
		    node)))
	     (let ((node (sexp->node v stack loc site genv)))
		(cond
		   ((cast? node)
		    (with-access::cast node (arg type)
		       (if (var? arg)
			   (vset type node (cdr l2))
			   (error-sexp->node "Illegal ->" exp loc genv))))
		   ((var? node)
		    (with-access::variable (var-variable node) (type)
		       (vset type node (cdr l2))))
		   ((= *nb-error-on-pass* 0)
		    (error-sexp->node "Unbound variable" exp loc genv))
		   (else
		    node)))))))

