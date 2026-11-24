;*=====================================================================*/
;*    serrano/prgm/project/bigloo/5.0.x/comptime/Flx/walk.scm          */
;*    -------------------------------------------------------------    */
;*    Author      :  Manuel Serrano                                    */
;*    Creation    :  Tue Sep  7 05:11:17 2010                          */
;*    Last change :  Tue Nov 24 09:41:05 2026 (serrano)                */
;*    Copyright   :  2010-26 Manuel Serrano                            */
;*    -------------------------------------------------------------    */
;*    Optimize tagged binary operators by avoid useless tagging        */
;*    untagging operations. Typically, replaces:                       */
;*       (let ((z1::long (bint->long e1))                              */
;*             (z2::long e2))                                          */
;*          (long->bint (+ z1 z2)))                                    */
;*    with                                                             */
;*        ($addfx e1 (long->bint e2))                                  */
;*=====================================================================*/

;*---------------------------------------------------------------------*/
;*    The module                                                       */
;*---------------------------------------------------------------------*/
(module flx_walk
   (include "Engine/pass.sch"
	    "Ast/node.sch"
	    "Tools/location.sch")
   (import  tools_error
	    tools_shape
	    tools_location
	    type_cache
            type_env
	    ast_ident
	    ast_local
	    ast_env
	    ast_sexp
	    ast_private
	    ast_lvtype
	    ast_dump
	    ast_walk
	    engine_param
	    backend_backend)
   (export  (flx-walk! globals)
	    (init-flx-cache!)))

;*---------------------------------------------------------------------*/
;*    flx-walk! ...                                                    */
;*---------------------------------------------------------------------*/
(define (flx-walk! globals)
   (pass-prelude "Flx" init-flx-cache!) 
   (for-each flx-fun! globals)
   (pass-postlude globals clear-flx-cache!))

;*---------------------------------------------------------------------*/
;*    cache ...                                                        */
;*---------------------------------------------------------------------*/
(define *long->bint* #unspecified)
(define *bint->long* #unspecified)
(define *flxs* '())

;*---------------------------------------------------------------------*/
;*    init-flx-cache! ...                                              */
;*---------------------------------------------------------------------*/
(define (init-flx-cache!)
   (unless (pair? *flxs*)
      (set! *flxs*
	 (map (lambda (e)
		 (cons (find-global (get-genv) (car e))
                    (map (lambda (c)
                            (cons (find-type (car c))
                               (find-global (get-genv) (cadr c) 'foreign)))
                       (cdr e))))
            '((+ (long +fx) (bint +fx) (double +fl) (real +fl))))))
   #unspecified)

;*---------------------------------------------------------------------*/
;*    clear-flx-cache! ...                                             */
;*---------------------------------------------------------------------*/
(define (clear-flx-cache!)
   (set! *long->bint* #f)
   (set! *bint->long* #f)
   (set! *flxs* '()))

;*---------------------------------------------------------------------*/
;*    flx-fun! ...                                                     */
;*---------------------------------------------------------------------*/
(define (flx-fun! var::variable)
   (with-trace 'flx_walk "flx-fun!"
      (trace-item "var=" (shape var))
      (let ((fun (variable-value var)))
         (with-access::sfun fun (body type)
            (set! body (flx! body (variable-type var)))
            var))))

;*---------------------------------------------------------------------*/
;*    flx! ...                                                         */
;*---------------------------------------------------------------------*/
(define-walk-method (flx! node::node ty::type)
   (with-trace 'flx_walk "flx! ::node"
      (trace-item "node=" (typeof node))
      (trace-item "type=" (shape ty))
      (call-default-walker)))

;*---------------------------------------------------------------------*/
;*    flx! ::app ...                                                   */
;*---------------------------------------------------------------------*/
(define-walk-method (flx! node::app ty::type)
   (with-trace 'flx_walk "flx! ::app"
      (trace-item "node=" (typeof node))
      (trace-item "type=" (shape ty))
      (with-access::app node (fun args)
         (trace-item "fun=" (shape fun))
         (let ((e (assq (var-variable fun) *flxs*)))
            (call-default-walker)))))

;;; {*---------------------------------------------------------------------*}
;;; {*    flx! ::let-var ...                                              *}
;;; {*---------------------------------------------------------------------*}
;;; (define-walk-method (flx! node::let-var)
;;;    
;;;    (define (bint->long? expr)
;;;       (when (isa? expr app)
;;; 	 (let ((v (var-variable (app-fun expr))))
;;; 	    (eq? v *bint->long*))))
;;;    
;;;    (define (long->bint? expr)
;;;       (when (isa? expr app)
;;; 	 (let ((v (var-variable (app-fun expr))))
;;; 	    (eq? v *long->bint*))))
;;;    
;;;    (define (find-flx expr)
;;;       (when (isa? expr app)
;;; 	 (let ((v (var-variable (app-fun expr))))
;;; 	    (let ((c (assq v *flxs*)))
;;; 	       (when c (cdr c))))))
;;;    
;;;    (define (flx-double-int-letvar? bindings body)
;;;       ;; true iff:
;;;       ;;   - there are two arguments
;;;       ;;   - at least one is a conversion bint->long
;;;       ;;   - the return is a known flx converted to bint
;;;       (and (=fx (length bindings) 2)
;;; 	   (or (or (bint->long? (cdar bindings))
;;; 		   (eq? (variable-type (caar bindings)) *bint*)
;;; 		   (eq? (variable-type (caar bindings)) *long*))
;;; 	       (or (bint->long? (cdadr bindings))
;;; 		   (eq? (variable-type (caadr bindings)) *bint*)
;;; 		   (eq? (variable-type (caadr bindings)) *long*)))
;;; 	   (isa? body app)
;;; 	   (long->bint? body)
;;; 	   (find-flx (car (app-args body)))))
;;; 
;;;    (define (flx-simple-int-letvar? bindings body)
;;;       ;; true iff:
;;;       ;;   - there is only one variable
;;;       ;;   - at least one is a conversion bint->long
;;;       ;;   - the return is a known flx converted to bint
;;;       (and (=fx (length bindings) 1)
;;; 	   (bint->long? (cdar bindings))
;;; 	   (isa? body app)
;;; 	   (long->bint? body)
;;; 	   (find-flx (car (app-args body)))))
;;; 
;;;    (define (flx-bool-letvar? bindings body)
;;;       ;; true iff:
;;;       ;;   - there are two arguments
;;;       ;;   - both are conversions bint->long
;;;       ;;   - the operator is known
;;;       (and (app? body)
;;; 	   (=fx (length bindings) 2)
;;; 	   (and (bint->long? (cdar bindings))
;;; 		(bint->long? (cdadr bindings)))
;;; 	   (find-flx (car (app-args body)))))
;;; 
;;;    (define (bint::node expr::node)
;;;       (with-access::node expr (type)
;;; 	 (cond
;;; 	    ((eq? type *bint*)
;;; 	     expr)
;;; 	    ((bint->long? expr)
;;; 	     (car (app-args expr)))
;;; 	    (else
;;; 	     (instantiate::app
;;; 		(type *bint*)
;;; 		(fun (instantiate::ref
;;; 			(variable *long->bint*)
;;; 			(type *bint*)))
;;; 		(args (list expr)))))))
;;; 		
;;;    (define (tag-double-int-flx op node)
;;;       (with-access::let-var node (loc type bindings)
;;; 	 (instantiate::app
;;; 	    (type *bint*)
;;; 	    (fun (instantiate::ref
;;; 		    (variable op)
;;; 		    (type *bint*)))
;;; 	    (args (list
;;; 		     (bint (cdar bindings))
;;; 		     (bint (cdadr bindings)))))))
;;; 
;;;    (define (tag-simple-int-flx op node)
;;;       (with-access::let-var node (loc type bindings)
;;; 	 (let ((call (car (app-args (let-var-body node)))))
;;; 	    (with-access::app call (fun args)
;;; 	       (instantiate::app
;;; 		  (type *bint*)
;;; 		  (fun (instantiate::ref
;;; 			  (variable op)
;;; 			  (type *bint*)))
;;; 		  (args (list
;;; 			   (if (and (var? (car args))
;;; 				    (eq? (var-variable (car args))
;;; 				       (caar bindings)))
;;; 			       (bint (cdar bindings))
;;; 			       (bint (car args)))
;;; 			   (if (and (var? (cadr args))
;;; 				    (eq? (var-variable (cadr args))
;;; 				       (caar bindings)))
;;; 			       (bint (cdar bindings))
;;; 			       (bint (cadr args))))))))))
;;; 
;;;    (define (tag-bool-flx op node)
;;;       (with-access::let-var node (loc type bindings)
;;; 	 (instantiate::app
;;; 	    (type *bool*)
;;; 	    (fun (instantiate::ref
;;; 		    (variable op)
;;; 		    (type (variable-type op))))
;;; 	    (args (list
;;; 		     (bint (cdar bindings))
;;; 		     (bint (cdadr bindings)))))))
;;; 
;;;    (with-access::let-var node (bindings body type)
;;;       (cond
;;; 	 ((and (eq? type *bint*) (flx-double-int-letvar? bindings body))
;;; 	  =>
;;; 	  (lambda (op)
;;; 	     (tag-double-int-flx op node)))
;;; 	 ((and (eq? type *bint*) (flx-simple-int-letvar? bindings body))
;;; 	  =>
;;; 	  (lambda (op)
;;; 	     (tag-simple-int-flx op node)))
;;; 	 ((and (eq? type *bool*) (flx-bool-letvar? bindings body))
;;; 	  =>
;;; 	  (lambda (op)
;;; 	     (tag-bool-flx op node)))
;;; 	 (else
;;; 	  (call-default-walker)))))
