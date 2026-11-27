;*=====================================================================*/
;*    serrano/prgm/project/bigloo/5.0.x/comptime/Arithop/walk.scm      */
;*    -------------------------------------------------------------    */
;*    Author      :  Manuel Serrano                                    */
;*    Creation    :  Fri Nov 27 08:15:14 2026                          */
;*    Last change :  Fri Nov 27 08:48:14 2026 (serrano)                */
;*    Copyright   :  2026 Manuel Serrano                               */
;*    -------------------------------------------------------------    */
;*    Arithmetic operator expansion                                    */
;*=====================================================================*/

;*---------------------------------------------------------------------*/
;*    The module                                                       */
;*---------------------------------------------------------------------*/
(module arithop_walk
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
   (export  (arithop-walk! globals)))

;*---------------------------------------------------------------------*/
;*    arithop-walk! ...                                                */
;*---------------------------------------------------------------------*/
(define (arithop-walk! globals)
   (pass-prelude "Arithop" init-arithop-cache!) 
   (for-each arithop-fun! globals)
   (pass-postlude globals clear-arithop-cache!))

;*---------------------------------------------------------------------*/
;*    cache ...                                                        */
;*---------------------------------------------------------------------*/
(define *2+* #unspecified)
(define *2-* #unspecified)
(define *2** #unspecified)
(define *2/* #unspecified)

(define *fx+* #unspecified)
(define *fx-* #unspecified)
(define *fx** #unspecified)
(define *fx/* #unspecified)

(define *fx-type* #unspecified)

;*---------------------------------------------------------------------*/
;*    init-arithop-cache! ...                                          */
;*---------------------------------------------------------------------*/
(define (init-arithop-cache!)
   (let ((env (get-genv)))
      
      (set! *2+* (find-global/module env '2+ '__r4_numbers_6_5))
      (set! *2-* (find-global/module env '2- '__r4_numbers_6_5))
      (set! *2** (find-global/module env '2* '__r4_numbers_6_5))
      (set! *2/* (find-global/module env '2/ '__r4_numbers_6_5))
      
      (cond
         ((and *arithmetic-overflow* *arithmetic-new-overflow*)
          (set! *fx+* (find-global/module env '+fx/ov '__r4_numbers_6_5_fixnum))
          (set! *fx-* (find-global/module env '-fx/ov '__r4_numbers_6_5_fixnum))
          (set! *fx** (find-global/module env '*fx/ov '__r4_numbers_6_5_fixnum))
          (set! *fx/* (find-global/module env '/fx/ov '__r4_numbers_6_5_fixnum))
          (set! *fx-type* *obj*))
         (*arithmetic-overflow*
          (set! *fx+* (find-global/module env '+fx-safe '__bignum))
          (set! *fx-* (find-global/module env '-fx-safe '__bignum))
          (set! *fx** (find-global/module env '*fx-safe '__bignum))
          (set! *fx/* (find-global/module env '/fx-safe '__bignum))
          (set! *fx-type* *obj*))
         (else
          (set! *fx+* (find-global/module env '+fx '__r4_numbers_6_5_fixnum))
          (set! *fx-* (find-global/module env '-fx '__r4_numbers_6_5_fixnum))
          (set! *fx** (find-global/module env '*fx '__r4_numbers_6_5_fixnum))
          (set! *fx/* (find-global/module env '/fx '__r4_numbers_6_5_fixnum))
          (set! *fx-type* *long*)))
      
      #unspecified))

;*---------------------------------------------------------------------*/
;*    clear-arithop-cache! ...                                         */
;*---------------------------------------------------------------------*/
(define (clear-arithop-cache!)
   (set! *2+* #unspecified)
   (set! *2-* #unspecified)
   (set! *2** #unspecified)
   (set! *2/* #unspecified)
   (set! *fx+* #unspecified)
   (set! *fx-* #unspecified)
   (set! *fx** #unspecified)
   (set! *fx/* #unspecified)
   (set! *fx-type* #unspecified))

;*---------------------------------------------------------------------*/
;*    arithop-fun! ...                                                 */
;*---------------------------------------------------------------------*/
(define (arithop-fun! var::variable)
   (with-trace 'arithop_walk "arithop-fun!"
      (trace-item "var=" (shape var))
      (let ((fun (variable-value var)))
         (with-access::sfun fun (body type)
            (set! body (arithop! body (variable-type var)))
            var))))

;*---------------------------------------------------------------------*/
;*    arithop! ...                                                     */
;*---------------------------------------------------------------------*/
(define-walk-method (arithop! node::node ty::type)
   (with-trace 'arithop_walk "arithop! ::node"
      (trace-item "node=" (typeof node))
      (trace-item "type=" (shape ty))
      (call-default-walker)))

;*---------------------------------------------------------------------*/
;*    operators ...                                                    */
;*---------------------------------------------------------------------*/
(define (operators id)
   (case id
      ((+) (values *fx+* *2+*))
      ((-) (values *fx-* *2-*))
      ((*) (values *fx** *2**))
      ((/) (values *fx/* *2/*))
      (else (error "arithop!" "Illegal operator" id))))

;*---------------------------------------------------------------------*/
;*    is-fixnum? ...                                                   */
;*---------------------------------------------------------------------*/
(define (is-fixnum? node::node)
   (cond
      ((isa? node literal)
       (with-access::literal node (value)
          (fixnum? value)))
      ((isa? node ref)
       (with-access::ref node (variable)
          (let ((tv (variable-type variable)))
             (or (eq? tv *int*)
                 (eq? tv *long*)
                 (eq? tv *bint*)
                 (eq? tv *integer*)))))
      (else
       #f)))
            
;*---------------------------------------------------------------------*/
;*    is-fast-flonum? ...                                              */
;*---------------------------------------------------------------------*/
(define (is-fast-flonum? node::node)
   (when (isa? node literal)
      (with-access::literal node (value)
         (when (flonum? value)
            ($fast-flonum? value)))))
   
;*---------------------------------------------------------------------*/
;*    arithop! ::arith-op ...                                          */
;*---------------------------------------------------------------------*/
(define-walk-method (arithop! node::arith-op ty::type)
   (with-trace 'arithop_walk "arithop! ::arith-op"
      (trace-item "node=" (typeof node))
      (trace-item "type=" (shape ty))
      (with-access::arith-op node (op expr* loc)
         (bind-values (fx gen)
            (operators op)
            (let ((a (car expr*))
                  (b (cadr expr*)))
               (cond
                  ((is-fixnum? a)
                   (if (is-fixnum? b)
                       (instantiate::app
                          (type *fx-type*)
                          (fun (instantiate::ref
                                  (type *fx-type*)
                                  (variable fx)))
                          (args expr*))
                       (instantiate::app
                          (type *obj*)
                          (fun (instantiate::ref
                                  (type *obj*)
                                  (variable gen)))
                          (args expr*))))
                   (else
                    (instantiate::app
                       (type *obj*)
                       (fun (instantiate::ref
                               (type *obj*)
                               (variable gen)))
                       (args expr*)))))))))
