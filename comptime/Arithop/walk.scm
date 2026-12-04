;*=====================================================================*/
;*    serrano/prgm/project/bigloo/5.0.x/comptime/Arithop/walk.scm      */
;*    -------------------------------------------------------------    */
;*    Author      :  Manuel Serrano                                    */
;*    Creation    :  Fri Nov 27 08:15:14 2026                          */
;*    Last change :  Thu Dec  3 20:22:14 2026 (serrano)                */
;*    Copyright   :  2026 Manuel Serrano                               */
;*    -------------------------------------------------------------    */
;*    Delayed arithmetic operator expansion                            */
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
            type_typeof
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
   (for-each assign-temp-type-fun! globals)
   (for-each arithop-fun! globals)
   (pass-postlude globals clear-arithop-cache!))

;*---------------------------------------------------------------------*/
;*    cache ...                                                        */
;*---------------------------------------------------------------------*/
(define *2+* #unspecified)
(define *2-* #unspecified)
(define *2** #unspecified)
(define *2/* #unspecified)
(define *2<* #unspecified)
(define *2<=* #unspecified)
(define *2>* #unspecified)
(define *2>=* #unspecified)
(define *2=* #unspecified)

(define *fx+* #unspecified)
(define *fx-* #unspecified)
(define *fx** #unspecified)
(define *fx/* #unspecified)

(define *$fx+* #unspecified)
(define *$fx-* #unspecified)
(define *$fx** #unspecified)
(define *$fx/* #unspecified)
(define *$fx<* #unspecified)
(define *$fx<=* #unspecified)
(define *$fx>* #unspecified)
(define *$fx>=* #unspecified)
(define *$fx=* #unspecified)

(define *fx-type* #unspecified)

(define *fl+* #unspecified)
(define *fl-* #unspecified)
(define *fl** #unspecified)
(define *fl/* #unspecified)
(define *fl<* #unspecified)
(define *fl<=* #unspecified)
(define *fl>* #unspecified)
(define *fl>=* #unspecified)
(define *fl=* #unspecified)

(define *fixnum?* #f)
(define *flonum?* #f)
(define *fast-flonum?* #f)
(define *fast-real->double* #f)

;*---------------------------------------------------------------------*/
;*    init-arithop-cache! ...                                          */
;*---------------------------------------------------------------------*/
(define (init-arithop-cache!)
   (let ((env (get-genv)))
      
      (set! *2+* (find-global/module env '2+ '__r4_numbers_6_5))
      (set! *2-* (find-global/module env '2- '__r4_numbers_6_5))
      (set! *2** (find-global/module env '2* '__r4_numbers_6_5))
      (set! *2/* (find-global/module env '2/ '__r4_numbers_6_5))
      (set! *2<* (find-global/module env '2< '__r4_numbers_6_5))
      (set! *2<=* (find-global/module env '2<= '__r4_numbers_6_5))
      (set! *2>* (find-global/module env '2> '__r4_numbers_6_5))
      (set! *2>=* (find-global/module env '2>= '__r4_numbers_6_5))
      (set! *2=* (find-global/module env '2= '__r4_numbers_6_5))
      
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

      (set! *$fx+* (find-global/module env '$+fx 'foreign))
      (set! *$fx-* (find-global/module env '$-fx 'foreign))
      (set! *$fx** (find-global/module env '$*fx 'foreign))
      (set! *$fx/* (find-global/module env '$/fx 'foreign))
      (set! *$fx<* (find-global/module env '$<fx 'foreign))
      (set! *$fx<=* (find-global/module env '$<=fx 'foreign))
      (set! *$fx>* (find-global/module env '$>fx 'foreign))
      (set! *$fx>=* (find-global/module env '$>=fx 'foreign))
      (set! *$fx=* (find-global/module env '$=fx 'foreign))
          
      (set! *fl+* (find-global/module env '+fl '__r4_numbers_6_5_flonum))
      (set! *fl-* (find-global/module env '-fl '__r4_numbers_6_5_flonum))
      (set! *fl** (find-global/module env '*fl '__r4_numbers_6_5_flonum))
      (set! *fl/* (find-global/module env '/fl '__r4_numbers_6_5_flonum))
      (set! *fl>* (find-global/module env '>fl '__r4_numbers_6_5_flonum))
      (set! *fl>=* (find-global/module env '>=fl '__r4_numbers_6_5_flonum))
      (set! *fl<* (find-global/module env '<fl '__r4_numbers_6_5_flonum))
      (set! *fl<=* (find-global/module env '<=fl '__r4_numbers_6_5_flonum))
      (set! *fl=* (find-global/module env '=fl '__r4_numbers_6_5_flonum))
          
      (set! *fixnum?* (find-global env '$fixnum? 'foreign))
      (set! *flonum?* (find-global env '$flonum? 'foreign))
      (set! *fast-flonum?* (find-global env '$fast-flonum? 'foreign))
      (set! *fast-real->double* (find-global env '$fast-real->double 'foreign))
      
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
   
   (set! *$fx+* #unspecified)
   (set! *$fx-* #unspecified)
   (set! *$fx** #unspecified)
   (set! *$fx/* #unspecified)
   (set! *$fx<* #unspecified)
   (set! *$fx<=* #unspecified)
   (set! *$fx>* #unspecified)
   (set! *$fx>=* #unspecified)
   (set! *$fx=* #unspecified)
   
   (set! *fx-type* #unspecified)

   (set! *fl+* #unspecified)
   (set! *fl-* #unspecified)
   (set! *fl** #unspecified)
   (set! *fl/* #unspecified)
   (set! *fl<* #unspecified)
   (set! *fl<=* #unspecified)
   (set! *fl>* #unspecified)
   (set! *fl>=* #unspecified)
   (set! *fl=* #unspecified)
   
   (set! *fixnum?* #f)
   (set! *flonum?* #f)
   (set! *fast-flonum?* #f)
   (set! *fast-real->double* #f))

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
;*    arithop! ::let-var ...                                           */
;*---------------------------------------------------------------------*/
(define-walk-method (arithop! node::let-var ty::type)
   (with-trace 'arithop_walk "arithop! ::let-var"
      (trace-item "node=" (typeof node))
      (trace-item "type=" (shape ty))
      (with-access::let-var node (bindings body)
         (for-each (lambda (b)
                      (set-cdr! b (arithop! (cdr b) (variable-type (car b)))))
            bindings)
         (set! body (arithop! body ty))
         node)))

;*---------------------------------------------------------------------*/
;*    operators ...                                                    */
;*---------------------------------------------------------------------*/
(define (operators id)
   (case id
      ((+) (values *fx+* *$fx+* *fl+* *2+*))
      ((-) (values *fx-* *$fx-* *fl-* *2-*))
      ((*) (values *fx** *$fx** *fl** *2**))
      ((/) (values *fx/* *$fx/* *fl/* *2/*))
      ((<) (values *$fx<* *$fx<* *fl<* *2<*))
      ((<=) (values *$fx<=* *$fx<=* *fl<=* *2<=*))
      ((>) (values *$fx>* *$fx>* *fl>* *2>*))
      ((>=) (values *$fx>=* *$fx>=* *fl>=* *2>=*))
      ((=) (values *$fx=* *$fx=* *fl=* *2=*))
      (else (error "arithop!" "Illegal operator" id))))

;*---------------------------------------------------------------------*/
;*    is-fixnum? ...                                                   */
;*---------------------------------------------------------------------*/
(define (is-fixnum? node::node)
   (let ((ty (get-type node #f)))
      (cond
         ((or (eq? ty *long*) (eq? ty *int*) (eq? ty *integer*) (eq? ty *bint*))
          #t)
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
          #f))))
            
;*---------------------------------------------------------------------*/
;*    is-fast-flonum? ...                                              */
;*---------------------------------------------------------------------*/
(define (is-fast-flonum? node::node)
   (when (isa? node literal)
      (with-access::literal node (value)
         (when (flonum? value)
            ($fast-flonum? value)))))

;*---------------------------------------------------------------------*/
;*    is-flonum? ...                                                   */
;*---------------------------------------------------------------------*/
(define (is-flonum? node::node)
   (let ((ty (get-type node #f)))
      (cond
         ((or (eq? ty *breal*) (eq? ty *real*))
          #t)
         ((isa? node literal)
          (with-access::literal node (value)
             (flonum? value)))
         ((isa? node ref)
          (with-access::ref node (variable)
             (let ((tv (variable-type variable)))
                (or (eq? tv *breal*)
                    (eq? tv *real*)))))
         (else
          #f))))

;*---------------------------------------------------------------------*/
;*    new-ref ...                                                      */
;*---------------------------------------------------------------------*/
(define (new-ref loc var::variable)
   (instantiate::ref (type (variable-type var)) (variable var)))

;*---------------------------------------------------------------------*/
;*    dup-ref ...                                                      */
;*---------------------------------------------------------------------*/
(define (dup-ref r::ref)
   (duplicate::ref r))

;*---------------------------------------------------------------------*/
;*    new-app ...                                                      */
;*---------------------------------------------------------------------*/
(define (new-app::app loc ty::type var::variable . args::pair-nil)
   (instantiate::app
      (type ty)
      (fun (instantiate::ref (type ty) (variable var)))
      (args args)))

;*---------------------------------------------------------------------*/
;*    new-if ...                                                       */
;*---------------------------------------------------------------------*/
(define (new-if::conditional loc test::node true::node false::node)
   (instantiate::conditional
      (type *_*)
      (loc loc)
      (test test)
      (true true)
      (false false)))

;*---------------------------------------------------------------------*/
;*    new-let ...                                                      */
;*---------------------------------------------------------------------*/
(define (new-let::let-var loc ty::type bindings::pair body::node)
   (instantiate::let-var
      (loc loc)
      (type ty)
      (bindings bindings)
      (body body)))
         
;*---------------------------------------------------------------------*/
;*    arithop! ::arith-op ...                                          */
;*---------------------------------------------------------------------*/
(define-walk-method (arithop! node::arith-op ty::type)
   (with-trace 'arithop_walk "arithop! ::arith-op"
      (trace-item "node=" (shape node))
      (with-access::arith-op node (op expr* loc type)
         (bind-values (fx $fx fl gen)
            (operators op)
            (let ((a (car expr*))
                  (b (cadr expr*)))
               (trace-item "a=" (shape a)
                  " " (is-fixnum? a) " " (is-fast-flonum? a))
               (trace-item "b=" (shape b)
                  " " (is-fixnum? b) " " (is-fast-flonum? b))
               (cond
                  ;; fixnum
                  ((is-fixnum? a)
                   (cond
                      ((is-fixnum? b)
                       (if (eq? ty *long*)
                           (new-app loc *long* $fx
                              (arithop! a *long*) (arithop! b *long*))
                           (new-app loc *fx-type* fx
                              (arithop! a *fx-type*) (arithop! b *fx-type*))))
                      ((isa? b ref)
                       (new-if loc
                          (new-app loc *bool* *fixnum?* (dup-ref b))
                          (if (eq? ty *long*)
                              (new-app loc *long* $fx (arithop! a *long*) (dup-ref b))
                              (new-app loc *fx-type* fx (arithop! a *fx-type*) (dup-ref b)))
                          (new-app loc *obj* gen (arithop! a *obj*) (dup-ref b))))
                      ((and (isa? b arith-op) (eq? ty *long*))
                       (new-app loc *long* $fx
                          (arithop! a *long*) (arithop! b *long*)))
                      (else
                       (let ((nb (make-local-svar (gensym 'b) (get-type b #t))))
                          (arithop!
                             (new-let loc type
                                (list (cons nb b))
                                (duplicate::arith-op node
                                   (expr* (list a (new-ref (node-loc b) nb)))))
                             ty)))))
                  ((is-fixnum? b)
                   (cond
                      ((isa? a ref)
                       (new-if loc
                          (new-app loc *bool* *fixnum?* (dup-ref a))
                          (if (eq? ty *long*)
                              (new-app loc *long* $fx (dup-ref a) (arithop! b *long*))
                              (new-app loc *fx-type* fx (dup-ref a) (arithop! b *fx-type*)))
                          (new-app loc *obj* gen (dup-ref a) (arithop! b *obj*))))
                      ((and (isa? a arith-op) (eq? ty *long*))
                       (new-app loc *long* $fx
                          (arithop! a *long*) (arithop! b *long*)))
                      (else
                       (let ((na (make-local-svar (gensym 'a) (get-type a #t))))
                          (arithop!
                             (new-let loc type
                                (list (cons na a))
                                (duplicate::arith-op node
                                   (expr* (list (new-ref (node-loc a) na) b))))
                             ty)))))

                  ;; flonum
                  ((is-flonum? a)
                   (cond
                      ((is-flonum? b)
                       (new-app loc *real* fl
                          (arithop! a *real*) (arithop! b *real*)))
                      ((isa? b ref)
                       (new-if loc
                          (new-app loc *bool* *fast-flonum?*
                             (dup-ref b))
                          (new-app loc *real* fl (arithop! a *real*)
                             (new-app loc *real* *fast-real->double* (dup-ref b)))
                          (new-app loc *obj* gen (arithop! a *obj*) (dup-ref b))))
                      ((and (isa? b arith-op) (eq? ty *real*))
                       (new-app loc *real* fl
                          (arithop! a *real*) (arithop! b *real*)))
                      (else
                       (let ((nb (make-local-svar (gensym 'b) (get-type b #t))))
                          (arithop!
                             (new-let loc type
                                (list (cons nb b))
                                (duplicate::arith-op node
                                   (expr* (list a (new-ref (node-loc b) nb)))))
                             ty)))))
                  ((is-flonum? b)
                   (cond
                      ((isa? a ref)
                       (new-if loc
                          (new-app loc *bool* *fast-flonum?* (dup-ref a))
                          (new-app loc *real* fl (dup-ref a)
                             (new-app loc *real* *fast-real->double*
                                (arithop! b *real*)))
                          (new-app loc *obj* gen (dup-ref a) (arithop! b *obj*))))
                      ((and (isa? a arith-op) (eq? ty *real*))
                       (new-app loc *real* fl
                          (arithop! a *real*) (arithop! b *real*)))
                      (else
                       (let ((na (make-local-svar (gensym 'a) (get-type a #t))))
                          (arithop!
                             (new-let loc type
                                (list (cons na a))
                                (duplicate::arith-op node
                                   (expr* (list (new-ref (node-loc a) na) b))))
                             ty)))))

                  ;; ref x ref
                  ((and (isa? a ref) (isa? b ref))
                   (if (eq? (ref-variable a) (ref-variable b))
                       (new-if loc
                          (new-app loc *bool* *fixnum?* (dup-ref a))
                          (new-app loc *fx-type* fx (dup-ref a) (dup-ref b))
                          (new-if loc
                             (new-app loc *bool* *fast-flonum?* (dup-ref a))
                             (new-app loc *real* fl
                                (new-app loc *real* *fast-real->double* (dup-ref a))
                                (new-app loc *real* *fast-real->double* (dup-ref b)))
                             (new-app loc *obj* gen (dup-ref a) (dup-ref b))))
                       (new-if loc
                          (new-app loc *bool* *fixnum?* (dup-ref a))
                          (new-if loc
                             (new-app loc *bool* *fixnum?* (dup-ref b))
                             (new-app loc *fx-type* fx (dup-ref a) (dup-ref b))
                             (new-app loc *obj* gen (dup-ref a) (dup-ref b)))
                          (new-if loc
                             (new-app loc *bool* *fast-flonum?* (dup-ref a))
                             (new-if loc
                                (new-app loc *bool* *fast-flonum?* (dup-ref b))
                                (new-app loc *real* fl
                                   (new-app loc *real* *fast-real->double* (dup-ref a))
                                   (new-app loc *real* *fast-real->double* (dup-ref b)))
                                (new-app loc *obj* gen (dup-ref a) (dup-ref b)))
                             (new-app loc *obj* gen (dup-ref a) (dup-ref b))))))

                  ;; ref
                  ((isa? a ref)
                   (let ((nb (make-local-svar (gensym 'b) (get-type b #t))))
                      (arithop!
                         (new-let loc type
                            (list (cons nb b))
                            (duplicate::arith-op node
                               (expr* (list (dup-ref a) (new-ref (node-loc b) nb)))))
                         ty)))
                  ((isa? b ref)
                   (let ((na (make-local-svar (gensym 'a) (get-type a #t))))
                      (arithop!
                         (new-let loc type
                            (list (cons na a))
                            (duplicate::arith-op node
                               (expr* (list (new-ref (node-loc a) na) (dup-ref b)))))
                         ty)))
                  (else
                   (let ((na (make-local-svar (gensym 'a) (get-type a #t)))
                         (nb (make-local-svar (gensym 'b) (get-type a #t))))
                      (arithop!
                         (new-let loc type
                            (list (cons na a))
                            (new-let loc type
                               (list (cons nb b))
                               (duplicate::arith-op node
                                  (expr* (list
                                            (new-ref (node-loc a) na)
                                            (new-ref (node-loc a) nb))))))
                         ty)))))))))

;*---------------------------------------------------------------------*/
;*    assign-temp-type-fun! ...                                        */
;*---------------------------------------------------------------------*/
(define (assign-temp-type-fun! var::variable)
   (with-trace 'arithop_walk "assign-temp-type-fun!"
      (trace-item "var=" (shape var))
      (let ((fun (variable-value var)))
         (with-access::sfun fun (body type)
            (set! body (temp-type! body))
            var))))

;*---------------------------------------------------------------------*/
;*    temp-type! ...                                                   */
;*---------------------------------------------------------------------*/
(define-walk-method (temp-type! node::node)
   (with-trace 'arithop_walk "temp-type! ::node"
      (trace-item "node=" (typeof node))
      (call-default-walker)))

;*---------------------------------------------------------------------*/
;*    function-args-types ...                                          */
;*---------------------------------------------------------------------*/
(define (function-args-types var::variable)
   (let ((fun (variable-value var)))
      (cond
         ((isa? fun sfun)
          (map (lambda (a) (if (variable? a) (variable-type a) a))
             (sfun-args fun)))
         ((isa? fun cfun)
          (cfun-args-type fun))
         (else
          '()))))

;*---------------------------------------------------------------------*/
;*    temp-type! ::let-var ...                                         */
;*    -------------------------------------------------------------    */
;*    Assign types to temporaries introduced at a call-side. Let us    */
;*    consider the following:                                          */
;*                                                                     */
;*      (let ((t::_ (arith-op ...)))                                   */
;*         (foo 1 t 3))                                                */
;*                                                                     */
;*    And let us assume that the second argument of foo is ::long,     */
;*    then t is assign the type long.                                  */
;*---------------------------------------------------------------------*/
(define-walk-method (temp-type! node::let-var)
   (with-trace 'arithop_walk "temp-type! ::let-var"
      (trace-item "node=" (typeof node))
      (with-access::let-var node (bindings body)
         (when (isa? body app)
            (with-access::app body (fun args)
               (let ((ft (function-args-types (ref-variable fun))))
                  (let loop ((ft ft)
                             (args args))
                     (when (and (pair? ft) (pair? args))
                        (unless (eq? (car ft) *_*)
                           (let ((a (car args)))
                              (when (isa? a ref)
                                 (with-access::ref a (variable)
                                    (with-access::variable variable (type)
                                       (when (eq? type *_*)
                                          (when (assq variable bindings)
                                             (set! type (car ft)))))))))
                        (loop (cdr ft) (cdr args)))))))
         (call-default-walker))))
   



