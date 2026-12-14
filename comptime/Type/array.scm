;*=====================================================================*/
;*    serrano/prgm/project/bigloo/5.0.x/comptime/Type/array.scm        */
;*    -------------------------------------------------------------    */
;*    Author      :  Manuel Serrano                                    */
;*    Creation    :  Fri Dec  4 13:44:16 2026                          */
;*    Last change :  Mon Dec 14 07:37:11 2026 (serrano)                */
;*    Copyright   :  2026 Manuel Serrano                               */
;*    -------------------------------------------------------------    */
;*    Array type                                                       */
;*=====================================================================*/

;*---------------------------------------------------------------------*/
;*    The module                                                       */
;*---------------------------------------------------------------------*/
(module type_array
   
   (import
      tools_error
      tools_shape
      type_type
      type_cache
      type_env
      type_coercion
      module_module
      module_pragma
      engine_param
      ast_var
      ast_ident
      ast_private
      (find-location tools_location))
   
   (export
      (wide-class tarray::type
         module 
         (item::type read-only))
      
      (declare-array-type!::type ::symbol ::symbol ::pair ::symbol)
      (get-array-list::pair-nil)))

;*---------------------------------------------------------------------*/
;*    *array-type-list* ...                                            */
;*---------------------------------------------------------------------*/
(define *array-type-list* '())

;*---------------------------------------------------------------------*/
;*    declare-array-type! ...                                          */
;*---------------------------------------------------------------------*/
(define (declare-array-type! id item expr module)
   (with-trace 'type_array "declare-array-type!"
      (trace-item "id=" id)
      (trace-item "item=" item)
      (trace-item "expr=" expr)
      (let* ((name (id->name id))
             (sizeof (string-append "struct " name "_bgl"))
             (t-name (string-append name "_bglt"))
             (ty (declare-subtype! id t-name '(array obj) 'bigloo))
             (pred `(lambda (a::array) (array-of? a ,id))))
         
         (add-coercion! ty *array*
            (list (cons #t ty)) (list (cons #t *array*)))
         
         (add-coercion! *array* ty
            (list (cons pred *array*)) (list (cons #t ty)))

         (set! *array-type-list* (cons ty *array-type-list*))

         (widen!::tarray ty
            (module module)
            (item (find-type/expr item expr))))))

;*---------------------------------------------------------------------*/
;*    get-array-list ...                                               */
;*---------------------------------------------------------------------*/
(define (get-array-list)
   *array-type-list*)

;*---------------------------------------------------------------------*/
;*    generate-type-array-fill ...                                     */
;*---------------------------------------------------------------------*/
(define (generate-type-array-fill ty::tarray)
   (with-access::tarray ty (id item)
      (let ((ta (string->symbol
                   (format "arr::~a" id)))
            (to (string->symbol
                   (format "obj::~a" (type-id item))))
            (fill (string->symbol
                     (format "~a-fill!::~a" id id)))
            (set (string->symbol
                    (format "~a-set!" id))))
         `(define (,fill ,ta to)
             (let loop ((i (-fx (array-length arr) 1)))
                (when (>=fx i 0)
                   (,set arr i obj)
                   (loop (-fx i 1))))))))

;*---------------------------------------------------------------------*/
;*    generate-array-ref ...                                           */
;*---------------------------------------------------------------------*/
(define (generate-array-ref ty::tarray)
   (with-access::tarray ty (id item)
      (let ((ta (string->symbol
                   (format "arr::~a" id)))
            (ref (string->symbol
                    (format "~a-ref::~a" (type-id id) (type-id item))))
            (set (string->symbol
                    (format "~a-set!" (type-id id))))
            (op (if *unsafe-range* 'vref_ur 'vref)))
         `(define (,ref ,ta index::long)
             ,(make-private-sexp op 'arr id (type-id item) 'int)))))
   
;*---------------------------------------------------------------------*/
;*    generate-array-set ...                                           */
;*---------------------------------------------------------------------*/
(define (generate-array-set ty::tarray)
   (with-access::tarray ty (id item)
      (let ((ta (string->symbol
                   (format "arr::~a" id)))
            (to (string->symbol
                   (format "obj::~a" (type-id item))))
            (ref (string->symbol
                    (format "~a-ref::~a" (type-id id) (type-id item))))
            (set (string->symbol
                    (format "~a-set!" (type-id id))))
            (op (if *unsafe-range* 'vset_ur 'vet)))
         `(define (,ref ,ta index::long ,to)
             ,(make-private-sexp op 'arr id (type-id item) 'int 'ob)))))
   
