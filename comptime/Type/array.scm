;*=====================================================================*/
;*    serrano/prgm/project/bigloo/5.0.x/comptime/Type/array.scm        */
;*    -------------------------------------------------------------    */
;*    Author      :  Manuel Serrano                                    */
;*    Creation    :  Fri Dec  4 13:44:16 2026                          */
;*    Last change :  Fri Dec 11 08:25:47 2026 (serrano)                */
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
      (find-location tools_location))
   
   (export
      (wide-class tarray::type
         (item::type read-only))
      
      (declare-array-type!::type ::symbol ::symbol ::pair)))

;*---------------------------------------------------------------------*/
;*    declare-array-type! ...                                          */
;*---------------------------------------------------------------------*/
(define (declare-array-type! id item expr)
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
         
         (widen!::tarray ty
            (item (find-type/expr item expr))))))

   
