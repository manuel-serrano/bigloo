;*=====================================================================*/
;*    serrano/prgm/project/bigloo/5.0.x/comptime/Type/array.scm        */
;*    -------------------------------------------------------------    */
;*    Author      :  Manuel Serrano                                    */
;*    Creation    :  Fri Dec  4 13:44:16 2026                          */
;*    Last change :  Mon Dec 14 18:03:59 2026 (serrano)                */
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
      tools_location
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
      (get-array-list::pair-nil)
      (generate-array-definitions::pair ::symbol ::bstring ::pair)))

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
(define (generate-type-array-fill id item expr)
   (let ((ta (string->symbol (format "arr::~a" id)))
         (to (string->symbol (format "obj::~a" item)))
         (fill (string->symbol (format "~a-fill!::~a" id id)))
         (set (string->symbol (format "~a-set!" id))))
      (localize expr
         `(define (,fill ,ta ,to)
             (let loop ((i (-fx (array-length arr) 1)))
                (when (>=fx i 0)
                   (,set arr i obj)
                   (loop (-fx i 1))))))))

;*---------------------------------------------------------------------*/
;*    generate-type-array-ref ...                                      */
;*---------------------------------------------------------------------*/
(define (generate-type-array-ref id::symbol item::bstring expr)
   (let ((ta (string->symbol (format "arr::~a" id)))
         (ref (string->symbol (format "~a-ref::~a" id item)))
         (vref (if *unsafe-range* 'vref-ur 'vref)))
      (localize expr
         `(define-inline (,ref ,ta index::int)
             ,(make-private-sexp vref id (string->symbol item) 'int 
                 "ARRAY_REF($1, $2)" 'arr 'index)))))
   
;*---------------------------------------------------------------------*/
;*    generate-type-array-set ...                                      */
;*---------------------------------------------------------------------*/
(define (generate-type-array-set id::symbol item::bstring expr)
   (let ((ta (string->symbol (format "arr::~a" id)))
         (to (string->symbol (format "obj::~a" item)))
         (set (string->symbol (format "~a-set!" id)))
         (vset (if *unsafe-range* 'vset-ur! 'vset!)))
      (localize expr
         `(define-inline (,set ,ta index::int ,to)
             ,(make-private-sexp vset id (string->symbol item) 'int
                 "ARRAY_SET($1, $2, $3)" 'arr 'index 'obj)))))

;*---------------------------------------------------------------------*/
;*    generate-type-array-map ...                                      */
;*---------------------------------------------------------------------*/
(define (generate-type-array-map id::symbol item::bstring expr)
   (let ((ta (string->symbol (format "arr::~a" id)))
         (map (string->symbol (format "~a-map::~a" id id)))
         (ref (string->symbol (format "~a-ref" id)))
         (set (string->symbol (format "~a-set!" id))))
      (localize expr
         `(define (,map ,ta proc::procedure)
             (let* ((len (array-length arr))
                    (new ,(make-private-sexp 'valloc id (string->symbol item) 'int
                             "glop" "glip" #f 'len)))
                (let loop ((i 0))
                   (if (<fx i len)
                       (begin
                          (,set new i (proc (,ref arr i)))
                          (loop (+fx i 1)))
                       new)))))))

;*---------------------------------------------------------------------*/
;*    generate-type-array-for-each ...                                 */
;*---------------------------------------------------------------------*/
(define (generate-type-array-for-each id::symbol item::bstring expr)
   (let ((ta (string->symbol (format "arr::~a" id)))
         (for-each (string->symbol (format "~a-for-each::~a" id id)))
         (ref (string->symbol (format "~a-ref" id))))
      (localize expr
         `(define (,for-each ,ta proc::procedure)
             (let ((len (array-length arr)))
                (let loop ((i 0))
                   (when (<fx i len)
                      (proc (,ref arr i))
                      (loop (+fx i 1)))))))))

;*---------------------------------------------------------------------*/
;*    generate-type-array-registration ...                             */
;*---------------------------------------------------------------------*/
(define (generate-type-array-registration id::symbol expr)
   (localize expr
      `(define ,(symbol-append id '::array-type)
          ((@ register-array-type! __array)
           ',id
           ,(string->symbol (format "~a-fill!" id))
           ,(string->symbol (format "~a-ref" id))
           ,(string->symbol (format "~a-set!" id))
           ,(string->symbol (format "~a-map" id))
           ,(string->symbol (format "~a-for-each" id))))))

;*---------------------------------------------------------------------*/
;*    generate-array-definitions ...                                   */
;*---------------------------------------------------------------------*/
(define (generate-array-definitions id::symbol item::bstring expr::pair)
   (list
      (generate-type-array-ref id item expr)
      (generate-type-array-set id item expr)
      (generate-type-array-map id item expr)
      (generate-type-array-for-each id item expr)
      (generate-type-array-fill id item expr)
      (generate-type-array-registration id expr)))
   
