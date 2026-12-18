;*=====================================================================*/
;*    serrano/prgm/project/bigloo/5.0.x/comptime/Type/array.scm        */
;*    -------------------------------------------------------------    */
;*    Author      :  Manuel Serrano                                    */
;*    Creation    :  Fri Dec  4 13:44:16 2026                          */
;*    Last change :  Fri Dec 18 10:36:42 2026 (serrano)                */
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
      (get-declared-arrays::pair-nil)
      (generate-array-definitions::pair ::symbol ::bstring ::pair)))

;*---------------------------------------------------------------------*/
;*    *array-type-list* ...                                            */
;*---------------------------------------------------------------------*/
(define *array-type-list* '())

;*---------------------------------------------------------------------*/
;*    array-type-c-name ...                                            */
;*---------------------------------------------------------------------*/
(define (array-type-c-name id)
   (let ((name (id->name id)))
      (string-append name "_bglt")))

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
             (t-name (array-type-c-name id))
             (ty (declare-subtype! id t-name '(array obj) 'bigloo))
             (predarr `(lambda (a::array) (array-of? a ,id)))
             (predobj `(lambda (o::obj) (is-array-of? o ,id))))
         
         (add-coercion! ty *array*
            (list (cons #t ty)) (list (cons #t *array*)))
         
         (add-coercion! *obj* ty
            (list (cons predobj *obj*)) (list (cons #t ty)))
         
         (add-coercion! *array* ty
            (list (cons predarr *array*)) (list (cons #t ty)))
         
         (set! *array-type-list* (cons ty *array-type-list*))
         
         (type-size-set! ty sizeof)
         
         (widen!::tarray ty
            (module module)
            (item (find-type/expr item expr))))))

;*---------------------------------------------------------------------*/
;*    get-array-list ...                                               */
;*---------------------------------------------------------------------*/
(define (get-array-list)
   *array-type-list*)

;*---------------------------------------------------------------------*/
;*    get-declared-arrays ...                                          */
;*---------------------------------------------------------------------*/
(define (get-declared-arrays)
   (filter (lambda (t)
              (with-access::tarray t (module)
                 (eq? module *module*)))
      *array-type-list*))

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
                (if (>=fx i 0)
                    (begin
                       (,set arr i obj)
                       (loop (-fx i 1)))
                    arr))))))

;*---------------------------------------------------------------------*/
;*    generate-type-array-allocate ...                                 */
;*---------------------------------------------------------------------*/
(define (generate-type-array-allocate id item expr)
   (let ((alloc (string->symbol (format "~a-allocate::~a" id id))))
      (localize expr
         `(define-inline (,alloc len::int)
             ($array-allocate ,id len)))))

;*---------------------------------------------------------------------*/
;*    generate-type-array-copy ...                                     */
;*---------------------------------------------------------------------*/
(define (generate-type-array-copy id item expr)
   (let ((copy (string->symbol (format "~a-copy" id)))
         (ts (string->symbol (format "src::~a" id)))
         (tt (string->symbol (format "tgt::~a" id))))
      (localize expr
         `(define (,copy ,tt tstart::int ,ts sstart::int send::int)
             'todo
             tgt))))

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
                 (format "BGL_ARRAY_REF(~a, $1, $2)" (array-type-c-name id))
                 'arr 'index)))))
   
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
                 (format "BGL_ARRAY_SET(~a, $1, $2, $3)" (array-type-c-name id))
                 'arr 'index 'obj)))))

;*---------------------------------------------------------------------*/
;*    generate-type-array-registration ...                             */
;*---------------------------------------------------------------------*/
(define (generate-type-array-registration id::symbol expr)
   (localize expr
      `(define ,(symbol-append id '::array-type)
          ((@ register-array-type! __array)
           ',id
           ,(string->symbol (format "~a-allocate" id))
           ,(string->symbol (format "~a-copy" id))
           ,(string->symbol (format "~a-fill!" id))
           ,(string->symbol (format "~a-ref" id))
           ,(string->symbol (format "~a-set!" id))))))

;*---------------------------------------------------------------------*/
;*    generate-array-definitions ...                                   */
;*---------------------------------------------------------------------*/
(define (generate-array-definitions id::symbol item::bstring expr::pair)
   (list
      (generate-type-array-ref id item expr)
      (generate-type-array-set id item expr)
      (generate-type-array-copy id item expr)
      (generate-type-array-fill id item expr)
      (generate-type-array-allocate id item expr)
      (generate-type-array-registration id expr)))
   
