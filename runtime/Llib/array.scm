;*=====================================================================*/
;*    serrano/prgm/project/bigloo/5.0.x/runtime/Llib/array.scm         */
;*    -------------------------------------------------------------    */
;*    Author      :  Manuel Serrano                                    */
;*    Creation    :  Mon Mar 27 09:38:41 1995                          */
;*    Last change :  Sun Dec 20 20:11:57 2026 (serrano)                */
;*    -------------------------------------------------------------    */
;*    Typed Arrays (array replacement).                                */
;*=====================================================================*/

;*---------------------------------------------------------------------*/
;*    The module                                                       */
;*---------------------------------------------------------------------*/
(module __array

   (import  __error
	    __hash
	    __reader
	    __param
	    __bexit
	    __bignum
	    __object
	    __thread
	    __r4_symbols_6_4)
   
   (use     __type
	    __bigloo
	    __structure
	    __r4_numbers_6_5_fixnum
	    __r4_numbers_6_5_flonum
	    __r4_numbers_6_5_flonum_dtoa
	    __r4_equivalence_6_2
	    __r4_booleans_6_1
	    __r4_characters_6_6
	    __r4_vectors_6_8
	    __r4_pairs_and_lists_6_3
	    __r4_strings_6_7
	    __r4_output_6_10_3
	    __r4_ports_6_10_1
	    __r4_control_features_6_9
	    __evenv
	    __bit)

   (extern ($make-array-type::array-type (::symbol ::procedure ::procedure ::procedure ::procedure ::procedure)
              "bgl_make_array_type")
           (macro $array-type?::bool (::obj)
		  "BGL_ARRAY_TYPEP")
           (macro $array-atype-name::symbol (::array-type)
                  "BGL_ARRAY_TYPE_NAME")
           ($make-array-literal::array-literal (::symbol ::obj)
              "bgl_make_array_literal")
           (macro $array-literal?::bool (::obj)
                  "BGL_ARRAY_LITERALP")
           (macro $array-literal-name::symbol (::obj)
                  "BGL_ARRAY_LITERAL_NAME")
           (macro $array-literal-value::obj (::obj)
                  "BGL_ARRAY_LITERAL_VALUE")
           (macro $array?::bool (::obj)
		  "BGL_ARRAYP")
           (macro $array-of?::bool (::array ::array-type)
                  "BGL_ARRAYOFP")
           (macro $array-atype::array-type (::array)
                  "BGL_ARRAY_ATYPE")
            (macro $array-length::long (::array)
                  "BGL_ARRAY_LENGTH")
           (macro $array-type-alloc::obj (::array-type)
                  "BGL_ARRAY_TYPE_ALLOC")
           (macro $array-type-fill::obj (::array-type)
                  "BGL_ARRAY_TYPE_FILL")
           (macro $array-type-copy::obj (::array-type)
                  "BGL_ARRAY_TYPE_COPY")
           (macro $array-type-ref::obj (::array-type)
                  "BGL_ARRAY_TYPE_REF")
           (macro $array-type-set::obj (::array-type)
                  "BGL_ARRAY_TYPE_SET"))
   
   (java   (class foreign
              (method static $array-type?::bool (::obj)
		  "BGL_ARRAY_TYPEP")
              (method static $array-atype-name::symbol (::array-type)
                 "BGL_ARRAY_TYPE_NAME")
              (method static $make-array-literal::array-literal (::symbol ::obj)
                 "bgl_make_array_literal")
              (method static $array-literal?::bool (::obj)
                 "BGL_ARRAY_LITERALP")
              (method static $array-literal-name::symbol (::obj)
                 "BGL_ARRAY_LITERAL_NAME")
              (method static $array-literal-value::obj (::obj)
                 "BGL_ARRAY_LITERAL_VALUE")
	      (method static $array?::bool (::obj)
                 "BGL_ARRAYP")
              (method static $make-array-type::array-type (::symbol ::procedure ::procedure ::procedure ::procedure ::procedure)
                 "bgl_make_array_type")
              (method static $array-of?::bool (::array ::array-type)
                 "BGL_ARRAYOFP")
              (method static $array-atype::array-type (::array)
                 "BGL_ARRAY_ATYPE")
              (method static $array-atype-set!::void (::array ::array-type)
                 "BGL_ARRAY_ATYPE_SET")
	      (method static static $array-length::int (::array)
                 "BGL_ARRAY_LENGTH")
              (method static $array-type-alloc::obj (::array-type)
                 "BGL_ARRAY_TYPE_ALLOC")
              (method static $array-type-fill::obj (::array-type)
                 "BGL_ARRAY_TYPE_FILL")
              (method static $array-type-copy::obj (::array-type)
                  "BGL_ARRAY_TYPE_COPY")
              (method static $array-type-ref::obj (::array-type)
                 "BGL_ARRAY_TYPE_REF")
              (method static $array-type-set::obj (::array-type)
                 "BGL_ARRAY_TYPE_SET")))

   (export  (register-array-type!::array-type ::symbol 
               ::procedure ::procedure ::procedure ::procedure ::procedure)
            (inline array-type-name::symbol ::array-type)
            (inline array-type?::bool ::obj)
            (inline array-literal?::bool ::obj)
            (inline make-array-literal::array-literal ::symbol ::obj)
            (inline array-literal-name::symbol ::array-literal)
            (inline array-literal-value::obj ::array-literal)
            (inline array?::bool ::obj)
            (inline array-of?::bool ::array ::array-type)
            (inline is-array-of?::bool ::obj ::array-type)
            (inline array-type::array-type ::array)
	    (inline array-length::long ::array)
            (array-fill!::array ::array ::obj)
            (array-ref::obj ::array ::long)
            (array-set!::obj ::array ::long ::obj)
            (array->vector::vector ::array)
            (vector->array::array ::vector ::array-type)
            (array-copy! ::array ::long source::array
	       #!optional (sstart::long 0) (send::long (array-length source))))

   (pragma  ($array? (predicate-of array) no-cfa-top nesting)
	    ($array-length side-effect-free no-cfa-top nesting args-safe)))

;*---------------------------------------------------------------------*/
;*    array-type? ...                                                  */
;*---------------------------------------------------------------------*/
(define-inline (array-type?::bool obj)
   ($array-type? obj))

;*---------------------------------------------------------------------*/
;*    register-array-type! ...                                         */
;*---------------------------------------------------------------------*/
(define (register-array-type!::array-type name::symbol
           allocate::procedure
           copy::procedure
           fill::procedure
           ref::procedure
           set::procedure)
   ($make-array-type name allocate copy fill ref set))

;*---------------------------------------------------------------------*/
;*    array-literal? ...                                               */
;*---------------------------------------------------------------------*/
(define-inline (array-literal?::bool obj)
   ($array-literal? obj))

;*---------------------------------------------------------------------*/
;*    make-array-literal ...                                           */
;*---------------------------------------------------------------------*/
(define-inline (make-array-literal name::symbol value)
   ($make-array-literal name value))

;*---------------------------------------------------------------------*/
;*    array-literal-name ...                                           */
;*---------------------------------------------------------------------*/
(define-inline (array-literal-name::symbol al::array-literal)
   ($array-literal-name al))

;*---------------------------------------------------------------------*/
;*    array-literal-value ...                                          */
;*---------------------------------------------------------------------*/
(define-inline (array-literal-value::obj al::array-literal)
   ($array-literal-value al))

;*---------------------------------------------------------------------*/
;*    array? ...                                                       */
;*---------------------------------------------------------------------*/
(define-inline (array?::bool obj)
   ($array? obj))

;*---------------------------------------------------------------------*/
;*    array-of? ...                                                    */
;*---------------------------------------------------------------------*/
(define-inline (array-of?::bool arr::array ty::array-type)
   (eq? (array-type arr) ty))

;*---------------------------------------------------------------------*/
;*    is-array-of? ...                                                 */
;*---------------------------------------------------------------------*/
(define-inline (is-array-of?::bool arr::obj ty::array-type)
   (array-of? arr ty))

;*---------------------------------------------------------------------*/
;*    array-type-name ...                                              */
;*---------------------------------------------------------------------*/
(define-inline (array-type-name::symbol ty::array-type)
   ($array-atype-name ty))

;*---------------------------------------------------------------------*/
;*    array-type ...                                                   */
;*---------------------------------------------------------------------*/
(define-inline (array-type::array-type arr::array)
   ($array-atype arr))

;*---------------------------------------------------------------------*/
;*    array-length ...                                                 */
;*---------------------------------------------------------------------*/
(define-inline (array-length::long arr::array)
   ($array-length arr))

;*---------------------------------------------------------------------*/
;*    array-fill! ...                                                  */
;*---------------------------------------------------------------------*/
(define (array-fill! arr::array obj::obj)
   (($array-type-fill ($array-atype arr)) arr obj))

;*---------------------------------------------------------------------*/
;*    array-ref ...                                                    */
;*---------------------------------------------------------------------*/
(define (array-ref arr::array index::long)
   (($array-type-ref ($array-atype arr)) arr index))

;*---------------------------------------------------------------------*/
;*    array-set! ...                                                   */
;*---------------------------------------------------------------------*/
(define (array-set! arr::array index::long obj::obj)
   (($array-type-set ($array-atype arr)) arr index obj))

;*---------------------------------------------------------------------*/
;*    array->vector ...                                                */
;*---------------------------------------------------------------------*/
(define (array->vector::vector arr::array)
   (let* ((len (array-length arr))
          (v (make-vector len)))
      (let loop ((i 0))
         (if (=fx i len)
             v
             (begin
                (vector-set! v i (array-ref arr i))
                (loop (+fx i 1)))))))
   
;*---------------------------------------------------------------------*/
;*    vector->array ...                                                */
;*---------------------------------------------------------------------*/
(define (vector->array::array vec::vector at::array-type)
   (let* ((len (vector-length vec))
          (arr (($array-type-alloc at) len)))
      (let loop ((i 0))
         (if (=fx i len)
             arr
             (begin
                (array-set! arr i (vector-ref vec i))
                (loop (+fx i 1)))))))

;*---------------------------------------------------------------------*/
;*    array-copy! ...                                                  */
;*---------------------------------------------------------------------*/
(define (array-copy! target::array tstart::long source::array
	   #!optional (sstart::long 0) (send::long (array-length source)))
   (cond-expand
      ((not unsafe-type)
       (unless (eq? ($array-atype target) ($array-atype source))
          (error "array-copy!" "target and source have different types"
             (cons target source)))))
   (cond-expand
      ((not unsafe-range)
       (unless (and (>fx tstart 0) (<fx tstart (array-length target)))
          (error "array-copy!" "tstart index out of range" tstart))
       (unless (and (>fx sstart 0) (<fx sstart (array-length source)))
          (error "array-copy!" "sstart index out of range" sstart))
       (unless (and (>=fx send sstart) (<fx send (array-length source)))
          (error "array-copy!" "sned index out of range" send))))
      (($array-type-copy ($array-atype target))
       target tstart source sstart send))
