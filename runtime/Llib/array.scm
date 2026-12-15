;*=====================================================================*/
;*    serrano/prgm/project/bigloo/5.0.x/runtime/Llib/array.scm         */
;*    -------------------------------------------------------------    */
;*    Author      :  Manuel Serrano                                    */
;*    Creation    :  Mon Mar 27 09:38:41 1995                          */
;*    Last change :  Mon Dec 14 18:21:40 2026 (serrano)                */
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

   (extern ($make-array-type::array-type (::symbol)
              "bgl_make_array_type")
           (macro $array?::bool (::obj)
		  "BGL_ARRAYP")
           (macro $array-of?::bool (::array ::array-type)
                  "BGL_ARRAYOFP")
           (macro $array-atype::array-type (::array)
                  "BGL_ARRAY_ATYPE")
           (macro $array-atype-set!::void (::array ::array-type)
                  "BGL_ARRAY_ATYPE_SET")
           (macro $array-length::long (::array)
                  "BGL_ARRAY_LENGTH")
           (macro $array-type-fill::obj (::array-type)
                  "BGL_ARRAY_TYPE_FILL")
           (macro $array-type-ref::obj (::array-type)
                  "BGL_ARRAY_TYPE_REF")
           (macro $array-type-set::obj (::array-type)
                  "BGL_ARRAY_TYPE_SET")
           (macro $array-type-map::obj (::array-type)
                  "BGL_ARRAY_TYPE_MAP")
           (macro $array-type-for-each::obj (::array-type)
                  "BGL_ARRAY_TYPE_FOREACH"))
   
   (java   (class foreign
	      (method static $array?::bool (::obj)
                 "BGL_ARRAYP")
              (method static $make-array-type::array-type (::symbol)
                 "bgl_make_array_type")
              (method static $array-of?::bool (::array ::array-type)
                 "BGL_ARRAYOFP")
              (method static $array-atype::array-type (::array)
                 "BGL_ARRAY_ATYPE")
              (method static $array-atype-set!::void (::array ::array-type)
                 "BGL_ARRAY_ATYPE_SET")
	      (method static static $array-length::int (::array)
                 "BGL_ARRAY_LENGTH")
              (method static $array-type-fill::obj (::array-type)
                 "BGL_ARRAY_TYPE_FILL")
              (method static $array-type-ref::obj (::array-type)
                 "BGL_ARRAY_TYPE_REF")
              (method static $array-type-set::obj (::array-type)
                 "BGL_ARRAY_TYPE_SET")
              (method static $array-type-map::obj (::array-type)
                 "BGL_ARRAY_TYPE_MAP")
              (method static $array-type-for-each::obj (::array-type)
                 "BGL_ARRAY_TYPE_FOREACH")))

   (export  (register-array-type!::array-type ::symbol ::procedure
               ::procedure ::procedure ::procedure ::procedure)
            (inline array-type?::bool ::obj)
            (inline array?::bool ::obj)
            (inline array-of?::bool ::array ::array-type)
            (inline array-type::array-type ::array)
            (inline array-type-set!::obj ::array ::array-type)
	    (inline array-length::long ::array)
            (array-fill!::array ::array ::obj)
            (array-ref::obj ::array ::long)
            (array-set!::obj ::array ::long ::obj)
            (array-map::array ::procedure ::array)
            (array-for-each::obj ::procedure ::array))

   (pragma  ($array? (predicate-of array) no-cfa-top nesting)
	    ($array-length side-effect-free no-cfa-top nesting args-safe)))

;*---------------------------------------------------------------------*/
;*    array-type? ...                                                  */
;*---------------------------------------------------------------------*/
(define-inline (array-type?::bool obj)
   #f)

;*---------------------------------------------------------------------*/
;*    register-array-type! ...                                         */
;*---------------------------------------------------------------------*/
(define (register-array-type!::array-type id::symbol
           fill::procedure
           ref::procedure
           set::procedure
           map::procedure
           for-each::procedure)
   ($make-array-type id))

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
;*    array-type ...                                                   */
;*---------------------------------------------------------------------*/
(define-inline (array-type::array-type arr::array)
   ($array-atype arr))

;*---------------------------------------------------------------------*/
;*    array-type-set! ...                                              */
;*---------------------------------------------------------------------*/
(define-inline (array-type-set!::obj arr::array at::array-type)
   ($array-atype-set! arr at))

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
;*    array-map ...                                                    */
;*---------------------------------------------------------------------*/
(define (array-map proc::procedure arr::array)
   (($array-type-map ($array-atype arr)) proc arr))

;*---------------------------------------------------------------------*/
;*    array-for-each ...                                               */
;*---------------------------------------------------------------------*/
(define (array-for-each proc::procedure arr::array)
   (($array-type-for-each ($array-atype arr)) proc arr))
