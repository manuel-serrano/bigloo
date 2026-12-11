;*=====================================================================*/
;*    serrano/prgm/project/bigloo/5.0.x/runtime/Llib/array.scm         */
;*    -------------------------------------------------------------    */
;*    Author      :  Manuel Serrano                                    */
;*    Creation    :  Mon Mar 27 09:38:41 1995                          */
;*    Last change :  Fri Dec 11 08:36:49 2026 (serrano)                */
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

   (extern (macro $array?::bool (::obj)
		  "BGL_ARRAYP")
           ($make-array-type::array-type (::symbol)
              "bgl_make_array_type")
           (macro $array-of?::bool (::array ::array-type)
                  "BGL_ARRAYOFP")
           (macro $array-length::long (::array)
                  "BGL_ARRAY_LENGTH"))
   
   (java   (class foreign
	      (method static $array?::bool (::obj)
                 "BGL_ARRAYP")
              (method static $make-array-type::array-type (::symbol)
                 "bgl_make_array_type")
              (method static $array-of?::bool (::array ::array-type)
                 "BGL_ARRAYOFP")
	      (method static $array-length::int (::array)
                 "BGL_ARRAY_LENGTH")))

   (export  (inline array-type?::bool ::obj)
            (register-array-type!::array-type ::symbol)
            (inline array?::bool ::obj)
            (inline array-of?::bool ::array ::array-type)
	    (inline array-length::long ::array))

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
(define (register-array-type!::array-type id::symbol)
   ($make-array-type id))

;*---------------------------------------------------------------------*/
;*    array? ...                                                       */
;*---------------------------------------------------------------------*/
(define-inline (array?::bool obj)
   ($array? obj))

;*---------------------------------------------------------------------*/
;*    array-of? ...                                                    */
;*---------------------------------------------------------------------*/
(define-inline (array-of?::bool obj::array ty::array-type)
   ($array-of? obj ty))

;*---------------------------------------------------------------------*/
;*    array-length ...                                                 */
;*---------------------------------------------------------------------*/
(define-inline (array-length::long obj::array)
   ($array-length obj))
