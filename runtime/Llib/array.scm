;*=====================================================================*/
;*    serrano/prgm/project/bigloo/5.0.x/runtime/Llib/array.scm         */
;*    -------------------------------------------------------------    */
;*    Author      :  Manuel Serrano                                    */
;*    Creation    :  Mon Mar 27 09:38:41 1995                          */
;*    Last change :  Sat Dec  5 06:04:02 2026 (serrano)                */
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
	   (macro $array-length::long (::array)
		  "BGL_ARRAY_LENGTH"))
   
   (wasm   ($array-length "(i64.extend_i32_u (array.len ~0))"))

   (java   (class foreign
	      (method static $array?::bool (::obj)
		      "BGL_ARRAYP")
	      (method static $array-length::int (::obj)
		      "BGL_ARRAY_LENGTH")))

   (export  (inline array?::bool ::obj)
	    (inline array-length::long ::array))

   (pragma  ($array? (predicate-of array) no-cfa-top nesting)
	    ($array-length side-effect-free no-cfa-top nesting args-safe)))

;*---------------------------------------------------------------------*/
;*    array? ...                                                       */
;*---------------------------------------------------------------------*/
(define-inline (array? obj)
   ($array? obj))

;*---------------------------------------------------------------------*/
;*    array-length ...                                                 */
;*---------------------------------------------------------------------*/
(define-inline (array-length obj)
   ($array-length obj))
