;*=====================================================================*/
;*    serrano/prgm/project/bigloo/5.0.x/runtime/Wlib/warray.wat        */
;*    -------------------------------------------------------------    */
;*    Author      :  Manuel Serrano                                    */
;*    Creation    :  Sun Dec 22 07:27:20 2024                          */
;*    Last change :  Fri Dec 18 18:19:22 2026 (serrano)                */
;*    Copyright   :  2024-26 Manuel Serrano                            */
;*    -------------------------------------------------------------    */
;*    WASM arrays                                                      */
;*=====================================================================*/

(module $__bigloo_array

   ;; -----------------------------------------------------------------
   ;; Type declarations 
   ;; -----------------------------------------------------------------
   (type $array-type (struct
                        (field $name (ref eq))
                        (field $fill (ref eq))
                        (field $ref (ref eq))))
   (type $array (sub (struct
                        (field $atype (ref $array-type)))))

   ;; -----------------------------------------------------------------
   ;; Imports 
   ;; -----------------------------------------------------------------
   
   (import "__bigloo" "BNIL" (global $BNIL (ref eq)))
   (import "__bigloo" "BUNSPEC" (global $BUNSPEC (ref eq)))

   ;; -----------------------------------------------------------------
   ;; Global variables 
   ;; -----------------------------------------------------------------
   
   (global $array-type-default-value
      (export "BGL_ARRAY_TYPE_DEFAULT_VALUE") (ref $array-type)
      (struct.new $array-type  (global.get $BUNSPEC) (global.get $BUNSPEC) (global.get $BUNSPEC)))

   (global $array-default-value
      (export "BGL_ARRAY_DEFAULT_VALUE") (ref $array)
      (struct.new $array (global.get $array-type-default-value)))
   
   ;; -----------------------------------------------------------------
   ;; Library functions
   ;; -----------------------------------------------------------------
   
   (func $bgl_make_array-type (export "bgl_make_array-type")
      (param $name (ref eq))
      (param $fill (ref eq))
      (param $ref (ref eq))
      (result (ref $array-type))
      (struct.new $array-type
         (local.get $name)
         (local.get $fill)
         (local.get $ref)))

   (func $BGL_ARRAYP (export "BGL_ARRAYP")
      (param $v (ref eq))
      (result i32)
      (return (ref.test (ref array) (local.get $v))))

   (func $BGL_ARRAYOPP (export "BGL_ARRAYOPP")
      (param $v (ref $array))
      (param $t (ref $array-type))
      (result i32)
      (return
         (ref.eq
            (struct.get $array $atype (local.get $v))
            (local.get $t))))
	     
   (func $BGL_ARRAY_LENGTH (export "BGL_ARRAY_LENGTH")
      (param  $arr (ref $array))
      (result i64)
      (return (i64.const 0)))
         
   )


   
