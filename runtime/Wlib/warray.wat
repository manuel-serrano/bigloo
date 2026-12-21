;*=====================================================================*/
;*    serrano/prgm/project/bigloo/5.0.x/runtime/Wlib/warray.wat        */
;*    -------------------------------------------------------------    */
;*    Author      :  Manuel Serrano                                    */
;*    Creation    :  Sun Dec 22 07:27:20 2024                          */
;*    Last change :  Sun Dec 20 20:15:51 2026 (serrano)                */
;*    Copyright   :  2024-26 Manuel Serrano                            */
;*    -------------------------------------------------------------    */
;*    WASM arrays                                                      */
;*=====================================================================*/

(module $__bigloo_array

   ;; -----------------------------------------------------------------
   ;; Type declarations 
   ;; -----------------------------------------------------------------
   (type $array-type (struct
                        (field $name (ref $symbol))
                        (field $alloc (ref $procedure))
                        (field $copy (ref $procedure))
                        (field $fill (ref $procedure))
                        (field $ref (ref $procedure))
                        (field $set (ref $procedure))))
   (type $array-literal (struct
                           (field $name (ref $symbol))
                           (field $value (ref eq))))
   (type $array (sub (struct
                        (field $atype (ref $array-type))
                        (field $elements (ref null array)))))

   ;; -----------------------------------------------------------------
   ;; Imports 
   ;; -----------------------------------------------------------------
   
   (import "__bigloo" "BNIL" (global $BNIL (ref eq)))
   (import "__bigloo" "BUNSPEC" (global $BUNSPEC (ref eq)))
   (import "__bigloo" "BGL_SYMBOL_DEFAULT_VALUE" (global $symbol-default-value (ref $symbol)))
   (import "__bigloo" "BGL_PROCEDURE_DEFAULT_VALUE" (global $procedure-default-value (ref $procedure)))

   ;; -----------------------------------------------------------------
   ;; Global variables 
   ;; -----------------------------------------------------------------
   
   (global $array-type-default-value
      (export "BGL_ARRAY_TYPE_DEFAULT_VALUE") (ref $array-type)
      (struct.new $array-type
         (global.get $symbol-default-value)
         (global.get $procedure-default-value)
         (global.get $procedure-default-value)
         (global.get $procedure-default-value)
         (global.get $procedure-default-value)
         (global.get $procedure-default-value)))

   (global $array-liberal-default-value
      (export "BGL_ARRAY_LITERAL_DEFAULT_VALUE") (ref $array-literal)
      (struct.new $array-literal
         (global.get $symbol-default-value)
         (global.get $BUNSPEC)))

   (global $array-default-value
      (export "BGL_ARRAY_DEFAULT_VALUE") (ref $array)
      (struct.new $array
         (global.get $array-type-default-value)
         (ref.null array)))
   
   ;; -----------------------------------------------------------------
   ;; Library functions
   ;; -----------------------------------------------------------------
   
   (func $bgl_make_array_type (export "bgl_make_array_type")
      (param $name (ref $symbol))
      (param $alloc (ref $procedure))
      (param $copy (ref $procedure))
      (param $fill (ref $procedure))
      (param $ref (ref $procedure))
      (param $set (ref $procedure))
      (result (ref $array-type))
      (struct.new $array-type
         (local.get $name)
         (local.get $alloc)
         (local.get $copy)
         (local.get $fill)
         (local.get $ref)
         (local.get $set)))

   (func $BGL_ARRAY_TYPEP (export "BGL_ARRAY_TYPEP")
      (param $obj (ref eq))
      (result i32)
      (ref.test (ref $array-type) (local.get $obj)))
   
   (func $BGL_ARRAY_TYPE_NAME (export "BGL_ARRAY_TYPE_NAME")
      (param $at (ref $array-type))
      (result (ref $symbol))
      (return (struct.get $array-type $name (local.get $at))))

   (func $BGL_ARRAY_TYPE_ALLOC (export "BGL_ARRAY_TYPE_ALLOC")
      (param $at (ref $array-type))
      (result (ref $procedure))
      (return (struct.get $array-type $alloc (local.get $at))))

   (func $BGL_ARRAY_TYPE_COPY (export "BGL_ARRAY_TYPE_COPY")
      (param $at (ref $array-type))
      (result (ref $procedure))
      (return (struct.get $array-type $copy (local.get $at))))

   (func $BGL_ARRAY_TYPE_FILL (export "BGL_ARRAY_TYPE_FILL")
      (param $at (ref $array-type))
      (result (ref $procedure))
      (return (struct.get $array-type $fill (local.get $at))))

   (func $BGL_ARRAY_TYPE_REF (export "BGL_ARRAY_TYPE_REF")
      (param $at (ref $array-type))
      (result (ref $procedure))
      (return (struct.get $array-type $ref (local.get $at))))

   (func $BGL_ARRAY_TYPE_SET (export "BGL_ARRAY_TYPE_SET")
      (param $at (ref $array-type))
      (result (ref $procedure))
      (return (struct.get $array-type $set (local.get $at))))

   (func $bgl_make_array_literal (export "bgl_make_array_literal")
      (param $name (ref $symbol))
      (param $value (ref eq))
      (result (ref $array-literal))
      (return (struct.new $array-literal
                 (local.get $name)
                 (local.get $value))))

   (func $BGL_ARRAY_LITERALP (export "BGL_ARRAY_LITERALP")
      (param $obj (ref eq))
      (result i32)
      (return (ref.test (ref $array-literal) (local.get $obj))))

   (func $BGL_ARRAY_LITERAL_NAME (export "BGL_ARRAY_LITERAL_NAME")
      (param $at (ref $array-literal))
      (result (ref $symbol))
      (return (struct.get $array-literal $name (local.get $at))))

   (func $BGL_ARRAY_LITERAL_VALUE (export "BGL_ARRAY_LITERAL_VALUE")
      (param $al (ref $array-literal))
      (result (ref eq))
      (return (struct.get $array-literal $value (local.get $al))))

   (func $BGL_ARRAYP (export "BGL_ARRAYP")
      (param $obj (ref eq))
      (result i32)
      (return (ref.test (ref $array) (local.get $obj))))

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
      (return
         (i64.extend_i32_s
            (array.len (struct.get $array $elements (local.get $arr))))))

   (func $BGL_ARRAY_ATYPE (export "BGL_ARRAY_ATYPE")
      (param  $arr (ref $array))
      (result (ref $array-type))
      (return (struct.get $array $atype (local.get $arr))))

   )


   
