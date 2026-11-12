;*=====================================================================*/
;*    serrano/prgm/project/bigloo/5.0.x/test/src/assert.wat            */
;*    -------------------------------------------------------------    */
;*    Author      :  Manuel Serrano                                    */
;*    Creation    :  Sat Sep 28 06:41:16 2024                          */
;*    Last change :  Thu Nov 12 19:02:24 2026 (serrano)                */
;*    Copyright   :  2024-26 Manuel Serrano                            */
;*    -------------------------------------------------------------    */
;*    WASM extern                                                      */
;*=====================================================================*/

(module $__assert

   (func $assert (export "assert")
      (param $x i32)
      (result i32)
      (return (i32.add (local.get $x) (i32.const 100)))))
   
