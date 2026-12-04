;*=====================================================================*/
;*    serrano/prgm/project/bigloo/5.0.x/comptime/Type/array.scm        */
;*    -------------------------------------------------------------    */
;*    Author      :  Manuel Serrano                                    */
;*    Creation    :  Fri Dec  4 13:44:16 2026                          */
;*    Last change :  Fri Dec  4 14:34:16 2026 (serrano)                */
;*    Copyright   :  2026 Manuel Serrano                               */
;*    -------------------------------------------------------------    */
;*    Array type                                                       */
;*=====================================================================*/

;*---------------------------------------------------------------------*/
;*    The module                                                       */
;*---------------------------------------------------------------------*/
(module type_array

   (import  tools_error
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

   (export  (wide-class tarray::type
               (tyitem::type read-only))))

   
