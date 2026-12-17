;*=====================================================================*/
;*    serrano/prgm/project/bigloo/5.0.x/comptime/Cgen/compile.scm      */
;*    -------------------------------------------------------------    */
;*    Author      :  Manuel Serrano                                    */
;*    Creation    :  Tue Feb 21 08:37:48 1995                          */
;*    Last change :  Thu Dec 17 08:51:41 2026 (serrano)                */
;*    Copyright   :  1995-2026 Manuel Serrano, see LICENSE file        */
;*    -------------------------------------------------------------    */
;*    The `C generation' pass.                                         */
;*=====================================================================*/

;*---------------------------------------------------------------------*/
;*    The module                                                       */
;*---------------------------------------------------------------------*/
(module cgen_compile
   
   (import  tools_shape
	    tools_error
	    engine_param
	    engine_configure
	    module_module
	    module_library
	    type_type
	    type_cache
            type_array
	    object_class
	    object_slots
	    ast_var
	    ast_node
	    ast_env
	    object_class
	    cgen_cop
	    cgen_cgen
	    backend_backend
	    backend_init
	    backend_cvm
	    backend_c_emit
	    backend_c_prototype
	    backend_c_main
	    backend_cplib))

;*---------------------------------------------------------------------*/
;*    backend-compile-functions ::cgen ...                             */
;*---------------------------------------------------------------------*/
(define-method (backend-compile-functions me::cgen)
   (for-each cgen-function (cvm-functions me)))

