;*=====================================================================*/
;*    serrano/prgm/project/bigloo/5.0.x/recette/main4.sch              */
;*    -------------------------------------------------------------    */
;*    Author      :  manuel serrano                                    */
;*    Creation    :  Wed Oct  8 14:12:11 2025                          */
;*    Last change :  Fri Dec 18 06:07:04 2026 (serrano)                */
;*    Copyright   :  2025-26 manuel serrano                            */
;*    -------------------------------------------------------------    */
;*    Module4 directives                                               */
;*=====================================================================*/

(directives
   (main recette)
   
   (import utils
	   srfi4
	   struct
	   print
	   bchar
	   string
	   bind-exit
	   vararity
	   globalisation
	   kapture
	   rgc-trap
	   rgc-jm
	   rgc-eval
	   rgc-insert
	   rgc
	   input-port
	   mmap
           input-mmap-port
	   callcc
	   fringe
	   tail
	   sqic
	   reval
	   inline
	   letrec
	   macro
	   define
	   error
	   include
	   0cfa
	   sua
	   alias
	   alias-aux
	   module
	   import1
	   import2
	   object
	   object-sans
	   object5
	   object5-sans
	   hygiene
	   unicode
	   optim
	   pregexp
	   system
           process
           weakptr
	   crypto)
   
   (cond-expand
      (bigloo-jvm (import external_jvm)))
   
   (option (bigloo-debug-set! 0)))
