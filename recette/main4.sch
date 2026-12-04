;*=====================================================================*/
;*    serrano/prgm/project/bigloo/5.0.x/recette/main4.sch              */
;*    -------------------------------------------------------------    */
;*    Author      :  manuel serrano                                    */
;*    Creation    :  Wed Oct  8 14:12:11 2025                          */
;*    Last change :  Fri Dec  4 06:36:25 2026 (serrano)                */
;*    Copyright   :  2025-26 manuel serrano                            */
;*    -------------------------------------------------------------    */
;*    Module4 directives                                               */
;*=====================================================================*/

(directives
   (main recette)
   
   (import utils
	   hash
	   bool
	   list
	   srfi4
	   struct
	   print
	   bchar
	   string
	   kwote
	   bind-exit
	   vararity
	   apply
	   globalisation
	   kapture
	   rgc-trap
	   rgc-jm
	   rgc-eval
	   rgc-insert
	   rgc
	   lalr
	   input-port
	   mmap
           input-mmap-port
	   read
	   callcc
	   fringe
	   tail
	   sqic
	   reval
	   inline
	   letrec
	   macro
	   flonum
	   number
	   bignum
	   define
	   cse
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
	   date
           process
           weakptr
	   crypto
	   crc
	   ssr)
   
   (cond-expand
      (bigloo-jvm (import external_jvm)))
   
   (option (bigloo-debug-set! 0)))
