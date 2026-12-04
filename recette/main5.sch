;*=====================================================================*/
;*    serrano/prgm/project/bigloo/5.0.x/recette/main5.sch              */
;*    -------------------------------------------------------------    */
;*    Author      :  manuel serrano                                    */
;*    Creation    :  Wed Oct  8 14:12:11 2025                          */
;*    Last change :  Fri Dec  4 06:37:40 2026 (serrano)                */
;*    Copyright   :  2025-26 manuel serrano                            */
;*    -------------------------------------------------------------    */
;*    Module5 include file                                             */
;*=====================================================================*/

(main recette)

(import :version 4 "utils.scm")
(import :version 4 "hash.scm")
(import :version 4 "bool.scm")
(import :version 4 "list.scm")
(import :version 4 "srfi4.scm")
(import :version 4 "struct.scm")
(import :version 4 "print.scm")
(import :version 4 "bchar.scm")
(import :version 4 "string.scm")
(import :version 4 "kwote.scm")
(import :version 4 "bexit.scm")
(import :version 4 "vararity.scm")
(import :version 4 "apply.scm")
(import :version 4 "globalis.scm")
(import :version 4 "kapture.scm")
(import :version 4 "rgc_trap.scm")
(import :version 4 "rgc_jm.scm")
(import :version 4 "rgc_eval.scm")
(import :version 4 "rgc_insert.scm")
(import :version 4 "rgc.scm")
(import :version 4 "lalr.scm")
(import :version 4 "port.scm")
(import :version 4 "mmap.scm")
(import :version 4 "input_mmap_port.scm")
(import :version 4 "read.scm")
(import :version 4 "callcc.scm")
(import :version 4 "fringe.scm")
(import :version 4 "tail.scm")
(import :version 4 "sqic.scm")
(import :version 4 "eval.scm")
(import :version 4 "inline.scm")
(import :version 4 "letrec.scm")
(import :version 4 "macro.scm")
(import :version 4 "flonum.scm")
(import :version 4 "number.scm")
(import :version 4 "bignum.scm")
(import :version 4 "define.scm")
(import :version 4 "cse.scm")
(import :version 4 "error.scm")
(import :version 4 "include.scm")
(import :version 4 "cfa.scm")
(import :version 4 "sua.scm")
(import :version 4 "alias.scm")
(import :version 4 "alias_aux.scm")
(import :version 4 "module.scm")
(import :version 4 "import1.scm")
(import :version 4 "import2.scm")
(import :version 4 "object.scm")
(import :version 4 "object_sans.scm")
(import :version 4 "object5.scm")
(import :version 4 "object5_sans.scm")
(import :version 4 "hygiene.scm")
(import :version 4 "unicode.scm")
(import :version 4 "optim.scm")
(import :version 4 "pregexp.scm")
(import :version 4 "system.scm")
(import :version 4 "date.scm")
(import :version 4 "process.scm")
(import :version 4 "weakptr.scm")
(import :version 4 "crypto.scm")
(import :version 4 "crc.scm")
(import :version 4 "ssr.scm")

(import :version 5 "module5.scm" test-module5)

(cond-expand
   (bigloo-jvm (import external_jvm)))
   
(option (bigloo-debug-set! 0))
