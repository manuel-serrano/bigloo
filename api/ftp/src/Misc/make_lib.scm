;*=====================================================================*/
;*    .../prgm/project/bigloo/5.0.x/api/ftp/src/Misc/make_lib.scm      */
;*    -------------------------------------------------------------    */
;*    Author      :  Manuel Serrano                                    */
;*    Creation    :  Tue Nov  6 15:09:37 2001                          */
;*    Last change :  Fri Dec  4 05:27:20 2026 (serrano)                */
;*    Copyright   :  2001-26 Manuel Serrano                            */
;*    -------------------------------------------------------------    */
;*    The module used to build the heap file.                          */
;*=====================================================================*/

;*---------------------------------------------------------------------*/
;*    The module                                                       */
;*---------------------------------------------------------------------*/
(module __ftp-makelib

   (import __ftp)

   (eval   (export-all)
	   (class Ftp)
           (class FtpError)
           (class FtpParseError)))


