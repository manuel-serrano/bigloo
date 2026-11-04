;*=====================================================================*/
;*    .../project/bigloo/5.0.x/api/http/src/Misc/make_lib5.scm         */
;*    -------------------------------------------------------------    */
;*    Author      :  Manuel Serrano                                    */
;*    Creation    :  Sat Oct 31 21:41:52 2026                          */
;*    Last change :  Wed Nov  4 09:17:05 2026 (serrano)                */
;*    Copyright   :  2026 Manuel Serrano                               */
;*    -------------------------------------------------------------    */
;*    Module5 heap file.                                               */
;*=====================================================================*/

;*---------------------------------------------------------------------*/
;*    http                                                             */
;*---------------------------------------------------------------------*/
(module http
   (library pthread)
   (export :version 4 "../Llib/types.scm")
   (export :version 4 "../Llib/accept.scm")
   (export :version 4 "../Llib/pipeline.scm")
   (export :version 4 "../Llib/scheduler.scm")
   (export :version 4 "../Llib/scheduler_nothread.scm")
   (export :version 4 "../Llib/scheduler_pool.scm")
   (export :version 4 "../Llib/parser.scm")
   (export :version 4 "../Llib/response.scm"))
   
