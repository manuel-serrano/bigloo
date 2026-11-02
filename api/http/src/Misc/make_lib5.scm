;*=====================================================================*/
;*    .../project/bigloo/5.0.x/api/http/src/Misc/make_lib5.scm         */
;*    -------------------------------------------------------------    */
;*    Author      :  Manuel Serrano                                    */
;*    Creation    :  Sat Oct 31 21:41:52 2026                          */
;*    Last change :  Mon Nov  2 08:25:44 2026 (serrano)                */
;*    Copyright   :  2026 Manuel Serrano                               */
;*    -------------------------------------------------------------    */
;*    Module5 heap file.                                               */
;*=====================================================================*/

;*---------------------------------------------------------------------*/
;*    http                                                             */
;*---------------------------------------------------------------------*/
(module http
   (library pthread)
   (import :version 4 "../Llib/types.scm")
   (import :version 4 "../Llib/accept.scm")
   (import :version 4 "../Llib/pipeline.scm")
   (import :version 4 "../Llib/scheduler.scm")
   (import :version 4 "../Llib/scheduler_nothread.scm")
   (import :version 4 "../Llib/scheduler_amany.scm")
   (import :version 4 "../Llib/scheduler_oto.scm")
   (import :version 4 "../Llib/scheduler_queue.scm")
   (import :version 4 "../Llib/scheduler_pool.scm")
   (import :version 4 "../Llib/parser.scm"))
   
