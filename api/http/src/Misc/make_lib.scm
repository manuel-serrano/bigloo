;*=====================================================================*/
;*    .../prgm/project/bigloo/5.0.x/api/http/src/Misc/make_lib.scm     */
;*    -------------------------------------------------------------    */
;*    Author      :  Manuel Serrano                                    */
;*    Creation    :  Fri Aug  9 14:00:32 2013                          */
;*    Last change :  Wed Dec  2 07:47:33 2026 (serrano)                */
;*    Copyright   :  2013-26 Manuel Serrano                            */
;*    -------------------------------------------------------------    */
;*    THe module used to build the http heap file.                     */
;*=====================================================================*/

;*---------------------------------------------------------------------*/
;*    The module                                                       */
;*---------------------------------------------------------------------*/
(module __http_makelib
   
   (library pthread)
   
   (import __http_types
	   __http_accept
	   __http_pipeline
	   __http_scheduler
	   __http_scheduler-nothread
	   __http_scheduler-pool
           __http_response
	   __http_parser)

   (eval   (export-all)

           (class HttpScheduler)
           (class HttpRowScheduler)
           (class HttpPoolScheduler)
	   
	   (class HttpMessage)

	   (class HttpRequest)
	   (class HttpServerRequest)
	   (class HttpProxyRequest)

	   (class HttpResponse)
	   (class HttpResponseProxy)
	   (class HttpResponseServer)
	   (class HttpResponseString)
	   (class HttpResponseAsync)
	   (class HttpResponseAbort)
	   (class HttpResponseFile)
	   (class HttpResponseError)))
