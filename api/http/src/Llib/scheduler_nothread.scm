;*=====================================================================*/
;*    .../bigloo/5.0.x/api/http/src/Llib/scheduler_nothread.scm        */
;*    -------------------------------------------------------------    */
;*    Author      :  Manuel Serrano                                    */
;*    Creation    :  Fri Feb 22 14:28:00 2008                          */
;*    Last change :  Wed Dec  2 07:50:24 2026 (serrano)                */
;*    Copyright   :  2008-26 Manuel Serrano                            */
;*    -------------------------------------------------------------    */
;*    NOTHREAD scheduler                                               */
;*=====================================================================*/

;*---------------------------------------------------------------------*/
;*    The module                                                       */
;*---------------------------------------------------------------------*/
(module __http_scheduler-nothread

   (library pthread)
   
   (import __http_scheduler)

   (include "stage.sch")

   (export (class HttpNothreadScheduler::HttpRowScheduler)
	   (nothread-scheduler-get-fake-thread proc)))

;*---------------------------------------------------------------------*/
;*    *fake-thread* ...                                                */
;*---------------------------------------------------------------------*/
(define *fake-thread* #f)

;*---------------------------------------------------------------------*/
;*    nothread-scheduler-get-fake-thread ...                           */
;*---------------------------------------------------------------------*/
(define (nothread-scheduler-get-fake-thread proc)
   (unless (isa? *fake-thread* thread)
      (set! *fake-thread* (instantiate::ScdThread (body proc))))
   *fake-thread*)

;*---------------------------------------------------------------------*/
;*    stage ...                                                        */
;*---------------------------------------------------------------------*/
(define-method (stage scd::HttpNothreadScheduler thread proc::procedure . args)
   (apply proc scd thread args))

;*---------------------------------------------------------------------*/
;*    spawn ...                                                        */
;*---------------------------------------------------------------------*/
(define-method (spawn scd::HttpNothreadScheduler proc::procedure . args)
   (with-access::ScdThread *fake-thread* (onerror)
      (set! onerror #f))
   (apply stage scd *fake-thread* proc args))

;*---------------------------------------------------------------------*/
;*    spawn0 ...                                                       */
;*---------------------------------------------------------------------*/
(define-method (spawn0 scd::HttpNothreadScheduler proc::procedure)
   (with-access::ScdThread *fake-thread* (onerror)
      (set! onerror #f))
   (stage scd *fake-thread* proc))

;*---------------------------------------------------------------------*/
;*    spawn1 ...                                                       */
;*---------------------------------------------------------------------*/
(define-method (spawn1 scd::HttpNothreadScheduler proc::procedure a0)
   (with-access::ScdThread *fake-thread* (onerror)
      (set! onerror #f))
   (stage scd *fake-thread* proc a0))

;*---------------------------------------------------------------------*/
;*    spawn2 ...                                                       */
;*---------------------------------------------------------------------*/
(define-method (spawn2 scd::HttpNothreadScheduler proc::procedure a0 a1)
   (with-access::ScdThread *fake-thread* (onerror)
      (set! onerror #f))
   (stage scd *fake-thread* proc a0 a1))

;*---------------------------------------------------------------------*/
;*    spawn3 ...                                                       */
;*---------------------------------------------------------------------*/
(define-method (spawn3 scd::HttpNothreadScheduler proc::procedure a0 a1 a2)
   (with-access::ScdThread *fake-thread* (onerror)
      (set! onerror #f))
   (stage scd *fake-thread* proc a0 a1 a2))

;*---------------------------------------------------------------------*/
;*    spawn4 ...                                                       */
;*---------------------------------------------------------------------*/
(define-method (spawn4 scd::HttpNothreadScheduler proc::procedure a0 a1 a2 a3)
   (with-access::ScdThread *fake-thread* (onerror)
      (set! onerror #f))
   (stage scd *fake-thread* proc a0 a1 a2 a3))

;*---------------------------------------------------------------------*/
;*    spawn5 ...                                                       */
;*---------------------------------------------------------------------*/
(define-method (spawn5 scd::HttpNothreadScheduler proc::procedure a0 a1 a2 a3 a4)
   (with-access::ScdThread *fake-thread* (onerror)
      (set! onerror #f))
   (stage scd *fake-thread* proc a0 a1 a2 a3 a4))

