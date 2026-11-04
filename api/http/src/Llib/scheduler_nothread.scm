;*=====================================================================*/
;*    .../bigloo/5.0.x/api/http/src/Llib/scheduler_nothread.scm        */
;*    -------------------------------------------------------------    */
;*    Author      :  Manuel Serrano                                    */
;*    Creation    :  Fri Feb 22 14:28:00 2008                          */
;*    Last change :  Wed Nov  4 09:14:00 2026 (serrano)                */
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

   (export (class http-nothread-scheduler::http-row-scheduler)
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
      (set! *fake-thread* (instantiate::scdthread (body proc))))
   *fake-thread*)

;*---------------------------------------------------------------------*/
;*    stage ...                                                        */
;*---------------------------------------------------------------------*/
(define-method (stage scd::http-nothread-scheduler thread proc::procedure . args)
   (apply proc scd thread args))

;*---------------------------------------------------------------------*/
;*    spawn ...                                                        */
;*---------------------------------------------------------------------*/
(define-method (spawn scd::http-nothread-scheduler proc::procedure . args)
   (with-access::scdthread *fake-thread* (onerror)
      (set! onerror #f))
   (apply stage scd *fake-thread* proc args))

;*---------------------------------------------------------------------*/
;*    spawn0 ...                                                       */
;*---------------------------------------------------------------------*/
(define-method (spawn0 scd::http-nothread-scheduler proc::procedure)
   (with-access::scdthread *fake-thread* (onerror)
      (set! onerror #f))
   (stage scd *fake-thread* proc))

;*---------------------------------------------------------------------*/
;*    spawn1 ...                                                       */
;*---------------------------------------------------------------------*/
(define-method (spawn1 scd::http-nothread-scheduler proc::procedure a0)
   (with-access::scdthread *fake-thread* (onerror)
      (set! onerror #f))
   (stage scd *fake-thread* proc a0))

;*---------------------------------------------------------------------*/
;*    spawn2 ...                                                       */
;*---------------------------------------------------------------------*/
(define-method (spawn2 scd::http-nothread-scheduler proc::procedure a0 a1)
   (with-access::scdthread *fake-thread* (onerror)
      (set! onerror #f))
   (stage scd *fake-thread* proc a0 a1))

;*---------------------------------------------------------------------*/
;*    spawn3 ...                                                       */
;*---------------------------------------------------------------------*/
(define-method (spawn3 scd::http-nothread-scheduler proc::procedure a0 a1 a2)
   (with-access::scdthread *fake-thread* (onerror)
      (set! onerror #f))
   (stage scd *fake-thread* proc a0 a1 a2))

;*---------------------------------------------------------------------*/
;*    spawn4 ...                                                       */
;*---------------------------------------------------------------------*/
(define-method (spawn4 scd::http-nothread-scheduler proc::procedure a0 a1 a2 a3)
   (with-access::scdthread *fake-thread* (onerror)
      (set! onerror #f))
   (stage scd *fake-thread* proc a0 a1 a2 a3))

;*---------------------------------------------------------------------*/
;*    spawn5 ...                                                       */
;*---------------------------------------------------------------------*/
(define-method (spawn5 scd::http-nothread-scheduler proc::procedure a0 a1 a2 a3 a4)
   (with-access::scdthread *fake-thread* (onerror)
      (set! onerror #f))
   (stage scd *fake-thread* proc a0 a1 a2 a3 a4))

