;*=====================================================================*/
;*    serrano/prgm/project/bigloo/5.0.x/comptime/Cnst/cache.scm        */
;*    -------------------------------------------------------------    */
;*    Author      :  Manuel Serrano                                    */
;*    Creation    :  Sun Feb 19 10:35:59 1995                          */
;*    Last change :  Sun Dec 20 09:10:36 2026 (serrano)                */
;*    Copyright   :  1995-2026 Manuel Serrano, see LICENSE file        */
;*    -------------------------------------------------------------    */
;*    A cache to be able to recognize function call very fast.         */
;*=====================================================================*/

;*---------------------------------------------------------------------*/
;*    The module                                                       */
;*---------------------------------------------------------------------*/
(module cnst_cache
   (import  type_type
	    ast_var
	    ast_env
	    engine_param)
   (export  (start-cnst-cache!)
	    (stop-cnst-cache!)
	    *cnst-table-ref*
	    *cnst-table-set!*
	    *cons*
	    *btrue*
	    *bfalse*
	    *string->bstring*
	    *string->ucs2string*
	    *bstring->symbol*
	    *bstring->keyword*
	    *bool->bbool*
	    *long->int*
	    *make-fx-procedure*
	    *make-va-procedure*
	    *make-l-procedure*
	    *long->bint*
	    *long->integer*
	    *double->real*
	    *elong->belong*
	    *llong->bllong*
	    *int32->bint32*
	    *uint32->buint32*
	    *int64->bint64*
	    *uint64->buint64*
	    *list->vector*
	    *vector-tag-set!*
	    *string->bignum*
	    *fixnum->bignum*
	    *list->struct*
            *vector->array*))

;*---------------------------------------------------------------------*/
;*    The cache registers definition                                   */
;*---------------------------------------------------------------------*/
(define *cache-started?* #f)

(define *cnst-table-ref* #f)
(define *cnst-table-set!* #f)
(define *cons* #f)
(define *btrue* #f)
(define *bfalse* #f)
(define *string->bstring* #f)
(define *string->ucs2string* #f)
(define *bstring->symbol* #f)
(define *bstring->keyword* #f)
(define *bool->bbool* #f)
(define *long->int* #f)
(define *make-fx-procedure* #f)
(define *make-va-procedure* #f)
(define *make-l-procedure* #f)
(define *long->bint* #f)
(define *long->integer* #f)
(define *double->real* #f)
(define *elong->belong* #f)
(define *llong->bllong* #f)
(define *int32->bint32* #f)
(define *uint32->buint32* #f)
(define *int64->bint64* #f)
(define *uint64->buint64* #f)
(define *list->vector* #f)
(define *vector-tag-set!* #f)
(define *list->struct* #f)
(define *vector->array* #f)
(define *string->bignum* #f)
(define *fixnum->bignum* #f)

;*---------------------------------------------------------------------*/
;*    start-cnst-cache! ...                                            */
;*---------------------------------------------------------------------*/
(define (start-cnst-cache!)
   (if (not *cache-started?*)
       (begin
	  (set! *cache-started?* #t)
	  (set! *cnst-table-ref*
             (get-global/module (get-genv) 'cnst-table-ref 'foreign))
	  (set! *cnst-table-set!*
             (get-global/module (get-genv) 'cnst-table-set! 'foreign))
	  (set! *cons*
             (get-global/module (get-genv) '$cons 'foreign))
	  (set! *btrue*
             (get-global/module (get-genv) 'btrue 'foreign))
	  (set! *bfalse*
             (get-global/module (get-genv) 'bfalse 'foreign))
	  (set! *string->bstring*
             (get-global/module (get-genv) '$string->bstring 'foreign))
	  (set! *string->ucs2string*
             (get-global/module (get-genv) 'c-utf8-string->ucs2-string 'foreign))
	  (set! *bstring->symbol*
             (get-global/module (get-genv) 'string->symbol '__r4_symbols_6_4))
	  (set! *bstring->keyword*
             (get-global/module (get-genv) 'string->keyword '__r4_symbols_6_4))
	  (set! *bool->bbool*
             (get-global/module (get-genv) '$bool->bbool 'foreign))
	  (set! *long->int*
             (get-global/module (get-genv) '$long->int 'foreign))
	  (set! *make-fx-procedure*
             (get-global/module (get-genv) 'make-fx-procedure 'foreign))
	  (set! *make-va-procedure*
             (get-global/module (get-genv) 'make-va-procedure 'foreign))
	  (set! *make-l-procedure*
             (get-global/module (get-genv) 'make-l-procedure 'foreign))
	  (set! *long->bint*
             (get-global/module (get-genv) '$long->bint 'foreign))
	  (set! *long->integer*
             (get-global/module (get-genv) '$long->integer 'foreign))
	  (set! *double->real*
             (get-global/module (get-genv) '$double->real 'foreign))
	  (set! *elong->belong*
             (get-global/module (get-genv) '$elong->belong 'foreign))
	  (set! *llong->bllong*
             (get-global/module (get-genv) '$llong->bllong 'foreign))
	  (set! *int32->bint32*
             (get-global/module (get-genv) '$int32->bint32 'foreign))
	  (set! *uint32->buint32*
             (get-global/module (get-genv) '$uint32->buint32 'foreign))
	  (set! *int64->bint64*
             (get-global/module (get-genv) '$int64->bint64 'foreign))
	  (set! *uint64->buint64*
             (get-global/module (get-genv) '$uint64->buint64 'foreign))
	  (set! *list->vector*
             (find-global (get-genv) 'list->vector))
	  (set! *vector-tag-set!*
             (find-global (get-genv) 'vector-tag-set!))
	  (set! *list->struct*
             (find-global (get-genv) 'list->struct))
          (set! *vector->array*
             (find-global (get-genv) 'vector->array '__array))
	  (set! *string->bignum*
             (or (find-global (get-genv) '$string->bignum 'foreign)
                 (get-global/module (get-genv) '$string->bignum '__bignum)))
	  (set! *fixnum->bignum*
             (or (find-global (get-genv) '$fixnum->bignum 'foreign)
                 (get-global/module (get-genv) '$fixnum->bignum '__bignum)))
	  #t)
       #t))

;*---------------------------------------------------------------------*/
;*    stop-cnst-cache! ...                                             */
;*---------------------------------------------------------------------*/
(define (stop-cnst-cache!)
   (set! *fixnum->bignum* #f)
   (set! *string->bignum* #f)
   (set! *string->bstring* #f)
   (set! *string->ucs2string* #f)
   (set! *bstring->symbol* #f)
   (set! *bstring->keyword* #f)
   (set! *bool->bbool* #f)
   (set! *long->int* #f)
   (set! *make-fx-procedure* #f)
   (set! *make-va-procedure* #f)
   (set! *long->bint* #f)
   (set! *long->integer* #f)
   (set! *double->real* #f)
   (set! *cons* #f)
   (set! *btrue* #f)
   (set! *bfalse* #f)
   #t)






