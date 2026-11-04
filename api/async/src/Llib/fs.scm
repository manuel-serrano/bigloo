;*=====================================================================*/
;*    serrano/prgm/project/bigloo/5.0.x/api/async/src/Llib/fs.scm      */
;*    -------------------------------------------------------------    */
;*    Author      :  manuel serrano                                    */
;*    Creation    :  Wed Nov  4 08:00:05 2026                          */
;*    Last change :  Wed Nov  4 08:33:19 2026 (serrano)                */
;*    Copyright   :  2026 manuel serrano                               */
;*    -------------------------------------------------------------    */
;*    Asynchronous promise-based file system operations.               */
;*=====================================================================*/

;*---------------------------------------------------------------------*/
;*    __async_fs                                                       */
;*---------------------------------------------------------------------*/
(module __async_fs
   (import __async_pool)
   (export
      (read/rp*::promise ::procedure ::input-port . obj)
      (read/lalrp*::promise lalr::procedure rgc::procedure port::input-port . eof-fun?)
      (read-char*::promise #!optional (ip::input-port (current-input-port)))
      (peek-char*::promise #!optional (ip::input-port (current-input-port)))
      (read-byte*::promise #!optional (ip::input-port (current-input-port)))
      (peek-byte*::promise #!optional (ip::input-port (current-input-port)))
      (read-line*::promise #!optional (ip::input-port (current-input-port)))
      (read-line-newline*::promise #!optional (ip::input-port (current-input-port)))
      (read-lines*::promise #!optional (ip::input-port (current-input-port)))
      (read-of-strings*::promise #!optional (ip::input-port (current-input-port)))
      (read-chars*::promise #!optional (ip::input-port (current-input-port)))
      (read-chars!*::promise ::bstring ::obj #!optional (ip::input-port (current-input-port)))
      (read-fill-string!*::promise s::bstring o::long len::long #!optional (ip::input-port (current-input-port)))
      (port->string-list*::promise ::input-port)
      (file->string*::promise ::bstring)
      (send-chars/size*::promise ip::input-port op::output-port size::elong offset::elong)
      (send-chars*::promise ip::input-port op::output-port
         #!optional (size -1) (offset -1))
      (send-file*::promise file::bstring op::output-port
         #!optional (size::elong #e-1) (offset::elong #e-1))
      (read*::promise #!optional (iport::input-port (current-input-port)) location)))

;*---------------------------------------------------------------------*/
;*    promisify ...                                                    */
;*---------------------------------------------------------------------*/
(define-macro (promisify expr)
   `(make-thread-promise
       (lambda (res rej)
          (with-handler
             rej
             (res ,expr)))
       :pool (async-thread-pool)))

;*---------------------------------------------------------------------*/
;*    read/rp* ...                                                     */
;*---------------------------------------------------------------------*/
(define (read/rp*::promise grammar::procedure port::input-port . opts)
   (promisify (apply read/rp grammar port opts)))

;*---------------------------------------------------------------------*/
;*    read/lalrp* ...                                                  */
;*---------------------------------------------------------------------*/
(define (read/lalrp*::promise lalr::procedure rgc::procedure port::input-port . eof-fun?)
   (promisify (apply read/lalrp lalr rgc port eof-fun?)))

;*---------------------------------------------------------------------*/
;*    read-char* ...                                                   */
;*---------------------------------------------------------------------*/
(define (read-char*::promise #!optional (ip::input-port (current-input-port)))
   (promisify (read-char ip)))

;*---------------------------------------------------------------------*/
;*    peek-char* ...                                                   */
;*---------------------------------------------------------------------*/
(define (peek-char*::promise #!optional (ip::input-port (current-input-port)))
   (promisify (peek-char ip)))

;*---------------------------------------------------------------------*/
;*    read-byte* ...                                                   */
;*---------------------------------------------------------------------*/
(define (read-byte*::promise #!optional (ip::input-port (current-input-port)))
   (promisify (read-byte ip)))

;*---------------------------------------------------------------------*/
;*    peek-byte* ...                                                   */
;*---------------------------------------------------------------------*/
(define (peek-byte*::promise #!optional (ip::input-port (current-input-port)))
   (promisify (peek-byte ip)))

;*---------------------------------------------------------------------*/
;*    read-line* ...                                                   */
;*---------------------------------------------------------------------*/
(define (read-line*::promise #!optional (ip::input-port (current-input-port)))
   (promisify (read-line ip)))

;*---------------------------------------------------------------------*/
;*    read-line-newline* ...                                           */
;*---------------------------------------------------------------------*/
(define (read-line-newline*::promise #!optional (ip::input-port (current-input-port)))
   (promisify (read-line-newline ip)))

;*---------------------------------------------------------------------*/
;*    read-lines* ...                                                  */
;*---------------------------------------------------------------------*/
(define (read-lines*::promise #!optional (ip::input-port (current-input-port)))
   (promisify (read-lines ip)))

;*---------------------------------------------------------------------*/
;*    read-of-strings* ...                                             */
;*---------------------------------------------------------------------*/
(define (read-of-strings*::promise #!optional (ip::input-port (current-input-port)))
   (promisify (read-of-strings ip)))

;*---------------------------------------------------------------------*/
;*    read-chars* ...                                                  */
;*---------------------------------------------------------------------*/
(define (read-chars*::promise #!optional (ip::input-port (current-input-port)))
   (promisify (read-chars* ip)))

;*---------------------------------------------------------------------*/
;*    read-chars!* ...                                                 */
;*---------------------------------------------------------------------*/
(define (read-chars!*::promise buf::bstring l #!optional (ip::input-port (current-input-port)))
   (promisify (read-chars! buf l ip)))

;*---------------------------------------------------------------------*/
;*    read-fill-string!* ...                                           */
;*---------------------------------------------------------------------*/
(define (read-fill-string!*::promise s::bstring o::long len::long #!optional (ip::input-port (current-input-port)))
   (promisify (read-fill-string! s o len ip)))

;*---------------------------------------------------------------------*/
;*    port->string-list* ...                                           */
;*---------------------------------------------------------------------*/
(define (port->string-list*::promise ip::input-port)
   (promisify (port->string-list ip)))

;*---------------------------------------------------------------------*/
;*    file->string* ...                                                */
;*---------------------------------------------------------------------*/
(define (file->string*::promise path::bstring)
   (promisify (file->string path)))

;*---------------------------------------------------------------------*/
;*    send-chars/size* ...                                             */
;*---------------------------------------------------------------------*/
(define (send-chars/size*::promise ip::input-port op::output-port size::elong offset::elong)
   (promisify (send-chars/size ip op size offset)))

;*---------------------------------------------------------------------*/
;*    send-chars* ...                                                  */
;*---------------------------------------------------------------------*/
(define (send-chars*::promise ip::input-port op::output-port #!optional (size -1) (offset -1))
   (promisify (send-chars ip op size offset)))

;*---------------------------------------------------------------------*/
;*    send-file* ...                                                   */
;*---------------------------------------------------------------------*/
(define (send-file*::promise file::bstring op::output-port
           #!optional
           (size::elong #e-1)
           (offset::elong #e-1))
   (promisify (send-file file op size offset)))

;*---------------------------------------------------------------------*/
;*    read* ...                                                        */
;*---------------------------------------------------------------------*/
(define (read*::promise #!optional (iport::input-port (current-input-port)) location)
   (promisify (read iport location)))
   
   
