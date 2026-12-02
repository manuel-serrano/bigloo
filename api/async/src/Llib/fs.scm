;*=====================================================================*/
;*    serrano/prgm/project/bigloo/5.0.x/api/async/src/Llib/fs.scm      */
;*    -------------------------------------------------------------    */
;*    Author      :  manuel serrano                                    */
;*    Creation    :  Wed Nov  4 08:00:05 2026                          */
;*    Last change :  Wed Dec  2 08:21:34 2026 (serrano)                */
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
      (read/rp*::Promise ::procedure ::input-port . obj)
      (read/lalrp*::Promise lalr::procedure rgc::procedure port::input-port . eof-fun?)
      (read-char*::Promise #!optional (ip::input-port (current-input-port)))
      (peek-char*::Promise #!optional (ip::input-port (current-input-port)))
      (read-byte*::Promise #!optional (ip::input-port (current-input-port)))
      (peek-byte*::Promise #!optional (ip::input-port (current-input-port)))
      (read-line*::Promise #!optional (ip::input-port (current-input-port)))
      (read-line-newline*::Promise #!optional (ip::input-port (current-input-port)))
      (read-lines*::Promise #!optional (ip::input-port (current-input-port)))
      (read-of-strings*::Promise #!optional (ip::input-port (current-input-port)))
      (read-chars*::Promise #!optional (ip::input-port (current-input-port)))
      (read-chars!*::Promise ::bstring ::obj #!optional (ip::input-port (current-input-port)))
      (read-fill-string!*::Promise s::bstring o::long len::long #!optional (ip::input-port (current-input-port)))
      (port->string-list*::Promise ::input-port)
      (file->string*::Promise ::bstring)
      (send-chars/size*::Promise ip::input-port op::output-port size::elong offset::elong)
      (send-chars*::Promise ip::input-port op::output-port
         #!optional (size -1) (offset -1))
      (send-file*::Promise file::bstring op::output-port
         #!optional (size::elong #e-1) (offset::elong #e-1))
      (read*::Promise #!optional (iport::input-port (current-input-port)) location)))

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
(define (read/rp*::Promise grammar::procedure port::input-port . opts)
   (promisify (apply read/rp grammar port opts)))

;*---------------------------------------------------------------------*/
;*    read/lalrp* ...                                                  */
;*---------------------------------------------------------------------*/
(define (read/lalrp*::Promise lalr::procedure rgc::procedure port::input-port . eof-fun?)
   (promisify (apply read/lalrp lalr rgc port eof-fun?)))

;*---------------------------------------------------------------------*/
;*    read-char* ...                                                   */
;*---------------------------------------------------------------------*/
(define (read-char*::Promise #!optional (ip::input-port (current-input-port)))
   (promisify (read-char ip)))

;*---------------------------------------------------------------------*/
;*    peek-char* ...                                                   */
;*---------------------------------------------------------------------*/
(define (peek-char*::Promise #!optional (ip::input-port (current-input-port)))
   (promisify (peek-char ip)))

;*---------------------------------------------------------------------*/
;*    read-byte* ...                                                   */
;*---------------------------------------------------------------------*/
(define (read-byte*::Promise #!optional (ip::input-port (current-input-port)))
   (promisify (read-byte ip)))

;*---------------------------------------------------------------------*/
;*    peek-byte* ...                                                   */
;*---------------------------------------------------------------------*/
(define (peek-byte*::Promise #!optional (ip::input-port (current-input-port)))
   (promisify (peek-byte ip)))

;*---------------------------------------------------------------------*/
;*    read-line* ...                                                   */
;*---------------------------------------------------------------------*/
(define (read-line*::Promise #!optional (ip::input-port (current-input-port)))
   (promisify (read-line ip)))

;*---------------------------------------------------------------------*/
;*    read-line-newline* ...                                           */
;*---------------------------------------------------------------------*/
(define (read-line-newline*::Promise #!optional (ip::input-port (current-input-port)))
   (promisify (read-line-newline ip)))

;*---------------------------------------------------------------------*/
;*    read-lines* ...                                                  */
;*---------------------------------------------------------------------*/
(define (read-lines*::Promise #!optional (ip::input-port (current-input-port)))
   (promisify (read-lines ip)))

;*---------------------------------------------------------------------*/
;*    read-of-strings* ...                                             */
;*---------------------------------------------------------------------*/
(define (read-of-strings*::Promise #!optional (ip::input-port (current-input-port)))
   (promisify (read-of-strings ip)))

;*---------------------------------------------------------------------*/
;*    read-chars* ...                                                  */
;*---------------------------------------------------------------------*/
(define (read-chars*::Promise #!optional (ip::input-port (current-input-port)))
   (promisify (read-chars* ip)))

;*---------------------------------------------------------------------*/
;*    read-chars!* ...                                                 */
;*---------------------------------------------------------------------*/
(define (read-chars!*::Promise buf::bstring l #!optional (ip::input-port (current-input-port)))
   (promisify (read-chars! buf l ip)))

;*---------------------------------------------------------------------*/
;*    read-fill-string!* ...                                           */
;*---------------------------------------------------------------------*/
(define (read-fill-string!*::Promise s::bstring o::long len::long #!optional (ip::input-port (current-input-port)))
   (promisify (read-fill-string! s o len ip)))

;*---------------------------------------------------------------------*/
;*    port->string-list* ...                                           */
;*---------------------------------------------------------------------*/
(define (port->string-list*::Promise ip::input-port)
   (promisify (port->string-list ip)))

;*---------------------------------------------------------------------*/
;*    file->string* ...                                                */
;*---------------------------------------------------------------------*/
(define (file->string*::Promise path::bstring)
   (promisify (file->string path)))

;*---------------------------------------------------------------------*/
;*    send-chars/size* ...                                             */
;*---------------------------------------------------------------------*/
(define (send-chars/size*::Promise ip::input-port op::output-port size::elong offset::elong)
   (promisify (send-chars/size ip op size offset)))

;*---------------------------------------------------------------------*/
;*    send-chars* ...                                                  */
;*---------------------------------------------------------------------*/
(define (send-chars*::Promise ip::input-port op::output-port #!optional (size -1) (offset -1))
   (promisify (send-chars ip op size offset)))

;*---------------------------------------------------------------------*/
;*    send-file* ...                                                   */
;*---------------------------------------------------------------------*/
(define (send-file*::Promise file::bstring op::output-port
           #!optional
           (size::elong #e-1)
           (offset::elong #e-1))
   (promisify (send-file file op size offset)))

;*---------------------------------------------------------------------*/
;*    read* ...                                                        */
;*---------------------------------------------------------------------*/
(define (read*::Promise #!optional (iport::input-port (current-input-port)) location)
   (promisify (read iport location)))
   
   
