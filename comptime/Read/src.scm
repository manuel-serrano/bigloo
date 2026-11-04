;*=====================================================================*/
;*    serrano/prgm/project/bigloo/5.0.x/comptime/Read/src.scm          */
;*    -------------------------------------------------------------    */
;*    Author      :  Manuel Serrano                                    */
;*    Creation    :  Mon Dec 26 10:44:03 1994                          */
;*    Last change :  Wed Nov  4 10:00:43 2026 (serrano)                */
;*    Copyright   :  1994-2026 Manuel Serrano, see LICENSE file        */
;*    -------------------------------------------------------------    */
;*    We read the source file                                          */
;*=====================================================================*/

;*---------------------------------------------------------------------*/
;*    The module                                                       */
;*---------------------------------------------------------------------*/
(module read_src
   (include "Tools/location.sch")
   (import  read_reader
	    engine_param
	    engine_engine
 	    init_main)
   (export  (read-src)
	    (read-src-first-loc)))

;*---------------------------------------------------------------------*/
;*    read-src ...                                                     */
;*    -------------------------------------------------------------    */
;*    If the first source file start by an expression like             */
;*    #!...                                                            */
;*    we must evaluate the file rather than compile it. Hence,         */
;*    read_src returns `#f' to the compiler which means that the       */
;*    compiler will stop and jump to the interpreter.                  */
;*---------------------------------------------------------------------*/
(define (read-src)
   (assert (*src-files*) (pair? *src-files*))
   ;; we read the first source file (which must be containing the
   ;; module clause).
   (let ((mod (read-module-clause)))
      (if (not (pair? mod))
	  mod
	  (let loop ((src (read-src/port))
		     (sfiles (cdr *src-files*)))
	     (if (null? sfiles)
		 (cons mod src)
		 (loop (append! src (read-src-file (car sfiles)))
                    (cdr sfiles)))))))

;*---------------------------------------------------------------------*/
;*    read-src-first-loc ...                                           */
;*---------------------------------------------------------------------*/
(define (read-src-first-loc)
   (call-with-input-file (car *src-files*)
      (lambda (ip)
	 (let loop ((pos 0)
		    (lnum 0))
	    (let ((c (read-char ip)))
	       (cond
		  ((eof-object? c)
		   (location (car *src-files*) 0 0))
		  ((char=? c #\newline)
		   (loop (+fx pos 1) (+fx lnum 1)))
		  ((char-whitespace? (read-char ip))
		   (loop (+fx pos 1) lnum))
		  (else
		   (location (car *src-files*) pos lnum))))))))

;*---------------------------------------------------------------------*/
;*    read-handler ...                                                 */
;*---------------------------------------------------------------------*/
(define (read-handler e)
   (if (isa? e &error)
       (begin
	  ;; before producing the error, we display the
	  ;; source file name
	  (hello-world)
	  ;; then we display the error.
	  (error-notify e)
	  (close-src-port)
	  (compiler-exit 3))
       (raise e)))

;*---------------------------------------------------------------------*/
;*    read-module-clause ...                                           */
;*---------------------------------------------------------------------*/
 (define (read-module-clause)
    (open-src-file (car *src-files*))
    (let ((mod (with-exception-handler
                  read-handler
                  (lambda ()
                     (compiler-read-src *port* #t)))))
       (if (and *bigloo-interpreter* (null? *o-files*) (not *dest*))
           ;; the `*bigloo-interpreter* variable is setted by the
           ;; reader when it seees a #!... expression
           #f
           mod)))

;*---------------------------------------------------------------------*/
;*    read-src/port ...                                                */
;*---------------------------------------------------------------------*/
(define (read-src/port)

   (define (shift-pos r)
      (cond
         ((pair? r) 0)
         ((symbol? r) (string-length (symbol->string! r)))
         ((string? r) (string-length r))
         ((keyword? r) (+fx 1 (string-length (keyword->string! r))))
         ((boolean? r) 2)
         ((number? r) (string-length (number->string r)))
         (else 0)))
   
   (let ((port *port*))
      (with-exception-handler
	 read-handler
	 (lambda ()
            (let ((name (input-port-name port)))
               (let loop ((r (compiler-read-src port #t))
                          (acc '()))
                  (if (eof-object? r)
                      (begin
                         (close-src-port)
                         (ereverse acc))
                      (let* ((pos (input-port-position port))
                             (loc (make-source-location name
                                     (-fx pos (shift-pos r)))))
                         (loop (compiler-read-src port #t)
                            (econs r acc loc))))))))))

;*---------------------------------------------------------------------*/
;*    read-src-file ...                                                */
;*---------------------------------------------------------------------*/
(define (read-src-file sfile)
   (open-src-file sfile)
   (read-src/port))

;*---------------------------------------------------------------------*/
;*    *port* ...                                                       */
;*---------------------------------------------------------------------*/
(define *port* #f)
		  
;*---------------------------------------------------------------------*/
;*    open-src-file ...                                                */
;*---------------------------------------------------------------------*/
(define (open-src-file sfile)
   (reader-reset!)
   (set! *port*
      (if (string? sfile)
	  (let ((found (find-file/path sfile *load-path*)))
	     (if found
		 (let ((port (open-input-file found)))
		    (if (input-port? port)
			(begin
			   (reader-reset!)
			   port)
			(error "src-file->memory" "Can't open such file" found)))
		 (error "src-file->memory" "Can't find such file" sfile)))
	  (current-input-port))))

;*---------------------------------------------------------------------*/
;*    close-src-port ...                                               */
;*---------------------------------------------------------------------*/
(define (close-src-port)
   (if (and (input-port? *port*) (not (eq? *port* (current-input-port))))
       (close-input-port *port*)))

   
