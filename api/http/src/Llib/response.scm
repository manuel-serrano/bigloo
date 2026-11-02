;*=====================================================================*/
;*    .../prgm/project/bigloo/5.0.x/api/http/src/Llib/response.scm     */
;*    -------------------------------------------------------------    */
;*    Author      :  Manuel Serrano                                    */
;*    Creation    :  Mon Nov  2 11:53:54 2026                          */
;*    Last change :  Mon Nov  2 12:29:25 2026 (serrano)                */
;*    Copyright   :  2026 Manuel Serrano                               */
;*    -------------------------------------------------------------    */
;*    http responses                                                   */
;*=====================================================================*/

;*---------------------------------------------------------------------*/
;*    The module                                                       */
;*---------------------------------------------------------------------*/
(module __http_response

   (import __http_utils
      __http_types)

    (export (generic http-response::symbol ::%http-response ::obj ::socket)))

;*---------------------------------------------------------------------*/
;*    output-timeout-set! ...                                          */
;*---------------------------------------------------------------------*/
(define (output-timeout-set! p::output-port tm::long)
   (when (>fx tm 0)
      (output-port-timeout-set! p (*fx 1000 tm))))

;*---------------------------------------------------------------------*/
;*    http-write-line ...                                              */
;*---------------------------------------------------------------------*/
(define-macro (http-write-line p . args)
   (if (> (bigloo-compiler-debug) 1)
       `(begin
           (when (>fx (bigloo-debug) 0)
              (trace-item "http-write-line=" ,@args))
           ,@(map (lambda (a) `(display ,a ,p)) args)
           (display-string "\r\n" ,p))
       `(begin
           ,@(map (lambda (a) `(display ,a ,p)) args)
           (display-string "\r\n" ,p))))

;*---------------------------------------------------------------------*/
;*    http-write-content-type ...                                      */
;*---------------------------------------------------------------------*/
(define (http-write-content-type p content-type charset)
   (let ((ctype (or content-type "text/plain")))
      (if charset
	  (http-write-line p "Content-type: " ctype "; charset=" charset)
	  (http-write-line p "Content-type: " ctype))))

;*---------------------------------------------------------------------*/
;*    http-write-header ...                                            */
;*---------------------------------------------------------------------*/
(define (http-write-header p header)
   (with-trace 'http 'http-write-header
      (for-each (lambda (h)
                   (if (pair? h)
                       (let ((k (car h))
                             (v (cdr h)))
                          (trace-item k " " v)
                          (if (string? k)
                              (http-write-line p k ": " v)
                              (http-write-line p (keyword->string! k) ": " v)))
                       (http-write-line p h)))
         header)
      (flush-output-port p)))

;*---------------------------------------------------------------------*/
;*    http-header-field ...                                            */
;*---------------------------------------------------------------------*/
(define (http-header-field header kwd)
   (let loop ((hs header))
      (cond
	 ((null? hs) #f)
	 ((not (pair? (car hs))) (loop (cdr hs)))
	 ((eq? (caar hs) kwd) (cdar hs))
	 (else (loop (cdr hs))))))

;*---------------------------------------------------------------------*/
;*    http-file-not-found ...                                          */
;*---------------------------------------------------------------------*/
(define (http-file-not-found file server)
   (instantiate::http-response-string
      (start-line "HTTP/1.1 404 Not Found")
      (server server)
      (header '((Cache-Control: . "no-cache") (Pragma: . "no-cache")))))

;*---------------------------------------------------------------------*/
;*    http-response ...                                                */
;*---------------------------------------------------------------------*/
(define-generic (http-response::symbol r::%http-response request socket))

;*---------------------------------------------------------------------*/
;*    http-response ::http-response-string ...                         */
;*---------------------------------------------------------------------*/
(define-method (http-response r::http-response-string request socket)
   (with-trace 'http "http-response::http-response-string"
      (with-access::http-response-string r (start-line
                                              header
                                              content-type charset
                                              server content-length
                                              bodyp body
                                              timeout)
	 (let* ((p (socket-output socket))
		(body body)
		(connection (with-access::http-request request (connection)
			       connection))
		(clen (if (=elong content-length #e-1)
			  (string-length body)
			  content-length)))
            (output-timeout-set! p timeout)
	    (http-write-line p start-line)
	    (http-write-header p header)
	    (if (>= clen 0)
		(http-write-line p "Content-Length: " clen)
		(set! connection 'close))
	    (http-write-line p "Connection: " connection)
	    (http-write-content-type p content-type charset)
	    (http-write-line p "Server: " server)
	    (http-write-line p)
	    (when bodyp (display body p))
	    (flush-output-port p)
	    connection))))

;*---------------------------------------------------------------------*/
;*    http-response-range ...                                          */
;*---------------------------------------------------------------------*/
(define (http-response-range range r::http-response-file request socket::socket)

   (define (http-parse-range range)
      
      (define (err)
         (raise (instantiate::&io-parse-error
                   (proc "http-parse-range")
                   (msg "Illegal range")
                   (obj range))))
      
      (define (string->fixnum string offset len)
         (let loop ((i offset)
                    (acc #e0))
            (if (=fx i len)
                acc
                (let ((d (fixnum->elong
                            (-fx (char->integer (string-ref string i))
                               (char->integer #\0)))))
                   (loop (+fx i 1) (+elong (*elong acc #d10) d))))))
      
      (if (not (substring-ci-at? range "bytes=" 0))
          (err)
          (let ((i (string-index range #\- 6))
                (l (string-length range)))
             (cond
                ((not i)
                 (err))
                ((= i 6)
                 (values #f (string->fixnum range 7 l)))
                ((= i (-fx (string-length range) 1))
                 (values (string->fixnum range 6 i) #f))
                (else
                 (values (string->fixnum range 6 i)
                    (string->fixnum range (+fx i 1) l)))))))


   (define (response-error status-line request socket header server)
      (http-response
       (instantiate::http-response-string
	  (start-line status-line)
	  (server server)
	  (header header))
       request
       socket))

   (define (response-header conn beg end size p r file)
      (with-access::http-response-file r (start-line header
					    content-type charset
					    server)
	 (with-access::http-request request (http)
	    ;; partial content header
	    (display http p)
	    (http-write-line p " 206 Partial Content")
	    (http-write-header p header)
	    (http-write-line p "Connection: " conn)
	    (http-write-content-type p content-type charset)
	    (http-write-line p "Server: " server)
	    (let ((dtc (date->rfc2822-date (current-date))))
	       ;; don't need to explicitly display the last-modified
	       ;; header entry because it is contained in the
	       ;; pre-computed header response
	       (http-write-line p "Date: " dtc))
	    ;; content-length
	    (display "Content-Length: " p)
	    (display-elong (+elong #e1 (-elong end beg)) p)
	    (http-write-line p)
	    ;; content-range
	    (display "Content-Range: bytes " p)
	    (display-elong beg p)
	    (display "-" p)
	    (display-elong end p)
	    (display "/" p)
	    (display-elong size p)
	    (http-write-line p)
	    ;; close the header
	    (http-write-line p))))
   
   (with-access::http-response-file r (start-line file bodyp timeout server)
      (let ((size (file-size file)))
	 (if (>=elong size #e0)
	     (with-handler
		(lambda (e)
		   (exception-notify e)
		   (response-error "HTTP/1.0 400 Bad Request"
                      request socket '() server))
		(bind-values (beg end)
		   (http-parse-range range)
		   (with-access::http-request request (connection host port path)
		      (let ((p (socket-output socket)))
			 ;; fill the default arguments
			 (unless end (set! end (-elong size #e1)))
			 (unless beg (set! beg (-elong size end)))
			 (when (>elong end size) (set! end (-elong size 1)))
			 ;; check the correctness
			 (unless (and (>=elong beg 0) (<=elong beg end))
			    (response-error
			       "HTTP/1.0 416 Requested range not satisfiable"
			       request
			       socket
			       `((Content-Range: .
				    ,(string-append "bytes */"
                                        (elong->string size))))
                               server))
			 (output-timeout-set! p timeout)
			 ;; the header
			 (response-header connection beg end size p r file)
			 ;; the body
                         (when bodyp
                            (send-file file p (+elong #e1 (-elong end beg)) beg)
                            (flush-output-port p))
			 connection))))
	     (http-response (http-file-not-found file server) request socket)))))

;*---------------------------------------------------------------------*/
;*    http-response-regular-file ...                                   */
;*---------------------------------------------------------------------*/
(define (http-response-regular-file r::http-response-file request socket::socket)
   (with-access::http-response-file r (start-line header
					 content-type charset
					 server file bodyp
					 size offset
					 timeout
					 (respconn connection))
      (let ((size (if (=elong size #e-1)
		      (let ((fs (file-size file)))
			 (if (<=elong offset 0)
			     fs
			     (-elong fs offset))))))
	 (if (>=elong size #e0)
	     (with-access::http-request request ((reqconn connection))
		(let ((connection (or respconn reqconn))
		      (p (socket-output socket)))
		   (output-timeout-set! p timeout)
		   (http-write-line p start-line)
		   (http-write-header p header)
		   (http-write-line p "Connection: " connection)
		   (http-write-content-type p content-type charset)
		   (http-write-line p "Server: " server)
		   (unless (eq? connection 'close)
		      (display "Content-Length: " p)
		      (display-elong size p)
		      (http-write-line p))
		   (http-write-line p)
		   (flush-output-port p)
		   ;; the body
		   (when bodyp (send-file file p size offset))
		   (flush-output-port p)
		   connection))
	     (http-response (http-file-not-found file server)
                request socket)))))

;*---------------------------------------------------------------------*/
;*    http-response ::http-response-file ...                           */
;*---------------------------------------------------------------------*/
(define-method (http-response r::http-response-file request socket)
   (with-trace 'http "http-response ::http-response-file"
      (with-access::http-response-file r (start-line header file)
	 (with-access::http-request request (header)
	    (cond
	       ((http-header-field header range:)
		=>
		(lambda (range) (http-response-range range r request socket)))
	       (else
		(http-response-regular-file r request socket)))))))

