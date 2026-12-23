;*=====================================================================*/
;*    serrano/prgm/project/bigloo/api/csv/src/Llib/csv.sch             */
;*    -------------------------------------------------------------    */
;*    Author      :  Joseph Donaldson (donaldsonjw@yahoo.com)          */
;*    Creation    :  Fri Feb 24 07:12:29 2012                          */
;*    Last change :  Wed Dec 23 12:54:17 2026 (donaldsonjw)            */
;*    Copyright   :  2011-17 Joseph Donaldson                          */
;*    -------------------------------------------------------------    */
;*    This file is part of bigloo-csv.                                 */
;*=====================================================================*/

;*---------------------------------------------------------------------*/
;*    make-csv-lexer                                                   */
;*---------------------------------------------------------------------*/
(define-macro (make-csv-lexer sep quot)
   (if (and (char? sep) (char? quot))
       `(regular-grammar ((quote ,quot)
			  (separator ,sep))
           ;; A quoted field as a single token: opening quote, then any
	   ;; number of (non-quote chars or doubled quotes), then a
	   ;; closing quote.  The action only unescapes the doubled quotes.
	   ((: quote (* (or (out quote) (: quote quote))) quote)
	    (cons 'text (csv-unescape-quoted (the-string) ,quot)))
	   ;; A lone quote that does not start a well-formed quoted field
	   ;; (i.e., the full-field pattern above failed to match, e.g. an
	   ;; unterminated field): raise a parse error the old.
	   (quote
            (raise (instantiate::&io-parse-error
                      (proc "csv lexer")
                      (msg "failed to parse")
                      (obj (the-failure)))))
           (separator
	    'separator)
	   ((or (: #\return #\newline) #\newline)
	    'newline)
	   ((+ (out quote separator #\return #\newline))
	    (cons 'text (the-string)))
	   (else 
	    (let ((c (the-failure)))
	       (if (eof-object? c)
		   c
		   (error "csv-lexer" "Illegal character" c)))))
       (error "csv-lexer"
	  "separator and quote must be a single character"
	  (list sep quot))))
