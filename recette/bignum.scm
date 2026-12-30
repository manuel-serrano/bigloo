;*=====================================================================*/
;*    serrano/prgm/project/bigloo/bigloo/recette/bignum.scm            */
;*    -------------------------------------------------------------    */
;*    Author      :  Manuel Serrano                                    */
;*    Creation    :  Thu Mar 13 05:06:17 2008                          */
;*    Last change :  Wed Jan 28 11:22:34 2026 (serrano)                */
;*    Copyright   :  2008-26 Manuel Serrano                            */
;*    -------------------------------------------------------------    */
;*    Test bignums                                                     */
;*=====================================================================*/

;*---------------------------------------------------------------------*/
;*    The module                                                       */
;*---------------------------------------------------------------------*/
(module bignum
   (import (main "main.scm"))
   (include "test.sch")
   (export (test-bignum)))

;*---------------------------------------------------------------------*/
;*    bigfactorial ...                                                 */
;*---------------------------------------------------------------------*/
(define (factorial n::bignum)
   (let loop ((n n) (f #z1))
      (if (positivebx? n)
	  (loop (-bx n #z1) (*bx f n))
	  f)))

;*---------------------------------------------------------------------*/
;*    fixbig? ...                                                      */
;*---------------------------------------------------------------------*/
(define (fixbig? n)
   (cond-expand
      (enable-gmp (fixnum? n))
      (else (or (fixnum? n) (bignum? n)))))

;*---------------------------------------------------------------------*/
;*    test-bignum ...                                                  */
;*---------------------------------------------------------------------*/
(define (test-bignum)
   (test-module "bignum" "bignum.scm")
   (test "bignum?.1" (bignum? 1) #f)
   (test "bignum?.2" (bignum? #e1) #f)
   (test "bignum?.3" (bignum? #l1) #f)
   (test "bignum?.4" (bignum? #z1) #t)
   (test "bignum?.5" (bignum? "#z1") #f)
   (test "number?.1" (number? #z1) #t)
   (test "integer?.1" (integer? #z1) #t)
   (test "write.1" (with-output-to-string (lambda () (write #z123457)))
      "#z123457")
   (test "read.1" (with-input-from-string "#z123457" read) (+ #z123456 1))
   (test "read.2" (number? (cadr (with-input-from-string "(i64.const 9223372036854775807)" read))) #t)
   (test "string->bignum.1" (string->bignum "1000111010110000111110101111101010101" 2) #z76606824277)
   (test "string->bignum.2" (string->bignum "160756243201251221" 8)
      #z3974619006849681)
   (test "string->bignum.3"  (string->bignum "7F02BC" 16)
      #z8323772)
   (test "string->bignum.4"
      (string->bignum "74982374918237438749182374013432141" 10)
      #z74982374918237438749182374013432141)
   (test "factorial.1" (factorial #z10) #z3628800)
   (test "factorial.2" (factorial #z20) #z2432902008176640000)
   (test "even.1" (even? #z5327) #f)
   (test "even.2" (even? #z5328) #t)
   (test "even.3" (evenbx? #z5327) #f)
   (test "even.4" (evenbx? #z5328) #t)
   (test "odd.1" (odd? #z5327) #t)
   (test "odd.2" (odd? #z5328) #f)
   (test "odd.3" (oddbx? #z5327) #t)
   (test "odd.4" (oddbx? #z5328) #f)
   (test "cnst.1" (let ((x 444432895893458734875837457834)) (+ 1 x))
      (string->bignum "444432895893458734875837457835"))
   (test "bignum.1" (bignum->string (string->bignum "123")) "123")
   (test "bignum.2" (bignum->string (string->bignum "-123")) "-123")
   (test "bignum.3" (=bx (string->bignum "987654321") (string->bignum "987654321")) #t)
   (test "bignum.4" (<bx (string->bignum "987654321") (string->bignum "987654322")) #t)
   (test "bignum.5" (<=bx (string->bignum "987654321") (string->bignum "987654322")) #t)
   (test "bignum.6" (>bx (string->bignum "987654321") (string->bignum "987654320")) #t)
   (test "bignum.7" (>=bx (string->bignum "987654321") (string->bignum "987654320")) #t)
   (test "bignum.8" (zerobx? (string->bignum "0")) #t)
   (test "bignum.9" (not (zerobx? (string->bignum "123"))) #t)
   (test "bignum.10" (negativebx? (string->bignum "-123")) #t)
   (test "bignum.11" (not (negativebx? (string->bignum "0"))) #t)
   (test "bignum.12" (positivebx? (string->bignum "123")) #t)
   (test "bignum.13" (not (positivebx? (string->bignum "0"))) #t)
   (test "bignum.14" (evenbx? (string->bignum "10")) #t)
   (test "bignum.15" (evenbx? (string->bignum "-10")) #t)
   (test "bignum.16" (not (evenbx? (string->bignum "9"))) #t)
   (test "bignum.17" (oddbx? (string->bignum "17")) #t)
   (test "bignum.18" (oddbx? (string->bignum "-17")) #t)
   (test "bignum.19" (not (oddbx? (string->bignum "10"))) #t)
   (test "bignum.20" (=bx (string->bignum "123")
			(+bx (string->bignum "115") (string->bignum "8"))) #t)
   (test "bignum.21" (=bx (string->bignum "5")
			(+bx (string->bignum "-4") (string->bignum "9"))) #t)
   (test "bignum.22" (=bx (string->bignum "100")
			(-bx (string->bignum "115") (string->bignum "15"))) #t)
   (test "bignum.23" (=bx (string->bignum "-9")
			(-bx (string->bignum "11") (string->bignum "20"))) #t)
   (test "bignum.24" (=bx (string->bignum "-731")
			(*bx (string->bignum "-43") (string->bignum "17"))) #t)
   (test "bignum.25" (=bx (string->bignum "-58823")
			(quotientbx (string->bignum "1000000")
			   (string->bignum "-17"))) #t)
   (test "bignum.26" (=bx (string->bignum "9")
			(remainderbx (string->bignum "1000000")
			   (string->bignum "-17"))) #t)
   (test "bignum.27" (=bx (string->bignum "-8")
			(modulobx (string->bignum "1000000")
			   (string->bignum "-17"))) #t)
   (test "bignum.28" (=bx (string->bignum "654321")
			(maxbx (string->bignum "123456")
			   (string->bignum "654321"))) #t)
   (test "bignum.29" (=bx (string->bignum "123456")
			(minbx (string->bignum "123456")
			   (string->bignum "654321"))) #t)
   (test "bignum.30" (>bx (string->bignum "ABCDEF" 16)
			(string->bignum "ABCDEE" 16)) #t)
   (test "bignum.31" (*bx #z10000 #z0) #z0)
   (test "bignum.32" (*bx #z10000000000000000000000000000000000 #z0) #z0)
   (test "bignum.33" (fixbig? (+ 34 (car (list 35)))) #t)
   (test "bignum.34" (fixbig? (+ 34 (car (list #z35)))) #t)
   (test "bignum.35" (fixbig? (+ #z34 (car (list #z35)))) #t)
   (test "bignum.36" (fixnum? (+ #z34 (car (list 35)))) #t)
   (test "bignum.37" (number? (/ #z2 (if (> (current-seconds) 0) 1 2))) #t)
   (test "bignum.38" (number? (/ #z3 (if (> (current-seconds) 0) 2 2))) #t)
   (test "bignum.39" (let ((n #z-123433501646591633158596049484350423312)
			   (m #z294753032762170191753873821847264131470))
			(-bx n m))
      #z-418186534408761824912469871331614554782)
   (test "bignum.40" (let ((n 9999999999999))
			(bignum? (eval `(* (string->number "9999999999999") ,n))))
      #t)
   (test "bignum.41" (let ((n 9999999999999))
			(bignum? (eval `(2* (string->number "9999999999999") ,n))))
      #t)
   ;; exact->inexact returns the nearest double (R5RS and R7RS 6.2.6),
   ;; ties to even; it used to truncate (GMP) or round at each digit
   ;; (generic), and gave the double below or above
   (test "exact->inexact.1"
      (=fl (exact->inexact #z9223372036854775807) 9223372036854775808.0) #t)
   (test "exact->inexact.2"
      (=fl (exact->inexact #z-9223372036854775807) -9223372036854775808.0) #t)
   (test "exact->inexact.3"
      (=fl (exact->inexact #z1153282882803111895) 1153282882803111936.0) #t)
   (test "exact->inexact.4"
      (=fl (exact->inexact #z1000000000000000000000000000000) 1e30) #t)
   ;; a tie between 2^54+4 and 2^54+8 rounds to even, up
   (test "exact->inexact.5"
      (=fl (exact->inexact #z18014398509481990) 18014398509481992.0) #t)
   ;; halfway between the largest double and 2^1024 rounds to even: +inf
   (test "exact->inexact.6"
      (=fl (exact->inexact (- (expt #z2 1024) (expt #z2 970))) +inf.0) #t)
   (test "exact->inexact.7"
      (=fl (exact->inexact (- (expt #z2 1024) (expt #z2 970) 1))
	 1.7976931348623157e308)
      #t)
   ;; a leading + on an integer too large for a fixnum (R5RS and R7RS
   ;; 7.1.1); it used to read as 0
   (test "string->number.+1"
      (string->number "+12345678901234567890") #z12345678901234567890)
   (test "string->number.+2"
      (string->number "+000883700451766423203476") #z883700451766423203476)
   ;; the reader stops at the end of a big integer followed by white
   ;; space; it used to read on into the next tokens
   (test "read.big.1"
      (with-input-from-string "12345678901234567890 5"
	 (lambda () (let* ((a (read)) (b (read))) (list a b))))
      (list #z12345678901234567890 5))
   (test "read.big.2"
      (with-input-from-string "12345678901234567890\n42"
	 (lambda () (let* ((a (read)) (b (read))) (list a b))))
      (list #z12345678901234567890 42))
   (test "read.big.3"
      (with-input-from-string "12345678901234567890 x"
	 (lambda () (let* ((a (read)) (b (read))) (list a b))))
      (list #z12345678901234567890 'x))
   (test "read.big.4"
      (with-input-from-string "+12345678901234567890 7"
	 (lambda () (let* ((a (read)) (b (read))) (list a b))))
      (list #z12345678901234567890 7)))
			
 
