;*=====================================================================*/
;*    .../prgm/project/bigloo/5.0.x/api/image/src/Llib/exif.scm        */
;*    -------------------------------------------------------------    */
;*    Author      :  Manuel Serrano                                    */
;*    Creation    :  Thu Apr 29 05:30:36 2004                          */
;*    Last change :  Sat Dec 12 06:25:53 2026 (serrano)                */
;*    Copyright   :  2004-26 Manuel Serrano                            */
;*    -------------------------------------------------------------    */
;*    Jpeg Exif information                                            */
;*    -------------------------------------------------------------    */
;*    See https://exiftool.org/TagNames/EXIF.html                      */
;*        https://exiftool.org/TagNames/GPS.html                       */
;*        https://enqtran.com/standard-exif-tags/                      */
;*        https://learn.microsoft.com/en-us/windows/win32/gdiplus      */
;*           /-gdiplus-constant-property-item-                         */
;*           descriptions?redirectedfrom=MSDN                          */
;*=====================================================================*/

;; TIFF
;; ====
;; 
;; Specification
;;   http://partners.adobe.com/public/developer/en/tiff/TIFF6.pdf
;;   http://partners.adobe.com/public/developer/en/tiff/TIFFPM6.pdf
;;   http://partners.adobe.com/public/developer/en/tiff/TIFFphotoshop.pdf
;; Metadata tags
;;   http://www.digitizationguidelines.gov/guidelines/TIFF_Metadata_Final.pdf
;;   http://www.digitalpreservation.gov/formats/content/tiff_tags.shtml

;*---------------------------------------------------------------------*/
;*    The module                                                       */
;*---------------------------------------------------------------------*/
(module __image-exif 

   (export (class Exif
	      (version (default #f))
	      (jpeg-encoding (default #f))
	      (jpeg-compress (default #f))
	      (software (default #f))
	      (comment (default #f))
	      (description (default #f))
	      (date (default #f))
	      (offset-time (default #f))
	      (offset-time-original (default #f))
	      (offset-time-digitized (default #f))
	      (make (default #f))
	      (model (default #f))
	      (unique-camera-model (default #f))
	      (camera-serial-number (default #f))
	      (orientation (default 'landscape))
	      (width (default #f))
	      (height (default #f))
	      (iwidth (default #f))
	      (ilength (default #f))
	      (ewidth (default #f))
	      (eheight (default #f))
	      (xresolution (default #f))
	      (yresolution (default #f))
	      (resolution-unit (default #f))
	      (focal-length (default #f))
	      (focal-length35 (default #f))
	      (custom-render (default #f))
	      (exposure-mode (default #f))
	      (white-balance (default #f))
	      (digital-zoom-ratio (default #f))
	      (light-source (default #f))
	      (flash (default #f))
	      (fnumber (default #f))
	      (iso (default #f))
	      (shutter-speed-value (default #f))
	      (exposure-program (default #f))
	      (exposure-time (default #f))
	      (exposure-bias-value (default #f))
	      (aperture (default #f))
	      (max-aperture (default #f))
	      (metering-mode (default #f))
	      (cdd-width (default #f))
	      (cdd-height (default #f))
	      (bits-per-sample (default #f))
	      (samples-per-pixel (default #f))
	      (focal-plane-xres (default #f))
	      (focal-plane-yres (default #f))
	      (focal-plane-units (default #f))
	      (brightness-value (default #f))
	      (subject-distance (default #f))
	      (colorspace (default #f))
	      (sensing-method (default #f))
	      (composite-image (default #f))
              (lens-serial-number (default #f))
              (lens-info (default #f))
	      (lens-make (default #f))
	      (lens-model (default #f))
	      (digitalZoomRatio (default #f))
	      (scene-capture-type (default "???"))
	      (gain-control (default "???"))
	      (contrast (default "???"))
	      (saturation (default "???"))
	      (sharpness (default "???"))
	      (distance-subject-range (default #f))
	      (new-subfile-type (default #f))
	      (YCbCr-coef (default #f))
	      (YCbCr-subsampling (default #f))
	      (YCbCr-positioning (default #f))
	      (refere (default #f))
	      (rating (default #f))
	      (rating-percentage (default #f))
	      (copyright (default #f))
	      (artist (default #f))
	      (maker-note (default #f))
	      (thumbnail (default #f))
	      (%thumbnail-path (default #f))
	      (%thumbnail-offset (default #f))
	      (%thumbnail-length (default #f))
	      (endianess (default #f))
	      (file-source (default "???"))
	      (%gps-tag (default #f))
	      (%gps-latitude-ref (default #f))
	      (gps-latitude (default #f))
	      (gps-longitude (default #f))
	      (%gps-longitude-ref (default #f))
	      (gps-altitude (default #f))
	      (%gps-altitude-ref (default #f))
	      (gps-satelites (default #f))
	      (gps-measure-mode (default #f))
	      (gps-status (default #f))
	      (gps-time-stamp (default #f))
	      (gps-date-stamp (default #f))
              (xmp (default #f)))
	   
	   (jpeg-exif::Exif ::bstring #!key (xmp::bool #f))
	   (jpeg-exif-mmap::Exif ::mmap #!key (xmp::bool #f))
           
	   (parse-exif-date::date ::bstring)
           (date->exif-date::bstring ::date)

           (jpeg-exif-update! ::bstring ::Exif)
           (jpeg-exif-mmap-update! ::mmap ::Exif)
           (jpeg-exif-reset! ::bstring)
           (jpeg-exif-mmap-reset! ::mmap)
           
           (jpeg-exif-comment-set! ::bstring ::bstring)
	   (jpeg-exif-orientation-set! ::bstring ::symbol)))

;*---------------------------------------------------------------------*/
;*    exif-error ...                                                   */
;*---------------------------------------------------------------------*/
(define (exif-error proc msg obj)
   (error/errno $errno-io-parse-error proc msg obj))

;*---------------------------------------------------------------------*/
;*    xmp-tables ...                                                   */
;*---------------------------------------------------------------------*/
(define bmh-xmp-beg-table #f)
(define bmh-xmp-end-table #f)

(define (xmp-beg-table)
   (unless bmh-xmp-beg-table
      (set! bmh-xmp-beg-table
         (bmh-table "<x:xmpmeta xmlns:x=\"adobe:ns:meta/\" x:xmptk=\"XMP Core 4.4.0-Exiv2\">")))
   bmh-xmp-beg-table)

(define (xmp-end-table)
   (unless bmh-xmp-end-table
      (set! bmh-xmp-end-table
         (bmh-table "</x:xmpmeta>")))
   bmh-xmp-end-table)

;*---------------------------------------------------------------------*/
;*    strnwrt ...                                                      */
;*---------------------------------------------------------------------*/
(define (strnwrt bytes o max str)
   
   (define (string-strnwrt o max str)
      (let ((len (string-length str)))
         (let loop ((i 0))
            (cond
               ((=fx i max)
                (string-set! bytes (+fx o (-fx i 1)) #a000))
               ((>=fx i len)
                (string-set! bytes (+fx o i) #a000)
                (loop (+fx i 1)))
               (else
                (string-set! bytes (+fx o i) (string-ref str i))
                (loop (+fx i 1)))))))
   
   (define (mmap-strnwrt o max str)
      (let ((len (string-length str)))
         (let loop ((i 0))
            (cond
               ((=fx i max)
                (mmap-set! bytes (+fx o (-fx i 1)) #a000))
               ((>=fx i len)
                (mmap-set! bytes (+fx o i) #a000)
                (loop (+fx i 1)))
               (else
                (mmap-set! bytes (+fx o i) (string-ref str i))
                (loop (+fx i 1)))))))
   
   (if (string? bytes)
       (string-strnwrt o max str)
       (mmap-strnwrt o max str)))

;*---------------------------------------------------------------------*/
;*    getbuffer ...                                                    */
;*---------------------------------------------------------------------*/
(define-inline (getbuffer bytes start end)
   (if (string? bytes)
       (substring bytes start end)
       (mmap-substring bytes start end)))

;*---------------------------------------------------------------------*/
;*    getascii ...                                                     */
;*---------------------------------------------------------------------*/
(define (getascii::bstring bytes o::int)
   
   (define (string-getascii bytes::bstring o)
      (let loop ((i o))
	 (if (char=? (string-ref bytes i) #a000)
	     (substring bytes o i)
	     (loop (+fx i 1)))))
   
   (define (mmap-getascii bytes::mmap o)
      (let loop ((i (fixnum->elong o)))
	 (if (char=? (mmap-ref bytes i) #a000)
	     (mmap-substring bytes (fixnum->elong o) i)
	     (loop (+elong i 1)))))

   (if (string? bytes)
       (string-getascii bytes o)
       (mmap-getascii bytes o)))
   
;*---------------------------------------------------------------------*/
;*    setascii! ...                                                    */
;*---------------------------------------------------------------------*/
(define (setascii! bytes o::int str::bstring)
   
   (define (string-setascii! bytes::bstring o str)
      (let loop ((i 0))
	 (unless (char=? (string-ref bytes (+fx i o)) #a000)
            (string-set! bytes (+fx i o) (string-ref str i))
            (loop (+fx i 1)))))
   
   (define (mmap-setascii! bytes::mmap o str)
      (let loop ((i 0))
	 (unless (char=? (mmap-ref bytes (+fx i o)) #a000)
            (mmap-set! bytes (+fx i o) (string-ref str i))
            (loop (+fx i 1)))))
   
   (if (string? bytes)
       (string-setascii! bytes o str)
       (mmap-setascii! bytes o str)))
   
;*---------------------------------------------------------------------*/
;*    get16u ...                                                       */
;*    -------------------------------------------------------------    */
;*    Get a 16 bits unsigned integer                                   */
;*---------------------------------------------------------------------*/
(define (get16u::elong en::bool bytes o::int)
   
   (define (string-get16u::elong en::bool bytes::bstring o::int)
      (fixnum->elong
	 (if en
	     (bit-or (bit-lsh (char->integer (string-ref bytes o)) 8)
		(char->integer (string-ref bytes (+fx 1 o))))
	     (bit-or (bit-lsh (char->integer (string-ref bytes (+fx 1 o))) 8)
		(char->integer (string-ref bytes o))))))
   
   (define (mmap-get16u::elong en::bool bytes::mmap o::long)
      (fixnum->elong
	 (if en
	     (bit-or (bit-lsh (char->integer (mmap-ref bytes o)) 8)
		(char->integer (mmap-ref bytes (+fx 1 o))))
	     (bit-or (bit-lsh (char->integer (mmap-ref bytes (+fx 1 o))) 8)
		(char->integer (mmap-ref bytes o))))))
   
   (if (string? bytes)
       (string-get16u en bytes o)
       (mmap-get16u en bytes o)))

;*---------------------------------------------------------------------*/
;*    set16u! ...                                                      */
;*---------------------------------------------------------------------*/
(define (set16u! en::bool bytes o::int val::elong)
   (let ((a (integer->char (bit-and #xff (elong->fixnum val))))
         (b (integer->char (bit-and #xff (bit-lsh (elong->fixnum val) 8)))))
      (if en
          (if (string? bytes)
              (begin
                 (string-set! bytes o b)
                 (string-set! bytes (+fx o 1) a))
              (begin
                 (mmap-set! bytes o b)
                 (mmap-set! bytes (+fx o 1) a)))
          (if (string? bytes)
              (begin
                 (string-set! bytes o a)
                 (string-set! bytes (+fx o 1) b))
              (begin
                 (mmap-set! bytes o a)
                 (mmap-set! bytes (+fx o 1) b))))))

;*---------------------------------------------------------------------*/
;*    get32u ...                                                       */
;*    -------------------------------------------------------------    */
;*    Get a 32 bits unsigned integer                                   */
;*---------------------------------------------------------------------*/
(define (get32u::elong en::bool bytes o::int)
   
   (define (string-get32u::elong en::bool bytes::bstring o::int)
      (let ((e0 (fixnum->elong (char->integer (string-ref bytes o))))
	    (e1 (fixnum->elong (char->integer (string-ref bytes (+fx 1 o)))))
	    (e2 (fixnum->elong (char->integer (string-ref bytes (+fx 2 o)))))
	    (e3 (fixnum->elong (char->integer (string-ref bytes (+fx 3 o))))))
	 (if en
	     (bit-orelong
		(bit-lshelong e0 24)
		(bit-orelong
		   (bit-lshelong e1 16)
		   (bit-orelong (bit-lshelong e2 8) e3)))
	     (bit-orelong
		(bit-lshelong e3 24)
		(bit-orelong
		   (bit-lshelong e2 16)
		   (bit-orelong (bit-lshelong e1 8) e0))))))
   
   (define (mmap-get32u::elong en::bool bytes::mmap o::long)
      (let ((e0 (fixnum->elong (char->integer (mmap-ref bytes o))))
	    (e1 (fixnum->elong (char->integer (mmap-ref bytes (+fx 1 o)))))
	    (e2 (fixnum->elong (char->integer (mmap-ref bytes (+fx 2 o)))))
	    (e3 (fixnum->elong (char->integer (mmap-ref bytes (+fx 3 o))))))
	 (if en
	     (bit-orelong
		(bit-lshelong e0 24)
		(bit-orelong
		   (bit-lshelong e1 16)
		   (bit-orelong (bit-lshelong e2 8) e3)))
	     (bit-orelong
		(bit-lshelong e3 24)
		(bit-orelong
		   (bit-lshelong e2 16)
		   (bit-orelong (bit-lshelong e1 8) e0))))))
   
   (if (string? bytes)
       (string-get32u en bytes o)
       (mmap-get32u en bytes o)))

;*---------------------------------------------------------------------*/
;*    set32u! ...                                                      */
;*---------------------------------------------------------------------*/
(define (set32u! en::bool bytes o::int val::elong)
   (let ((a (integer->char (bit-and #xff (elong->fixnum val))))
         (b (integer->char (bit-and #xff (bit-lsh (elong->fixnum val) 8))))
         (c (integer->char (bit-and #xff (bit-lsh (elong->fixnum val) 16))))
         (d (integer->char (bit-and #xff (bit-lsh (elong->fixnum val) 24)))))
      (if en
          (if (string? bytes)
              (begin
                 (string-set! bytes o d)
                 (string-set! bytes (+fx o 1) c)
                 (string-set! bytes (+fx o 2) b)
                 (string-set! bytes (+fx o 3) a))
              (begin
                 (mmap-set! bytes o d)
                 (mmap-set! bytes (+fx o 1) c)
                 (mmap-set! bytes (+fx o 2) b)
                 (mmap-set! bytes (+fx o 3) a)))
          (if (string? bytes)
              (begin
                 (string-set! bytes o a)
                 (string-set! bytes (+fx o 1) b)
                 (string-set! bytes (+fx o 2) c)
                 (string-set! bytes (+fx o 3) d))
              (begin
                 (mmap-set! bytes o a)
                 (mmap-set! bytes (+fx o 1) b)
                 (mmap-set! bytes (+fx o 2) c)
                 (mmap-set! bytes (+fx o 3) d))))))

;*---------------------------------------------------------------------*/
;*    getformat ...                                                    */
;*    -------------------------------------------------------------    */
;*    Get a value (e.g., a number) according to the specified format.  */
;*---------------------------------------------------------------------*/
(define (getformat::obj en::bool bytes o::int fmt::int)
   (case fmt
      ((1 6 7) 
       ;; FMT_BYTE, FMT_SBYTE, UNKNOWN_BYTE
       (char->integer
	  (if (string? bytes)
	      (string-ref bytes o)
	      (mmap-ref bytes (fixnum->elong o)))))
      ((2)
       ;; ASCII
       (getascii bytes o))
      ((3 8)
       ;; FMT_USHORT, FMT_SSHORT
       (get16u en bytes o))
      ((4 9)
       ;; FMT_ULONG, FMT_SLONG
       (get32u en bytes o))
      ((5 10)
       ;; FMT_URATIONAL, FMT_SRATIONAL
       (let ((num (get32u en bytes o))
	     (den (get32u en bytes (+fx o 4))))
	  (cons num den)))
      ((11)
       ;; FMT_SINGLE 32bit
       (exif-error "exif" "Unsupported number format" fmt))
      ((12)
       ;; FMT_DOUBLE 64bit
       (exif-error "exif" "Unsupported number format" fmt))
      ((257)
       ;; PANASONIC bool
       (char->integer
	  (if (string? bytes)
	      (string-ref bytes o)
	      (mmap-ref bytes (fixnum->elong o)))))
      ((258)
       ;; PANASONIC 1|2|3
       (char->integer
	  (if (string? bytes)
	      (string-ref bytes o)
	      (mmap-ref bytes (fixnum->elong o)))))
      (else
       (tprint "unknown format " fmt)
       0)))

;*---------------------------------------------------------------------*/
;*    setformat! ...                                                   */
;*---------------------------------------------------------------------*/
(define (setformat!::obj en::bool bytes o::int fmt::int val)
   
   (define (number->elong n)
      (cond
         ((elong? n) n)
         ((fixnum? n) (fixnum->elong n))
         (else #e0)))
          
   (case fmt
      ((1 6 7) 
       ;; FMT_BYTE, FMT_SBYTE, UNKNOWN_BYTE
       (if (string? bytes)
           (string-set! bytes o (integer->char val))
           (mmap-set! bytes (fixnum->elong o) (integer->char val))))
      ((2)
       ;; ASCII
       (setascii! bytes o val))
      ((3 8)
       ;; FMT_USHORT, FMT_SSHORT
       (set16u! en bytes o (number->elong val)))
      ((4 9)
       ;; FMT_ULONG, FMT_SLONG
       (set32u! en bytes o (number->elong val)))
      ((5 10)
       ;; FMT_URATIONAL, FMT_SRATIONAL
       (let ((num (number->elong (car val)))
             (den (number->elong (cdr val))))
          (set32u! en bytes o num)
          (set32u! en bytes (+fx o 4) den)))
      ((11)
       ;; FMT_SINGLE 32bit
       (exif-error "exif" "Unsupported number format" fmt))
      ((12)
       ;; FMT_DOUBLE 64bit
       (exif-error "exif" "Unsupported number format" fmt))
      ((257)
       ;; PANASONIC bool
       (if (string? bytes)
           (string-set! bytes o (integer->char val))
           (mmap-set! bytes (fixnum->elong o) (integer->char val))))
      ((258)
       ;; PANASONIC 1|2|3
       (if (string? bytes)
           (string-set! bytes o (integer->char val))
           (mmap-set! bytes (fixnum->elong o) (integer->char val))))
      (else
       (tprint "unknown format " fmt)
       0)))
   
;*---------------------------------------------------------------------*/
;*    getformat/fx ...                                                 */
;*---------------------------------------------------------------------*/
(define (getformat/fx::int en::bool bytes o::int fmt::int)
   (let ((res (getformat en bytes o fmt)))
      (cond
	 ((fixnum? res) res)
	 ((elong? res) (elong->fixnum res))
	 (else 0))))

;*---------------------------------------------------------------------*/
;*    getformatRat3 ...                                                */
;*---------------------------------------------------------------------*/
(define (getformatRat3 en bytes valptr fmt)
   (let* ((sz (vector-ref *exif-formats-size* fmt))
	  (r0 (getformat en bytes valptr fmt))
	  (r1 (getformat en bytes (+fx valptr sz) fmt))
	  (r2 (getformat en bytes (+fx valptr (+fx sz sz)) fmt)))
      (+fl (/fl (elong->flonum (car r0)) (elong->flonum (cdr r0)))
	 (+fl (/fl (elong->flonum (car r1)) (*fl 60. (elong->flonum (cdr r1))))
	    (/fl (elong->flonum (car r2)) (*fl 3600. (elong->flonum (cdr r2))))))))

;*---------------------------------------------------------------------*/
;*    setformatRat3! ...                                               */
;*---------------------------------------------------------------------*/
(define (setformatRat3! en bytes valptr fmt val::double)
   
   (define (real->rational x precision)
      (let* ((n (flonum->fixnum (round (* x precision))))
             (g (gcd n precision)))
         (cons (/fx n g) (/fx precision g))))
   
   (let* ((x (absfl val))
          (degrees (floorfl val))
          (minutes-dec (*fl (-fl val degrees) 60.))
          (minutes (floorfl minutes-dec))
          (seconds (*fl (-fl minutes-dec minutes) 60.)))
      (let ((r0 (cons (flonum->fixnum degrees) 1))
            (r1 (cons (flonum->fixnum minutes) 1))
            (r2 (real->rational seconds 1000)))
         (let ((sz (vector-ref *exif-formats-size* fmt)))
            (setformat! en bytes valptr fmt r0)
            (setformat! en bytes (+fx valptr sz) fmt r1)
            (setformat! en bytes (+fx valptr (+fx sz sz)) fmt r2)))))

;*---------------------------------------------------------------------*/
;*    *exif-formats-size* ...                                          */
;*---------------------------------------------------------------------*/
(define *exif-formats-size*
   '#(_ 1 1 2 4 8 1 1 2 4 8 4 8))

;*---------------------------------------------------------------------*/
;*    read-jpeg-marker ...                                             */
;*    -------------------------------------------------------------    */
;*    Returns the marker (a char) or #f on failure.                    */
;*---------------------------------------------------------------------*/
(define (read-jpeg-marker p)
   (when (char=? (mmap-get-char p) #a255)
      (char->integer (mmap-get-char p))))

;*---------------------------------------------------------------------*/
;*    remove-trailing-spaces! ...                                      */
;*---------------------------------------------------------------------*/
(define (remove-trailing-spaces! s)
   (let ((len (string-length s)))
      (if (=fx len 0)
	  s
	  (let ((start (-fx len 1)))
	     (let loop ((i start))
		(cond
		   ((char=? (string-ref s i) #\space)
		    (loop (-fx i 1)))
		   ((=fx i 0)
		    "")
		   (else
		    (if (=fx i start)
			s
			(string-shrink! s (+fx i 1))))))))))

;*---------------------------------------------------------------------*/
;*    process-exif-dir! ...                                            */
;*---------------------------------------------------------------------*/
(define (process-exif-dir! en::bool bytes start::int base::int exif o0 tag-base::long read-next::bool extension mode::symbol)

   (define (strncpy o max)

      (define (string-strncpy o max)
	 (let loop ((i 0))
	    (if (=fx i max)
		(substring bytes o (+fx o i))
		(let ((c (string-ref bytes (+fx i o))))
		   (if (char=? c #a000)
		       (substring bytes o (+fx o i))
		       (loop (+fx i 1)))))))
      
      (define (mmap-strncpy o max)
	 (let loop ((i 0))
	    (if (=fx i max)
		(mmap-substring bytes o (+fx o i))
		(let ((c (mmap-ref bytes (+fx i o))))
		   (if (char=? c #a000)
		       (mmap-substring bytes o (+fx i o))
		       (loop (+fx i 1)))))))
      
      (if (string? bytes)
	  (string-strncpy o max)
	  (mmap-strncpy o max)))

   (define (charwrt o char)
      (if (string? bytes)
          (string-set! bytes o char)
          (mmap-set! bytes o char)))

   (define (strncpy2 o max)

      (define (string-strncpy o max)
	 (let loop ((i 0))
	    (if (=fx i max)
		(substring bytes o (+fx o i))
		(let ((c (string-ref bytes (+fx i o))))
		   (if (char=? c #a000)
		       (substring bytes o (+fx o i))
		       (loop (+fx i 1)))))))
      
      (define (mmap-strncpy o max)
	 (let loop ((i 0))
	    (if (=fx i max)
		(mmap-substring bytes o (+fx o i))
		(let ((c (mmap-ref bytes (+fx i o))))
		   (if (char=? c #a000)
		       (mmap-substring bytes o (+fx i o))
		       (loop (+fx i 1)))))))
      
      (if (string? bytes)
	  (string-strncpy o max)
	  (mmap-strncpy o max)))

   (define (exif-gps tag tag-base valptr bcount fmt)
      (case (+fx tag tag-base)
         ((#x10001)
          ;; TAG_GPS_LATITUDE_REF
          (with-access::Exif exif (%gps-latitude-ref)
             (set! %gps-latitude-ref (strncpy valptr bcount)))
          #t)
         ((#x10002)
          ;; TAG_GPS_LATITUDE
          (with-access::Exif exif (gps-latitude)
             (cond
                ((eq? mode 'read)
                 (set! gps-latitude (getformatRat3 en bytes valptr fmt)))
                ((real? gps-latitude)
                 (setformatRat3! en bytes valptr fmt gps-latitude))))
          #t)
         ((#x10003)
          ;; TAG_GPS_LONGITUDE_REF
          (with-access::Exif exif (%gps-longitude-ref)
             (set! %gps-longitude-ref (strncpy valptr bcount)))
          #t)
         ((#x10004)
          
          ;; TAG_GPS_LONGITUDE
          (with-access::Exif exif (gps-longitude)
             (cond
                ((eq? mode 'read)
                 (set! gps-longitude (getformatRat3 en bytes valptr fmt)))
                ((real? gps-longitude)
                 (setformatRat3! en bytes valptr fmt gps-longitude))))
          #t)
         ((#x10005)
          ;; TAG_GPS_ALTITUDE_REF
          (with-access::Exif exif (%gps-altitude-ref)
             (set! %gps-altitude-ref (getformat/fx en bytes valptr fmt)))
          #t)
         ((#x10006)
          ;; TAG_GPS_ALTITUDE
          (with-access::Exif exif (gps-altitude)
             (cond
                ((eq? mode 'read)
                 (set! gps-altitude (getformat en bytes valptr fmt)))
                ((number? (pair? gps-altitude))
                 (setformat! en bytes valptr fmt gps-altitude))))
          #t)
         ((#x10007)
          ;; TAG_GPS_TIMESPTAMP
          (with-access::Exif exif (gps-time-stamp)
             (set! gps-time-stamp (getformatRat3 en bytes valptr fmt)))
          #t)
         ((#x10008)
          ;; TAG_GPS_SATELITE
          (with-access::Exif exif (gps-satelites)
             (set! gps-satelites (strncpy valptr bcount)))
          #t)
         ((#x10009)
          ;; TAG_GPS_STATUS
          (with-access::Exif exif (gps-status)
             (set! gps-status (strncpy valptr bcount)))
          #t)
         ((#x1000a)
          ;; TAG_GPS_MEASURE_EMODE
          (with-access::Exif exif (gps-measure-mode)
             (set! gps-measure-mode (strncpy valptr bcount)))
          #t)
         ((#x1001b #x1001c)
          ;; TAG_GPS_SPEED_REF
          #unspecified)
         ((#x1001d)
          ;; TAG_GPS_DATE_STAMP
          (with-access::Exif exif (gps-date-stamp)
             (set! gps-date-stamp (strncpy valptr bcount))))
         ((#x1000b)
          ;; TAG_GPS_DOP
          #unspecified)
         ((#x1000c)
          ;; TAG_GPS_SPEED_REF
          #unspecified)
         ((#x1000d)
          ;; TAG_GPS_SPEED
          #unspecified)
         ((#x1000e)
          ;; TAG_GPS_TRACK_REF
          #unspecified)
         ((#x1000f)
          ;; TAG_GPS_TRACK
          #unspecified)
         ((#x10010)
          ;; TAG_GPS_IMG_DIRECTION_REF
          #unspecified)
         ((#x10011)
          ;; TAG_GPS_IMG_DIRECTION
          #unspecified)
         (else
          #f)))

   (let ((dnum (elong->fixnum (get16u en bytes start))))
      
      (let loop ((de 0))
	 (when (<fx de dnum)
	    (let* ((da (+ start 2 (*fx 12 de)))
		   (tag (elong->fixnum (get16u en bytes da)))
		   (fmt (elong->fixnum (get16u en bytes (+fx 2 da))))
		   (cmp (get32u en bytes (+fx 4 da))))
	       (let* ((bcount (*fx (elong->fixnum cmp)
				 (if (>elong fmt (vector-length *exif-formats-size*))
				     1
				     (vector-ref *exif-formats-size*
					(elong->fixnum fmt)))))
		      (valptr (if (>fx bcount 4)
				  (let ((ov (get32u en bytes (+fx 8 da))))
				     (+fx base (elong->fixnum ov)))
				  (+fx 8 da))))
		  ;; the tag-base is used to avoid tag confusion between
		  ;; various extensions (e.g. GPS, see below)
		  (case (+fx tag tag-base)
		     ((#x1)
		      ;; INTEROPINDEX
		      (let ((o (strncpy valptr bcount)))
			 #unspecified))
		     ((#xfe)
		      ;; NEW SUBFILE TYPE
		      (let ((s (getformat/fx en bytes valptr fmt)))
			 '(tprint "NEW_SUBFILE TYPE=" s)
			 (with-access::Exif exif (new-subfile-type)
			    (set! new-subfile-type s))))
		     ((#xff)
		      ;; SUBFILE TYPE
		      (let ((s (getformat/fx en bytes valptr fmt)))
			 '(tprint "SUBFILE TYPE=" s)))
		     ((#x100)
		      ;; IMAGE_WIDTH
		      (let ((w (getformat/fx en bytes valptr fmt)))
			 (with-access::Exif exif (iwidth)
			    (set! iwidth w))))
		     ((#x101)
		      ;; IMAGE_LENGTH
		      (let ((l (getformat/fx en bytes valptr fmt)))
			 (with-access::Exif exif (ilength)
			    (set! ilength l))))
		     ((#x102)
		      ;; BIT_PER_SAMPLE
		      (let ((bps (getformat/fx en bytes valptr fmt)))
			 (with-access::Exif exif (bits-per-sample)
			    (set! bits-per-sample bps))))
		     ((#x103)
		      ;; COMPRESSION
		      (let ((c (getformat en bytes valptr fmt)))
			 (with-access::Exif exif (jpeg-compress)
			    (set! jpeg-compress c))))
		     ((#x106)
		      ;; TAG_COMPRESS
		      (let ((c (getformat en bytes valptr fmt)))
			 (with-access::Exif exif (jpeg-compress)
			    (set! jpeg-compress c))))
		     ((#x10e)
		      ;; TAG_DESCRIPTION
		      (with-access::Exif exif (description)
                         (cond
                            ((eq? mode 'read)
                             (set! description (strncpy valptr bcount)))
                            ((string? description)
                             (strnwrt bytes valptr bcount description)))))
		     ((#x10f)
		      ;; TAG_MAKE
		      (with-access::Exif exif (make)
                         (cond
                            ((eq? mode 'read)
                             (set! make (strncpy valptr 31)))
                            ((string? make)
                             (strnwrt bytes valptr bcount make)))))
		     ((#x110)
		      ;; TAG_MODEL
		      (with-access::Exif exif (model)
                         (cond
                            ((eq? mode 'read)
                             (set! model (strncpy valptr 31)))
                            ((string? model)
                             (strnwrt bytes valptr bcount model)))))
		     ((#x111)
		      ;; STRIP_OFFSET
		      '(tprint "STRIP_OFFSET=" (getformat en bytes valptr fmt)))
		     ((#x112)
		      ;; TAG_ORIENTATION
		      (let ((o (getformat en bytes valptr fmt)))
			 (with-access::Exif exif (orientation)
                            (if (eq? mode 'read)
                                (set! orientation
                                   (case o
                                      ((#e1) 'landscape)
                                      ((#e6) 'portrait)
                                      ((#e8) 'upsidedown)
                                      (else 'seascape)))
                                (case orientation
                                   ((landscape) (charwrt valptr #a001))
                                   ((portrait) (charwrt valptr #a006))
                                   ((upsidedown) (charwrt valptr #a008))
                                   ((seascape) (charwrt valptr #a001)))))))
		     ((#x115)
		      ;; SAMPLES_PER_PIXEL
		      (let ((spp (getformat/fx en bytes valptr fmt)))
			 (with-access::Exif exif (samples-per-pixel)
			    (set! samples-per-pixel spp))))
		     ((#x116)
		      ;; ROWS_PER_STRIP
		      '(tprint "ROWS_PER_STRIP" (getformat en bytes valptr fmt)))
		     ((#x117)
		      ;; STRIP_BYTE_COUNT
		      '(tprint "STRIP_BYTE_COUNT" (getformat en bytes valptr fmt)))
		     ((#x11a)
		      ;; TAG_XRESOLUTION
		      (let ((xr (getformat en bytes valptr fmt)))
			 (with-access::Exif exif (xresolution)
			    (set! xresolution xr))))
		     ((#x11b)
		      ;; TAG_YRESOLUTION
		      (let ((yr (getformat en bytes valptr fmt)))
			 (with-access::Exif exif (yresolution)
			    (set! yresolution yr))))
		     ((#x11c)
		      ;; PLANAR_CONFIGURATION
		      'todo)
		     ((#x128)
		      ;; TAG_RESOLUTION_UNIT
		      (let ((ru (getformat en bytes valptr fmt)))
			 (with-access::Exif exif (resolution-unit)
			    (set! resolution-unit ru))))
		     ((#x131)
		      ;; TAG_SOFTWARE
		      (with-access::Exif exif (software)
                         (cond
                            ((eq? mode 'read)
                             (set! software (strncpy valptr bcount)))
                            ((string? software)
                             (strnwrt bytes valptr bcount software)))))
		     ((#x132)
		      ;; TAG_DATE_TIME
		      (let ((dt (strncpy valptr 31)))
			 (with-access::Exif exif (date)
                            (cond
                               ((eq? mode 'read)
                                (set! date (parse-exif-date dt)))
                               ((date? date)
                                (strnwrt bytes valptr bcount (date->exif-date date)))))))
		     ((#x13b)
		      ;; ARTIST
                      (with-access::Exif exif (artist)
                         (cond
                            ((eq? mode 'read)
                             (set! artist (strncpy valptr bcount)))
                            ((string? artist)
                             (strnwrt bytes valptr bcount artist)))))
		     ((#x14a)
		      ;; TIFF_SUB_ID
		      ;; https://web.archive.org/web/20060114005938/http://partners.adobe.com/public/developer/en/tiff/TIFFPM6.pdf
		      'ignored)
		     ((#x15a)
		      ;; TIFF_INDEXED_IMAGE
		      'ignored)
		     ((#x201)
		      ;; TAG_THUMBNAIL_OFFSET
		      (let* ((ol (getformat/fx en bytes valptr fmt))
			     (of (+fx ol base)))
			 (with-access::Exif exif (%thumbnail-offset)
			    (set! %thumbnail-offset of))))
		     ((#x202)
		      ;; TAG_THUMBNAIL_LENGTH
		      (let ((le (getformat/fx en bytes valptr fmt)))
			 (with-access::Exif exif (%thumbnail-length)
			    (set! %thumbnail-length le))))
		     ((#x203)
		      ;; JPEGR
		      'todo)
		     ((#x205)
		      ;; JPEGLo
		      'todo)
		     ((#x206)
		      ;; JPEGP
		      'todo)
		     ((#x207)
		      ;; JPEGQ
		      'todo)
		     ((#x208)
		      ;; JPEGD
		      'todo)
		     ((#x211)
		      ;; TAG_YCbCrcoef
		      (let ((co (getformat en bytes valptr fmt)))
			 (with-access::Exif exif (YCbCr-coef)
			    (set! YCbCr-coef co))))
		     ((#x212)
		      ;; TAG_YCbCrsubsampling
		      (let ((ss (getformat/fx en bytes valptr fmt)))
			 (with-access::Exif exif (YCbCr-subsampling)
			    (set! YCbCr-subsampling ss))))
		     ((#x213)
		      ;; TAG_YCbCrPositioning
		      (let ((pos (getformat/fx en bytes valptr fmt)))
			 (with-access::Exif exif (YCbCr-positioning)
			    (set! YCbCr-positioning pos))))
		     ((#x214)
		      ;; REFERE
		      (let ((ref (getformat en bytes valptr fmt)))
			 (with-access::Exif exif (refere)
			    (set! refere ref))))
		     ((#x4746)
		      ;; RATING
		      (let ((ra (getformat en bytes valptr fmt)))
			 (with-access::Exif exif (rating)
			    (set! rating ra))))
		     ((#x4749)
		      ;; RATING PERCENT
		      (let ((ra (getformat en bytes valptr fmt)))
			 (with-access::Exif exif (rating-percentage)
			    (set! rating-percentage ra))))
		     ((#x8298)
		      ;; COPYRIGHT
		      (with-access::Exif exif (copyright)
			 (set! copyright (strncpy valptr bcount))))
		     ((#x829A)
		      ;; TAG_EXPOSURETIME
		      (let ((et (getformat en bytes valptr fmt)))
			 (with-access::Exif exif (exposure-time)
                            (cond
                               ((eq? mode 'read)
                                (set! exposure-time et))
                               ((pair? exposure-time)
                                (setformat! en bytes valptr fmt exposure-time))))))
		     ((#x829D)
		      ;; TAG_FNUMBER
		      (let ((fn (getformat en bytes valptr fmt)))
			 (with-access::Exif exif (fnumber)
                            (cond
                               ((eq? mode 'read)
                                (set! fnumber fn))
                               ((pair? fnumber)
                                (setformat! en bytes valptr fmt fnumber))))))
		     ((#x8769)
		      ;; TAG_EXIF_OFFSET
		      (let ((ss (+fx base (elong->fixnum (get32u en bytes valptr)))))
			 (process-exif-dir! en bytes ss base exif o0 0 #t extension mode)))
		     ((#x8822)
		      ;; EXPOSURE_PROGRAM
		      (let ((e (getformat en bytes valptr fmt)))
			 (with-access::Exif exif (exposure-program)
			    (set! exposure-program e))))
		     ((#x8825)
		      ;; GPS_TAG
		      (let ((t (getformat/fx en bytes valptr fmt)))
			 (with-access::Exif exif (%gps-tag)
			    (set! %gps-tag t))))
		     ((#x8827)
		      ;; ISO
		      (let ((is (getformat en bytes valptr fmt)))
			 (with-access::Exif exif (iso)
                            (cond
                               ((eq? mode 'read)
                                (set! iso is))
                               ((number? iso)
                                (setformat! en bytes valptr fmt iso))))))
		     ((#x9000)
		      ;; TAG_EXIF_VERSION
		      (with-access::Exif exif (version)
			 (set! version (strncpy2 valptr bcount))))
		     ((#x9003 #x9004)
		      ;; TAG_DATE_TIME_ORIGINAL, TAG_DATE_TIME_DIGITIZED
		      (with-access::Exif exif (date)
                         (cond
                            ((eq? mode 'read)
                             (set! date (parse-exif-date (strncpy valptr 19))))
                            ((date? date)
                             (strnwrt bytes valptr bcount (date->exif-date date))))))
		     ((#x9010)
		      ;; OFFSET_TIME
		      (with-access::Exif exif (offset-time)
			 (set! offset-time (strncpy valptr bcount))))
		     ((#x9011)
		      ;; OFFSET_TIME_ORIGINAL
		      (with-access::Exif exif (offset-time-original)
			 (set! offset-time-original (strncpy valptr bcount))))
		     ((#x9012)
		      ;; OFFSET_TIME_DIGITIZED
		      (with-access::Exif exif (offset-time-digitized)
			 (set! offset-time-digitized (strncpy valptr bcount))))
		     ((#x9101)
		      ;; COMPONENT_CONFIGURATION
		      #unspecified)
		     ((#x9102)
		      ;; COMPRESS_BIT_PER_PIXEL
		      #unspecified)
		     ((#x9201)
		      ;; TAG_SHUTTER_SPEED_VALUE
		      (let ((sv (getformat en bytes valptr fmt)))
			 (with-access::Exif exif (shutter-speed-value)
                            (cond
                               ((eq? mode 'read)
                                (set! shutter-speed-value sv))
                               ((pair? shutter-speed-value)
                                (setformat! en bytes valptr fmt shutter-speed-value))))))
		     ((#x9203)
		      ;; TAG_BRIGHTNESS_VALUE
		      (let ((bv (getformat en bytes valptr fmt)))
			 (with-access::Exif exif (brightness-value)
			    (set! brightness-value bv))))
		     ((#x9202)
		      ;; TAG_APERTURE
		      (let ((ap (getformat en bytes valptr fmt)))
			 (with-access::Exif exif (aperture)
                            (cond
                               ((eq? mode 'read)
                                (set! aperture ap))
                               ((pair? aperture)
                                (setformat! en bytes valptr fmt aperture))))))
		     ((#x9204)
		      ;; TAG_EXPOSURE_BIAS_VALUE
		      (let ((bv (getformat en bytes valptr fmt)))
			 (with-access::Exif exif (exposure-bias-value)
			    (set! exposure-bias-value bv))))
		     ((#x9205)
		      ;; TAG_MAX_APERTURE
		      (let ((ap (getformat en bytes valptr fmt)))
			 (with-access::Exif exif (max-aperture)
			    (set! max-aperture ap))))
		     ((#x9206)
		      ;; TAG_SUBJECT_DISTANCE
		      (let ((sd (getformat en bytes valptr fmt)))
			 (with-access::Exif exif (subject-distance)
			    (set! subject-distance sd))))
		     ((#x9207)
		      ;; TAG_METERING_MODE
		      (let ((mm (case (getformat/fx en bytes valptr fmt)
				   ((2) "center weight")
				   ((3) "spot")
				   ((5) "matrix")
				   (else "???"))))
			 (with-access::Exif exif (metering-mode)
			    (set! metering-mode mm))))
		     ((#x9208)
		      ;; TAG_LIGHTSOURCE
		      (let* ((fl (getformat/fx en bytes valptr fmt))
			     (f (not (=fx (bit-and fl 7) 0))))
			 (with-access::Exif exif (light-source)
			    (set! light-source f))))
		     ((#x9209)
		      ;; TAG_FLASH
		      (let* ((fl (getformat/fx en bytes valptr fmt))
			     (f (not (=fx (bit-and fl 7) 0))))
			 (with-access::Exif exif (flash)
			    (set! flash f))))
		     ((#x920a)
		      ;; TAG_FOCALLENGTH
		      (let ((fl (getformat en bytes valptr fmt)))
			 (with-access::Exif exif (focal-length)
                            (cond
                               ((eq? mode 'read)
                                (set! focal-length fl))
                               ((pair? focal-length)
                                (setformat! en bytes valptr fmt focal-length))))))
		     ((#x9286)
		      ;; TAG_USERCOMMENT
		      (with-access::Exif exif (comment)
			 (when (substring-at? bytes "ASCII\000\000\000" valptr)
                            (cond
                               ((eq? mode 'read)
                                (set! comment
                                   (remove-trailing-spaces!
                                      (strncpy (+fx 8 valptr) 191))))
                               ((string? comment)
                                (let ((buf (make-string 191 #\space)))
                                   (blit-string! comment 0 buf 0
                                      (minfx (string-length comment)
                                         (string-length buf)))
                                   (strnwrt bytes (+fx 8 valptr)
                                      (string-length buf)
                                      buf)))))))
		     ((#x927c)
		      ;; MAKER NOTE
		      (with-access::Exif exif (maker-note)
			 (let ((buf (if (string? bytes)
					(substring bytes valptr (+fx valptr bcount))
					(mmap-substring bytes valptr (+fx valptr bcount)))))
			    (set! maker-note (strncpy valptr bcount))
			    (read-maker-note en buf exif mode))))
		     ((#x9290)
		      ;; SUB_SEC_TIME (ascii)
		      '(tprint "SUB_SEC_TIME " (strncpy valptr bcount) " " bcount)
		      #unspecified)
		     ((#x9291)
		      ;; SUB_SEC_TIME_ORIGINAL (ascii)
		      '(tprint "SUB_SEC_TIME_ORIGINAL " (strncpy valptr bcount)
			" " bcount)
		      #unspecified)
		     ((#x9292)
		      ;; SUB_SEC_TIME_DIGITIZED (ascii)
		      '(tprint "SUB_SEC_TIME_DIGITIZED " (strncpy valptr bcount))
		      #unspecified)
		     ((#xa000)
		      ;; TAG_FLASH_PIX_VERSION
		      '(tprint "FLASH_PIX_VERSION " (getformat en bytes valtr fmt))
		      #unspecified)
		     ((#xa001)
		      ;; TAG_COLOR_SPACE
		      (let ((cs (getformat/fx en bytes valptr fmt)))
			 (with-access::Exif exif (colorspace)
			    (set! colorspace cs))))
		     ((#xa002)
		      ;; TAG_EXIF_IMAGEWIDTH
		      (let ((w (getformat/fx en bytes valptr fmt)))
			 (with-access::Exif exif (ewidth)
			    (set! ewidth w))))
		     ((#xa003)
		      ;; TAG_EXIF_IMAGELENGTH
		      (let ((w (getformat/fx en bytes valptr fmt)))
			 (with-access::Exif exif (eheight)
			    (set! eheight w))))
		     ((#xa005)
		      ;; TAG_INTEROP_OFFSET
		      #unspecified)
		     ((#xa20e)
		      ;; TAG_FOCALPLANEXRES
		      (let ((r (getformat en bytes valptr fmt)))
			 (with-access::Exif exif (focal-plane-xres)
			    (set! focal-plane-xres
			       (if (pair? r) (/ (car r) (cdr r)) r)))))
		     ((#xa20f)
		      ;; TAG_FOCALPLANEYRES
		      (let ((r (getformat en bytes valptr fmt)))
			 (with-access::Exif exif (focal-plane-yres)
			    (set! focal-plane-yres
			       (if (pair? r) (/ (car r) (cdr r)) r)))))
		     ((#xa210)
		      ;; TAG_FOCALPLANEUNITS
		      (let ((fpu (case (getformat/fx en bytes valptr fmt)
				    ((1) 25.4)
				    ((2) 25.4)
				    ((3) 10)
				    ((4) 1)
				    ((5) .001))))
			 (with-access::Exif exif (focal-plane-units)
			    (set! focal-plane-units fpu))))
		     ((#xa217)
		      ;; TAG_SENSING_METHOD
		      (let ((sm (getformat en bytes valptr fmt)))
			 (with-access::Exif exif (sensing-method)
			    (set! sensing-method sm))))
		     ((#xa300)
		      ;; FILE_SOURCE
		      (with-access::Exif exif (file-source)
			 (set! file-source
			    (case (getformat en bytes valptr fmt)
			       ((1) "Film Scanner")
			       ((2) "Reflection Print Scanner")
			       ((3) "Digital Camera")
			       (else "unknown")))))
		     ((#xa301)
		      ;; TAG_SCENE_TYPE
		      #unspecified)
		     ((#xa401)
		      ;; CUSTOM_RENDER
		      (let ((cr (case (getformat/fx en bytes valptr fmt)
				   ((0) "normal")
				   ((1) "custom")
				   ((2) "HDR (no original saved)")
				   ((3) "HDR (original saved)")
				   ((4) "original (for HDR)")
				   ((6) "panorama")
				   ((7) "portrait HDR")
				   ((8) "portraitauto")
				   (else "???"))))
			 (with-access::Exif exif (custom-render)
			    (set! custom-render cr))))
		     ((#xa402)
		      ;; EXPOSURE_MODE
		      (let ((em (case (getformat/fx en bytes valptr fmt)
				   ((0) "auto")
				   ((1) "manual")
				   ((1) "auto bracket")
				   (else "???"))))
			 (with-access::Exif exif (exposure-mode)
			    (set! exposure-mode em))))
		     ((#xa403)
		      ;; WHITE_BALANCE
		      (let ((wb (case (getformat/fx en bytes valptr fmt)
				   ((0) "auto")
				   ((1) "manual")
				   (else "???"))))
			 (with-access::Exif exif (white-balance)
			    (set! white-balance wb))))
		     ((#xa404)
		      ;; DIGITAL_ZOOM_RATIO
		      (let ((dz (getformat en bytes valptr fmt)))
			 (with-access::Exif exif (digital-zoom-ratio)
			    (set! digital-zoom-ratio dz))))
		     ((#xa405)
		      ;; FOCAL_LENGTH_IN_35MM
		      (let ((fl (getformat en bytes valptr fmt)))
			 (with-access::Exif exif (focal-length35)
                            (cond
                               ((eq? mode 'read)
                                (set! focal-length35 fl))
                               ((number? focal-length35)
                                (setformat! en bytes valptr fmt focal-length35))))))
		     ((#xa406)
		      ;; SCENE_CAPTURE_TYPE
		      (let ((mm (case (getformat/fx en bytes valptr fmt)
				   ((0) "standard")
				   ((1) "landscape")
				   ((2) "portrait")
				   ((3) "night")
				   ((3) "other")
				   (else "???"))))
			 (with-access::Exif exif (scene-capture-type)
			    (set! scene-capture-type mm))))
		     ((#xa407)
		      ;; GAIN_CONTROL
		      (let ((gc (case (getformat/fx en bytes valptr fmt)
				   ((0) "none")
				   ((1) "low gain up")
				   ((2) "high gain up")
				   ((3) "low gain down")
				   ((4) "high gain down")
				   (else "???"))))
			 (with-access::Exif exif (gain-control)
			    (set! gain-control gc))))
		     ((#xa408)
		      ;; CONTRAST
		      (let ((mm (case (getformat/fx en bytes valptr fmt)
				   ((0) "normal")
				   ((1) "low")
				   ((2) "hight")
				   (else "???"))))
			 (with-access::Exif exif (contrast)
			    (set! contrast mm))))
		     ((#xa409)
		      ;; SATURATION
		      (let ((mm (case (getformat/fx en bytes valptr fmt)
				   ((0) "normal")
				   ((1) "low")
				   ((2) "hight")
				   (else "???"))))
			 (with-access::Exif exif (saturation)
			    (set! saturation mm))))
		     ((#xa40a)
		      ;; SHARPNESS
		      (let ((mm (case (getformat/fx en bytes valptr fmt)
				   ((0) "normal")
				   ((1) "soft")
				   ((2) "hard")
				   (else "???"))))
			 (with-access::Exif exif (sharpness)
			    (set! sharpness mm))))
		     ((#xa40c)
		      ;; DISTANCE_SUBJECT_RANGE
		      (let ((d (case (getformat/fx en bytes valptr fmt)
				  ((0) "unkown")
				  ((1) "macro")
				  ((2) "close")
				  ((3) "distant")
				  (else "???"))))
			 (with-access::Exif exif (distance-subject-range)
			    (set! distance-subject-range d))))
                     ((#xa431 #xa435)
                      ;; LENS_SERIAL_NUMBER
                      (with-access::Exif exif (lens-serial-number)
                         (cond
                            ((eq? mode 'read)
                             (set! lens-serial-number (strncpy valptr bcount)))
                            ((string? lens-serial-number)
                             (strnwrt bytes valptr bcount lens-serial-number)))))
                     ((#xa432)
                      ;; LENS_INFO
                      (with-access::Exif exif (lens-info)
                         (cond
                            ((eq? mode 'read)
                             (set! lens-info
                                (vector (getformat en bytes valptr fmt)
                                   (getformat en bytes (+fx valptr 8) fmt)
                                   (getformat en bytes (+fx valptr 16) fmt)
                                   (getformat en bytes (+fx valptr 24) fmt))))
                            ((and (vector? lens-info) (=fx (vector-length lens-info) 4))
                             (setformat! en bytes valptr fmt (vector-ref lens-info 0))
                             (setformat! en bytes (+fx valptr 8) fmt (vector-ref lens-info 1))
                             (setformat! en bytes (+fx valptr 16) fmt (vector-ref lens-info 2))
                             (setformat! en bytes (+fx valptr 24) fmt (vector-ref lens-info 3))))))
		     ((#xa433)
		      ;; LENS_MAKE
		      (with-access::Exif exif (lens-make)
                         (cond
                            ((eq? mode 'read)
                             (set! lens-make (strncpy valptr bcount)))
                            ((string? lens-make)
                             (strnwrt bytes valptr bcount lens-make)))))
		     ((#xa434)
		      ;; LENS_MODEL
                      (with-access::Exif exif (lens-model)
                         (cond
                            ((eq? mode 'read)
                             (set! lens-model (strncpy valptr bcount)))
                            ((string? lens-model)
                             (strnwrt bytes valptr bcount lens-model)))))
		     ((#xa460)
		      ;; COMPOSITE_IMAGE
		      (with-access::Exif exif (composite-image)
			 (set! composite-image (strncpy valptr bcount))))
		     ((#xc612 #xc613)
		      ;; DNG version
		      'ignored)
		     ((#xc614)
		      ;; UNIQUE CAMERA MODEL
		      (with-access::Exif exif (unique-camera-model)
			 (set! unique-camera-model (strncpy valptr bcount))))
		     ((#xc615)
		      ;; LOCALIZED UNIQUE CAMERA MODEL
		      'ignored)
		     ((#xc621 #xc622 #xc623)
		      ;; CAMERA CALIBRAIION ...
		      'ignored)
		     ((#xc624)
		      ;; CAMERA CALIBRAIION2
		      'ignored)
		     ((#xc625)
		      ;; RESOLUTION MATRIX1
		      'ignored)
		     ((#xc626)
		      ;; RESOLUTION MATRIX2
		      'ignored)
		     ((#xc627)
		      ;; ANALOG BALANCE
		      'ignored)
		     ((#xc628)
		      ;; AS SHOT
		      'ignored)
		     ((#xc629)
		      ;; AS SHOT
		      'ignored)
		     ((#xc62a)
		      ;; BASELINE EXPOSURE
		      'ignored)
		     ((#xc62b)
		      ;; BASELINE NOISE
		      'ignored)
		     ((#xc62c)
		      ;; BASELINE SHARPNESS
		      'ignored)
		     ((#xc62d)
		      ;; BAYER GREEN SPLIT
		      'ignored)
		     ((#xc62e)
		      ;; LINEAR RESPONSE LIMIT
		      'ignored)
		     ((#xc62f)
		      ;; CAMERA SERIAL NUMBER
		      (with-access::Exif exif (camera-serial-number)
			 (set! camera-serial-number (strncpy valptr bcount))))
		     ((#xc633)
		      ;; SHADOW SCALE
		      'ignored)
		     ((#xc634)
		      ;; DNGPrivateData
		      'ignored)
		     ((#xc635)
		      ;; MakerNoteSafety
		      'ignored)
		     ((#xc65a #xc65b #xc65c)
		      ;; SHORT ILLUMINATION ILLUMINANT1 ...
		      'ignored)
		     ((#xc65d)
		      ;; BYTE DATA UNIQUE ID
		      'ignored)
		     ((#xc6f3)
		      ;; CAMERA CALIBRATION SIGNATURE
		      'ignored)
		     ((#xc6f4)
		      ;; PROFILE CALIBRATION SIGNATURE
		      'ignored)
		     ((#xc6f6)
		      ;; AS SHOT PROFILE NAME
		      'ignored)
		     ((#xc6f7)
		      ;; NOISE REDUCTION APPLIED
		      'ignored)
		     ((#xc6f8)
		      ;; PROFILE NAME
		      'ignored)
		     ((#xc761)
		      ;; NOISE PROFILE
		      'ignored)
		     ((#xc6f9 #xc6fa #xc6fb #xc6fc #xc6fd)
		      ;; HUE_SAT_MAP_DIMS...
		      'ignored)
		     ((#xc6fe)
		      ;; CAMERA PROFILE COPYRIGHT
		      'ignored)
		     ((#xa302)
		      ;; CFAPattern
		      'ignored)
		     ((#xc714 #xc715 #xc716 #xc717 #xc718 #xc719 #xc71a)
		      'ignored)
		     ((#xc71b)
		      ;; PREVIEW DATE TIME
		      'ignored)
		     ((#xc725  #xc726)
		      ;; LOOK_TABLE_DIMS
		      'ignored)
		     ((#xc7a7)
		      ;; NEW RAW IMAGE DIGEST
		      'ignored)
		     (else
		      ;; TAG_UNKNOWN
                      (or (exif-gps tag tag-base valptr bcount fmt)
                          (extension exif tag en bytes fmt bcount valptr))))
		  (loop (+fx de 1))))))
      
      (when (and read-next
		 (< (+ start 2 4 (*fx 12 dnum)) (if (string? bytes) (string-length bytes) (mmap-length bytes))))
	 (let ((of (get32u en bytes (+ start 2 (*fx 12 dnum)))))
	    (when (>elong of #e0)
		(process-exif-dir! en bytes
		   (+fx (elong->fixnum of) base)
		   base exif o0 0 read-next extension mode))))))

;*---------------------------------------------------------------------*/
;*    read-jpeg-exif! ...                                              */
;*---------------------------------------------------------------------*/
(define (read-jpeg-exif! exif bytes pos mode)
   
   (define (exif-endianess)
      (cond
	 ((substring-at? bytes "II" 6)
	  ;; Intel is big endian
	  #f)
	 ((substring-at? bytes "MM" 6)
	  ;; Intel is little endian
	  #t)
	 (else
	  (warning "'read-jpeg-exif"
	     "Unknown exif endianess, assuming big endian")
	  #f)))
   
   (if (and (char=? (string-ref bytes 4) #a000)
	    (char=? (string-ref bytes 5) #a000))
       (let* ((en (exif-endianess))
	      (hd (get16u en bytes 8)))
	  (if (not (=elong hd #e42))
	      (exif-error "read-jpeg-exif" "Illegal exif header" hd)
	      (let ((fo (elong->fixnum (get32u en bytes 10))))
		 (if (or (<fx fo 8) (>fx fo 16))
		     (exif-error "read-jpeg-exit"
			"Suspicious offset of first IFD value"
			fo)
		     (with-access::Exif exif ((s %thumbnail-offset)
					      (l %thumbnail-length)
					      thumbnail
					      cdd-width
					      cdd-height
					      ewidth
					      eheight
					      focal-plane-xres
					      focal-plane-units
					      endianess)
			(set! endianess en)
			(process-exif-dir! en bytes (+fx 6 fo) 6 exif pos 0 #t
			   (lambda (exif tag en bytes fmt bcount valptr)
			      '(tprint "jpeg-extension tag=" tag " " valptr)
			      'unknown)
                           mode)
			;; CDD width
			(when (and (number? ewidth)
				   (number? eheight)
				   (number? focal-plane-xres)
				   (number? focal-plane-units))
			   (let ((w (/ (* ewidth focal-plane-units)
				       focal-plane-xres)))
			      (set! cdd-width w))
			   (let ((h (/ (* eheight focal-plane-units)
				       focal-plane-xres)))
			      (set! cdd-height h)))
			;; thumbnail
			(unless thumbnail
			   (when (and (integer? s) (integer? l))
			      (let ((th (getbuffer bytes s (+fx s l))))
				 (set! thumbnail th))))
			exif)))))))

;*---------------------------------------------------------------------*/
;*    read-COM! ...                                                    */
;*---------------------------------------------------------------------*/
(define (read-COM! bytes)
   (let ((len (string-length bytes)))
      (let loop ((i 0))
         (cond
            ((=fx i len)
             bytes)
            ((char=? (string-ref bytes i) #a000)
             (substring bytes 0 i))
            (else
             (loop (+fx i 1)))))))

;*---------------------------------------------------------------------*/
;*    read-SOFn! ...                                                   */
;*---------------------------------------------------------------------*/
(define (read-SOFn! exif bytes encoding)
   (with-access::Exif exif (width height jpeg-encoding)
      (unless width (set! width (elong->fixnum (get16u #t bytes 3))))
      (unless height (set! height (elong->fixnum (get16u #t bytes 1))))
      (set! jpeg-encoding encoding))
   exif)

;*---------------------------------------------------------------------*/
;*    read-jpeg-section ...                                            */
;*---------------------------------------------------------------------*/
(define (read-jpeg-section mm::mmap)
   ;; padding bytes and section marker
   (let loop ((a 0)
	      (m (mmap-get-char mm)))
      (if (char=? m #a255)
	  (if (>= a 6)
	      (exif-error "read-jpeg-section" "Too many padding bytes" a)
	      (loop (+ a 1) (mmap-get-char mm)))
	  ;; the section length
	  (let* ((lh (char->integer (mmap-get-char mm)))
		 (ll (char->integer (mmap-get-char mm)))
		 (l (fixnum->elong (bit-or (bit-lsh lh 8) ll))))
	     (cond
		((<elong l #e2)
		 (exif-error "read-jpeg-section" "Section too small" a))
		((>=elong (+elong l (mmap-read-position mm)) (mmap-length mm))
		 (exif-error "read-jpeg-section"
		    (format "Premature end of section read: ~s"
		       (-elong (mmap-length mm)
			  (mmap-read-position mm)))
		    (format ", expected: ~s" (- l 2))))
		(else
		 (let ((offset (mmap-read-position mm)))
		    (values (char->integer m)
		       (mmap-get-string mm (-elong l #e2))
		       (elong->fixnum offset)))))))))

;*---------------------------------------------------------------------*/
;*    read-jpeg-sections ...                                           */
;*---------------------------------------------------------------------*/
(define (read-jpeg-sections exif mm::mmap mode::symbol decode-xmp::bool)
   (let ((m (read-jpeg-marker mm)))
      (if (not (eq? m #xd8)) ;; M_SOI
	  (exif-error "read-jpeg-sections" "Illegal section marker"
	     (-elong (mmap-read-position mm) 1))
	  (let loop ()
	     (bind-values (m bytes offset)
		(read-jpeg-section mm)
		(case m
		   ((#xda) ;; M_SOS
		    'sos)
		   ((#xd9) ;; M_EOI
		    'eoi)
		   ((#xfe) ;; M_COM
                    (with-access::Exif exif (comment)
                       (cond
                          ((eq? mode 'read)
                           (set! comment (read-COM! bytes)))
                          ((string? comment)
                           (string-fill! bytes #a000)
                           (let ((len (minfx (string-length comment)
                                         (string-length bytes))))
                              (blit-string! comment 0 bytes 0 len)
                              (mmap-substring-set! mm (fixnum->elong offset)
                                 bytes)))))
		    (loop))
		   ((#xe0) ;; MJFIF
		    ;; not implemented
		    (loop))
		   ((#xe1) ;; M_EXIF
		    (cond
                       ((substring=? bytes "Exif\000\000" 6)
                        ;; EXIF segment
                        (with-access::Exif exif (%gps-tag endianess)
                           (read-jpeg-exif! exif
                              bytes
                              (- (mmap-read-position mm)
                                 (string-length bytes))
                              mode)
                           (when (eq? mode 'write)
                              (mmap-substring-set! mm (fixnum->elong offset)
                                 bytes))
                           ;; gps
                           (when %gps-tag
                              (process-exif-dir! endianess bytes
                                 (+fx %gps-tag 6) 6 exif 0 #x10000 #t
                                 (lambda (exif tag en bytes fmt bcount valptr)
                                    'unknown)
                                 mode)
                              (if (eq? mode 'write)
                                  (mmap-substring-set! mm (fixnum->elong offset)
                                     bytes)
                                  (with-access::Exif exif (gps-altitude
                                                             gps-latitude
                                                             gps-longitude
                                                             %gps-altitude-ref
                                                             %gps-latitude-ref
                                                             %gps-longitude-ref)
                                     ;; patch the relative values
                                     (when (and (integer? %gps-altitude-ref)
                                                (=fx %gps-altitude-ref 1))
                                        (set-car! gps-altitude
                                           (- (car gps-altitude))))
                                     (when (and (equal? %gps-latitude-ref "S")
                                                (real? gps-latitude))
                                        (set! gps-latitude
                                           (negfl gps-latitude)))
                                     (when (and (equal? %gps-longitude-ref "W")
                                                (real? gps-longitude))
                                        (set! gps-longitude
                                           (negfl gps-longitude))))))))
                       ((substring=? bytes "http://ns.adobe.com/xap/1.0/" 28)
                        ;; APP1 segment
                        (cond
                           ((eq? mode 'read)
                            (when decode-xmp
                               (let ((i (bmh-string (xmp-beg-table) bytes 28)))
                                  (when (>fx i 0)
                                     (let ((j (bmh-string (xmp-end-table) bytes i)))
                                        (when (>fx j 0)
                                           (with-access::Exif exif (xmp)
                                              (set! xmp
                                                 (substring bytes i (+fx j 13))))))))))
                           (else
                            (with-access::Exif exif (xmp)
                               (if (string? xmp)
                                   (if (>fx (string-length xmp) 0)
                                       (let ((i (bmh-string (xmp-beg-table) bytes 28)))
                                          (when (>fx i 0)
                                             (let ((j (bmh-string (xmp-end-table) bytes i)))
                                                (when (>fx j 0)
                                                   (string-fill! bytes #\space i (+fx j 13))
                                                   (blit-string! xmp 0 bytes i
                                                      (minfx (string-length xmp)
                                                         (+fx (-fx j i) 13)))
                                                   (set! xmp
                                                      (substring bytes i (+fx j 13)))))))
                                       ;; replace the whole APP1 segment with an APP segment
                                       (begin
                                          (mmap-set! mm (-fx offset 3) (integer->char #xef))
                                          (string-fill! bytes #\space)))))))))
		    (loop))
		   ((#xc0) ;; M_SOFO
		    (read-SOFn! exif bytes "baseline")
		    (loop))
		   ((#xc1) ;; M_SOF1
		    (read-SOFn! exif bytes "extended sequential")
		    (loop))
		   ((#xc2) ;; M_SOF2
		    (read-SOFn! exif bytes "progressive")
		    (loop))
		   ((#xc3) ;; M_SOF3
		    (read-SOFn! exif bytes "lossless")
		    (loop))
		   ((#xc5) ;; M_SOF5
		    (read-SOFn! exif bytes "differential sequential")
		    (loop))
		   ((#xc6) ;; M_SOF6
		    (read-SOFn! exif bytes "differential progressive")
		    (loop))
		   ((#xc7) ;; M_SOF7
		    (read-SOFn! exif bytes "differential lossless")
		    (loop))
		   ((#xc9) ;; M_SOF9
		    (read-SOFn! exif bytes "extended sequential, arithmetic coding")
		    (loop))
		   ((#xca) ;; M_SOFA
		    (read-SOFn! exif bytes "progressive, arithmetic coding")
		    (loop))
		   ((#xcb) ;; M_SOFB
		    (read-SOFn! exif bytes "lossless, arithmetic coding")
		    (loop))
		   ((#xcc) ;; M_SOFC
		    (read-SOFn! exif bytes "differential sequential, arithmetic coding")
		    (loop))
		   ((#xcd) ;; M_SOFD
		    (read-SOFn! exif bytes "differential progressive, arithmetic coding")
		    (loop))
		   ((#xce) ;; M_SOFE
		    (read-SOFn! exif bytes "differential lossless, arithmetic coding")
		    (loop))
		   ((#xcf) ;; M_SOFF
		    (read-SOFn! exif bytes "?")
		    (loop))
		   (else
		    (loop)))))))
   exif)

;*---------------------------------------------------------------------*/
;*    read-maker-note ...                                              */
;*---------------------------------------------------------------------*/
(define (read-maker-note en bytes::bstring exif::Exif mode::symbol)
   (cond
      ((string-prefix? "Panasonic" bytes)
       (process-exif-dir! en bytes 12 0 exif 0 20000 #f
	  (lambda (exif tag en bytes fmt bcount valptr)
	     (case tag
		((#x004b)
		 (with-access::Exif exif (width)
		    (set! width (getformat en bytes valptr fmt))))
		((#x004c)
		 (with-access::Exif exif (height)
		    (set! height (getformat en bytes valptr fmt))))
		((#x00d1)
		 '(tprint "ISO=" (getformat en bytes valptr fmt)))
		(else
		 '(tprint "Panasonic extension " (integer->string tag 16) " valptr=" valptr
		   " fmt=" fmt " bcount=" bcount
		   " -> " (getformat en bytes valptr fmt)))))
          mode))))

;*---------------------------------------------------------------------*/
;*    read-tiff-sections ...                                           */
;*    -------------------------------------------------------------    */
;*    https://www.awaresystems.be/imaging/tiff/specification/TIFF6.pdf */
;*---------------------------------------------------------------------*/
(define (read-tiff-sections exif::Exif mm::mmap mode::symbol decode-xmp::bool)

   (define (tiff-endianess)
      ;; big endian
      (char=? (mmap-ref mm 0) #a077))

   (define (strncpy o max)
      (let loop ((i 0))
	 (if (=fx i max)
	     (mmap-substring mm o (+fx o i))
	     (let ((c (mmap-ref mm (+fx i o))))
		(if (char=? c #a000)
		    (mmap-substring mm o (+fx i o))
		    (loop (+fx i 1)))))))

   (define (read-ifd en offset)
      (process-exif-dir! en mm (elong->fixnum offset) 0 exif 0 0 #t
	 (lambda (exif tag en bytes fmt bcount valptr)
	    (tprint "read-ifd extension" tag " " valptr)
	    'unknown)
         mode))
			       
   (let* ((en (tiff-endianess))
	  (offset (get32u en mm 4)))
      (read-ifd en offset)))

;*---------------------------------------------------------------------*/
;*    read-rw2-sections ...                                            */
;*    -------------------------------------------------------------    */
;*    https://www.exiftool.org/TagNames/PanasonicRaw.html              */
;*---------------------------------------------------------------------*/
(define (read-rw2-sections exif mm::mmap mode::symbol decode-xmp::bool)
   
   (define (tiff-endianess)
      ;; big endian
      (char=? (mmap-ref mm 0) #a077))
   
   (define (strncpy o max)
      (let loop ((i 0))
	 (if (=fx i max)
	     (mmap-substring mm o (+fx o i))
	     (let ((c (mmap-ref mm (+fx i o))))
		(if (char=? c #a000)
		    (mmap-substring mm o (+fx i o))
		    (loop (+fx i 1)))))))
   
   (define camera-ifd 0)
   
   (define (extension exif tag en bytes fmt bcount valptr)
      (case tag
	 ((#x0001)
	  '(tprint "panasonicrawversion " (getformat en bytes valptr fmt)) 
	  #unspecified)
	 ((#x0002)
	  (let ((w (getformat en bytes valptr fmt)))
	     (with-access::Exif exif (cdd-width)
		(set! cdd-width w))))
	 ((#x0003)
	  (let ((h (getformat en bytes valptr fmt)))
	     (with-access::Exif exif (cdd-height)
		(set! cdd-height h))))
	 ((#x0004 #x0005 #x0006 #x0007)
	  '(tprint "sensorborder " tag " " (getformat en bytes valptr fmt)))
	 ((#x0008)
	  (let ((spp (getformat/fx en bytes valptr fmt)))
	     (with-access::Exif exif (samples-per-pixel)
		(set! samples-per-pixel spp))))
	 ((#x0009)
	  '(tprint "cfapattern"))
	 ((#x000a)
	  (let ((bps (getformat en bytes valptr fmt)))
	     (with-access::Exif exif (bits-per-sample)
		(set! bits-per-sample bps))))
	 ((#x000b)
	  (let ((c (getformat en bytes valptr fmt)))
	     (with-access::Exif exif (jpeg-compress)
		(set! jpeg-compress c))))
	 ((#x000e #x000f #x0010 #x0011 #x0012)
	  '(tprint "red-green-blue " tag " " (getformat en bytes valptr fmt)))
	 ((#x0013)
	  ;; WBInfo (see WBInfow2)
	  '(tprint "WBInfo"))
	 ((#x0017)
	  (let ((is (getformat/fx en bytes valptr fmt)))
	     (with-access::Exif exif (iso)
		(set! iso is))))
	 ((#x0018 #x0019 #x001a)
	  '(tprint "iso multipliers " tag " " (getformat en bytes valptr fmt)))
	 ((#x001b)
	  '(tprint "noise reduction"))
	 ((#x001c #x001d #x001e #x0024 #x0025 #x0026)
	  '(tprint "black levels " tag " " (getformat en bytes valptr fmt)))
	 ((#x0027)
	  ;; WBINFO2 (the data is directly encoded into in the buffer at vallptr
	  ;; (let* ((is (getformat/fx en bytes valptr fmt))
          ;;		 (buf (if (string? bytes)
          ;;			  (substring bytes valptr (+fx valptr bcount))
          ;;			  (mmap-substring bytes valptr (+fx valptr bcount)))))
          ;;    (tprint (map (lambda (c) (integer->string (char->integer c) 16)) (string->list buf)))))
	  #unspecified)
	 ((#x002d)
	  '(tprint "raw format " (getformat en bytes valptr fmt)))
	 ((#x002e)
	  (with-access::Exif exif (%thumbnail-offset %thumbnail-length thumbnail)
	     (set! %thumbnail-offset valptr)
	     (set! %thumbnail-length bcount)
	     (set! thumbnail (getbuffer bytes valptr (+fx valptr bcount)))
	     (read-jpeg-sections exif (string->mmap thumbnail) mode decode-xmp)))
	 ((#x002f #x0030 #x0031 #x0032)
	  '(tprint "crop " tag " " (getformat en bytes valptr fmt)))
	 ((#x004b)
	  (tprint "Panasonic image width " (getformat en bytes valptr fmt)))
	 ((#x004c)
	  (tprint "Panasonic image height " (getformat en bytes valptr fmt)))
	 ((#x0116)
	  '(tprint "RowsPerStrip " (getformat en bytes valptr fmt)))
	 ((#x0117)
	  (tprint "StripByteCounts " (getformat en bytes valptr fmt)))
	 ((#x0118)
	  '(tprint "RawDataOffset " (getformat en bytes valptr fmt)))
	 ((#x0119)
	  '(tprint "DistortionInof"))
	 ((#x0120)
	  (set! camera-ifd valptr))
	 ((#x0121)
	  '(tprint "multishot"))
	 ((#x0127)
	  '(tprint "jpegfromraw2"))
	 ((#x013b)
	  (with-access::Exif exif (artist)
	     (set! artist (strncpy valptr bcount))))
	 ((#x02bc)
	  '(tprint "application nnodes"))
	 ((#x83bb)
	  '(tprint "iptc-naa"))
	 (else
	  (let ((val (getformat en bytes valptr fmt)))
	     '(tprint "read-rw2-extension " (integer->string tag 16)
	       " bcount=" bcount " valptr=" valptr " val=" val)
	     'unknown))))
   
   (define (camera-ifd-extension exif tag en bytes fmt bcount valptr)
      (case tag
	 ((#x1100)
	  '(tprint "FocusStepNear"))
	 ((#x1101)
	  '(tprint "FocusStepCount"))
	 ((#x1102)
	  '(tprint "FlashFired " (getformat en bytes valptr fmt)))
	 ((#x1105)
	  '(tprint "ZoomPosition " (getformat en bytes valptr fmt)))
	 ((#x1200)
	  '(tprint "LensAttached " (getformat en bytes valptr fmt)))
	 ((#x1201)
	  (with-access::Exif exif (lens-make)
             (cond
                ((eq? mode 'read)
                 (set! lens-make (strncpy valptr bcount)))
                ((string? lens-make)
                 (strnwrt bytes valptr bcount lens-make)))))
	 ((#x1202)
	  (with-access::Exif exif (lens-model)
             (cond
                ((eq? mode 'read)
                 (set! lens-model (strncpy valptr bcount)))
                ((string? lens-model)
                 (strnwrt bytes valptr bcount lens-model)))))
	 ((#x1203)
	  (with-access::Exif exif (focal-length35)
	     (set! focal-length35 (getformat en bytes valptr fmt))))
	 ((#x1301)
	  (let ((v (getformat en bytes valptr fmt)))
	     (with-access::Exif exif (aperture)
		(set! aperture (expt 2 (/ v 512))))))
	 ((#x1302)
	  (let ((v (getformat en bytes valptr fmt)))
	     (with-access::Exif exif (shutter-speed-value)
		(set! shutter-speed-value
		   (if (< (/ v 256) 100)
		       (expt 2 (/ (- v) 256))
		       0)))))
	 ((#x1303)
	  '(tprint "SensitivityValue "
	    (/ (getformat en bytes valptr fmt) 256)))
	 ((#x1305)
	  '(tprint "HighIsoMode"))
	 ((#x1412)
	  '(tprint "FacesDetected "
	    (getformat en bytes valptr fmt)))
	 ((#x1447)
	  '(tprint "FujiModel "
	    (getformat en bytes valptr fmt)))
	 ((#x3200 3201 3202)
	  '(tprint "WC_CFA" tag " "
	    (getformat en bytes valptr fmt)))
	 ((#x3300)
	  '(tprint "WhiteBalanceSet"))
	 ((#x3420 #x3421)
	  '(tprint "WB_RED/BLUE" tag " "
	    (getformat en bytes valptr fmt)))
	 ((#x3501)
	  (let ((o (getformat en bytes valptr fmt)))
	     (with-access::Exif exif (orientation)
		(set! orientation
		   (case o
		      ((#e1 #e2) 'landscape)
		      ((#e3) 'upsidedown)
		      ((#e5 #e6 #e7 #e8) 'portrait)
		      (else 'seascape))))))
	 ((#x3600)
	  '(tprint "WhiteBalanceDetected"))
	 (else
	  '(tprint "CAMERA-IFD unsupported tag"
	    (integer->string tag 16)))))
   
   (define (read-ifd en offset)
      (process-exif-dir! en mm (elong->fixnum offset) 0 exif 0 0 #t
	 extension mode))
   
   (let* ((en (tiff-endianess))
	  (offset (get32u en mm 4)))
      (read-ifd en offset)
      (when (>fx camera-ifd 0)
	 (let* ((offset (elong->fixnum (get32u en mm (+fx camera-ifd 4))))
		(start (+fx camera-ifd offset)))
	    (process-exif-dir! en mm start 0 exif 0 0 #f
	       camera-ifd-extension mode)))
      exif))
		
;*---------------------------------------------------------------------*/
;*    read-raf-sections ...                                            */
;*    -------------------------------------------------------------    */
;*    https://libopenraw.freedesktop.org/formats/raf/                  */
;*---------------------------------------------------------------------*/
(define (read-raf-sections exif mm::mmap mode::symbol decode-xmp::bool)
   (let* ((pos (mmap-read-position mm))
	  (fmtv (mmap-substring mm pos (+elong pos 4)))
	  (id (mmap-substring mm (+elong pos 4) (+elong pos 12))))
      ; skip 8 bytes
      (set! pos (mmap-read-position mm))
      ;; read the camera string
      (let* ((buf (mmap-substring mm pos (+elong pos 32)))
	     (i (string-index buf #a000))
	     (model (substring buf 0 i)))
	 (with-access::Exif exif (make unique-camera-model camera-serial-number)
	    (set! make "FUJIFILM")
	    (set! unique-camera-model model)
	    (set! camera-serial-number id)
	    (let* ((version (mmap-get-string mm 4))
		   (unknown (mmap-get-string mm 20))
		   (jpegoff (mmap-get-string mm 4))
		   (metaoff (mmap-get-string mm 4))
		   (metalen (mmap-get-string mm 4))
		   (cfaoff (mmap-get-string mm 4))
		   (cfalen (mmap-get-string mm 4))
		   (unknownlen (mmap-get-string mm 12))
		   (someoff (mmap-get-string mm 4)))
	       (mmap-read-position-set! mm (+elong (mmap-read-position mm) 28))
	       (read-jpeg-sections exif mm mode decode-xmp))))))
		
;*---------------------------------------------------------------------*/
;*    tiff? ...                                                        */
;*---------------------------------------------------------------------*/
(define (tiff? mm::mmap)
   ;; 32bit dng is denoted by the #a042 tag
   ;; 64bit dng is denoted by the #a043 tag, which is currently not supported
   (let ((res (case (mmap-ref mm 0)
		 ((#a073)
		  ;; #x49
		  (and (char=? (mmap-get-char mm) #a073)
		       ;; 32bit dng
		       (char=? (mmap-get-char mm) #a042) 
		       (char=? (mmap-get-char mm) #a000)))
		 ((#a077)
		  ;; #x4d
		  (and (char=? (mmap-get-char mm) #a077)
		       (char=? (mmap-get-char mm) #a000)
		       ;; 32bit dng
		       (char=? (mmap-get-char mm) #a042)))
		 (else
		  #f))))
      (unless res
	 (mmap-read-position-set! mm 0))
      res))
		
;*---------------------------------------------------------------------*/
;*    rw2? ...                                                         */
;*---------------------------------------------------------------------*/
(define (rw2? mm::mmap)
   (let ((res (and (char=? (mmap-ref mm 0) #a073)
		   (char=? (mmap-get-char mm) #a073)
		   (char=? (mmap-get-char mm) #a085)
		   (char=? (mmap-get-char mm) #a000)
		   (memq (mmap-get-char mm) '(#a008 #a024))
		   (char=? (mmap-get-char mm) #a000)
		   (char=? (mmap-get-char mm) #a000)
		   (char=? (mmap-get-char mm) #a000))))
      (unless res
	 (mmap-read-position-set! mm 0))
      res))

;*---------------------------------------------------------------------*/
;*    raf? ...                                                         */
;*    -------------------------------------------------------------    */
;*    Fujifilm Raw Format                                              */
;*      https://libopenraw.freedesktop.org/formats/raf/                */
;*---------------------------------------------------------------------*/
(define (raf? mm::mmap)
   (let* ((sig "FUJIFILMCCD-RAW ")
	  (mark (mmap-substring mm 0 (string-length sig)))
	  (res (string=? mark sig)))
      (unless res
	 (mmap-read-position-set! mm 0))
      res))

;*---------------------------------------------------------------------*/
;*    jpeg-exif-mmap ...                                               */
;*---------------------------------------------------------------------*/
(define (jpeg-exif-mmap::Exif mm::mmap #!key (xmp::bool #f))
   (let ((exf (instantiate::Exif)))
      (when (> (mmap-length mm) 64)
         (cond
            ((tiff? mm)
             (read-tiff-sections exf mm 'read xmp))
            ((rw2? mm)
             (read-rw2-sections exf mm 'read xmp))
            ((raf? mm)
             (read-raf-sections exf mm 'read xmp))
            (else
             (mmap-read-position-set! mm 0)
             (read-jpeg-sections exf mm 'read xmp))))
      exf))
   
;*---------------------------------------------------------------------*/
;*    jpeg-exif ...                                                    */
;*    -------------------------------------------------------------    */
;*    This is the main function which reads a JPEG image a             */
;*    returns an EXIF structure.                                       */
;*---------------------------------------------------------------------*/
(define (jpeg-exif::Exif path::bstring #!key (xmp::bool #f))
   (if (not (file-exists? path))
       (error/errno $errno-io-file-not-found-error
	  "jpeg-exif" "Can't find file" path)
       (let ((mm (open-mmap path write: #f)))
          (unwind-protect
             (jpeg-exif-mmap mm :xmp xmp)
             (close-mmap mm)))))
		
;*---------------------------------------------------------------------*/
;*    parse-exif-date ...                                              */
;*---------------------------------------------------------------------*/
(define (parse-exif-date d)
   
   (define (parse-error d i)
      (raise (instantiate::&io-parse-error
		(proc 'parse-exif-date)
		(msg "Illegal syntax")
		(obj (format "~a{~a}~a"
			(substring d 0 i)
			(string-ref d i)
			(substring d (+fx i 1) (string-length d)))))))
   
   (define (substring->int d i l)
      (let ((len (+fx i l))
	    (zero (char->integer #\0)))
	 (let loop ((i i)
		    (acc 0))
	    (if (=fx i len)
		acc
		(let ((v (-fx (char->integer (string-ref d i)) zero)))
		   (if (or (<fx v 0) (>fx v 9))
		       (parse-error d i)
		       (loop (+fx i 1) (+fx v (*fx acc 10)))))))))

   (if (and (=fx (string-length d) 19)
	    (char=? (string-ref d 4) #\:)
	    (char=? (string-ref d 7) #\:)
	    (char=? (string-ref d 10) #\space)
	    (char=? (string-ref d 13) #\:)
	    (char=? (string-ref d 16) #\:))
       (make-date
	  :sec (substring->int d 17 2)
	  :min (substring->int d 14 2)
	  :hour (substring->int d 11 2)
	  :day (substring->int d 8 2)
	  :month (substring->int d 5 2)
	  :year (substring->int d 0 4))
       (parse-error d 0)))

;*---------------------------------------------------------------------*/
;*    date->exif-date ...                                              */
;*---------------------------------------------------------------------*/
(define (date->exif-date::bstring d::date)
   (format "~a:~2,0d:~2,0d ~2,0d:~2,0d:~2,0d"
      (date-year d) (date-month d) (date-day d)
      (date-hour d) (date-minute d) (date-second d)))

;*---------------------------------------------------------------------*/
;*    jpeg-exif-mmap-update! ...                                       */
;*---------------------------------------------------------------------*/
(define (jpeg-exif-mmap-update! mm::mmap exf::Exif)
   (when (> (mmap-length mm) 64)
      (cond
         ((tiff? mm)
          (read-tiff-sections exf mm 'write #t))
         ((rw2? mm)
          (read-rw2-sections exf mm 'write #t))
         ((raf? mm)
          (read-raf-sections exf mm 'write #t))
         (else
          (mmap-read-position-set! mm 0)
          (read-jpeg-sections exf mm 'write #t)))))

;*---------------------------------------------------------------------*/
;*    jpeg-exif-update! ...                                            */
;*    -------------------------------------------------------------    */
;*    Update exif values                                               */
;*---------------------------------------------------------------------*/
(define (jpeg-exif-update! path::bstring exf::Exif)
   (if (not (file-exists? path))
       (error/errno $errno-io-file-not-found-error
	  "jpeg-exif-update!" "Can't find file" path)
       (let ((mm (open-mmap path read: #t write: #t)))
	  (unwind-protect
	     (jpeg-exif-mmap-update! mm exf)
	     (close-mmap mm)))))

;*---------------------------------------------------------------------*/
;*    jpeg-exif-mmap-reset! ...                                        */
;*---------------------------------------------------------------------*/
(define (jpeg-exif-mmap-reset! mm::mmap)
   (let ((exf (instantiate::Exif
                 (make "")
                 (model "")
                 (software "")
                 (description "")
                 (comment "")
                 (lens-serial-number "")
                 (lens-info '#((1 . 1) (1 . 1) (1 . 1) (1 . 1)))
                 (lens-make "")
                 (lens-model "")
                 (date (seconds->date #e0))
                 (focal-length '(1 . 1))
                 (focal-length35 1)
                 (fnumber '(1 . 1))
                 (aperture '(1 . 1))
                 (exposure-time '(1 . 1))
                 (iso 1)
                 (shutter-speed-value '(1 . 1))
                 (gps-latitude '(1 . 1))
                 (gps-longitude 1.)
                 (gps-altitude 1.)
                 (xmp ""))))
      (jpeg-exif-mmap-update! mm exf)))

;*---------------------------------------------------------------------*/
;*    jpeg-exif-reset! ...                                             */
;*---------------------------------------------------------------------*/
(define (jpeg-exif-reset! path::bstring)
   (if (not (file-exists? path))
       (error/errno $errno-io-file-not-found-error
	  "jpeg-exif-reset!" "Can't find file" path)
       (let ((mm (open-mmap path read: #t write: #t)))
	  (unwind-protect
	     (jpeg-exif-mmap-reset! mm)
	     (close-mmap mm)))))

;*---------------------------------------------------------------------*/
;*    jpeg-exif-comment-set! ...                                       */
;*---------------------------------------------------------------------*/
(define (jpeg-exif-comment-set! path comment)
   (jpeg-exif-update! path
      (instantiate::Exif (comment comment))))
		
;*---------------------------------------------------------------------*/
;*    jpeg-exif-orientation-set! ...                                   */
;*---------------------------------------------------------------------*/
(define (jpeg-exif-orientation-set! path orientation)
   (jpeg-exif-update! path
      (instantiate::Exif (orientation orientation))))
		


