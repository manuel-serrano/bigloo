(module saw_jvm_out
   (import type_type
           ast_var
           ast_node
           engine_param
           engine_configure
           module_module
           type_env
           type_array
           foreign_jtype
           object_class
           object_slots
           tvector_tvector
           read_jvm
           backend_backend
           backend_bvm
           backend_jvm_class
           backend_cplib
           saw_defs
           saw_jvm_names 
           tools_shape)
   (export (open-class me::jvm class::type super)
	   (close-class me::jvm class::type)
           (open-array me::jvm array::tarray)
	   (close-array me::jvm array::tarray)
	   (open-module me::jvm)
	   (close-module me::jvm)
	   (declare-method me::jvm id owner mod type name args)
	   (declare-global me::jvm var::global)
	   (compile-slot me::jvm field::slot)
	   (compile-global me::jvm var::global)
	   (open-global-method me::jvm var::global)
	   (close-method me::jvm)
	   (declare-locals me::jvm p l)
	   (localvar me::jvm r b e id)
	   (code! me::jvm ins)
	   (push-num me::jvm n type)
	   (push-int me::jvm n)
	   (push-string me::jvm s::bstring)
	   (call-global me::jvm var::global)
	   (newobj me::jvm type::type gen types)
	   (newarray me::jvm type::type gen ctor)
           (newarray-constr me::jvm type::type)
	   (load-field me::jvm type::type owner::type name::bstring)
	   (store-field me::jvm type::type owner::type name::bstring)
	   (label me::jvm lab)
	   (branch me::jvm cop lab)
	   (open-lib-method me::jvm id)
	   (compile-type me::jvm type::type)
           (tarray->jarray::jarray ::tarray)))

(define bgl-module-root-class '(procedure (class () "bigloo.procedure")))
(define bgl-module-implements '(serializable))

;;(define bgl-module-root-class (cons obj "Object"))
;;(define bgl-module-implements '(serializable callable))

;;
;; Classes & Modules
;;
(define (declare-class me::jvm name::symbol);
   (let ( (id (symbol-append 'c_ name)) )
      ;; CARE modifiers is needed only for the current class. Change Jas.
      (with-access::jvm me (declarations)
	 (unless (assq id declarations)
	    (set! declarations
		  (cons `(,id (class () ,(symbol->string name)))
			declarations )))
	 id )))

(define (open-class me::jvm class::type super);
   (with-access::jvm me (declarations fields methods)
      (define (super-name)
	 (if (eq? (type-name super) 'object)
	     "bigloo.object"
	     (if (eq? (type-name super) 'obj)
		 "java.lang.Object"
		 (type-name super) )))
      ;; CARE Why we don't have private classes.
      (set! declarations
	    (reverse (cons*
		      `(me (class (public) ,(type-name class)))
		      `(super (class () ,(super-name)))
		      (declare-lib 'class) )))
      (set! fields '())
      (set! methods '()) ))

(define (close-class me::jvm class::type);
   (define (unqualified name)
      (let ( (u (suffix name)))
	 (if (string=? u "") 
	     (string->symbol name)
	     (string->symbol u))))
   (with-access::jvm me (classes declarations fields methods)
      (let* ((file (car *src-files*))
             (name (type-name class))
             (bfile (basename file)))
         (set! classes
            (cons `((class ,(unqualified name))
                    me super ()
                    (declare ,@(reverse! declarations))
                    (fields ,@fields)
                    (sourcefile ,bfile)
                    (sde ,bfile ,file)
                    ,@methods)
               classes)))))

(define (open-array me::jvm array::tarray);
   (with-access::jvm me (declarations fields methods)
      (with-access::tarray array (item)
         (set! declarations
            (reverse (cons*
                        `(me (class (public) ,(type-name array)))
                        `(super (class () "bigloo.array"))
                        '(init_elements (method me (public) void "<init>"
                                           int array-type))
                        '(length (method me (public) int "length"))
                        `(,(field-id (compile-type me array) 'atype)
                         (field ,(compile-type me array)
                            (public final) c_bigloo.array-type "atype"))
                        (declare-lib 'class))))
         (set! fields
            (list
;;;                (declare-field me (compile-type me array) '(public final)
;;;                   (find-type 'array-type)
;;;                   "atype")
               (declare-field me (compile-type me array) '(public final)
                  (tarray->jarray array) "elements")))
         (let ((ty (compile-type me item)))
            (set! methods
               `((method
                    init_elements
                    (this p0 p1)
                    ()
                    l0
                    (aload this)
                    (invokespecial super-init)
                    (aload this)
                    (aload p1)
                    (putfield ,(field-id (compile-type me array) 'atype))
                    (aload this)
                    (iload p0)
                    ,(if (memq ty '(boolean byte char short int long float double))
                         `(newarray ,ty)
                         `(anewarray ,ty))
                    (putfield ,(field-id (compile-type me array) 'elements))
                    (return))
                 (method
                    length
                    (this)
                    ()
                    lo
                    (aload this)
                    (getfield ,(field-id (compile-type me array) 'elements))
                    (arraylength)
                    (ireturn))))))))
                    

(define (close-array me::jvm array::tarray);
   (define (unqualified name)
      (let ( (u (suffix name)) )
	 (if (string=? u "") 
	     (string->symbol name)
	     (string->symbol u) )))
   (with-access::jvm me (classes declarations fields methods)
      (let* ((file (car *src-files*))
             (name (type-name array))
             (bfile (basename file)))
         (set! classes
            (cons `((class ,(unqualified name))
                    me super ()
                    (declare ,@(reverse! declarations))
                    (fields ,@fields)
                    (sourcefile ,bfile)
                    (sde ,bfile ,file)
                    ,@methods)
               classes)))))

(define (declare-module me::jvm module::symbol)
   (if (eq? module *module*)
       'me
       (declare-class me (jvm-qualified-name-get module))))

(define (open-module me::jvm);
   (with-access::jvm me (declarations fields methods qname)
      (set! declarations
         (reverse (cons*
                     `(me (class (public) ,qname))
                     `(super (class () ,(caddr (cadr bgl-module-root-class))))
                     (append
                        (declare-lib 'module)
                        (declare-array-constructors (get-array-list))))))
      (set! fields '())
      (set! methods '())))

(define (close-module me::jvm);
   (with-access::jvm me (classes declarations fields methods)
      (let ( (file (car *src-files*)))
	 (let ((bfile (if (string? file) (basename file) "-")))
	    ;; CARE May be some cleanup of me (decl fields methods classes)
	    `((module me ,(car bgl-module-root-class) ,bgl-module-implements
		      (declare ,@(reverse! declarations))
		      (fields myname ,@fields)
		      (sourcefile ,bfile)
		      (sde ,bfile ,file)
		      ,@(reverse! methods))
	      ,@classes)))))

(define (dload-init-sym)
   (let ((sym (cond
		 ((symbol? *dlopen-init*)
		  (symbol->string *dlopen-init*))
		 ((string? *dlopen-init*)
		  *dlopen-init*)
		 (else
		  bgl-foreign-dlopen-init))))
      (if (bigloo-need-mangling? sym)
	  (bigloo-mangle sym)
	  sym)))

(define (common-declarations)
   `(;; Java lib classes/methods
     (obj (class () "java.lang.Object"))
     (string (class () "java.lang.String"))
     (charsequence (class () "java.lang.CharSequence"))
     (serializable (class () "java.io.Serializable"))
     ,bgl-module-root-class
     ;;(callable (class () "bigloo.callable"))
     ;; BPS: changed 12 nov 09 (3.2c) (see, Fields/Methods of bigloo.foreign
     ;; (getbytes (method string () (vector byte) "getBytes"))
     (concat (method string () string "concat" string))
     (throwable (class () "java.lang.Throwable"))
     (runtimeexception (class () "java.lang.RuntimeException"))
     ;; Fields/Methods owned by the current class
     (myname (field me (public static) string "__the_module_name__"))
     (init (method me (public) void "<init>"))
     (super-init (method super (public) void "<init>"))
     (funcall0 (method me (public) obj "funcall0"))
     (funcall1 (method me (public) obj "funcall1" obj))
     (funcall2 (method me (public) obj "funcall2" obj obj))
     (funcall3 (method me (public) obj "funcall3" obj obj obj))
     (funcall4 (method me (public) obj "funcall4" obj obj obj obj))
     (apply (method me (public) obj "apply" obj))
     (main (method me (public static) void "main" (vector string)))
     (dlopen (method me (public static) void ,(dload-init-sym)))
     ;; Fields/Methods of bigloo.procedure
     (procenv (field procedure () (vector obj) "env"))
     (procarity (field procedure () int "arity"))
     (procindex (field procedure () int "index"))
     (pfuncall4 (method procedure () obj "funcall4" obj obj obj obj))
     (pfuncall3 (method procedure () obj "funcall3" obj obj obj))
     (pfuncall2 (method procedure () obj "funcall2" obj obj))
     (pfuncall1 (method procedure () obj "funcall1" obj))
     (pfuncall0 (method procedure () obj "funcall0"))
     (papply (method procedure (public) obj "apply" obj))
     ;; Fields/Methods of bigloo.unspecified
     (unspecified (class () "bigloo.unspecified"))
     (*unspecified* (field unspecified () unspecified "unspecified"))
     ;; Fields/Methods of bigloo.nil
     (nil (class () "bigloo.nil"))
     (*nil* (field nil (static) nil "nil"))
     ;; Fields/Methods of bigloo.eol
     (eof (class () "bigloo.eof"))
     (*eof* (field eof () eof "eof"))
     ;; Fields/Methods of bigloo.optional
     (optional (class () "bigloo.optional"))
     (*optional* (field optional () optional "optional"))
     ;; Fields/Methods of bigloo.rest
     (rest (class () "bigloo.rest"))
     (*rest* (field rest () rest "rest"))
     ;; Fields/Methods of bigloo.nil
     (key (class () "bigloo.key"))
     (*key* (field key () key "key"))
     ;; Fields/Methods of bigloo.bbool
     (bbool (class () "bigloo.bbool"))
     (faux (field bbool (static) bbool "faux"))
     (vrai (field bbool (static) bbool "vrai"))
     ;; Fields/Methods of bigloo.cell
     (cell (class () "bigloo.cell"))
     (unsafe-cell (class () "bigloo.cell"))
     (init_cell (method cell () void "<init>" obj))
     (ccar (field cell () obj "car"))
     ;; Fields/Methods of bigloo.pair
     (pair (class () "bigloo.pair"))
     (cdr (field pair () obj "cdr"))
     (car (field pair () obj "car"))
     (init_pair (method pair () void "<init>" obj obj))
     (cons (method pair () pair "cons" obj obj))
     ;; Fields/Methods of bigloo.bgldynamic
     (bgldynamic (class () "bigloo.bgldynamic"))
     ;; Fields/Methods of bigloo.extended_pair
     (extended_pair (class () "bigloo.extended_pair"))
     (cer (field extended_pair () obj "cer"))
     (init_extended_pair (method extended_pair () void "<init>"))
     ;; Fields/Methods of bigloo.bchar
     (bchar (class () "bigloo.bchar"))
     (bchar_value (field bchar () byte "value"))
     (bchar_allocated (field bchar () (vector bchar) "allocated"))
     ;; Fields/Methods of bigloo.bint
     ;; MS TBF BINT
     (bint (class () "bigloo.bint"))
     (bint_value (field bint () int "value"))
     ;; Fields/Methods of bigloo.bucs
     (bucs2 (class () "bigloo.bucs2"))
     (init_bucs2 (method bucs2 () void "<init>" char))
     ;; Fields/Methods of bigloo.bllong
     (bllong (class () "bigloo.bllong"))
     ;; Fields/Methods of bigloo.belong
     (belong (class () "bigloo.belong"))
     ;; Fields/Methods of bigloo.stdint
     (bint8 (class () "bigloo.bint8"))
     (buint8 (class () "bigloo.bint8"))
     (bint16 (class () "bigloo.bint16"))
     (buint16 (class () "bigloo.bint16"))
     (bint32 (class () "bigloo.bint32"))
     (buint32 (class () "bigloo.bint32"))
     (bint64 (class () "bigloo.bint64"))
     (buint64 (class () "bigloo.bint64"))
     (c_bigloo.buint8 (class () "bigloo.bint8"))
     (c_bigloo.buint16 (class () "bigloo.bint16"))
     (c_bigloo.buint32 (class () "bigloo.bint32"))
     (c_bigloo.buint64 (class () "bigloo.bint64"))
     ;; Fields/Methods of bigloo.bignum
     (bignum (class () "bigloo.bignum"))
     ;; Fields/Methods of bigloo.real
     (real (class () "bigloo.real"))
     (real_value (field real () double "value"))
     ;   (init_real (method j_real () void "<init>" double))
     ;   (double_to_real (method j_foreign (static) j_real "DOUBLE_TO_REAL" double))
     ;; Fields/Methods of bigloo.bexception
     (bexception (class () "bigloo.bexception"))
     ;; Fields/Methods of bigloo.symbol
     (symbol (class () "bigloo.symbol"))
     (symbol_string (field symbol () (vector byte) "string"))
     ;; Fields/Methods of bigloo.exit
     (exit (class () "bigloo.exit"))
     (object (class () "bigloo.object"))
     (widening (field object () obj "widening"))
     (header (field object () int "header"))
     ;; Just for changing names
     (output-port (class () "bigloo.output_port"))
     (input-port (class () "bigloo.input_port"))
     (binary-port (class () "bigloo.binary_port"))
     (datagram-socket (class () "bigloo.datagram_socket"))
     (regexp (class () "bigloo.regexp"))
     ;; arrays
     (array-type (class () "bigloo.array_type"))
     (c_bigloo.array-type (class () "bigloo.array_type"))
     (array-literal (class () "bigloo.array_literal"))
     (c_bigloo.array-literal (class () "bigloo.array_literal"))
     (array (class () "bigloo.array"))
     ;; homogeneous vectors
     (s8vector (class () "bigloo.s8vector"))
     (u8vector (class () "bigloo.u8vector"))
     (s16vector (class () "bigloo.s16vector"))
     (u16vector (class () "bigloo.u16vector"))
     (s32vector (class () "bigloo.s32vector"))
     (u32vector (class () "bigloo.u32vector"))
     (s64vector (class () "bigloo.s64vector"))
     (u64vector (class () "bigloo.u64vector"))
     (f32vector (class () "bigloo.f32vector"))
     (f64vector (class () "bigloo.f64vector"))
     (mutex (class () "bigloo.mutex"))
     (semaphore (class () "bigloo.semaphore"))
     ;; Fields/Methods of bigloo.class
     (class (class () "java.lang.Object"))
     ;; Fields/Methods of bigloo.foreign
     (foreign (class () "bigloo.foreign"))
     (foreign-print (method foreign () void "print" string))
     (getbytes (method foreign () (vector byte) "jstring_to_bstring" string))
     (make_vector0 (method foreign () (vector obj) "make_vector0"))
     (make_vector1 (method foreign () (vector obj) "make_vector1" obj))
     (make_vector2 (method foreign () (vector obj) "make_vector2" obj obj))
     (make_vector3 (method foreign () (vector obj) "make_vector3" obj obj obj))
     (make_vector4 (method foreign () (vector obj) "make_vector4" obj obj obj obj))
     (make_vector5 (method foreign () (vector obj) "make_vector5" obj obj obj obj obj))
     (list_to_vector (method foreign () (vector obj) "list_to_vector" obj))
     (listargv (method foreign () obj "listargv" (vector string)))
     (fail (method foreign () runtimeexception "fail" obj obj obj))
     (internalerror (method foreign () void "internalerror" throwable))
     (double_to_real (method foreign () real "DOUBLE_TO_REAL" double))
     (elong_to_belong (method foreign () belong "ELONG_TO_BELONG" long))
     (llong_to_bllong (method foreign () bllong "LLONG_TO_BLLONG" long))
     (BGL_INT8_TO_BINT8 (method foreign () bint8 "BGL_INT8_TO_BINT8" byte))
     (BGL_INT16_TO_BINT16 (method foreign () bint16 "BGL_INT16_TO_BINT16" short))
     (BGL_INT32_TO_BINT32 (method foreign () bint32 "BGL_INT32_TO_BINT32" int))
     (BGL_INT64_TO_BINT64 (method foreign () bint64 "BGL_INT64_TO_BINT64" long))
;*      (bgl_condvar_wait (method foreign () boolean "bgl_condvar_wait" condvar mutex)) */
     (jumpexit (method foreign () obj "jumpexit" obj obj))
     (debug_handler (method foreign () obj "debug_handler" bexception exit))
     (java_exception_handler (method foreign () obj "java_exception_handler" throwable exit))
     (setexit (method foreign () exit "setexit"))
     (bgl_string_to_bignum (method foreign () bignum "bgl_string_to_bignum" string))
     ;; MS17dec2026, wy declaring BINT (which is lower to bint and that
     ;; causes jas to report an error about the re-declaration of the
     ;; identifier bint, the previous one being a class).
     ;;(BINT (method foreign () obj "BINT" int))
     ))

(define (declare-lib module-or-class::symbol)
   (if (eq? module-or-class 'module)
       (cons '(clinit (method me (public static) void "<clinit>"))
          (common-declarations))
       (common-declarations)))

;;
;; Types
;;
(define (compile-type me::jvm type::type)
   (cond
      ((jvmbasic? type) (type-name type))
      ((tvec? type)
       `(vector ,(compile-type me (tvec-item-type type))))
      ((jarray? type)
       `(vector ,(compile-type me (jarray-item-type type))))
      (else (let ( (name (type-name type)))
	       (if (symbol? name)
		   name
		   (declare-class me (string->symbol name)))))))

(define (compile-bad-type me::jvm type)
   (cond
      ((local? type)
       (compile-type me (local-type type)) )
      ((type? type)
       (compile-type me type) )
      (else (error 'compile-bad-type "unknown type" type)) ))

(define (id-type type)
   (if (pair? type)
       (string-append "*" (id-type (cadr type)))
       (symbol->string type) ))

(define (tarray->jarray type::tarray)
   (let* ((id (type-id type))
          (o (assq id *jarrays*)))
      (if (pair? o)
          (cdr o)
          (with-access::tarray type (item)
             (let ((j (instantiate::jarray
                         (id (gensym 'jarray))
                         (init? #f)
                         (item-type item))))
                (set! *jarrays* (cons (cons id j) *jarrays*))
                j)))))

(define *jarrays* '())

;;
;; Fields & Globals
;;
(define (field-id owner::symbol name::symbol)
   (symbol-append 'f_ owner '_ name))

(define (declare-field::symbol me::jvm owner::symbol mod t::type name::bstring);
   (let ((id (field-id owner (string->symbol name))))
      (with-access::jvm me (declarations)
	 (unless (assq id declarations)
	    (set! declarations
		  (cons `(,id (field ,owner ,mod ,(compile-type me t) ,name))
			declarations ))))
      id ))

(define (declare-global me::jvm var::global);
   (with-access::global var (name module type)
      (declare-field me (declare-module me module) '() type name) ))


(define (add-field me::jvm id::symbol);
   (jvm-fields-set! me (cons id (jvm-fields me)))
   id )

(define (compile-slot me::jvm field::slot);
   ;; CARE Why we don't have private field.
   (add-field me (declare-field me 'me '(public)
				(get-field-type field)
				(slot-name field) )))

(define (compile-global me::jvm var::global);
   (add-field me (declare-field me 'me
				(cons (if (eq? (global-import var) 'export)
					  'public
					  'private )
				      '(static) )
				(global-type var)
				(global-name var) )))

;;
;; Methods
;;
(define (declare-method me::jvm id owner mod type name args);
   (with-access::jvm me (declarations)
      (unless (assq id declarations)
	 (set! declarations
	       (cons `(,id (method ,owner ,mod ,type ,name ,@args))
		     declarations ))))
   id )

(define (declare-global-method me::jvm var::global);
   (define (args var)
      (let ( (fun (global-value var)) )
	 (if (cfun? fun)
	     (if (memq 'static (cfun-method fun))
		 (cfun-args-type fun)
		 (cdr (cfun-args-type fun)) )
	     (sfun-args fun) )))
   (define (modifier var)
      (let ( (import (global-import var)) )
	(case import
	   ((import foreign) '(static))
	   ((static) '(private static))
	   ((export) '(public static))
	   (else (error "modifier" "unknown modifier" import)) )))
   (with-access::global var (alias id module type name)
      (let ( (id (symbol-append 'm_ module '_ id)) )
	 (declare-method me id (declare-module me module)
			 (modifier var)
			 (compile-type me type)
			 name
			 (map (lambda (a) (compile-bad-type me a))
			      (args var) )))))

(define (open-lib-method me::jvm id)
   (with-access::jvm me (current-method)
      (set! current-method id) ))

(define (open-global-method me::jvm var::global)
   (with-access::jvm me (current-method)
      (set! current-method (declare-global-method me var)) ))

(define (close-method me::jvm);
   (with-access::jvm me (current-method methods code)
      (set! methods (cons `(method ,current-method ,@(reverse! code))
			  methods ))
      (set! code '()) ))

;;
;; Array constructors
;;
(define (declare-array-constructors arrays)
   ;; see gen-fun ::rtl_valloc @ gen.scm
   (map (lambda (arr)
           (let ((name (string->symbol (type-name arr))))
              `(,(symbol-append 'c_ name '_init)
                (method ,(symbol-append 'c_ name)
                   (public static) void "<init>" int array-type))))
      arrays))

;;
;; Local variables
;;
(define (declare-locals me::jvm p l);
   (with-access::jvm me (code)
      (set! code (cons* l p '())) ))

(define (localvar me::jvm r b e id);
   (with-access::rtl_reg r (type var)
      (when (and (local? var) (local-user? var))
	 (let ( (user-name (bigloo-mangle (symbol->string (local-id var))))
		(type (compile-type me type)) )
	    (code! me `(localvar ,b ,e ,user-name ,type ,id)) ))))

;;
;; Simple instructions
;;
(define (code! me::jvm ins);
   (with-access::jvm me (code)
      (set! code (cons ins code)) ))

;;
;; Constants
;;
(define (push-num me::jvm n type);

   (define (ld-fixnum n)
      (case n
	 ((-1) '(iconst_m1))
	 ((0)  '(iconst_0))
	 ((1)  '(iconst_1))
	 ((2)  '(iconst_2))
	 ((3)  '(iconst_3))
	 ((4)  '(iconst_4))
	 ((5)  '(iconst_5))
	 (else
	  (cond ((and (> n -129) (< n 128)) `(bipush ,n))
		((and (> n -32769) (< n 32768)) `(sipush ,n))
		(else `(ldc ,n)) ))))
   
   (if (bignum? n)
       (begin
	  (code! me `(ldc ,(bignum->string n 10)))
	  (code! me '(invokestatic bgl_string_to_bignum)))
       (code! me
	      (case type
		 ((float)
		  (cond ((and (= n 0.0) (=fx (signbitfl n) 0)) '(fconst_0))
			((= n 1.0) '(fconst_1))
			((= n 2.0) '(fconst_2))
			(else `(ldc ,n)) ))
		 ((double)
		  (cond ((and (= n 0.0) (=fx (signbitfl n) 0)) '(dconst_0))
			((= n 1.0) '(dconst_1))
			(else `(ldc2_w ,n)) ))
		 ((long elong llong uelong ullong int64 uint64)
		  (cond ((= n 0) '(lconst_0))
			((= n 1) '(lconst_1))
			(else `(ldc2_w ,n)) ))
		 ((short)
		  (cond
		     ((int16? n) (ld-fixnum (int16->fixnum n)))
		     ((uint16? n) (ld-fixnum (uint16->fixnum n)))
		     (else (ld-fixnum n))))
		 (else ;(boolean byte char short int)
		  (ld-fixnum n))))))

(define (push-int me::jvm n);
   (push-num me n 'int) )

(define (push-string me::jvm s::bstring);
   (define (split start cur i8 end)
      (if (= cur end)
	  ;; we reach the end of the string
	  (if (= start 0)
	      ;; special case to avoid unecessary duplication
	      (code! me `(ldc ,s))
	      ;; here is the last shunk
	      (code! me `(ldc ,(substring s start end))) )
	  (let ( (cn (char->integer (string-ref s cur))) )
	     (let ( (cn8 (utf8-length1 cn)) )
		(if (> (+ i8 cn8) #xFFFF)
		    ;; this char overflow the shunk
		    (begin
		       ;; push the shunk
		       (code! me `(ldc ,(substring s start cur)))
		       ;; split the remaining string
		       (split cur cur 0 end)
		       ;; do the concatenation
		       (code! me '(invokevirtual concat)) )
		    ;; ok we advance a little
		    (split start (+ cur 1) (+ i8 cn8) end) )))))
   (split 0 0 0 (string-length s)) )

(define (utf8-length1 cn)
   (cond
      ((= cn 0) 2)
      ((< cn #x80) 1)
      ((< cn #x800) 2)
      (else 3) ))

;;
;; Method call
;;
(define (call-constructor me::jvm owner::symbol params)
   (let ( (types (map (lambda (t) (compile-type me t)) params)) )
      (let ( (s (apply string-append (map id-type types))) )
	 (let ( (id (symbol-append 'c_ owner '_ (string->symbol s))) )
	    (code! me `(invokespecial
			,(declare-method me id owner
					 '(public static)
					 'void "<init>" types )))))))

(define (call-global me::jvm var::global);
   (define (callop v)
      (let ( (fun (variable-value v)) )
	 (if (cfun? fun)
	     (let ( (modifiers (cfun-method fun)) )
		(cond
		   ((memq 'static modifiers) 'invokestatic)
		   ((memq 'abstract modifiers) 'invokeinterface)
		   ;; MS 14 feb 2026
		   ;; final virtual methods must be invoked with
		   ;; invokevirtual
		   ;((memq 'final modifiers) 'invokespecial)
		   ((memq 'native modifiers) 'invokespecial)
		   (else 'invokevirtual) ))
	     'invokestatic )))
   (code! me `(,(callop var) ,(declare-global-method me var))) )

;;
;; Instructions on objects
;;
(define (newobj me::jvm type::type gen params);
   (let ( (c (compile-type me type)) )
      (code! me `(new ,c))
      (code! me '(dup))
      (gen)
      (call-constructor me c params) ))

(define (load-field me::jvm type::type owner::type name::bstring);
   (let ( (o (compile-type me owner)) )
      (code! me `(getfield ,(declare-field me o '() type name))) ))

(define (store-field me::jvm type::type owner::type name::bstring);
   (let ( (o (compile-type me owner)) )
      (code! me `(putfield ,(declare-field me o '() type name))) ))

;;
;; Instructions on arrays
;;
(define (newarray me::jvm type::type gen ctor);
   (let ((ty (compile-type me type)))
      (code! me `(new ,ty))
      (code! me '(dup))
      (gen)
      (code! me ctor)))

(define (newarray-constr me::jvm type::type)
   (let* ((name (type-name type))
          (init (symbol-append 'c_ (string->symbol name) '_init)))
      `(invokespecial ,init)))
;;
;; Branch instructions
;;
(define (check-label lab)
   (cond
      ((symbol? lab) lab)
      ((string? lab) (string->symbol lab))
      ((integer? lab)
       (string->symbol (string-append "L" (integer->string lab))) )
      (else (error 'label "wrong name" lab)) ))

(define (label me::jvm lab);
   (code! me (check-label lab)) )

(define (branch me::jvm cop lab)
   (code! me `(,cop ,(check-label lab))) )


