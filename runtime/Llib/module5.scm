;*=====================================================================*/
;*    serrano/prgm/project/bigloo/5.0.x/runtime/Llib/module5.scm       */
;*    -------------------------------------------------------------    */
;*    Author      :  manuel serrano                                    */
;*    Creation    :  Fri Sep 12 07:29:51 2025                          */
;*    Last change :  Wed Dec 16 15:43:47 2026 (serrano)                */
;*    Copyright   :  2025-26 manuel serrano                            */
;*    -------------------------------------------------------------    */
;*    module5 parser                                                   */
;*=====================================================================*/

;*---------------------------------------------------------------------*/
;*    The module                                                       */
;*---------------------------------------------------------------------*/
(module __module5
   
   (include "Llib/class.sch")
   
   (import  __error
	    __object
	    __configure
	    __reader
	    __hash
	    __library
	    __binary
	    __macro
	    __eval
	    __expander_srfi0
	    __expand
	    __class)
   
   (use     __type
	    __tvector
	    __bexit
	    __thread
	    __bit
	    __bignum
	    __bigloo
	    __os
	    __structure
	    __rgc
	    __evenv
	    __evobject
	    
	    __param
	    __trace
	    __intext
	    
	    __r4_input_6_10_2
	    __r4_numbers_6_5_fixnum
	    __r4_numbers_6_5_flonum
	    __r4_numbers_6_5_flonum_dtoa
	    __r4_equivalence_6_2
	    __r4_vectors_6_8
	    __r4_booleans_6_1
	    __r4_pairs_and_lists_6_3
	    __r4_control_features_6_9
	    __r4_characters_6_6
	    __r4_symbols_6_4
	    __r4_strings_6_7
	    __r4_output_6_10_3
	    __r4_ports_6_10_1
	    
	    __r5_control_features_6_4)
   
   (export (class BglModule
	      ;; the symbol identifier
	      (id::symbol read-only)
	      ;; the file from which this module has been created
	      (path::bstring read-only)
	      ;; the module expression
	      (expr::pair read-only)
	      ;; the module version
	      (version::long read-only (default 5))
	      ;; the initialization checksum
	      (checksum::long (default -1))
	      ;; the declarations, whatever scope
	      (decls read-only (default (create-hashtable :size 32 :weak 'open-string)))
	      ;; the exported variables
	      (exports read-only (default (create-hashtable :size 32 :weak 'open-string)))
	      ;; the imported variables
	      (imports read-only (default (create-hashtable :size 32 :weak 'open-string)))
	      ;; the local definitions
	      (defs read-only (default (create-hashtable :size 32 :weak 'open-string)))
	      ;; the visible classes
	      (classes read-only (default (create-hashtable :size 16 :weak 'open-string)))
              ;; the visible arrays
              (arrays read-only (default (create-hashtable :size 16 :weak 'open-string)))
	      ;; the optional program entry point
	      (main (default #f))
	      ;; the list of the modules to be initialized
	      (inits::pair-nil (default '()))
	      ;; the list of libraries used by this module
	      (libraries::pair-nil (default '()))
	      ;; the module body expressions
	      (body::obj (default '()))
	      ;; a mark to remember that the module has been expanded
	      ;; and resolved
	      (resolved::bool (default #f))
	      ;; the optional cache directory for the imported modules
	      (cache-dir (default #f))
	      ;; the heap the module comes from, if any
	      (heap (default #f))
	      ;; the qualified name when compiling to Java
	      (qualified-name (default #unspecified)))
	   
	   (class Decl
	      ;; the identifier
	      (id::symbol read-only)
	      ;; the identifier under which the variable is imported
	      (xid read-only (default #f))
	      ;; the variable alias
	      (alias::symbol read-only)
	      ;; the module of this declaration
	      mod::BglModule
	      ;; information of the declaring module
	      (modinfo (default #unspecified))
	      ;; the definition associated with this declaration, only
	      ;; valid of expand-and-resolve
	      (def (default #unspecified))
	      ;; the declaration expression
	      (expr (default #unspecified))
	      ;; read-only property for the declared variable
	      (ronly (default #unspecified))
	      ;; the scope, one of: static, import, export
	      scope::symbol
	      ;; variable attributes
	      (attributes::pair-nil (default '())))
	   
	   (class Def
	      ;; a variable definition, created by expand-and-resolve
	      (id::symbol read-only)
	      ;; the type of the variable
	      (type::obj (default #unspecified))
	      ;; the decl kind, one of: macro, expander, class, inline
	      kind::symbol
	      ;; the definition expression
	      (expr (default #unspecified))
	      ;; is the variable read-only
	      (ronly (default #unspecified))
	      ;; the declaration associated with this definition
	      (decl (default #unspecified)))
	   
	   (class KDef::Def
	      ;; the depth of the class declation
	      (depth::long read-only)
	      ;; should it be registered
	      (registration read-only)
	      ;; the super class
	      (super read-only)
	      ;; the class constructor
	      (ctor read-only)
	      ;; the kind of class, one of: abstract, class
	      (kkind::symbol read-only)
	      ;; the class info structures
	      (ci::struct read-only)
	      ;; the list of class properties
	      (properties::pair-nil read-only))

           (class CDef::Def
	      (args read-only)
	      (name::bstring read-only)
	      (infix::bool read-only (default #f))
	      (macro::bool read-only (default #f))
	      (module::symbol read-only)
	      (modifiers::pair-nil read-only (default '())))

           (class TDef::Def
	      (name::bstring read-only))

           (class JDef::TDef
	      (super::obj read-only)
	      (package::bstring read-only)
              (abstract?::bool read-only))

	   (class ADef::Def
              (item read-only (default #f)))
	   
	   (module5-default-version::long)
	   (module5-default-version-set! ::long)
	   (module5-cache-dir::bstring)
	   (module5-lib-path::pair-nil)
           (module5-find-lib-by-heap ::bstring)
	   (module5-register-plugin! ::symbol ::procedure)
	   (module4-register-plugin! ::symbol ::procedure)
	   (module5-register-extern-plugin! ::bstring ::procedure)
	   (module5-resolve-path ::bstring ::bstring)
	   (module5-resolve-library ::symbol ::pair-nil)
	   (module5-preload-cache! ::pair-nil)
	   (module5-find-module-by-path ::bstring)
	   (module5-find-module-by-id ::symbol)
	   (module5-read::BglModule ::bstring #!key (lib-path '()) cache-dir (heap-suffix ".heap5") expand (stack '()))
	   (module5-write-heap ::bstring ::BglModule)
	   (module5-parse::BglModule ::pair-nil ::bstring #!key (lib-path '()) cache-dir (heap-suffix ".heap5") expand (stack '()) (plugins '()))
	   (module5-import-all! ::BglModule ::BglModule)
	   (module5-expand-and-resolve!::BglModule ::BglModule ::procedure #!key (heap-modules '()) (default-package #f) (qualified-names #f))
	   (module5-checksum!::BglModule ::BglModule)
	   (module5-get-decl::Decl ::BglModule ::symbol ::obj)
	   (module5-get-decl*::Decl ::BglModule ::symbol ::obj)
	   (module5-get-def::Def ::BglModule ::symbol ::obj)
	   (module5-get-export-def ::BglModule ::symbol #!optional src)
	   (module5-get-class ::BglModule ::symbol)
	   (module5-get-array ::BglModule ::symbol)
	   (module5-get-native-class ::BglModule ::symbol)))

;*---------------------------------------------------------------------*/
;*    *module-version* ...                                             */
;*---------------------------------------------------------------------*/
(define *module-version* 0)

;*---------------------------------------------------------------------*/
;*    module5-default-version ...                                      */
;*---------------------------------------------------------------------*/
(define (module5-default-version)
   *module-version*)

;*---------------------------------------------------------------------*/
;*    module5-default-version-set! ...                                 */
;*---------------------------------------------------------------------*/
(define (module5-default-version-set! version)
   (set! *module-version* version))

;*---------------------------------------------------------------------*/
;*    module5-file-cache-enabled ...                                   */
;*---------------------------------------------------------------------*/
(define (module5-file-cache-enabled)
   ;; MS 21jun2026, module cache on disk is disable for three reason:
   ;;  - first and foremost, because I didn't manage to implement them
   ;;    correctly in presence of Java constructors and predicates
   ;;  - second, because the implementation is complex
   ;;  - third, because a quick experiment did not bring evidence
   ;;    that it accelerates the compation speed.
   ;; The implementation of FILECACHE-GET and FILECACHE-PUT! as
   ;; been kept in the the module but they might be removed in the
   ;; future.
   #F)

;*---------------------------------------------------------------------*/
;*    object-copy ::Decl ...                                           */
;*---------------------------------------------------------------------*/
(define-method (object-copy d::Decl)
   (duplicate::Decl d))

;*---------------------------------------------------------------------*/
;*    object-copy ::Def ...                                            */
;*---------------------------------------------------------------------*/
(define-method (object-copy d::Def)
   (duplicate::Def d))

;*---------------------------------------------------------------------*/
;*    object-copy ::KDef ...                                           */
;*---------------------------------------------------------------------*/
(define-method (object-copy d::KDef)
   (duplicate::KDef d))

;*---------------------------------------------------------------------*/
;*    cycle-error ...                                                  */
;*---------------------------------------------------------------------*/
(define (cycle-error mod msg path stack clause)
   (error/loc mod "Cyclic module4 import"
      (format "~( -> )" (reverse (cons path stack))) clause))

;*---------------------------------------------------------------------*/
;*    *modules-by-path* ...                                            */
;*---------------------------------------------------------------------*/
(define module-mutex (make-mutex "modules"))
(define heap-mutex (make-mutex "heaps"))
(define *modules-by-path* (create-hashtable :weak 'open-string))
(define *modules-by-id* (create-hashtable :weak 'open-string))
(define *heaps-by-path* (create-hashtable :weak 'open-string))
(define *libs-by-heap* (create-hashtable :weak 'open-string))
(define *native-class-table* (create-hashtable :weak 'open-string))
(define *plugins* '())
(define *plugins4* '())
(define *extern-plugins* '())

;*---------------------------------------------------------------------*/
;*    module5-find-lib-by-heap ...                                     */
;*---------------------------------------------------------------------*/
(define (module5-find-lib-by-heap path::bstring)
   (hashtable-get *libs-by-heap* path))

;*---------------------------------------------------------------------*/
;*    module5-hidden-decl? ...                                         */
;*---------------------------------------------------------------------*/
(define (module5-hidden-decl? d::Decl)
   (memq 'hidden (-> d attributes)))

;*---------------------------------------------------------------------*/
;*    module5-qualified-name ...                                       */
;*---------------------------------------------------------------------*/
(define (module5-qualified-name::symbol d::Decl mid::symbol)
   (if (module5-hidden-decl? d)
       (-> d id)
       (string->symbol (format "~a.~a" mid (-> d alias)))))
   
;*---------------------------------------------------------------------*/
;*    module5-preload-cache! ...                                       */
;*---------------------------------------------------------------------*/
(define (module5-preload-cache! modules::pair-nil)
   (synchronize module-mutex
      (for-each (lambda (m)
		   (with-access::BglModule m (path)
		      (hashtable-put! *modules-by-path* path m)))
	 modules)))

;*---------------------------------------------------------------------*/
;*    module5-cache-dir ...                                            */
;*---------------------------------------------------------------------*/
(define (module5-cache-dir)
   (or (getenv "BIGLOOCACHE")
       (make-file-path
	  (or (getenv "TMPDIR") "/tmp")
	  (or (getenv "USER") "/anonymous")
	  "cache"
	  "bigloo"
	  (bigloo-config 'release-number)
	  (bigloo-config 'build-tag))))

;*---------------------------------------------------------------------*/
;*    module5-lib-path ...                                             */
;*---------------------------------------------------------------------*/
(define (module5-lib-path)
   (let* ((env (getenv "BIGLOOLIB"))
	  (lib-env (if (string? env)
		       (string-split env ":")
		       (list (bigloo-config 'library-directory)))))
      (cons "." lib-env)))

;*---------------------------------------------------------------------*/
;*    module5-register-plugin! ...                                     */
;*---------------------------------------------------------------------*/
(define (module5-register-plugin! id::symbol plugin::procedure)
   (synchronize module-mutex
      (if (assq id *plugins*)
	  (error "module5-register-plugin!" "Plugin already registered" id)
	  (set! *plugins* (cons (cons id plugin) *plugins*)))))

;*---------------------------------------------------------------------*/
;*    module4-register-plugin! ...                                     */
;*---------------------------------------------------------------------*/
(define (module4-register-plugin! id::symbol plugin::procedure)
   (synchronize module-mutex
      (if (assq id *plugins4*)
	  (error "module4-register-plugin!" "Plugin already registered" id)
	  (set! *plugins4* (cons (cons id plugin) *plugins4*)))))

;*---------------------------------------------------------------------*/
;*    module5-register-extern-plugin! ...                              */
;*---------------------------------------------------------------------*/
(define (module5-register-extern-plugin! name::bstring plugin::procedure)
   (synchronize module-mutex
      (if (assoc name *extern-plugins*)
	  (error "module5-register-extern-plugin!" "Plugin already registered" name)
	  (set! *extern-plugins* (cons (cons name plugin) *extern-plugins*)))))

;*---------------------------------------------------------------------*/
;*    module5-with-plugins ...                                         */
;*---------------------------------------------------------------------*/
(define (module5-with-plugins plugins proc)
   (synchronize module-mutex
      (let ((old *plugins*))
	 (set! *plugins* (append plugins *plugins*))
	 (unwind-protect
	    (proc)
	    (set! *plugins* old)))))

;*---------------------------------------------------------------------*/
;*    absolute-file-name? ...                                          */
;*---------------------------------------------------------------------*/
(define (absolute-file-name? path)
   (when (>fx (string-length path) 0)
      (char=? (string-ref path 0) #\/)))

;*---------------------------------------------------------------------*/
;*    package-name ...                                                 */
;*---------------------------------------------------------------------*/
(define (package-name path)
   (let ((i (string-index path #\:)))
      (when i
         (let ((j (string-index path #\/)))
            (when (or (not j) (<fx i j))
               (substring path 0 i))))))

;*---------------------------------------------------------------------*/
;*    resolve-package-path ...                                         */
;*---------------------------------------------------------------------*/
(define (resolve-package-path path base pkg)
   (let* ((file (substring path (+fx (string-length pkg) 1)))
          (bgl (make-file-path pkg file)))
      (if (file-exists? bgl)
          bgl
          (let loop ((dir (dirname (file-name-unix-canonicalize base))))
             (let ((path (make-file-name dir bgl)))
                (cond
                   ((file-exists? path) path)
                   ((string=? dir "/") #f)
                   ((string=? dir ".") (loop (dirname (pwd))))
                   (else (loop (dirname dir)))))))))

;*---------------------------------------------------------------------*/
;*    module5-resolve-path ...                                         */
;*---------------------------------------------------------------------*/
(define (module5-resolve-path rel::bstring base::bstring)
   (with-trace '__module5 "module5-resolve-path"
      (trace-item "rel=" rel)
      (trace-item "base=" base)
      (let ((path (cond
                     ((absolute-file-name? rel) rel)
                     ((package-name rel) rel)
                     (else (make-file-name (dirname base) rel)))))
	 (synchronize module-mutex
	    (let ((m (hashtable-get *modules-by-path* path)))
	       (cond
		  ((isa? m BglModule)
		   (with-access::BglModule m (path)
		      path))
		  ((file-exists? path)
		   (file-name-unix-canonicalize! path))
                  ((package-name path)
                   =>
                   (lambda (pkg)
                      (resolve-package-path path base pkg)))))))))

;*---------------------------------------------------------------------*/
;*    module5-resolve-library ...                                      */
;*---------------------------------------------------------------------*/
(define (module5-resolve-library id::symbol search-path)
   (let* ((init (library-init-file id))
	  (path (find-file/path init search-path)))
      (when (and (string? path) (file-exists? path))
	 (file-name-unix-canonicalize! path))))

;*---------------------------------------------------------------------*/
;*    absolute-file-name ...                                           */
;*---------------------------------------------------------------------*/
(define (absolute-file-name path)
   (file-name-canonicalize (make-file-name (pwd) path)))

;*---------------------------------------------------------------------*/
;*    filecache-name ...                                               */
;*---------------------------------------------------------------------*/
(define (filecache-name path)
   (string-replace path #\/ #\_))

;*---------------------------------------------------------------------*/
;*    filecache-dirs ...                                               */
;*---------------------------------------------------------------------*/
(define (filecache-dirs path cache-dir)
   (let* ((apath (absolute-file-name path))
	  (cname (filecache-name apath))
	  (cpath (make-file-name cache-dir cname)))
      (values apath cname cpath)))

;*---------------------------------------------------------------------*/
;*    serialize ...                                                    */
;*---------------------------------------------------------------------*/
(define (serialize mod::BglModule)

   (define (decls->list decls)
      (hashtable-map
	 (lambda (k d::Decl)
	    (with-access::Decl d (mod)
	       (with-access::BglModule mod (path version id heap)
		  (let ((decl::Decl (duplicate::Decl d
				       (mod (class-nil BglModule))
				       (modinfo (cons (or heap version) path)))))
		     (when (isa? (-> d def) Def)
			(let ((def::Def (object-copy (-> d def))))
			   (set! (-> decl def) def)
			   (set! (-> def decl) decl)))
		     (cons k decl)))))
          decls))

   (define (classes->list classes exports)
      (hashtable-filter-map
	 (lambda (k ci)
	    (let* ((id (class-info-id ci))
		   (d (hashtable-get exports (symbol->string! id))))
	       (when d
		  (cons k ci))))
          (-> mod classes)))

   (with-trace '__module5 "serialize"
      (trace-item "mod=" (-> mod id))
      (trace-item "path=" (-> mod path))
      (if (eq? (-> mod decls) #unspecified)
	  mod
	  (begin
	     (module5-checksum! mod)
	     ;; eval need to save the expanded body in the cache
	     (duplicate::BglModule mod
		(inits '())
		(body '())
		(decls #unspecified)
		(defs #unspecified)
		(imports (decls->list (-> mod imports)))
		(exports (decls->list (-> mod exports)))
		(classes (classes->list (-> mod classes) (-> mod exports))))))))

;*---------------------------------------------------------------------*/
;*    unserialize ...                                                  */
;*---------------------------------------------------------------------*/
(define (unserialize mod::BglModule lib-path cache-dir hsuffix::bstring expand)

   (define (cannot-find d::Decl path)
      (error (-> mod id)
	 (format "Cannot find \"~a\" module source file" (-> d id))
	 path))

   (define (unserialize-resolve-path d path)
      (if (or (file-exists? path) (absolute-file-name? path))
	  path
	  (cannot-find d path)))
   
   (define (unserialize-decl d::Decl)
      (with-trace '__module5 "unserialize-decl"
	 (trace-item "id="(-> d id))
	 (trace-item "modinfo=" (-> d modinfo))
	 (match-case (-> d modinfo)
	    ((5 . ?path)
	     (set! (-> d mod)
		(module5-read (unserialize-resolve-path d path)
		   lib-path: lib-path
		   :cache-dir cache-dir
		   :heap-suffix hsuffix
		   :expand expand)))
	    ((4 . ?path)
	     (set! (-> d mod)
		(module4-read (unserialize-resolve-path d path)
		   lib-path: lib-path
		   :cache-dir cache-dir
		   :heap-suffix hsuffix
		   :expand expand)))
	    ((?heap . ?path)
	     (let* ((hmod::BglModule (module5-read-heap heap (-> d id) mod))
		    (def::Def (module5-get-export-def hmod (-> d id) (-> d expr)))
		    (decl::Decl (-> def decl)))
		(set! (-> d mod) (-> decl mod))))
	    (else
	     (error "unserialize" "Illegal serialized declaration" (-> mod id))))
	 d))
   
   (define (list->decls! env l)
      (for-each (lambda (e)
		   (hashtable-put! env (car e) (unserialize-decl (cdr e))))
	 l)
      env)
   
   (define (list->defs! env l)
      (for-each (lambda (e)
		   (with-access::Decl (cdr e) (id def scope)
		      (when (isa? def Def)
			 (with-access::Def def (decl)
			    (set! decl (cdr e))))
		      (when (eq? scope 'export)
			 (hashtable-put! env (symbol->string! id) def))))
	 l)
      env)
   
   (define (list->classes! env l)
      (for-each (lambda (e)
		   (hashtable-put! env (car e) (cdr e)))
	 l)
      env)

   (with-trace '__module5 "unserialize"
      (trace-item "mod=" (-> mod id))
      (trace-item "path=" (-> mod path))
      (let ((m::BglModule (duplicate::BglModule mod
			  (exports (create-hashtable :size 32 :weak 'open-string))
			  (imports (create-hashtable :size 32 :weak 'open-string))
			  (decls (create-hashtable :size 32 :weak 'open-string))
			  (defs (create-hashtable :size 32 :weak 'open-string))
			  (classes (create-hashtable :size 32 :weak 'open-string)))))
	 (hashtable-put! *modules-by-path* (-> mod path) m)
	 (list->decls! (-> m imports) (-> mod imports))
	 (list->decls! (-> m exports) (-> mod exports))
	 (list->defs! (-> m defs) (-> mod exports))
	 (list->classes! (-> m classes) (-> mod classes))
	 m)))

;*---------------------------------------------------------------------*/
;*    filecache-read ...                                               */
;*---------------------------------------------------------------------*/
(define (filecache-read path lib-path cache-dir hsuffix::bstring expand)
   (with-trace '__module5 "filecache-read"
      (trace-item "path=" path)
      (trace-item "lib-path=" lib-path)
      (trace-item "cache-dir=" cache-dir)
      (let ((p (open-input-binary-file path)))
	 (unwind-protect
	    (with-handler
	       (lambda (e)
		  (when (isa? e &exception)
		     (exception-notify e))
		  (error "filecache-read" "Cannot read cached module" path))
	       (unserialize (input-obj p) lib-path cache-dir hsuffix expand))
	    (close-binary-port p)))))

;*---------------------------------------------------------------------*/
;*    lock-path ...                                                    */
;*---------------------------------------------------------------------*/
(define (lock-path cache-dir)
   (make-file-name cache-dir "LOCK"))

;*---------------------------------------------------------------------*/
;*    filecache-get ...                                                */
;*---------------------------------------------------------------------*/
(define (filecache-get path lib-path cache-dir hsuffix::bstring expand parse)
   (with-trace '__module5 "filecache-get"
      (trace-item "path=" path)
      (trace-item "cache-dir=" cache-dir)
      (when (string? cache-dir)
	 (bind-values (apath cname cpath)
	    (filecache-dirs path cache-dir)
	    (trace-item "apath=" apath)
	    (trace-item "cname=" cname)
	    (trace-item "cpath=" cpath)
	    (unless (directory? cache-dir)
	       (make-directories cache-dir))
	    (call-with-output-file (lock-path cache-dir)
	       (lambda (lock)
		  (lockf lock 'lock)
		  (unwind-protect
		     (when (and (file-exists? cpath)
				(>=elong (file-modification-time cpath)
				   (file-modification-time apath)))
			(let ((m (filecache-read cpath
				    lib-path cache-dir hsuffix expand)))
			   (with-access::BglModule m (classes exports decls defs)
			      (trace-item "classes=" (hashtable-size classes))
			      (trace-item "exports=" (hashtable-size exports))
			      (trace-item "decls=" (typeof decls))
			      (trace-item "defs=" (hashtable-size defs))
			      (hashtable-put! *modules-by-path* path m)
			      m)))
		     (lockf lock 'ulock))))))))

;*---------------------------------------------------------------------*/
;*    filecache-put! ...                                               */
;*---------------------------------------------------------------------*/
(define (filecache-put! path mod::BglModule)
   (with-trace '__module5 "filecache-put!"
      (trace-item "path=" path)
      (when (string? (-> mod cache-dir))
	 (unless (directory? (-> mod cache-dir))
	    (make-directories (-> mod cache-dir)))
	 (bind-values (apath cname cpath)
	    (filecache-dirs path (-> mod cache-dir))
	    (call-with-output-file (lock-path (-> mod cache-dir))
	       (lambda (lock)
		  (lockf lock 'lock)
		  (unwind-protect
		     (let ((p (open-output-binary-file cpath)))
			(unwind-protect
			   (output-obj p (serialize mod))
			   (close-binary-port p)))
		     (lockf lock 'ulock))))))))

;*---------------------------------------------------------------------*/
;*    module5-find-module-by-path ...                                  */
;*---------------------------------------------------------------------*/
(define (module5-find-module-by-path path::bstring)
   (hashtable-get *modules-by-path* path))

;*---------------------------------------------------------------------*/
;*    module5-find-module-by-id ...                                    */
;*---------------------------------------------------------------------*/
(define (module5-find-module-by-id id::symbol)
   (hashtable-get *modules-by-id* (symbol->string! id)))

;*---------------------------------------------------------------------*/
;*    module-read ...                                                  */
;*---------------------------------------------------------------------*/
(define (module-read path::bstring lib-path cache-dir hsuffix::bstring expand stack parse)
   (with-trace '__module5 "module-read"
      (synchronize module-mutex
	 (trace-item "path=" path
	    (if (hashtable-get *modules-by-path* path) " [in-mem-cache]" ""))
	 (trace-item "hsuffix=" hsuffix)
	 (trace-item "stack=" stack)
	 (when (hashtable-get *modules-by-path* path)
	    (with-access::BglModule (hashtable-get *modules-by-path* path) (exports)
	       (trace-item "exports=" (hashtable-map
					 (lambda (k d::Decl)
					    (cons (-> d id) (-> d xid)))
                                          exports))))
	 (or (hashtable-get *modules-by-path* path)
	     ;;(filecache-get path lib-path cache-dir hsuffix expand parse)
	     (let ((exprs (call-with-input-file path
			     (lambda (p) (port->sexp-list p #t)))))
		(if (null? exprs)
		    (error "module5-read" "Missing module clause" path)
		    (parse exprs path
		       :lib-path lib-path
		       :cache-dir cache-dir
		       :heap-suffix hsuffix
		       :expand expand
		       :stack (cons path stack))))))))

;*---------------------------------------------------------------------*/
;*    compare-modules ...                                              */
;*---------------------------------------------------------------------*/
(define (compare-modules mr::BglModule mc::BglModule)
   (tprint "CMP-MODULE " (-> mr id) " " (-> mc id))
   (let ((kr (sort string<=?
		(hashtable-map (lambda (k d) k) (-> mr exports))))
	 (kc (sort string<=?
		(hashtable-map (lambda (k d) k) (-> mc exports)))))
      (tprint " exports k=" (equal? kr kc))
      (tprint "mr.k=" kr)
      (tprint "mc.k=" kc)
      (tprint " exports defs="
	 (equal?
	    (hashtable-map
	       (lambda (k d::Decl)
		  (list (-> d id) (-> d alias) (-> d xid)))
                (-> mr exports))
	    (hashtable-map 
	       (lambda (k d::Decl)
		  (list (-> d id) (-> d alias) (-> d xid)))
               (-> mc exports))))))

;*---------------------------------------------------------------------*/
;*    module5-read ...                                                 */
;*---------------------------------------------------------------------*/
(define (module5-read path::bstring #!key (lib-path '()) cache-dir (heap-suffix ".heap5") expand (stack '()))
   (module-read path (or lib-path '()) cache-dir heap-suffix expand stack module5-parse))

;*---------------------------------------------------------------------*/
;*    module4-read ...                                                 */
;*    -------------------------------------------------------------    */
;*    Read and parse a module4 when imported from a module 5.          */
;*---------------------------------------------------------------------*/
(define (module4-read path::bstring #!key (lib-path '()) cache-dir (heap-suffix ".heap5") expand (stack '()))
   (module-read path lib-path cache-dir heap-suffix expand stack module4-parse))

;*---------------------------------------------------------------------*/
;*    module5-read-library ...                                         */
;*---------------------------------------------------------------------*/
(define (module5-read-library lib::symbol path::bstring expr mod hsuffix::bstring)
   (with-trace '__module5 "module5-read-library"
      (trace-item "lib=" lib)
      (trace-item "path=" path)
      (trace-item "expr=" expr)
      (let ((init (module5-read-library-init! path)))
	 (match-case init 
	    ((declare-library! (quote ?id) . ?rest)
	     (let ((srfi (memq :srfi rest)))
		(match-case srfi
		   ((:srfi ?l . ?-)
		    (let ((srfis (eval l)))
		       (if (and (list? srfis) (every symbol? srfis))
			   (for-each register-srfi! srfis)
			   (error/loc mod "Illegal library" path init))))))
	     (let* ((heap (memq :heap rest))
                    (hpath (match-case heap
                              ((:heap (and (? string?) ?file . ?-))
                               (make-file-name (dirname path) file))
                              (else
                               (make-file-name (dirname path)
                                  (string-append (prefix (basename path))
                                     hsuffix))))))
                (hashtable-put! *libs-by-heap* hpath lib)
                (module5-read-heap hpath expr mod)))
	    (else
	     (error/loc mod "Illegal library" path init))))))

;*---------------------------------------------------------------------*/
;*    module5-read-library-init! ...                                   */
;*---------------------------------------------------------------------*/
(define (module5-read-library-init! path)
   (let ((init (call-with-input-file path read)))
      (module5-declare-library! init)
      init))
	
;*---------------------------------------------------------------------*/
;*    module5-declare-library! ...                                     */
;*    -------------------------------------------------------------    */
;*    Calling declare-library! is mandatory as it stores information   */
;*    about the library that is used by the compier, for instance,     */
;*    for associating the actual .so or .a file to the Bigloo          */
;*    library name.                                                    */
;*---------------------------------------------------------------------*/
(define (module5-declare-library! init)
   (apply declare-library!
      (map (lambda (e)
	      (match-case e
		 ((quote ?x) x)
		 (else e)))
	 (cdr init))))

;*---------------------------------------------------------------------*/
;*    module5-read-heap ...                                            */
;*---------------------------------------------------------------------*/
(define (module5-read-heap path::bstring expr mod)
   (with-trace '__module5 "module5-read-heap"
      (trace-item "path=" path)
      (synchronize heap-mutex
	 (or (hashtable-get *heaps-by-path* path)
	     (let ((port (open-input-binary-file path)))
		(if (not (binary-port? port))
		    (if (file-exists? path)
			(error/loc mod "Cannot read heap file" path expr)
			(error/loc mod "Cannot find heap file" path expr))
		    (unwind-protect
		       (let ((m (heap->module5 (input-obj port) path expr mod)))
			  (hashtable-put! *heaps-by-path* path m)
			  m)
		       (close-binary-port port))))))))

;*---------------------------------------------------------------------*/
;*    module5-write-heap ...                                           */
;*---------------------------------------------------------------------*/
(define (module5-write-heap path::bstring mod::BglModule)
   (with-trace '__module5 "module5-write-heap"
      (trace-item "heap=" path)
      (trace-item "mod=" (-> mod id))
      (trace-item "mod-path=" (-> mod path))
      (let ((port (open-output-binary-file path)))
	 (if (not (binary-port? port))
	     (error/loc mod "Cannot write heap file" path path)
	     (unwind-protect
		(output-obj port (module5->heap mod))
		(close-binary-port port))))))

;*---------------------------------------------------------------------*/
;*    *heap-signature* ...                                             */
;*---------------------------------------------------------------------*/
(define *heap-signature* 17051966)

;*---------------------------------------------------------------------*/
;*    heap->module5 ...                                                */
;*---------------------------------------------------------------------*/
(define (heap->module5::BglModule heap path expr mod)
   (with-trace '__module5 "heap->module5"
      (trace-item "path=" path)
      (trace-item "expr=" expr)
      (cond
	 ((or (not (vector? heap))
	      (not (=fx (vector-length heap) 4))
	      (not (=fx (vector-ref-ur heap 0) *heap-signature*)))
	  (error/loc mod "Corrupted head" path expr))
	 ((not (equal? (vector-ref-ur heap 1)
		  (bigloo-config 'release-number)))
	  (error/loc mod
	     (format "Heap incompatible, build-release ~s vs ~s"
		(vector-ref-ur heap 1) (bigloo-config 'release-number))
	     path expr))
	 ((not (equal? (vector-ref-ur heap 2)
		  (bigloo-config 'specific-version)))
	  (error/loc mod
	     (format "Heap incompatible, build-specific ~s vs ~s"
		(vector-ref-ur heap 2) (bigloo-config 'specific-version))
	     path expr))
	 (else
	  (let ((mod::BglModule (vector-ref-ur heap 3)))
	     (set! (-> mod heap) path)
	     (hashtable-for-each
		(lambda (key d::Decl)
		   (let ((imod::BglModule (-> d mod)))
                      (hashtable-put! *modules-by-id*
                         (symbol->string! imod.id) imod)
		      (set! (-> imod heap) path)))
                 (-> mod exports))
	     mod)))))

;*---------------------------------------------------------------------*/
;*    module5->heap ...                                                */
;*---------------------------------------------------------------------*/
(define (module5->heap mod::BglModule)
   (vector *heap-signature*
      (bigloo-config 'release-number)
      (bigloo-config 'specific-version)
      mod))

;*---------------------------------------------------------------------*/
;*    module5-parse ...                                                */
;*---------------------------------------------------------------------*/
(define (module5-parse::BglModule exprs path::bstring #!key (lib-path '()) cache-dir expand (heap-suffix ".heap5") (stack '()) (plugins '()))

   (define (parse5 id path clauses expr body)
      (let ((mod (instantiate::BglModule
		    (id id)
		    (path path)
		    (expr expr)
		    (body body)
		    (cache-dir (and (module5-file-cache-enabled) cache-dir)))))
	 (hashtable-put! *modules-by-path* path mod)
	 (let ((omod (hashtable-get *modules-by-id* (symbol->string id))))
	    (if omod
		(with-access::BglModule omod ((opath path))
		   (warning/loc mod
		      (format "Module \"~a\" has already been declared in file ~s"
			 id opath)
		      path expr))
		(hashtable-put! *modules-by-id* (symbol->string id) mod)))
	 
	 (for-each (lambda (c)
		      (module5-parse-clause c expr mod lib-path cache-dir heap-suffix expand stack))
	    clauses)

	 (with-access::BglModule mod (imports exports)
	    (trace-item "imports="
	       (hashtable-map
		  (lambda (k d::Decl)
		     (let ((m::BglModule (-> d mod)))
			(format "~a"
			   (vector k
			      alias: (-> d alias) id: (-> d id) mod: (-> m id)))))
                   imports))
	    (trace-item "exports="
	       (hashtable-map
		  (lambda (k d::Decl)
		     (let ((m::BglModule (-> d mod)))
			(format "~a"
			   (vector k
			      alias: (-> d alias) id: (-> d id) mod: (-> m id)))))
                   exports)))
	 
	 (with-access::BglModule mod (inits libraries)
	    (trace-item "libraries=" libraries)
	    (set! inits (delete-duplicates! inits
			   (lambda (x y)
			      (with-access::BglModule x ((xid id))
				 (with-access::BglModule y ((yid id))
				    (eq? xid yid))))))
	    ;; import all the hidden variables from all the imported modules
	    (for-each (lambda (imod::BglModule)
			 (with-access::BglModule imod (exports)
			    (hashtable-for-each
			       (lambda (key decl::Decl)
				  (let ((b (-> decl id)))
				     (when (memq 'hidden (-> decl attributes))
					(let ((nd::Decl (import-decl! decl b b b b mod)))
					   (set! (-> nd attributes)
					      (cons 'hidden 
						 (-> nd attributes)))))))
                                exports)))
	       inits))
	 
	 mod))

   (define (parse)
      (let ((expr (car exprs)))
	 (match-case expr
	    ((module (and (? symbol?) ?id) :version 5 . ?clauses)
	     (parse5 id path clauses expr (cdr exprs)))
	    ((module (and (? symbol?) ?id) . ?clauses)
	     (parse5 id path clauses expr (cdr exprs)))
	    (else
	     (error/location path "Illegal expression" expr path 1)))))

   (with-trace '__module5 "module5-parse"
      (trace-item "path=" path)
      (trace-item "exprs=" exprs)
      (trace-item "heap-suffix=" heap-suffix)
      (if (pair? plugins)
	  (module5-with-plugins plugins parse)
	  (parse))))

;*---------------------------------------------------------------------*/
;*    import-decl! ...                                                 */
;*---------------------------------------------------------------------*/
(define (import-decl!::Decl idecl::Decl id::symbol alias::symbol decl-id::symbol import-id::symbol mod::BglModule)
   (let ((d (duplicate::Decl idecl
	       (id id)
	       (alias alias)
	       (scope 'import))))
      (hashtable-symbol-put! (-> mod decls) decl-id d)
      (hashtable-symbol-put! (-> mod imports) import-id d)
      d))
      
;*---------------------------------------------------------------------*/
;*    module5-parse-clause ...                                         */
;*---------------------------------------------------------------------*/
(define (module5-parse-clause clause expr::pair mod::BglModule lib-path cache-dir hsuffix::bstring expand stack)

   (define (unbound-error path id clause)
      (error/loc mod (format "Can't find \"~a\" declaration in module" id)
	 path clause))

   (define (scope-error path id clause)
      (error/loc mod (format "Variable \"~a\" is not exported by module" id)
	 path clause))

   (define (parse-import-binding b imod::BglModule expr::pair mod::BglModule expand)
      (match-case b
	 ((? symbol?)
	  (let ((idecl (hashtable-symbol-get (-> imod exports) b)))
	     (if (isa? idecl Decl)
		 (import-decl! idecl b b b b mod)
		 (unbound-error (-> imod path) b clause))))
	 (((and (? symbol?) ?alias) (and (? symbol?) ?id))
	  (let ((idecl (hashtable-symbol-get (-> imod exports) id)))
	     (if (isa? idecl Decl)
		 (import-decl! idecl id alias alias id mod)
		 (unbound-error (-> imod path) id clause))))
	 (else
	  (error/loc mod "Illegal import binding" b clause))))

   (define (parse-reexport-binding b imod::BglModule expr::pair mod::BglModule expand)
      (match-case b
	 ((? symbol?)
	  (let ((idecl (hashtable-symbol-get (-> imod exports) b)))
	     (if (isa? idecl Decl)
		 (let* ((i::Decl idecl)
			(d (duplicate::Decl idecl
			     (xid (-> i id))
			     (alias b)
			     (scope 'import))))
		    (hashtable-symbol-put! (-> mod decls) b d)
		    (hashtable-symbol-put! (-> mod imports) b d)
		    d)
		 (unbound-error (-> imod path) b clause))))
	 (((and (? symbol?) ?alias) (and (? symbol?) ?id))
	  (let ((idecl (hashtable-symbol-get (-> imod exports) id)))
	     (if (isa? idecl Decl)
		 (let* ((i::Decl idecl)
		       (d (duplicate::Decl idecl
			     (xid id)
			     (alias alias)
			     (scope 'import))))
		    (hashtable-symbol-put! (-> mod decls) alias d)
		    (hashtable-symbol-put! (-> mod imports) alias d)
		    d)
		 (unbound-error (-> imod path) id clause))))
	 (else
	  (error/loc mod "Illegal reexport binding" b clause))))
   
   (define (parse-reexport-all clause::pair expr::pair mod::BglModule expand stack)
      (with-trace '__module5 "parse-reexport-all"
	 (trace-item "mod=" (-> mod id))
	 (let* ((path (cadr clause))
		(rfrom (module5-resolve-path path (-> mod path))))
	    (cond
	       ((not (string? rfrom))
		(error/loc mod "Cannot find file" path clause))
	       ((member rfrom stack)
		(cycle-error mod "Cyclic module5 import" rfrom stack clause))
	       (else
		(let ((imod::BglModule (module5-read rfrom
				       :lib-path lib-path
				       :cache-dir cache-dir
				       :heap-suffix hsuffix
				       :expand expand
				       :stack stack))
		      (mid (-> mod id)))
		   (hashtable-for-each
		      (lambda (key d::Decl)
			 (let ((nd (duplicate::Decl d
				      (scope 'import))))
			    (trace-item "id=" (-> d id)
			       " imod=" (-> imod id)
			       " (reexport-all)")
			    (hashtable-put! (-> mod exports) key nd)))
                       (-> imod exports))
		   (set! (-> mod inits)
		      (append! (-> mod inits) (list imod)))))))))
   
   (define (parse-reexport4-all clause::pair expr::pair mod::BglModule expand stack)
      (let* ((path (cadr (cddr clause)))
	     (rfrom (module5-resolve-path path (-> mod path)))
	     (rest (map (lambda (p) (module5-resolve-path p (-> mod path)))
		      (cddr (cddr clause)))))
	 (cond
	    ((not (string? rfrom))
	     (error/loc mod "Cannot find file" path clause))
	    ((not (every string? rest))
	     (error/loc mod "Cannot find file" (cddr (cddr clause)) clause))
	    ((member rfrom stack)
	     (cycle-error mod "Cyclic module5 import" rfrom stack clause))
	    (else
	     (let ((imod::BglModule (module4-read rfrom
				    :lib-path lib-path
				    :cache-dir cache-dir
				    :heap-suffix hsuffix
				    :expand expand
				    :stack stack)))
		(when (pair? rest)
		   (let ((rbody (append-map (lambda (p)
					       (call-with-input-file p port->sexp-list))
				   rest)))
		      (set! (-> imod body)
			 (append (-> imod body) rbody))))
		(hashtable-for-each
		   (lambda (key d::Decl)
		      (hashtable-put! (-> mod exports) key d))
                    (-> imod exports))
		(set! (-> mod inits)
		   (append! (-> mod inits) (list imod))))))))
   
   (define (parse-reexport-some clause::pair expr::pair mod::BglModule expand stack)
      (with-trace '__module5 "parse-reexport-some"
	 (trace-item "mod=" (-> mod id))
	 (let* ((path (cadr clause))
		(bindings (cddr clause))
		(rfrom (module5-resolve-path path (-> mod path))))
	    (cond
	       ((not (string? rfrom))
		(error/loc mod "Cannot find file" path clause))
	       ((member rfrom stack)
		(cycle-error mod "Cyclic module5 import" rfrom stack clause))
	       (else
		(let ((imod::BglModule (module5-read rfrom
				       :lib-path lib-path
				       :cache-dir cache-dir
				       :heap-suffix hsuffix
				       :expand expand
				       :stack stack)))
		   (for-each (lambda (b)
				(let ((d::Decl (parse-reexport-binding b
						  imod expr mod expand)))
				   (with-access::Decl d (scope id alias)
				      (trace-item "id=" id
					 " alias=" alias
					 " imod=" (-> imod id)
					 " (reexport-some)")
				      (hashtable-symbol-put!
					 (-> mod exports) alias d))
				   d))
		      bindings)
		   (set! (-> mod inits)
		      (append! (-> mod inits) (list imod)))))))))
   
   (define (parse-import-init clause::pair expr::pair mod::BglModule expand stack)
      (let* ((path (cadr clause))
	     (rfrom (module5-resolve-path path (-> mod path))))
	 (cond
	    ((not (string? rfrom))
	     (error/loc mod "Cannot find file" path clause))
	    ((member rfrom stack)
	     (cycle-error mod "Cyclic module5 import" rfrom stack clause))
	    (else
	     (let ((imod::BglModule (module5-read rfrom
				    :lib-path lib-path
				    :cache-dir cache-dir
				    :heap-suffix hsuffix
				    :expand expand
				    :stack stack)))
		(set! (-> mod inits) (append! (-> mod inits) (list imod))))))))
   
   (define (parse-import-all id clause::pair expr::pair mod::BglModule expand stack)
      (with-trace '__module5 "parse-import-all"
	 (trace-item "mod=" (-> mod id))
	 (let* ((path (cadr clause))
		(rfrom (module5-resolve-path path (-> mod path))))
	    (cond
	       ((not (string? rfrom))
		(error/loc mod "Cannot find file" path clause))
	       ((member rfrom stack)
		(cycle-error mod "Cyclic module5 import" rfrom stack clause))
	       (else
		(let ((imod::BglModule (module5-read rfrom
				       :lib-path lib-path
				       :cache-dir cache-dir
				       :heap-suffix hsuffix
				       :expand expand
				       :stack stack)))
		   (hashtable-for-each
		      (lambda (key d::Decl)
			 (let* ((alias (cond
					  ((eq? (-> d scope) 'extern)
					   (-> d alias))
					  ((memq 'extern (-> d attributes))
					   (-> d alias))
					  ((symbol? id)
					   (module5-qualified-name d id))
					  (else
					   (-> d alias))))
				(scope (if (eq? (-> d scope) 'extern)
					   'extern
					   'import))
				(nd (duplicate::Decl d
				       (alias alias)
				       (id (-> d alias))
				       (scope scope))))
			    (import-decl! d (-> d alias) alias alias alias mod)
			    (trace-item "id=" (-> d id)
			       " alias=" alias
			       " imod=" (-> imod id) " (import-all)")))
                       (-> imod exports))
		   (module-add-libraries! mod (-> imod libraries))
		   (set! (-> mod inits)
		      (append! (-> mod inits) (list imod)))))))))
   
   (define (parse-import-some clause::pair expr::pair mod::BglModule expand stack)
      (with-trace '__module5 "parse-import-some"
	 (trace-item "mod=" (-> mod id))
	 (let* ((path (cadr clause))
		(bindings (cddr clause))
		(rfrom (module5-resolve-path path (-> mod path))))
	    (trace-item "path=" path)
	    (cond
	       ((not (string? rfrom))
		(error/loc mod "Cannot find file" path clause))
	       ((member rfrom stack)
		(cycle-error mod "Cyclic module5 import" rfrom stack clause))
	       (else
		(let ((imod::BglModule (module5-read rfrom
				       :lib-path lib-path
				       :cache-dir cache-dir
				       :heap-suffix hsuffix
				       :expand expand
				       :stack stack)))
		   (trace-item "exports="
		      (hashtable-map (lambda (key d) key) (-> imod exports)))
		   (for-each (lambda (b)
				(trace-item "b=" b
				   " imod=" (-> imod id) " (import-some)")
				(parse-import-binding b imod expr mod expand))
		      bindings)
		   (module-add-libraries! mod (-> imod libraries))
		   (set! (-> mod inits)
		      (append! (-> mod inits) (list imod)))))))))

   (define (parse-import4-all clause::pair expr::pair mod::BglModule expand stack)
      (with-trace '__module5 "parse-import4-all"
	 (trace-item "mod=" (-> mod id))
	 (let* ((path (cadr (cddr clause)))
		(rfrom (module5-resolve-path path (-> mod path))))
	    (trace-item "path=" path)
	    (cond
	       ((not (string? rfrom))
		(error/loc mod "Cannot find file" path clause))
	       ((member rfrom stack)
		(cycle-error mod "Cyclic module5 import" rfrom stack clause))
	       (else
		(let ((imod::BglModule (module4-read rfrom
				       :lib-path lib-path
				       :cache-dir cache-dir
				       :heap-suffix hsuffix
				       :expand expand
				       :stack stack)))
		   (trace-item "exports="
		      (hashtable-map (lambda (key d) key) (-> imod exports)))
		   (hashtable-for-each
		      (lambda (key d::Decl)
			 (let* ((alias (-> d alias))
				(nd (duplicate::Decl d
				       (alias alias)
				       (scope 'import))))
			    (hashtable-put! (-> mod decls) key nd)
			    (hashtable-put! (-> mod imports) key nd)))
                       (-> imod exports))
		   (set! (-> mod inits)
		      (append! (-> mod inits) (list imod)))))))))

   (define (parse-export clause expr::pair mod::BglModule expand)
      (for-each-expr (lambda (expr src)
			(match-case expr
			   ((and ?id (? symbol?))
			    (let ((decl (instantiate::Decl
					   (id id)
					   (alias id)
					   (mod mod)
					   (scope 'export)
					   (expr src))))
			       (hashtable-symbol-put! (-> mod decls) id decl)
			       (hashtable-symbol-put! (-> mod exports) id decl)))
			   (((and ?alias (? symbol?)) (and ?id (? symbol?)))
			    (let ((decl (instantiate::Decl
					   (id id)
					   (alias alias)
					   (mod mod)
					   (scope 'export)
					   (expr expr))))
			       (hashtable-symbol-put! (-> mod decls) id decl)
			       (hashtable-symbol-put! (-> mod exports) alias decl)))
			   (else
			    (error/loc mod "Illegal export clause" clause expr))))
	 (cdr clause)))

   (define (parse-main id expr::pair mod::BglModule expand)
      (set! (-> mod main) id))

   (define (parse-include clause expr::pair mod::BglModule expand)
      (for-each (lambda (f)
		   (cond
		      ((not (string? f))
		       (error/loc mod "Illegal include clause" f clause))
		      ((module5-resolve-path f (-> mod path))
		       =>
		       (lambda (f)
			  (call-with-input-file f
			     (lambda (p)
				(for-each (lambda (c)
					     (module5-parse-clause c clause mod
						lib-path cache-dir hsuffix expand stack))
				   (port->sexp-list p #t))))))
		      (else
		       (error/loc mod "Cannot find include file" f clause))))
	 (cdr clause)))

   (define (parse-cond-expand clause expr::pair mod::BglModule expand)
      (let ((ec (expand clause)))
	 (when (epair? ec)
	    (module5-parse-clause ec expr mod lib-path cache-dir hsuffix expand stack))))

   (define (parse-library-all id clause expr::pair mod::BglModule expand)
      (let* ((lib (cadr clause))
	     (rlib (module5-resolve-library lib lib-path)))
	 (if (string? rlib)
	     (let ((lmod::BglModule (module5-read-library lib rlib clause mod hsuffix)))
		(hashtable-for-each 
		   (lambda (k d::Decl)
		      (let* ((alias (if id
					(module5-qualified-name d id)
					(-> d alias)))
			     (nd (duplicate::Decl d
				    (alias alias)
				    (scope 'import))))
			 (hashtable-put! (-> mod decls) k nd)
			 (hashtable-put! (-> mod imports) k nd)))
                   (-> lmod exports))
		;; MS 14may2026, not sure lib init modules must be
		;; imported explicitly or not
		(set! (-> mod inits)
		   (append! (-> mod inits) (list lmod)))
		(set! (-> mod libraries)
		   (cons (cons lib rlib) (-> mod libraries))))
	     (error/loc mod "Cannot find library" lib clause))))
   
   (define (parse-library-some clause expr::pair mod::BglModule expand)
      (let* ((lib (cadr clause))
	     (bindings (cddr clause))
	     (rlib (module5-resolve-library lib lib-path)))
	 (if (string? rlib)
	     (let ((lmod::BglModule (module5-read-library lib rlib clause mod hsuffix)))
		(for-each (lambda (b)
			     (parse-import-binding b lmod expr mod expand))
		   bindings)
		;; MS 14may2026, not sure lib init modules must be
		;; imported explicitly or not
		(set! (-> mod inits)
		   (append! (-> mod inits) (list lmod)))
		(set! (-> mod libraries)
		   (cons (cons lib rlib) (-> mod libraries))))
	     (error/loc mod "Cannot find library" lib clause))))

   (define (parse-extern clause expr::pair mod::BglModule expand)
      (let* ((name (cadr clause))
	     (plugin (assoc name *extern-plugins*)))
	 (if plugin
	     ((cdr plugin) mod clause) 
	     (error/loc mod "No extern plugin" name clause))))
      
   (with-trace '__module5 "module5-parse-clause"
      (trace-item "mod=" (-> mod id))
      (trace-item "mod-path=" (-> mod path))
      (trace-item "lib-path=" lib-path)
      (trace-item "clause=" clause)
      (trace-item "hsuffix=" hsuffix)
      (match-case clause
	 ((export (? string?))
	  (parse-reexport-all clause expr mod expand stack))
	 ((export (? string?) . ?-)
	  (parse-reexport-some clause expr mod expand stack))
	 ((export :version 4 (? string?))
	  (parse-reexport4-all clause expr mod expand stack))
	 ((export :version 4 (? string?) . (? (lambda (l) (every string? l))))
	  (parse-reexport4-all clause expr mod expand stack))
	 ((import :version 5 . ?rest)
	  (module5-parse-clause
	     (localize `(import ,@rest) clause)
	     expr mod lib-path cache-dir hsuffix expand stack))
	 ((import (? string?))
	  ;;(error/loc mod "Illegal module clause" clause expr)
	  (parse-import-all #f clause expr mod expand stack))
	 ((import (? string?) ())
	  (parse-import-init clause expr mod expand stack))
	 ((import (? string?) . (and (? symbol?) ?id))
	  (parse-import-all id clause expr mod expand stack))
	 ((import (? string?) . (? list?))
	  (parse-import-some clause expr mod expand stack))
	 ((import :version 4 (? string?))
	  (parse-import4-all clause expr mod expand stack))
	 ((export . ?bindings)
	  (parse-export clause expr mod expand))
	 ((main)
	  (parse-main 'main expr mod expand))
	 ((main (and (? symbol?) ?main))
	  (parse-main main expr mod expand))
	 ((include . ?-)
	  (parse-include clause expr mod expand))
	 ((library (? symbol?) . (and (? symbol?) ?id))
	  (parse-library-all id clause expr mod expand))
	 ((library (and ?id (? symbol?)))
	  (parse-library-all #f clause expr mod expand))
	 ((library (? symbol?) . (? list?))
	  (parse-library-some clause expr mod expand))
	 ((extern (and (? string?) ?name) . ?clauses)
	  (when (pair? clauses)
	     (parse-extern clause expr mod expand)))
	 ((cond-expand . ?-)
	  (parse-cond-expand clause expr mod expand))
	 ((?id . ?rest)
	  (let ((p (synchronize module-mutex (assq id *plugins*))))
	     (if p
		 ((cdr p) mod clause)
		 (error/loc mod "Illegal module clause" clause expr))))
	 (else
	  (error/loc mod "Illegal module clause" clause expr)))))

;*---------------------------------------------------------------------*/
;*    module5-import-all! ...                                          */
;*    -------------------------------------------------------------    */
;*    Used by the compiler to force a compiled module to import        */
;*    previously loaded module. Used to restore the classes of         */
;*    a heap4 file (see comptime/Module/module5.scm).                  */
;*---------------------------------------------------------------------*/
(define (module5-import-all! mod::BglModule imod::BglModule)
   (hashtable-for-each
      (lambda (key d::Decl)
	 (let* ((alias (-> d alias))
		(nd (duplicate::Decl d
		       (alias alias)
		       (scope 'import))))
	    (hashtable-put! (-> mod decls) key nd)
	    (hashtable-put! (-> mod imports) key nd)))
       (-> imod exports))
   (module-add-libraries! mod (-> imod libraries))
   (set! (-> mod inits) (append! (-> mod inits) (list imod))))

;*---------------------------------------------------------------------*/
;*    module-add-libraries! ...                                        */
;*---------------------------------------------------------------------*/
(define (module-add-libraries! mod::BglModule libs::pair-nil)
   (for-each (lambda (l)
		(module5-read-library-init! (cdr l))
		(unless (assq (car l) (-> mod libraries))
		   (set! (-> mod libraries) (cons l (-> mod libraries)))))
      libs))

;*---------------------------------------------------------------------*/
;*    module5-qualified-name-set! ...                                  */
;*---------------------------------------------------------------------*/
(define (module5-qualified-name-set! mod::BglModule default-package qualified-names)
   (define (default-qualified-name mod::BglModule default-package::symbol)
      (let* ((n (prefix (basename (-> mod path))))
	     (qn (format "~a.~a" default-package n)))
	 (string->symbol qn)))
   
   (cond
      (qualified-names
       (let ((p (hashtable-get qualified-names (symbol->string! (-> mod id)))))
	  (cond
	     ((symbol? p)
	      (set! (-> mod qualified-name) p))
	     ((symbol? default-package)
	      (set! (-> mod qualified-name)
		 (default-qualified-name mod default-qualified-name))))))
      ((symbol? default-package)
       (let* ((n (prefix (basename (-> mod path))))
	      (qn (format "~a.~a" default-package n)))
	  (set! (-> mod qualified-name)
	     (default-qualified-name mod default-qualified-name))))))

;*---------------------------------------------------------------------*/
;*    module5-expand-and-resolve! ...                                  */
;*---------------------------------------------------------------------*/
(define (module5-expand-and-resolve! mod::BglModule init-xenv
	   #!key
	   (heap-modules '())
	   (default-package #f)
	   (qualified-names #f))
   (unless (-> mod resolved)
      (with-trace '__module5 "module5-expand-and-resolve!"
	 (trace-item
	    "mod=" (-> mod id)
	    " resolved=" (-> mod resolved)
	    " qualified-name=" (-> mod qualified-name))
	 (trace-item "> decls="
	    (hashtable-map
	       (lambda (k d::Decl)
		  (format "~a/~a(~a)" (-> d id) (-> d alias) (-> d scope)))
                (-> mod decls)))
	 (trace-item "> defs="
	    (hashtable-map
	       (lambda (k d::Def)
		  (format "~a::~a" (-> d id) (typeof d)))
                (-> mod defs)))
	 (trace-item "> exports="
	    (hashtable-map
	       (lambda (k d::Decl)
		  (format "~a" (-> d id)))
                (-> mod exports)))
	 (trace-item "heap-modules="
	    (map (lambda (m)
		    (with-access::BglModule m (id) id))
	       heap-modules))
	 (set! (-> mod resolved) #t)
	 ;; set the module qualified-name
	 (when (eq? (-> mod qualified-name) #unspecified)
	    (module5-qualified-name-set! mod default-package qualified-names))
	 ;; force import the "heap-modules", i.e., the modules that
	 ;; come from a Bigloo heap file
	 (for-each (lambda (m) (module5-import-all! mod m)) heap-modules)
	 (let* ((xenv (init-xenv (make-module5-xenv) mod))
		(kx (define-class-expander mod xenv))
		(ko (co-instantiate-expander mod))
		(ki (include-expander mod))
                (ka (define-array-expander mod xenv)))
	    (install-module5-expander xenv 'define-class
	       '(define-class) kx)
	    (install-module5-expander xenv 'define-wide-class
	       '(define-class) kx)
	    (install-module5-expander xenv 'define-final-class
	       '(define-class) kx)
	    (install-module5-expander xenv 'define-abstract-class
	       '(define-class) kx)
	    (install-module5-expander xenv 'co-instantiate
	       '(co-instantiate) ko)
	    (install-module5-expander xenv 'include
	       '(include) ki)
            (install-module5-expander xenv 'define-array
               '(define-array) ka)
	    (hashtable-for-each
	       (lambda (k d::Decl)
		  (with-access::Decl d ((imod mod) alias id xid def scope expr)
		     (trace-item "dedl=" id " xid=" xid
			" alias=" alias
			" mod=" (-> imod id)
			" scope=" scope
			" def=" (typeof def))
		     (unless (eq? imod mod)
			(module5-expand-and-resolve! imod init-xenv
			   :heap-modules heap-modules
			   :default-package default-package
			   :qualified-names qualified-names)
			(let ((idef (module5-get-export-def imod (or xid id) expr)))
			   (with-access::Def idef (kind expr)
			      (case kind
				 ((macro)
				  (trace-item "bind-macro alias="
 				     alias " id=" id)
				  (install-module5-expander xenv alias expr
				     (eval! (macro->expander expr))))
				 ((expander)
				  (trace-item "bind-expander alias="
				     alias " id=" id)
				  (install-module5-expander xenv alias expr
				     (eval! (caddr expr))))
				 ((class)
				  (trace-item "bind-class alias="
				     alias " id=" id)
				  (set! def idef)
				  (with-access::KDef idef (ci decl)
				     (module5-bind-class! mod id ci)
				     (install-class-expanders ci xenv mod)))
                                 ((array)
                                  (trace-item "array-class alias="
				     alias " id=" id)
				  (set! def idef)
				  (with-access::ADef idef (decl)
				     (module5-bind-array! mod id '???)))))))))
               (-> mod decls))
	    ;; static binding of the module filename and dirname
	    (set! (-> mod body)
	       (let* ((id (string->symbol (format "~a.filename" (-> mod id))))
                      (x `(define ,id ,(-> mod path))))
                  ;; bind for macro expansion
                  (eval x)
		  (cons (localize x (-> mod expr)) (-> mod body))))
            (set! (-> mod body)
	       (let* ((id (string->symbol (format "~a.dirname" (-> mod id))))
                      (x `(define ,id ,(dirname (-> mod path)))))
                  ;; bind for macro expansion
                  (eval x)
		  (cons (localize x (-> mod expr)) (-> mod body))))
	    
	    (when (pair? (-> mod body))
	       (with-trace '__module5 "module-expand-and-resolve!, expand-body"
		  (trace-item "mod=" (-> mod id))
		  (trace-item "body=" (-> mod body))
		  (set! (-> mod body)
		     (map! (lambda (x) (expand/env x xenv)) (-> mod body)))))

	    ;; class registration cannot be expanded before all the classes
	    ;; are defined, otherwise a class that would have an instance
	    ;; as a default field value could not be declared
	    (hashtable-for-each
	       (lambda (k ci)
		  (class-info-registration-set! ci
		     (expand/env
			(localize (registration-expand ci mod)
			   (class-info-expr ci))
			xenv)))
                (-> mod classes))

	    ;; Macro and class definitions are erased by the macro-expansion.
	    ;; Because these definitions are needed to resolve the module
	    ;; exports, INSTALL-MODULE5-EXPANDER (runtime/macro.scm),
	    ;; stores these definitions in XENV.
	    (let ((dm (hashtable-filter-map (lambda (k e) (car e)) xenv)))
	       (collect-defines! mod dm))

	    ;; bind variables and macros
	    (collect-defines! mod (-> mod body))

	    ;; bind all the classes
	    (collect-classes! mod)

	    ;; bind all the arrays
	    (collect-arrays! mod)

	    ;; check unbound variables (i.e., user errorr)
	    (check-unbounds mod)

	    ;; auto export all the global variables referenced in exported
	    ;; inline functions and class defintions and patch the code
	    ;; so that they only use qualified naming for global variables
	    (auto-export-hidden! mod))
         
	 (ronly! mod)

	 ;; remove the macro and expanders definitions from body as these
	 ;; have already been evaluated and declared
	 (set! (-> mod body)
            ;; use filter! instead of filter to preserve epairs.
	    (filter! (lambda (x)
		       (match-case x
			  (#unspecified #f)
			  ((define-macro . ?-) #f)
			  ((define-expander . ?-) #f)
			  (else #t)))
	       (-> mod body)))

	 ;; store the body in cache for next use or import
	 (filecache-put! (-> mod path) mod)
	 
	 (trace-item "< decls="
	    (hashtable-map
	       (lambda (k d) (with-access::Decl d (id) id))
                (-> mod decls)))
	 (trace-item "< exports="
	    (hashtable-map 
	       (lambda (k d) (with-access::Decl d (id) id))
               (-> mod exports)))
	 (trace-item "< defs="
	    (hashtable-map
	       (lambda (k d) (with-access::Def d (id kind) (cons id kind)))
                (-> mod defs)))))
   mod)

;*---------------------------------------------------------------------*/
;*    module4-parse ...                                                */
;*---------------------------------------------------------------------*/
(define (module4-parse::BglModule exprs path::bstring #!key (lib-path '()) cache-dir (heap-suffix ".heap5") expand (stack '()))

   (define (define-class? x)
      (match-case x
	 ((define-class . ?-) #t)
	 ((define-wide-class . ?-) #t)
	 ((define-final-class . ?-) #t)
	 ((define-abstract-class . ?-) #t)
	 (else #f)))
   
   (define (parse4 id path clauses expr body)
      (let ((mod (instantiate::BglModule
		    (id id)
		    (path path)
		    (version 4)
		    (expr expr)
		    (body body)
		    (resolved #f))))
	 (hashtable-put! *modules-by-path* path mod)
	 (let ((omod (module5-find-module-by-id id)))
	    (if omod
		(with-access::BglModule omod ((opath path))
		   (warning/loc mod
		      (format "Module \"~a\" has already been declared in file ~s"
			 id opath)
		      path expr))
		(hashtable-put! *modules-by-id* (symbol->string id) mod)))
	 (let* ((nbody (append-map (lambda (c)
				      (module4-parse-clause c expr mod
					 lib-path cache-dir heap-suffix expand stack))
			  clauses))
		(nclasses (filter define-class? nbody))
		(others (filter (lambda (x) (not (define-class? x))) nbody)))
	    (with-access::BglModule mod (body)
	       (set! body (append! nclasses (append! others body)))))
	 (with-access::BglModule mod (inits)
	    (set! inits (delete-duplicates! inits)))
	 mod))

   (with-trace '__module5 "module4-parse"
      (trace-item "path=" path)
      (trace-item "exprs=" exprs)
      (trace-item "heap-suffix=" heap-suffix)
      (let ((expr (car exprs)))
	 (match-case expr
	    ((module (and (? symbol?) ?id) :version 4 . ?clauses)
	     (parse4 id path clauses expr (cdr exprs)))
	    ((module (and (? symbol?) ?id) . ?clauses)
	     (parse4 id path clauses expr (cdr exprs)))
	    (else
	     (error/loc #f "Illegal expression" expr #f))))))

;*---------------------------------------------------------------------*/
;*    module4-parse-clause ...                                         */
;*---------------------------------------------------------------------*/
(define (module4-parse-clause::pair-nil clause expr::pair mod::BglModule lib-path cache-dir hsuffix::bstring expand stack)
   
   (define (unbound-error path id clause)
      (error/loc mod (format "Cannot find declaration in module \"~a\"" path)
	 id clause))
   
   (define (scope-error path id clause)
      (error/loc mod (format "Module \"~a\" does not export" path)
	 id clause))
   
   (define (hashtable-symbol-get table id)
      (hashtable-get table (symbol->string! id)))
   
   (define (hashtable-symbol-put! table id d)
      (hashtable-put! table (symbol->string! id) d))

   (define (procedure4 expr id args nexpr)
      (let ((lnexpr (localize nexpr expr)))
	 (bind-values (name type)
	    (parse-ident id expr)
	    (let* ((attrs (if (eq? type #unspecified)
			      '()
			      (list (cons 'export-type type))))
		   (decl (instantiate::Decl
			    (id name)
			    (alias name)
			    (mod mod)
			    (scope 'export)
			    (ronly #t)
			    (expr expr)
			    (attributes attrs))))
	       (values name decl)))))
   
   (define (inline4 expr id args)
      (bind-values (name type)
	 (parse-ident id expr)
	 (let* ((attrs (if (eq? type #unspecified)
			   '()
			   (list (cons 'export-type type))))
		(decl (instantiate::Decl
			 (id name)
			 (alias name)
			 (mod mod)
			 (scope 'export)
			 (ronly #t)
			 (expr expr)
			 (attributes attrs))))
	    (values name decl))))
   
   (define (macro4 expr id)
      (bind-values (name type)
	 (parse-ident id expr)
	 (let ((decl (instantiate::Decl
			(id name)
			(alias name)
			(mod mod)
			(scope 'export)
			(ronly #t)
			(expr expr))))
	    (values name decl))))
   
   (define (variable4 expr id)
      (bind-values (name type)
	 (parse-ident id expr)
	 (let* ((attrs (if (eq? type #unspecified)
			   '()
			   (list (cons 'export-type type))))
		(decl (instantiate::Decl
			 (id name)
			 (alias name)
			 (mod mod)
			 (scope 'export)
			 (expr expr)
			 (attributes attrs))))
	    (values name decl))))

   (define (class4 expr id kind scope)
      (bind-values (name type)
	 (parse-ident id expr)
	 (let ((decl (instantiate::Decl
			(id name)
			(alias name)
			(mod mod)
			(scope scope)
			(ronly #t)
			(def #unspecified)
			(expr expr))))
	    (values name decl
	       (localize `(,kind ,@(cdr expr)) expr)))))

   (define (parse-import-all id path stack)
      (let ((imod::BglModule (module4-read path
			     :lib-path lib-path
			     :cache-dir cache-dir
			     :heap-suffix hsuffix
			     :expand expand
			     :stack stack)))
	 (hashtable-for-each
	    (lambda (key d::Decl)
	       (let* ((alias (if id
				 (string->symbol
				    (format "~a.~a"
				       id (-> d alias)))
				 (-> d alias)))
		      (nd (duplicate::Decl d
			     (alias alias)
			     (scope 'import))))
		  (hashtable-put! (-> mod decls) key nd)
		  (hashtable-put! (-> mod imports) key nd)))
             (-> imod exports))
	 (module-add-libraries! mod (-> imod libraries))
	 (set! (-> mod inits)
	    (append! (-> mod inits) (list imod)))))

   (define (parse-import-some syms id path stack)
      (let ((imod::BglModule (module4-read path
			     :lib-path lib-path
			     :cache-dir cache-dir
			     :heap-suffix hsuffix
			     :expand expand
			     :stack stack)))
	 (hashtable-for-each
	    (lambda (key d::Decl)
	       (when (memq (-> d id) syms)
		  (let* ((alias (if id
				    (string->symbol
				       (format "~a.~a"
					  id (-> d alias)))
				    (-> d alias)))
			 (nd (duplicate::Decl d
				(alias alias)
				(scope 'import))))
		     (hashtable-put! (-> mod decls) key nd)
		     (hashtable-put! (-> mod imports) key nd))))
             (-> imod exports))
	 (module-add-libraries! mod (-> imod libraries))
	 (set! (-> mod inits)
	    (append! (-> mod inits) (list imod)))))
   
   (define (parse-import import expr::pair mod::BglModule expand stack)
      (match-case import
	 ((and (? symbol?) ?id)
	  (let ((path (module4-resolve-module-path mod id)))
	     (cond
		((not (string? path))
		 (error (-> mod id)
		    (format "Cannot find \"~a\" module source file" (-> mod id))
		    id))
		((member path stack)
		 (cycle-error mod "Cyclic module4 import" path stack clause))
		(else
		 (parse-import-all id path stack)))))
	 (((and (? symbol?) ?id) (and (? string?) ?path))
	  (parse-import-all id path stack))
	 ((??- (and (? symbol?) ?id) (and (? string?) ?path))
	  (parse-import-some (cddr (reverse import)) id path stack))
	 (else
	  (tprint "parse-import (4) not implemented " import))))
	  
   (define (parse-static::pair-nil clause expr::pair mod::BglModule expand)
      
      (define nbody '())
      
      (for-each-expr (lambda (expr src)
			(match-case expr
			   ((class ?k . ?rest)
			    (bind-values (id decl expr)
			       (class4 expr k 'define-class 'static)
			       (hashtable-symbol-put! (-> mod decls) id decl)
			       (set! nbody (cons expr nbody))))
			   ((wide-class ?k . ?rest)
			    (bind-values (id decl expr)
			       (class4 expr k 'define-wide-class 'static)
			       (hashtable-symbol-put! (-> mod decls) id decl)
			       (set! nbody (cons expr nbody))))
			   ((final-class ?k . ?rest)
			    (bind-values (id decl expr)
			       (class4 expr k 'define-final-class 'static)
			       (hashtable-symbol-put! (-> mod decls) id decl)
			       (set! nbody (cons expr nbody))))
			   ((abstract-class ?k . ?rest)
			    (bind-values (id decl expr)
			       (class4 expr k 'define-abstract-class 'static)
			       (hashtable-symbol-put! (-> mod decls) id decl)
			       (set! nbody (cons expr nbody))))))
	 (cdr clause))

      (reverse! nbody))
			   
   (define (parse-export::pair-nil clause expr::pair mod::BglModule expand)
      
      (define nbody '())
      
      (for-each-expr (lambda (expr src)
			(match-case expr
			   ((inline ?id . ?args)
			    (bind-values (id decl)
			       (inline4 expr id args)
			       (hashtable-symbol-put! (-> mod decls) id decl)
			       (hashtable-symbol-put! (-> mod exports) id decl)))
			   ((generic ?id . ?args)
			    (bind-values (id decl)
			       (procedure4 expr id args
				  `(define-generic ,(cons id args) #unspecified))
			       (hashtable-symbol-put! (-> mod decls) id decl)
			       (hashtable-symbol-put! (-> mod exports) id decl)))
			   ((class ?k . ?rest)
			    (bind-values (id decl expr)
			       (class4 expr k 'define-class 'export)
			       (hashtable-symbol-put! (-> mod decls) id decl)
			       (hashtable-symbol-put! (-> mod exports) id decl)
			       (set! nbody (cons expr nbody))))
			   ((wide-class ?k . ?rest)
			    (bind-values (id decl expr)
			       (class4 expr k 'define-wide-class 'export)
			       (hashtable-symbol-put! (-> mod decls) id decl)
			       (hashtable-symbol-put! (-> mod exports) id decl)
			       (set! nbody (cons expr nbody))))
			   ((final-class ?k . ?rest)
			    (bind-values (id decl expr)
			       (class4 expr k 'define-final-class 'export)
			       (hashtable-symbol-put! (-> mod decls) id decl)
			       (hashtable-symbol-put! (-> mod exports) id decl)
			       (set! nbody (cons expr nbody))))
			   ((abstract-class ?k . ?rest)
			    (bind-values (id decl expr)
			       (class4 expr k 'define-abstract-class 'export)
			       (hashtable-symbol-put! (-> mod decls) id decl)
			       (hashtable-symbol-put! (-> mod exports) id decl)
			       (set! nbody (cons expr nbody))))
			   ((macro (and (? symbol?) ?id) . ?-)
			    (bind-values (id decl)
			       (macro4 expr id)
			       (hashtable-symbol-put! (-> mod decls) id decl)
			       (hashtable-symbol-put! (-> mod exports) id decl)))
			   ((?id . ?args)
			    (bind-values (id decl)
			       (procedure4 expr id args
				  `(define ,(cons id args) #unspecified))
			       (hashtable-symbol-put! (-> mod decls) id decl)
			       (hashtable-symbol-put! (-> mod exports) id decl)))
			   ((and ?id (? symbol?))
			    (bind-values (id decl)
			       (variable4 expr id)
			       (hashtable-symbol-put! (-> mod decls) id decl)
			       (hashtable-symbol-put! (-> mod exports) id decl)))
			   (else
			    (error/loc mod "Illegal export4 clause" clause expr))))
	 (cdr clause))

      (reverse! nbody))
   
   (define (parse-include::pair-nil clause expr::pair mod::BglModule expand)
      (append-map (lambda (f)
		     (cond
			((not (string? f))
			 (error/loc mod "Illegal include clause" f clause))
			((module5-resolve-path f (-> mod path))
			 =>
			 (lambda (f)
			    (let ((exprs (call-with-input-file f
					    (lambda (p)
					       (port->sexp-list p #t)))))
			       (match-case exprs
				  (((directives . ?clauses) . ?rest)
				   (append 
				      (append-map (lambda (c)
						     (module4-parse-clause c clause
							mod lib-path cache-dir hsuffix
							expand stack))
					 clauses)
				      rest))
				  (else
				   exprs)))))
			(else
			 (error/loc mod "Cannot find file" f clause))))
	 (cdr clause)))

   (define (parse-cond-expand clause expr mod expand)
      (let ((ec (expand clause)))
	 (if (epair? ec)
	     (module4-parse-clause ec expr mod lib-path cache-dir hsuffix expand stack)
	     '())))

   (define (parse-library-all id clause expr::pair mod::BglModule expand)
      (with-trace '__module5 "parse-library-all"
	 (trace-item "id=" id)
	 (trace-item "clause=" clause)
	 (trace-item "mod=" (-> mod id))
	 (let* ((lib (cadr clause))
		(rlib (module5-resolve-library lib lib-path)))
	    (if (string? rlib)
		(let ((lmod::BglModule (module5-read-library lib rlib clause mod hsuffix)))
		   (hashtable-for-each
		      (lambda (k d::Decl)
			 (let* ((alias (if id
					   (module5-qualified-name d id)
					   (-> d alias)))
				(nd (duplicate::Decl d
				       (alias alias)
				       (scope 'import))))
			    (hashtable-put! (-> mod decls) k nd)
			    (hashtable-put! (-> mod imports) k nd)))
                       (-> lmod exports))
		   (set! (-> mod inits)
		      (append! (-> mod inits) (list lmod)))
		   (set! (-> mod libraries)
		      (cons (cons lib rlib) (-> mod libraries))))
		(error/loc mod "Cannot find library" lib clause)))))
   
   (with-trace '__module5 "module4-parse-clause"
      (trace-item "clause=" clause)
      (trace-item "lib-path=" lib-path)

      (match-case clause
	 ((import :version 4 . ?imports)
	  (for-each (lambda (i) (parse-import i clause mod expand stack)) imports)
	  '())
	 ((import . ?imports)
	  (for-each (lambda (i) (parse-import i clause mod expand stack)) imports)
	  '())
	 ((export . ?bindings)
	  (parse-export clause expr mod expand))
	 ((main (and (? symbol?) ?main))
	  '())
	 ((include . ?-)
	  (parse-include clause expr mod expand))
	 ((library (? symbol?))
	  (parse-library-all #f clause expr mod expand)
	  '())
	 ((library (? symbol?) . (and (? symbol?) ?id))
	  (parse-library-all id clause expr mod expand)
	  '())
	 ((use . ?-)
	  '())
	 ((from . ?-)
	  '())
	 ((static . ?-)
	  (parse-static clause expr mod expand))
	 ((option . ?x)
	  (for-each eval x)
	  '())
	 ((cond-expand . ?-)
	  (parse-cond-expand clause expr mod expand))
	 ((?id . ?-)
	  (let ((plugin (assq id *plugins4*)))
	     (if plugin
		 ((cdr plugin) mod clause) 
		 (error/loc mod "Illegal module4 clause" clause expr))))
	 (else
	  (error/loc mod "Illegal module4 clause" clause expr)))))

;*---------------------------------------------------------------------*/
;*    module4-resolve-module-path ...                                  */
;*    -------------------------------------------------------------    */
;*    Module4 module identifier resolution. Contrary to module5,       */
;*    module4 path are relative to the direction from where the        */
;*    compiler is invoked, as are module4 .afile files.                */
;*---------------------------------------------------------------------*/
(define (module4-resolve-module-path mod::BglModule ident::symbol)
   
   (define (fallback dir ident)
      (any (lambda (suffix)
	      (let ((p (make-file-name dir
			  (format "~a.~a" ident suffix))))
		 (when (file-exists? p)
		    p)))
	 '("scm" "bgl")))
   
   (let* ((dir (pwd))
	  (afile (module4-load-afile (dirname (-> mod path)))))
      (if (pair? afile)
	  (let ((path (assq ident afile)))
	     (if (pair? path)
		 (cadr path)
		 (fallback dir ident)))
	  (fallback dir ident))))

;*---------------------------------------------------------------------*/
;*    *afiles* ...                                                     */
;*---------------------------------------------------------------------*/
(define *afiles* '())

;*---------------------------------------------------------------------*/
;*    module4-load-afile ...                                           */
;*---------------------------------------------------------------------*/
(define (module4-load-afile dir::bstring)
   (synchronize module-mutex
      (let loop ((dir dir))
	 (if (string=? dir "/")
	     '()
	     (let ((afile (assoc dir *afiles*)))
		(if (pair? afile)
		    (cdr afile)
		    (let ((aname (make-file-name dir ".afile")))
		       (if (file-exists? aname)
			   (let ((afile (call-with-input-file aname read)))
			      (set! *afiles* (cons (cons dir afile) *afiles*))
			      afile)
			   (loop (dirname dir))))))))))

;*---------------------------------------------------------------------*/
;*    check-unbounds ...                                               */
;*---------------------------------------------------------------------*/
(define (check-unbounds mod::BglModule)
   (with-trace '__module5 "check-unbounds"
      (trace-item "mod=" (-> mod id))
      (with-access::BglModule mod (decls (mid id) defs)
	 (let ((unbounds '()))
	    (hashtable-for-each
	       (lambda (k d)
		  (with-access::Decl d (def id scope (dmod mod))
		     (unless (or (isa? def Def) (not (eq? dmod mod)))
			(when (or (eq? scope 'export) (eq? scope 'static))
			   (set! unbounds (cons d unbounds))))))
                decls)
	    (when (pair? unbounds)
	       (trace-item "decls="
		  (hashtable-map (lambda (k d) (with-access::Decl d (id) id))
                      decls))
	       (for-each (lambda (d)
			    (with-access::Decl d (id expr)
			       (with-handler
				  exception-notify
				  (error/loc mod "Cannot find definition"
				     id expr))))
		  (reverse! unbounds))
	       (error mid "Unbound identifiers"
		  (map (lambda (d) (with-access::Decl d (id) id))
		     unbounds)))))))

;*---------------------------------------------------------------------*/
;*    parse-ident ...                                                  */
;*---------------------------------------------------------------------*/
(define (parse-ident id src)
   (let* ((s (symbol->string id))
	  (l (string-length s)))
      (let loop ((i 0))
	 (cond
	    ((>=fx i (-fx l 2))
	     (values id #unspecified))
	    ((char=? (string-ref s i) #\:)
	     (if (char=? (string-ref s (+fx i 1)) #\:)
		 (values (string->symbol (substring s 0 i))
		    (substring s (+fx i 2)))
		 (loop (+fx i 1))))
	    (else
	     (loop (+fx i 1)))))))

;*---------------------------------------------------------------------*/
;*    collect-defines! ...                                             */
;*---------------------------------------------------------------------*/
(define (collect-defines! mod body)
   
   (define (find-export-type attributes)
      (let loop ((attrs attributes))
	 (cond
	    ((not (pair? attrs))
	     #f)
	    ((and (pair? (car attrs)) (eq? (caar attrs) 'export-type))
	     (cdar attrs))
	    (else
	     (loop (cdr attrs))))))
   
   (define (module-define! mod kind::symbol id::symbol type src)
      (with-access::BglModule mod (defs decls)
	 (let* ((name (symbol->string! id))
		(old (hashtable-get defs name))
		(decl (hashtable-get decls name)))
	    (if (and old
		     (not (or (memq kind '(macro expander))
			      (memq (with-access::Def old (kind) kind)
				 '(macro expander)))))
		(warning/loc mod
		      (format "Identifier ~s has already been declared" name)
		      (with-access::Def old (expr) expr)
		      src)
		(let ((def (instantiate::Def
			      (id id)
			      (type type)
			      (kind kind)
			      (expr src))))
		   (hashtable-put! defs name def)
		   (when decl
		      (with-access::Decl decl (scope (ddef def) attributes)
			 (with-access::Def def ((ddecl decl) type)
			    (let ((xtype (find-export-type attributes)))
			       (when xtype
				  (cond
				     ((or (eq? type #unspecified)
					  (string=? type "obj"))
				      (set! type xtype))
				     ((not (string=? type xtype))
				      (error/loc mod
					 (format "Declared type ~s more specific than export type ~s" type xtype)
					 (with-access::Def def (expr) expr)
					 (with-access::Decl decl (expr) expr))))))
			    (case scope
			       ((export)
				(set! ddef def)
				(set! ddecl decl))
			       ((static)
				(set! ddef def)
				(set! ddecl decl))))))
		   def)))))

   (define (collect-define! mod::BglModule expr)
      (trace-item "collect-define! expr=" expr)
      (match-case expr
	 ((define (and (? symbol?) ?id) . ?-)
	  (bind-values (name type)
	     (parse-ident id expr)
	     (module-define! mod 'variable name type expr)))
	 ((define ((and (? symbol?) ?id) . ?-) . ?-)
	  (bind-values (name type)
	     (parse-ident id expr)
	     (module-define! mod 'variable name type expr)))
	 ((define-inline ((and (? symbol?) ?id) . ?args) . ?body)
	  (bind-values (name type)
	     (parse-ident id expr)
	     (module-define! mod 'inline name type expr)))
	 ((define-generic ((and (? symbol?) ?id) . ?-) . ?-)
	  (bind-values (name type)
	     (parse-ident id expr)
	     (module-define! mod 'generic name type expr)))
	 ((define-macro ((and (? symbol?) ?name) . ?-) . ?-)
	  (module-define! mod 'macro name #unspecified expr))
	 ((define-expander (and (? symbol?) ?name) . ?-)
	  (module-define! mod 'expander name #unspecified expr))
	 ((begin . ?exprs)
	  (collect-defines! mod exprs))))

   (with-trace '__module5 "collect-defines!"
      (for-each (lambda (expr) (collect-define! mod expr)) body)))

;*---------------------------------------------------------------------*/
;*    auto-export-hidden! ...                                          */
;*    -------------------------------------------------------------    */
;*    Export automatically global variables referenced in inline       */
;*    function bodies and class ctor and init values.                  */
;*---------------------------------------------------------------------*/
(define (auto-export-hidden! mod::BglModule)
   
   (define (args*->frame args src)
      (let loop ((args args)
		 (frame '()))
	 (cond
	    ((null? args)
	     frame)
	    ((symbol? args)
	     (loop (list args) frame))
	    ((symbol? (car args))
	     (bind-values (ident type)
		(parse-ident (car args) src)
		(loop (cdr args) (cons ident frame))))
	    ((and (pair? (car args)) (symbol? (caar args)))
	     (bind-values (ident type)
		(parse-ident (caar args) src)
		(loop (cdr args) (cons ident frame))))
	    ((memq (car args) '(#!key #!optional #!rest))
	     (loop (cdr args) frame))
	    (else
	     (error/loc mod "Illegal formal parameter" (car args) src)))))
   
   (define (find-decl id mod::BglModule)
      ;; find the declaration of g in mod, might return false
      (hashtable-get (-> mod decls) (symbol->string! id)))
   
   (define (find-def id mod::BglModule)
      ;; find the definition of g in mod, might return false
      (hashtable-get (-> mod defs) (symbol->string! id)))
   
   (define (free-global!::pair-nil expr::symbol mod::BglModule globals src)
      (cond
	 ((find-decl expr mod)
	  =>
	  (lambda (decl::Decl)
	     (let ((mod::BglModule (-> decl mod)))
		(unless (eq? (-> decl scope) 'extern)
		   (trace-item "@decl id=" (-> decl id) " scope=" (-> decl scope))
		   (set-car! src
		      (localize `(@ ,(-> decl id) ,(-> mod id)) src)))
		(cons decl globals))))
	 ((find-def expr mod)
	  =>
	  (lambda (def::Def)
	     (trace-item "@def id=" (-> def id))
	     (set-car! src (localize `(@ ,(-> def id) ,(-> mod id)) src))
	     (cons def globals)))
	 (else
	  globals)))
   
   (define (binding-id b)
      (if (pair? b)
	  (bind-values (id ty) (parse-ident (car b) b) id)
	  (bind-values (id ty) (parse-ident b b) id)))
   
   (define (free-vars*!::pair-nil expr*::pair-nil env globals::pair-nil)
      (if (null? expr*)
	  globals
	  (free-vars*! (cdr expr*) env
	     (free-vars! (car expr*) env globals expr*))))
   
   (define (free-vars!::pair-nil expr env::pair-nil globals::pair-nil src)
      ;; Compute the list of the all the global variables used
      ;; inside the macro-expanded "expr" and patch the code so that it uses
      ;; fully qualified variable names.
      (match-case expr
	 ((atom ?-)
	  (cond
	     ((not (symbol? expr)) globals)
	     ((memq expr env) globals)
	     (else (free-global! expr mod globals src))))
	 ((quote . ?-)
	  '())
	 ((@ ?id ?mod)
	  (let ((mod (module5-find-module-by-id mod)))
	     (if (isa? mod BglModule)
		 (free-global! id mod globals src)
		 globals)))
	 ((-> ?e . ?rest)
	  (free-vars! e env globals (cdr expr)))
	 ((set! ?var ?val)
	  (free-vars*! (cdr expr) env globals))
	 ((if ?test ?then ?otherwise)
	  (free-vars*! (cdr expr) env globals))
	 ((begin . ?exprs)
	  (free-vars*! (cdr exprs) env globals))
	 ((lambda ?args . ?body)
	  (let ((nenv (append (args*->frame args expr) env)))
	     (free-vars! body nenv globals (cddr expr))))
	 ((let (and (? symbol?) ?loop) ?bindings . ?body)
	  (bind-values (id ty)
	     (parse-ident loop expr)
	     (let ((nenv (cons id (map binding-id bindings))))
		(free-vars! body nenv globals (cddr expr)))))
	 ((let ?bindings . ?body)
	  (let ((nenv (map binding-id bindings)))
	     (free-vars! body nenv globals (cddr expr))))
	 ((let* ?bindings . ?body)
	  (let loop ((bindings bindings)
		     (env env)
		     (globals globals))
	     (cond
		((null? globals)
		 (free-vars! body env globals (cddr expr)))
		((pair? (car bindings))
		 (let ((var (caar bindings))
		       (val (cdar bindings)))
		    (bind-values (id ty)
		       (parse-ident var (car bindings))
		       (loop (cdr bindings)
			  (cons id env)
			  (free-vars! val env globals val)))))
		(else
		 (bind-values (id ty)
		    (parse-ident (car bindings) bindings)
		    (loop (cdr bindings)
		       (cons id env)
		       globals))))))
	 (((or letrec letrec*) ?bindings . ?body)
	  (let ((nenv (append (map binding-id bindings) env)))
	     (let loop ((bindings bindings)
			(globals globals))
		(cond
		   ((null? bindings)
		    (free-vars! body nenv globals (cddr expr)))
		   ((pair? (car bindings))
		    (let ((val (cdar bindings)))
		       (loop (cdr bindings)
			  (free-vars! val env globals val))))
		   (else
		    (loop (cdr bindings) globals))))))
	 ((labels ?bindings . ?body)
	  (let* ((frame (map (lambda (b)
				(bind-values (id ty)
				   (parse-ident (car b) b)
				   id))
			   bindings))
		 (nenv (append frame env)))
	     (let loop ((bindings bindings)
			(globals globals))
		(cond
		   ((null? bindings)
		    (free-vars! body nenv globals (cddr expr)))
		   (else
		    (let* ((b (car bindings))
			   (frame (args*->frame (cadr b) b))
			   (nenv (append frame env)))
		       (loop (cdr bindings)
			  (free-vars! (cddr b) nenv globals (cddr b)))))))))
	 (((or pragma pragma/effect free-pragma static-pragma free-pragma/effect) . ?body)
	  (free-vars! body env globals (cdr expr)))
	 ((cast-null? . ?-)
	  globals)
	 ((case ?expr . ?clauses)
	  (let loop ((clauses clauses)
		     (globals (free-vars! expr env globals (cdr expr))))
	     (if (null? clauses)
		 globals
		 (let ((clause (car clauses)))
		    (loop (cdr clauses)
		       (free-vars! (cdr clauses) env globals (cdr clauses)))))))
	 ((define . ?id)
	  (error (-> mod id)
	     "inner define is illegal in inline functions"
	     expr))
	 (((or (kwote or) (kwote and)) . ?args)
	  (free-vars*! args env globals))
	 ((___bgl_private_stamp_mark . ?0)
	  globals)
	 (else
	  (free-vars*! expr env globals))))
   
   (define (inline-free-vars! def::Def)
      (match-case (-> def expr)
	 ((define-inline (?id . ?args) . ?body)
	  (free-vars! body (args*->frame args (-> def expr)) '()
	     (cddr (-> def expr))))
	 (else
	  '())))
   
   (define (export-hidden! d::Decl mod::BglModule)
      (set! (-> d scope) 'export)
      (set! (-> d attributes) (cons 'hidden (-> d attributes)))
      (hashtable-symbol-put! (-> mod exports) (-> d id) d))
   
   (define (export-hidden-global! d)
      (cond
	 ((isa? d Decl)
	  (unless (eq? (-> (cast::Decl d) scope) 'export)
	     (export-hidden! d mod)))
	 ((isa? d Def)
	  ;; d was a static global variable, must
	  ;; declare a fresh declaration
	  (let* ((d::Def d)
		 (id (-> d id))
		 (decl (instantiate::Decl
			  (id id)
			  (alias id)
			  (mod mod)
			  (scope 'export)
			  (def d)
			  (expr (-> d expr)))))
	     (set! (-> d decl) decl)
	     (hashtable-symbol-put! (-> mod decls) id decl)
	     (export-hidden! decl mod)))))
   
   (with-trace '__module5 "auto-export-hidden!"
      (trace-item "mod=" (-> mod id))
      (hashtable-for-each
	 (lambda (k decl::Decl)
	    (when (isa? (-> decl def) Def)
	       (let ((def::Def (-> decl def)))
		  (cond
		     ((eq? (-> def kind) 'inline)
		      (trace-item "inline " (-> decl id))
		      (let ((ds::pair-nil (inline-free-vars! def)))
			 ;; export all the global used by the inline function
			 (trace-item "free="
			    (map (lambda (d::Decl) (-> d id)) ds))
			 (for-each export-hidden-global! ds)))
		     ((isa? def KDef)
		      (trace-item "kdef " (-> decl id))
		      (let* ((kdef::KDef def)
			     (ctor (-> kdef ctor)))
			 (when (symbol? ctor)
			    ;; export the class constructor
			    (let* ((e (list ctor))
				   (ds::pair-nil (free-vars! ctor '() '() e)))
			       (when (pair? ds)
				  (class-info-ctor-set! (-> kdef ci)
				     `(@ ,ctor ,(-> mod id)))
				  (export-hidden-global! (car ds)))))
			 (for-each (lambda (prop)
				      (let* ((v (prop-info-value prop))
					     (e (prop-info-expr prop))
					     (ds::pair-nil (free-vars!  v '() '() e)))
					 (for-each export-hidden-global! ds)))
			    (class-info-properties (-> kdef ci)))
			 ))))))
          (-> mod exports))))
	 
;*---------------------------------------------------------------------*/
;*    collect-classes! ...                                             */
;*---------------------------------------------------------------------*/
(define (collect-classes! mod::BglModule)

   (define (klass-def name::bstring ci)
      (let ((id (string->symbol name)))
	 (instantiate::KDef
	    (id id)
	    (depth (class-info-depth ci))
	    (type 'class)
	    (kind 'class)
	    (ronly #t)
	    (ctor (class-info-ctor ci))
	    (expr (class-info-expr ci))
	    (registration (class-info-registration ci))
	    (super (when (class-info-super ci)
		      (class-info-id (class-info-super ci))))
	    (kkind (class-info-kind ci))
	    (ci ci)
	    (properties (filter-map (lambda (p)
				       (when (eq? (prop-info-class p) id)
					  `((id . ,(prop-info-id p))
					    (expr . ,(prop-info-expr p))
					    (type . ,(prop-info-type p))
					    (ronly . ,(prop-info-ronly? p))
					    (defvalue . ,(prop-info-defv? p))
					    (value . ,(prop-info-value p))
					    (get . ,(prop-info-get p))
					    (set . ,(prop-info-set p))
					    (vindex . ,(prop-info-vindex p))
					    (info . ,(prop-info-info p)))))
			   (class-info-properties ci))))))

   (define talias (create-hashtable :size 64 :weak 'open-string))

   (hashtable-for-each
      (lambda (k d::Decl)
	 (hashtable-put! talias
	    (symbol->string! (-> d id)) (symbol->string! (-> d alias))))
       (-> mod decls))
      
   (hashtable-for-each
      (lambda (k ci)
	 (with-access::BglModule mod (defs decls)
	    (let* ((name (symbol->string! (class-info-id ci)))
		   (alias (or (hashtable-get talias name) name))
		   (old (hashtable-get defs alias))
		   (decl (hashtable-get decls alias)))
	       (if old
		   (warning/loc mod
		      (format "Identifier ~s has already been declared" alias)
		      (with-access::Def old (expr) expr)
		      (with-access::Decl decl (expr) expr))
		   (let ((def (klass-def alias ci)))
		      (hashtable-put! defs alias def)
		      (if decl
			 (with-access::Decl decl (scope ronly (ddef def))
			    (set! ronly #t)
			    (with-access::Def def ((ddecl decl))
			       (set! ddef def)
			       (set! ddecl decl)))
			 ;; class needs to preserve the invariant that
			 ;; all class definitions have an associated declaration
			 (let* ((id (class-info-id ci))
				(aid (string->symbol alias))
				(decl (instantiate::Decl
					(id id)
					(alias aid)
					(expr (class-info-expr ci))
					(mod mod)
					(scope 'static)
					(ronly #t)
					(def def))))
			    (hashtable-put! decls alias decl)
			    (with-access::Def def ((ddecl decl))
			       (set! ddecl decl))))
		      def)))))
       (-> mod classes)))

;*---------------------------------------------------------------------*/
;*    collect-arrays! ...                                              */
;*---------------------------------------------------------------------*/
(define (collect-arrays! mod::BglModule)

   (define talias (create-hashtable :size 64 :weak 'open-string))
   
   (with-trace '__module5 "collect-arrays!"
      (trace-item "mod=" (-> mod id))
      (hashtable-for-each
         (lambda (name def::ADef)
            (with-access::BglModule mod (defs decls)
               (let* ((alias (or (hashtable-get talias name) name))
                      (old (hashtable-get defs alias))
                      (decl (hashtable-get decls alias)))
                  (if decl
                      (warning/loc mod
                         (format "Identifier ~s has already been declared" alias)
                         (with-access::Def old (expr) expr)
                         (with-access::Decl decl (expr) expr))
                      (begin
                         (hashtable-put! defs alias def)
                         (if decl
                             (with-access::Decl decl (scope ronly (ddef def))
                                (set! ronly #t)
                                (with-access::Def def ((ddecl decl))
                                   (set! ddef def)
                                   (set! ddecl decl)))
                             ;; array needs to preserve the invariant that
                             ;; all array definitions have an associated
                             ;; declaration
                             (let* ((id (string->symbol name))
                                    (aid (string->symbol alias))
                                    (decl (instantiate::Decl
                                             (id id)
                                             (alias aid)
                                             (expr def.expr)
                                             (mod mod)
                                             (scope 'static)
                                             (ronly #t)
                                             (def def))))
                                (hashtable-put! decls alias decl)
                                (with-access::Def def ((ddecl decl))
                                   (set! ddecl decl))))
                         def)))))
         (-> mod arrays))))

;*---------------------------------------------------------------------*/
;*    ronly! ...                                                       */
;*---------------------------------------------------------------------*/
(define (ronly! mod::BglModule)

   (define (args-id args)
      (cond
	 ((null? args)
	  '())
	 ((pair? args)
	  (if (not (symbol? (car args)))
	      (args-id (cdr args))
	      (bind-values (name type)
		 (parse-ident (car args) args)
		 (cons name (args-id (cdr args))))))
	 (else
	  (bind-values (name type)
	     (parse-ident args args)
	     (list name)))))

   (define (binding-id binding)
      (bind-values (name type)
	 (if (pair? binding)
	     (parse-ident (car binding) binding)
	     (parse-ident binding binding))
	 name))
	  
   (define (bindings-id bindings)
      (map binding-id bindings))
   
   (define (ronly-exprs! exprs env defs)
      (let loop ((exprs exprs))
	 (cond
	    ((pair? exprs)
	     (ronly-expr! (car exprs) env defs)
	     (ronly-exprs! (cdr exprs) env defs))
	    ((null? exprs)
	     #unspecified)
	    (else
	     (ronly-expr! exprs env defs)))))
	  
   (define (ronly-expr! expr env defs)
      (when (pair? expr)
	 (match-case expr
            ((quote . ?-)
             #unspecified)
	    ((set! (and (? symbol?) ?id) . ?val)
	     (ronly-expr! val env defs)
	     (let ((def (hashtable-get defs (symbol->string! id))))
		(when (isa? def Def)
		   (let ((l (memq id env)))
		      (unless (pair? l)
			 (with-access::Def def (ronly)
			    (when (eq? ronly #t)
			       (error/loc mod "Illegal assignment" id expr))
			    (set! ronly #f)))))))
	    ((define (and (? symbol?) ?id) ?expr)
	     (ronly-expr! expr env defs))
	    ((define ((and (? symbol?) ?id) . ?args) . ?body)
	     (ronly-exprs! body (append (args-id args) env) defs))
	    ((define-inline ((and (? symbol?) ?id) . ?args) . ?body)
	     (bind-values (name type)
		(parse-ident id (cadr expr))
		(let ((def (hashtable-get defs (symbol->string! name))))
		   (if (isa? def Def)
		       (with-access::Def def (ronly kind)
			  (unless (eq? ronly #unspecified)
			     (error/loc mod "Illegal inline function assignment"
				id expr))
			  (begin
			     (set! ronly #t)
			     (set! kind 'inline))))))
	     (ronly-exprs! body (append (args-id args) env) defs))
	    ((define-generic ((and (? symbol?) ?id) . ?args) . ?body)
	     (bind-values (name type)
		(parse-ident id (cadr expr))
		(let ((def (hashtable-get defs (symbol->string! name))))
		   (if (isa? def Def)
		       (with-access::Def def (ronly kind)
			  (unless (eq? ronly #unspecified)
			     (error/loc mod "Illegal generic function assignment"
				id expr))
			  (begin
			     (set! ronly #t)
			     (set! kind 'generic))))))
	     (ronly-exprs! body (append (args-id args) env) defs))
            ((define-method ((and (? symbol?) ?id) . ?args) . ?body)
	     (bind-values (name type)
		(parse-ident id (cadr expr))
		(let ((def (hashtable-get defs (symbol->string! name))))
		   (when (isa? def Def)
                      (with-access::Def def (ronly kind)
                         (set! ronly #t)))))
	     (ronly-exprs! body (append (args-id args) env) defs))
	    ((define-class (and (? symbol?) ?id) . ?-)
	     (bind-values (name type)
		(parse-ident id (cdr expr))
		(let ((def (hashtable-get defs (symbol->string! name))))
		   (if (isa? def Def)
		       (with-access::Def def (ronly kind)
			  (unless (eq? ronly #unspecified)
			     (error/loc mod "Illegal class assignment"
				id expr))
			  (begin
			     (set! ronly #t)
			     (set! kind 'class)))))))
            ((define-array (and (? symbol?) ?id) . ?-)
             (bind-values (name type)
		(parse-ident id (cdr expr))
		(let ((def (hashtable-get defs (symbol->string! name))))
		   (if (isa? def Def)
		       (with-access::Def def (ronly kind)
			  (unless (eq? ronly #unspecified)
			     (error/loc mod "Illegal array assignment"
				id expr))
			  (begin
			     (set! ronly #t)
			     (set! kind 'array)))))))
	    ((begin . ?exprs)
	     (ronly-exprs! exprs env defs))
	    ((lambda ?args . ?exprs)
	     (ronly-exprs! exprs (append (args-id args) env) defs))
	    ((let (and (? symbol?) ?loop) ?bindings . ?exprs)
	     (bind-values (name type)
		(parse-ident loop (cdr expr))
		(let ((nenv (cons name (append (bindings-id bindings) env))))
		   (ronly-exprs! exprs nenv defs))))
	    (((or let let* letrec letrec*) ?bindings . ?exprs)
	     (let ((nenv (append (bindings-id bindings) env)))
		(ronly-exprs! exprs nenv defs)))
            ((case ?expr . ?clauses)
             (ronly-exprs! expr env defs)
             (for-each (lambda (c) (ronly-exprs! (cdr c) env defs)) clauses))
	    (else
	     (ronly-exprs! expr env defs)))))
	 
   (with-access::BglModule mod (body defs)
      (for-each (lambda (expr)
		   (ronly-expr! expr '() defs))
	 body)
      (hashtable-for-each
	 (lambda (k d)
	    (with-access::Def d (ronly expr kind)
	       (when (eq? ronly #unspecified)
		  (set! ronly #t)
		  (match-case expr
		     ((define ?- (lambda . ?-))
		      (set! kind 'procedure))
		     ((define (?- . ?-) . ?-)
		      (set! kind 'procedure))))))
          defs)))

;*---------------------------------------------------------------------*/
;*    module5-checksum ...                                             */
;*---------------------------------------------------------------------*/
(define (module5-checksum! mod::BglModule)
   
   (define (add-hash n checksum)
      (bit-and #xffffff (+fx n checksum)))
   
   (define (scope-number scope)
      (case scope
	 ((export) 124)
	 ((static) 23544)
	 (else 8843)))
   
   (define (kind-number kind)
      (case kind
	 ((procedure) 98)
	 ((inline) 2443)
	 ((generic) 223)
	 ((class) 33455)
	 ((variable) 8739284)
	 (else 3493)))
   
   (with-access::BglModule mod (defs decls checksum)
      (when (<fx checksum 0)
	 (let ((cs 0))
	    (hashtable-for-each
	       (lambda (k d)
		  (with-access::Def d (kind decl)
		     (when (isa? decl Decl)
			(with-access::Decl decl (alias scope)
			   (when (eq? scope 'export)
			      (set! cs (add-hash 1 cs))
			      (set! cs (add-hash (scope-number scope) cs))
			      (set! cs (add-hash (get-hashnumber alias) cs))
			      (set! cs (add-hash (get-hashnumber k) cs))
			      (set! cs (add-hash (kind-number kind) cs)))))))
                defs)
	    (set! checksum cs)))
      mod))

;*---------------------------------------------------------------------*/
;*    error/loc ...                                                    */
;*---------------------------------------------------------------------*/
(define (error/loc mod msg obj container)
   (let ((id (if (isa? mod BglModule)
		 (with-access::BglModule mod (id) id)
		 "module5")))
      (match-case (cond
		   ((epair? obj) (cer obj))
		   ((epair? container) (cer container))
		   (else #f))
	 ((at ?fname ?loc) (error/location id msg obj fname loc))
	 (else (error id msg obj)))))

;*---------------------------------------------------------------------*/
;*    warning/loc ...                                                  */
;*---------------------------------------------------------------------*/
(define (warning/loc mod msg obj container)
   (let ((id (if (isa? mod BglModule)
		 (with-access::BglModule mod (id) id)
		 "module5")))
      (match-case (cond
		   ((epair? obj) (cer obj))
		   ((epair? container) (cer container))
		   (else #f))
	 ((at ?fname ?loc) (warning/location fname loc id msg))
	 (else (warning id msg " -- " obj)))))

;*---------------------------------------------------------------------*/
;*    for-each-expr ...                                                */
;*---------------------------------------------------------------------*/
(define (for-each-expr proc lst)
   (let loop ((lst lst))
      (when (pair? lst)
	 (proc (car lst) lst)
	 (loop (cdr lst)))))

;*---------------------------------------------------------------------*/
;*    module5-get-decl ...                                             */
;*---------------------------------------------------------------------*/
(define (module5-get-decl mod::BglModule id src)
   (with-access::BglModule mod (decls (mid id))
      (let ((decl (hashtable-get decls (symbol->string! id))))
	 (if (isa? decl Decl)
	     decl
	     (error/loc mod "Cannot find declaration" id src)))))

;*---------------------------------------------------------------------*/
;*    module5-get-decl* ...                                            */
;*    -------------------------------------------------------------    */
;*    May return a local or imported declaration.                      */
;*---------------------------------------------------------------------*/
(define (module5-get-decl* mod::BglModule id src)
   (with-access::BglModule mod (decls imports defs (mid id))
      (let ((decl (hashtable-get decls (symbol->string! id))))
	 (if (isa? decl Decl)
	     decl
	     (let ((decl (hashtable-get imports (symbol->string! id))))
		(if (isa? decl Decl)
		    decl
		    (let ((def (hashtable-get defs (symbol->string! id))))
		       (if (isa? def Def)
			   (with-access::Def def (decl)
			      (if (isa? decl Decl)
				  decl
				  (error/loc mod "Cannot find declaration" id src)))
			   (error/loc mod "Cannot find declaration" id src)))))))))

;*---------------------------------------------------------------------*/
;*    module5-get-def ...                                              */
;*---------------------------------------------------------------------*/
(define (module5-get-def mod::BglModule id src)
   (with-access::BglModule mod (defs decls (mid id) resolved)
      (unless resolved
	 (error/loc mod "Module definitions not resolved yet" id #f))
      (let ((def (hashtable-get defs (symbol->string! id))))
	 (if (isa? def Def)
	     def
	     (error/loc mod "Cannot find definition" id src)))))

;*---------------------------------------------------------------------*/
;*    module5-get-export-def ...                                       */
;*---------------------------------------------------------------------*/
(define (module5-get-export-def mod::BglModule id #!optional src)
   (with-access::BglModule mod (exports (mid id) resolved defs decls)
      (if resolved
	  (let ((decl (hashtable-get exports (symbol->string! id))))
	     (if (isa? decl Decl)
		 (with-access::Decl decl (def expr (dmod mod))
		    (if (isa? def Def)
			def
			(error/loc mod "Cannot find exported definition"
			   `(@ ,id ,mid) expr)))
		 (error/loc mod "Cannot find exported declaration"
		    `(@ ,id ,mid) src)))
	  (error/loc mod "Module definitions not resolved yet" id src))))

;*---------------------------------------------------------------------*/
;*    define-class-expander ...                                        */
;*---------------------------------------------------------------------*/
(define (define-class-expander mod::BglModule xenv)

   (define (append-properties sp cp)
      ;; Same as append but for virtual property. If a virtual property
      ;; is overriden by the cp, use that version instead of the one
      ;; of the super class
      (let loop ((sp sp)
		 (cp cp))
	 (cond
	    ((null? sp)
	     cp)
	    ((prop-info-virtual? (car sp))
	     (let* ((s (car sp))
		    (p (find (lambda (p)
			       (eq? (prop-info-id p) (prop-info-id s)))
			  cp)))
		(if p
		    (cons p (loop (cdr sp) (remq p cp)))
		    (cons (car sp) (loop (cdr sp) cp)))))
	    (else
	     (cons (car sp) (loop (cdr sp) cp))))))
   
   (lambda (x e)
      (let ((ci (parse-class x mod)))
	 ;; bind the class in the module
	 (let ((o (module5-get-class mod (class-info-id ci))))
	    (if o
		(warning/loc mod
		   (format "Class \"~a\" has already been declared in module ~a"
		      (class-info-id ci) (-> mod id))
		   x x)
		(module5-bind-class! mod (class-info-id ci) ci)))
	 ;; check the super class
	 (when (class-info-super ci)
	    (let ((si (or (module5-get-class mod (class-info-super ci))
			  (module5-get-native-class mod (class-info-super ci)))))
	       (if si
		   ;; update the super class info and add additional props
		   (begin
		      (class-info-super-set! ci si)
		      (class-info-properties-set! ci
			 (append-properties (class-info-properties si)
			    (class-info-properties ci)))
		      (cond
			 ((class-info-ctor ci)
			  ;; use the class ctor
			  (class-info-register-ctor-set! ci
			     (class-info-ctor ci)))
			 ((class-info-register-ctor si)
			  ;; use the super class ctor
			  (if (hashtable-contains? (-> mod imports)
				 (symbol->string! (class-info-id si)))
			      ;; imported class
			      (begin
				 (class-info-ctor-set! ci
				    `((@ class-constructor __object)
				      ,(class-info-id ci)))
				 (class-info-register-ctor-set! ci
				    `((@ class-constructor __object)
				      ,(class-info-id si))))
			      ;; local class
			      (begin
				 (class-info-ctor-set! ci
				    (class-info-ctor si))
				 (class-info-register-ctor-set! ci
				    (class-info-ctor si)))))))
		   (error/loc mod
		      (format "Cannot find \"~a\" super class"
			 (class-info-id ci))
		      (class-info-super ci) x))))
	 ;; install the expanders
	 (install-class-expanders ci xenv mod)
	 ;; expanded class registration form (move to expand-and-resolve
	 ;; after all class expansions).
	 #unspecified)))

;*---------------------------------------------------------------------*/
;*    install-class-expanders ...                                      */
;*---------------------------------------------------------------------*/
(define (install-class-expanders ci xenv mod::BglModule)
   (with-trace '__module5 "install-class-expanders"
      (trace-item "ci=" (class-info-id ci))
      (install-module5-lazy-expander xenv
	 (string->symbol (format "instantiate::~a" (class-info-id ci)))
	 #f (lambda () (instantiate-expander ci mod)))
      (install-module5-lazy-expander xenv
	 (string->symbol (format "duplicate::~a" (class-info-id ci)))
	 #f (lambda () (duplicate-expander ci mod)))
      (install-module5-lazy-expander xenv
	 (string->symbol (format "with-access::~a" (class-info-id ci)))
	 #f (lambda () (with-access-expander ci mod)))
      (when (eq? (class-info-kind ci) 'define-wide-class)
	 (install-module5-lazy-expander xenv
	    (string->symbol (format "widen!::~a" (class-info-id ci)))
	    #f (lambda () (widen-expander ci mod))))))

;*---------------------------------------------------------------------*/
;*    include-expander ...                                             */
;*---------------------------------------------------------------------*/
(define (include-expander mod::BglModule)
   (lambda (x e)
      (match-case x
	 ((include ?path)
	  (cond
	     ((module5-resolve-path path (-> mod path))
	      =>
	      (lambda (f)
		 `(begin
		     ,@(map (lambda (x) (e x e))
			  (call-with-input-file f
			     (lambda (p) (port->sexp-list p #t)))))))
	     (else
	      (error/loc mod "Cannot find include file" path x))))
	 (else
	  (error/loc mod "Wrong include format" x x)))))

;*---------------------------------------------------------------------*/
;*    define-array-expander ...                                        */
;*---------------------------------------------------------------------*/
(define (define-array-expander mod::BglModule xenv)
   (with-trace '__module5 "define-array-expander"
      (lambda (x e)
         (match-case x
            ((define-array (and ?id (? symbol?)) (and ?item (? symbol?)))
             (bind-values (_ ty)
                (parse-ident item x)
                (let* ((name (symbol->string! id))
                       (old (hashtable-get (-> mod defs) name)))
                   (if old
                       (error/loc mod
                          (format "Identifier ~s has already been declared" name)
                          (with-access::Def old (expr) expr)
                          x)
                       (let ((def (instantiate::ADef
                                     (kind 'array)
                                     (id id)
                                     (item ty)
                                     (expr x))))
                          (hashtable-put! (-> mod defs) name def)
                          (hashtable-put! (-> mod arrays) name def)
                          (install-array-expanders id ty xenv mod))))
                #unspecified))
            (else
             (error/loc mod "Wrong array declaration" x x))))))
            
;*---------------------------------------------------------------------*/
;*    install-array-expanders ...                                      */
;*---------------------------------------------------------------------*/
(define (install-array-expanders id ty xenv mod::BglModule)
   
   (define (new-array-expander x e)
      (let ((nx (match-case x
                   ((?- ?val ?init)
                    (let* ((a (gensym))
                           (ta (string->symbol (format "~a::~a" a id))))
                       `(let ((,ta ($array-allocate ,id ,val)))
                           (array-fill! ,a ,init)
                           ,a)))
                   (else
                    (error/loc mod "Illegal form" x x)))))
         (e (localize nx x) e)))
   
   (install-module5-lazy-expander xenv
      (string->symbol (format "new::~a" id))
      #f (lambda () new-array-expander)))

;*---------------------------------------------------------------------*/
;*    module5-get-class ...                                            */
;*---------------------------------------------------------------------*/
(define (module5-get-class mod::BglModule id::symbol)
   (hashtable-get (-> mod classes) (symbol->string! id)))

;*---------------------------------------------------------------------*/
;*    module5-get-array ...                                            */
;*---------------------------------------------------------------------*/
(define (module5-get-array mod::BglModule id::symbol)
   (hashtable-get (-> mod arrays) (symbol->string! id)))

;*---------------------------------------------------------------------*/
;*    module5-get-native-class ...                                     */
;*    -------------------------------------------------------------    */
;*    Native classes are those already defined in the runtime system   */
;*    and that are never explicitly imported by the module. For        */
;*    instance there are the "object" or "&execption" classes.         */
;*---------------------------------------------------------------------*/
(define (module5-get-native-class mod::BglModule id::symbol)
   
   (define (native-prop-info f)
      (prop-info (class-field-name f)
	 ;; type
	 (class-field-type f)
	 ;; class
	 id
	 ;; defv?
	 (class-field-default-value? f)
	 ;; ronly?
	 (not (class-field-mutable? f))
	 ;; virtual?
	 (class-field-virtual? f)
	 ;; get
	 (class-field-accessor f)
	 ;; set
	 (class-field-mutator f)
	 ;; value
	 (class-field-default-value f)
	 ;; expr
	 #unspecified
	 ;; vindex
	 (class-field-index f)
	 ;; info
	 (class-field-info f)))
   
   (define (native-class-info id)
      (when (class-exists id)
	 (let ((k (find-class id)))
	    (when (class? k)
	       (let* ((super (class-super k))
		      (props (vector->list (class-all-fields k)))
		      (ci (class-info id
			     ;; depth
			     (class-depth k)
			     ;; super
			     (when super (class-name super))
			     ;; kind
			     'define-class
			     ;; ctor
			     #f
			     ;; properties
			     (filter-map (lambda (f)
					    (unless (class-field-virtual? f)
					       (native-prop-info f)))
				props)
			     ;; registration
			     #unspecified
			     ;; expr
			     #unspecified
			     ;; register-ctor
			     #f
			     ;; vproperties
			     (filter-map (lambda (f)
					    (when (class-field-virtual? f)
					       (native-prop-info f)))
				props)
                             ;; the module
                             mod)))
		  ci)))))
   
   (synchronize module-mutex
      (or (hashtable-get *native-class-table* (symbol->string! id))
	  (let ((k (native-class-info id)))
	     (when k
		(hashtable-put! *native-class-table* (symbol->string! id) k)
		k)))))

;*---------------------------------------------------------------------*/
;*    module5-bind-class! ...                                          */
;*---------------------------------------------------------------------*/
(define (module5-bind-class! mod::BglModule id::symbol ci)
   (with-trace '__module5 "module5-bind-class!"
      (trace-item "class=" id " module=" (-> mod id))
      (hashtable-put! (-> mod classes) (symbol->string! id) ci)))

;*---------------------------------------------------------------------*/
;*    module5-bind-array! ...                                          */
;*---------------------------------------------------------------------*/
(define (module5-bind-array! mod::BglModule id::symbol of)
   (with-trace '__module5 "module5-bind-array"
      (trace-item "array=" id " module=" (-> mod id))
      (tprint "MODULE5-BIND-ARRAY id=" id " of=" of)
      (hashtable-put! (-> mod arrays) (symbol->string! id) of)))

;*---------------------------------------------------------------------*/
;*    localize ...                                                     */
;*---------------------------------------------------------------------*/
(define (localize new old)
   (if (epair? old)
       (econs (car new) (cdr new) (cer old))
       new))   

;*---------------------------------------------------------------------*/
;*    hashtable-symbol-get ...                                         */
;*---------------------------------------------------------------------*/
(define (hashtable-symbol-get table id)
      (hashtable-get table (symbol->string! id)))

;*---------------------------------------------------------------------*/
;*    hashtable-symbol-put! ...                                        */
;*---------------------------------------------------------------------*/
(define (hashtable-symbol-put! table id d)
   (hashtable-put! table (symbol->string! id) d))
