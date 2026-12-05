;;; -*- Mode: Lisp; Syntax: Ansi-Common-Lisp; Package: CL-USER; Base: 10 -*-
;;;
;;; DLMAPS on a Symbolics Lisp machine: Genera 8.3 with CLIM 2.0.  This takes
;;; the place of dlmaps-sysdcl.lisp and its (DLMAPS): it reads the system
;;; definitions from dlmaps-sysdcl.lisp, query/queries-sysdcl.lisp and
;;; lracer/lracer-sysdcl.lisp, and compiles (when the source is newer) and
;;; loads the same files in the same order.
;;;
;;; Put DLMAPS on the machine (the distribution of Symbolics-XL1200-Programs,
;;; or genera-upload.sh), then in a Lisp Listener:
;;;
;;;   Load File SYS:CONTRIBUTED;DLMAPS;DLMAPS-GENERA-SYSDCL.LISP
;;;   (fcl-user::load-dlmaps)
;;;
;;; (or wherever DLMAPS is, e.g. XL1200:>lispm>dlmaps>).  The loader takes
;;; DLMAPS's directory from its own.

(in-package cl-user)

;;; ANSI CL-USER (FUTURE-COMMON-LISP-USER): "CL-USER" in a Listener can mean
;;; Genera's older COMMON-LISP-USER.
(defparameter *dlmaps-package* *package*)

;;; DLMAPS's directory: the one this file is in.  The binaries get the machine's
;;; type (IBIN on Ivory, VBIN on Open Genera).
(defparameter *dlmaps-directory*
  (let ((here (or *load-truename* (error "Load this file with Load File."))))
    (make-pathname :name nil :type nil :version nil :defaults here)))

;;; The type of the source files, as the file system writes it.
(defparameter *dlmaps-source-type* (pathname-type *load-truename*))

(defun dlmaps-subdirectory (names &optional wild)
  "The directory NAMES (strings) below DLMAPS's, with :WILD-INFERIORS when WILD.
Genera's own case (upper) for the names, which a host's pathnames turn into
its customary case."
  (make-pathname :directory (append (pathname-directory *dlmaps-directory*)
                                    (mapcar #'string-upcase names)
                                    (when wild '(:wild-inferiors)))
                 :name nil :type nil :version nil :defaults *dlmaps-directory*))

;;; The logical hosts that dlmaps-sysdcl.lisp and the code use, each translated
;;; to its directory on the machine.
;;;
;;; Genera merges a logical pathname without a directory, such as
;;; "maps:small.sqd", with the directory of the last physical default
;;; (MAPS:LISPM;SMALL.SQD).  The map host MAPS is flat: any directory of its
;;; translates to its one directory.

(defun define-dlmaps-host (host subdirectories &optional flat)
  (fs:set-logical-pathname-host
    host
    :translations
    `((,(concatenate 'string host ":**;*.*.*")
       ,(namestring (make-pathname :name :wild :type :wild :version :wild
				   :defaults (dlmaps-subdirectory subdirectories (not flat))))))))

(defparameter *dlmaps-hosts*
  '(("DLMAPS" ()) ("BASE" ())
    ("NRQL-DEV" ("query")) ("NRQL" ("query")) ("LRACER" ("lracer"))
    ("DL-TEST" ("prover" "dl-benchmark-suite")) ("MAPS" ("maps") :flat)
    ;; prover;midelora-lubm's LUBM data and benchmark results (not copied).
    ("DISS" ("prover" "diss"))))

(dolist (host *dlmaps-hosts*)
  (apply #'define-dlmaps-host host))

(defun dlmaps-physical (name)
  "The physical pathname of NAME (\"dlmaps:prover;settings.lisp\").  Genera
merges a logical pathname without a directory with the default directory, so
the loader translates the names itself.  As in dlmaps-sysdcl.lisp, DLMAPS:CODE;
is the top directory (demo.lisp)."
  (let* ((colon (position #\: name))
	 (host (assoc (subseq name 0 colon) *dlmaps-hosts* :test #'string-equal))
	 (rest (subseq name (1+ colon))))
    (when (and (string-equal (first host) "DLMAPS")
	       (> (length rest) 5)
	       (string-equal "code;" rest :end2 5))
      (setq rest (subseq rest 5)))
    (let* ((parts (loop for start = 0 then (1+ end)
			for end = (position #\; rest :start start)
			collect (subseq rest start end)
			while end))
	   (file (car (last parts)))
	   (dot (position #\. file :from-end t))
	   (type (and dot (subseq file (1+ dot)))))
      (make-pathname :directory (pathname-directory
				  (dlmaps-subdirectory (append (second host) (butlast parts))))
		     :name (string-upcase (if dot (subseq file 0 dot) file))
		     ;; .lisp: the type as the file system writes it
		     :type (if (and type (not (string-equal type "lisp")))
			       (string-upcase type)
			       *dlmaps-source-type*)
		     :version :newest
		     :defaults *dlmaps-directory*))))

;;; Many generic functions of MiDeLoRa, DLMAPS's prover, have methods with &KEY
;;; and methods with &REST but no &KEY, e.g. REGISTER-CHOICE-POINTS on a list,
;;; which applies itself to each element with the same keyword arguments.  By
;;; CLHS 7.6.5 a method with &REST but no &KEY accepts no keywords, so when it
;;; is the only applicable method a call with keywords is an error, and Genera
;;; signals ":ERROR-P is not a valid keyword"; Allegro and LispWorks accept the
;;; call.  This advice makes Genera's CLOS accept it too: when an applicable
;;; method has &REST but no &KEY, all keywords are allowed.

(si::advise clos-internals::keyword-information :around dlmaps-rest-methods nil
  (if (some #'(lambda (method)
		(multiple-value-bind (required optional rest keysp)
		    (clos-internals::lambda-list-components (clos:method-lambda-list method))
		  (declare (ignore required optional))
		  (and rest (not keysp))))
	    (second si::arglist))
      (values t t)
      :do-it))

;;; A DEFSTRUCT slot without an initform has no specified value until it is set
;;; (CLHS DEFSTRUCT).  Allegro and LispWorks make it NIL, and MiDeLoRa relies on
;;; that, e.g. for PREVIOUS-ACTION of the first action (prover;kernel16).
;;; Genera leaves it unbound ("Slot PREVIOUS-ACTION is unbound").  This advice
;;; makes the constructors of structures compiled from now on put NIL there, as
;;; Genera already does for list and vector structures.

(si::advise clos-internals::defstruct-compute-constructor :before dlmaps-nil-slots nil
  (unless (member :default-value (cddr si::arglist))
    (setq si::arglist (append si::arglist '(:default-value nil)))))

;;; Code compiled before that advice still leaves such slots unbound: Genera
;;; inlines a structure's constructor into its callers.  Reading an unbound slot
;;; traps, and the trap handler returns what SLOT-UNBOUND returns
;;; (debugger;itrap, DECODE-MEMORY-DATA-ERROR), so read NIL there too.  This
;;; holds for all structures in this world, where it would otherwise be an error.

(defmethod clos:slot-unbound ((class clos:structure-class) instance slot-name)
  (declare (ignore instance slot-name))
  nil)

;;; The features of (DLMAPS) and queries-sysdcl.lisp, with CLIM, which is in
;;; the world.  :MULTIPROCESS-QUERIES is left out: nRQL then answers queries in
;;; the calling process.

(dolist (feature '(:dlmaps :nrql-dev :midelora :lracer :owl-datatype-support :clim))
  (pushnew feature *features*))

;;; DEFINE-SYSTEM records the components; the original files' system
;;; definitions are read and evaluated, nothing else in them.

(defvar *dlmaps-systems* (make-hash-table))

(defmacro define-system (name (&key default-pathname pretty-name subsystem) components)
  (declare (ignore pretty-name subsystem))
  `(setf (gethash ',name *dlmaps-systems*) (list ,default-pathname ',components)))

(defun read-definitions (file &optional (operators '("(define-system" "(defparameter")))
  "Evaluate the top-level forms of FILE that start a line with one of OPERATORS."
  (let ((text (with-open-file (s (dlmaps-physical (concatenate 'string "DLMAPS:" file)))
		(let ((out (make-string-output-stream)))
		  (loop for line = (read-line s nil nil)
			while line do (write-line line out))
		  (get-output-stream-string out))))
	(*package* *dlmaps-package*))
    (dolist (operator operators)
      (loop for start = 0 then (1+ pos)
	    for pos = (search operator text :start2 start)
	    while pos
	    when (or (zerop pos) (char= (char text (1- pos)) #\Newline))
	      do (eval (read-from-string text t nil :start pos))))))

(defun system-files (name &optional (seen (make-hash-table)))
  "The files of system NAME in load order, each system once."
  (unless (gethash name seen)
    (setf (gethash name seen) t)
    (destructuring-bind (default components)
	(or (gethash name *dlmaps-systems*) (error "No system ~S" name))
      (labels ((walk (c)
		 (cond ((stringp c) (list (concatenate 'string default c)))
		       ((symbolp c) (system-files c seen))
		       ((consp c) (mapcan #'walk (rest c))))))  ; :serial, :parallel
	(walk components)))))

(defvar *dlmaps-files* nil)

(defun dlmaps-files ()
  (clrhash *dlmaps-systems*)
  (read-definitions "dlmaps-sysdcl.lisp" '("(define-system"))
  (read-definitions "query;queries-sysdcl.lisp" '("(define-system"))
  (read-definitions "lracer;lracer-sysdcl.lisp" '("(defparameter"))
  (setq *dlmaps-files*
	(append (list "DLMAPS:genera-patches")   ; CLIM work-arounds
		(mapcar #'(lambda (name) (concatenate 'string "LRACER:" name))
			(symbol-value '*lracer-filenames*))
		(system-files 'dlmaps))))

;;; The compiler recurses deeply on a prover's code (DEFINE-PROVER nests the
;;; rules), deeper than a listener's control stack: compiling ALCHN's init
;;; code stopped Lisp ("Error printing ... in extra stack mode").  So files
;;; are compiled in a process of their own, with a big control stack, while
;;; the caller waits.  It uses the caller's window, so its output and an
;;; error's debugger show up there.

(defun compile-with-big-stack (source)
  (let ((terminal *terminal-io*)
	(output *standard-output*)
	(readtable *readtable*)
	(package *package*)
	(features *features*)
	(print-level *print-level*)
	(print-length *print-length*)
	(done nil))
    (process:make-process
      "DLMAPS compiler"
      :regular-pdl-size 300000
      :absolute-control-stack-limit 2000000
      :initial-function
      #'(lambda ()
	  (let ((*terminal-io* terminal)
		(*standard-output* output)
		(*error-output* output)
		(*trace-output* output)
		(*readtable* readtable)
		(*package* package)
		(*features* features)
		(*print-level* print-level)
		(*print-length* print-length)
		(si:inhibit-fdefine-warnings :just-warn))
	    (unwind-protect (compile-file source)
	      (setq done t)))))
    (process:process-wait "Compile" #'(lambda () done))))

(defun load-dlmaps (&key recompile (from 0) to skip (files (dlmaps-files)))
  "Compile what is newer than its binary and load it all.  FROM skips the first
files, to go on after an error, or starts at the file whose name contains FROM;
TO stops before file number TO, or before the file whose name contains TO; SKIP
lists parts of file names to leave out.  FILES replaces the list of files, e.g.
with (\"dlmaps:map-viewer;interface\")."
  (let ((si:inhibit-fdefine-warnings :just-warn)
	;; Genera reads a file without an attribute line (-*- ... -*-) with the
	;; current readtable and package: make them ANSI Common Lisp's.
	(*readtable* (si:lisp-syntax-readtable (si:find-lisp-syntax :ansi-common-lisp)))
	(*package* *dlmaps-package*)
	;; The compiler prints the form in some of its messages: keep them short.
	(*print-level* 6)
	(*print-length* 12))
    (when (stringp from)
      (setq from (position from files :test #'(lambda (part name) (search part name :test #'char-equal)))))
    (when (stringp to)
      (setq to (position to files :test #'(lambda (part name) (search part name :test #'char-equal)))))
    (loop for name in (nthcdr from files)
	  for i from from below (or to most-positive-fixnum)
	  unless (some #'(lambda (part) (search part name :test #'char-equal)) skip)
	  do (let* ((source (dlmaps-physical (concatenate 'string name ".lisp")))
		    (binary (compile-file-pathname source)))
	       (format t "~&;;; ~D ~A~%" i name)
	       (when (or recompile
			 (not (probe-file binary))
			 (> (file-write-date source) (file-write-date binary)))
		 (compile-with-big-stack source))
	       (load binary)))))
