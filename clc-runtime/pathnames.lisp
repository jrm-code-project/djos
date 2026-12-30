;;; -*- mode: lisp; -*-
;;; Pathnames and files (CLHS 19, 20, 24.1).  Physical namestrings use the Unix syntax of the data
;;; volume ("/dir/sub/name.type"); logical pathnames the standard one ("HOST:DIR;NAME.TYPE.1").
;;; Files live on a volume in memory (a table from namestring to contents) until the storage stack
;;; is reachable from CLC code; OPEN, LOAD and COMPILE-FILE work on it.

(in-package "DJOS-SYSTEM")

(defstruct (pathname (:constructor build-pathname (host device directory name type version))
                     (:conc-name pathname/) (:predicate pathnamep) (:copier nil) (:print-object print-pathname))
  "Physical or logical file designator split into host, device, directory, name, type and version."
  (host nil :read-only t) (device nil :read-only t) (directory nil :read-only t)
  (name nil :read-only t) (type nil :read-only t) (version nil :read-only t))

(defstruct (logical-pathname (:conc-name logical-pathname/) (:predicate logical-pathname?) (:include pathname)
                             (:constructor make-logical-pathname (host device directory name type version))
                             (:copier nil) (:print-object print-pathname))
  "Pathname whose logical host selects the translation rules for a physical pathname.")

(defvar *logical-hosts* (make-hash-table :test 'equal) "logical host name -> translations")

(defun print-pathname (pathname stream)
  "Print a plain namestring or an escaped #P literal, checking round-trip equality in readable mode."
  ;; readably only when the namestring parses back to an equal pathname (".txt" is a name; a
  ;; namestring has no version, and directory (:RELATIVE) reads back as NIL)
  (when (and *print-readably*
             (not (ignore-errors (equal (parse-namestring (namestring pathname)) pathname))))
    (error 'print-not-readable :object pathname))
  (if (or *print-escape* *print-readably*)
      (progn (write-string "#P" stream) (prin1 (namestring pathname) stream))
      (write-string (namestring pathname) stream)))

(defun pathname-equal (a b)
  "Compare all six pathname components and whether the pathnames are logical.  A physical file has only its newest
version, so for one no version and :NEWEST are the same: its namestring cannot tell them apart."
  (and (equal (pathname-host a) (pathname-host b))
       (equal (pathname-device a) (pathname-device b))
       (equal (pathname-directory a) (pathname-directory b))
       (equal (pathname-name a) (pathname-name b))
       (equal (pathname-type a) (pathname-type b))
       (eq (logical-pathname? a) (logical-pathname? b))
       (or (equal (pathname-version a) (pathname-version b))
           (and (not (logical-pathname? a))
                (member (pathname-version a) '(nil :newest)) (member (pathname-version b) '(nil :newest))
                t))))

(defvar *default-pathname-defaults* (build-pathname nil nil '(:absolute) nil nil nil)
  "Default pathname for merging incomplete file specifications, initially the root directory.")

;;; ---- parsing

(defun split-string (string separator)
  "Split STRING at each occurrence of SEPARATOR, retaining empty fields."
  (let ((parts '()) (start 0))
    (dotimes (i (length string))
      (when (char= (char string i) separator)
        (push (subseq string start i) parts)
        (setq start (+ i 1))))
    (push (subseq string start) parts)
    (nreverse parts)))

(defun wild-word (word &optional (inferiors-allowed nil))
  "Convert a single star to :WILD and, when allowed, a double star to :WILD-INFERIORS."
  (cond ((string= word "*") :wild)
        ((and inferiors-allowed (string= word "**")) :wild-inferiors)
        (t word)))

(defun parse-physical-namestring (string)
  "Parse slash-separated directories, parent markers and a final name and optional extension."
  (if (string= string "")
      (build-pathname nil nil nil nil nil nil)
      (let* ((absolute (char= (char string 0) #\/))
             (parts (split-string (if absolute (subseq string 1) string) #\/))
             (file (car (last parts)))
             (directories (mapcan (lambda (part)
                                    (cond ((or (string= part "") (string= part ".")) '())
                                          ((string= part "..") (list :up))
                                          (t (list (wild-word part t)))))
                                  (butlast parts))))
        (let ((directory (cond (absolute (cons :absolute directories))
                               (directories (cons :relative directories))
                               (t nil)))
              (name nil) (type nil))
          (cond ((string= file "") nil)
                ((string= file "..") (setq directory (append (or directory (list :relative)) (list :up))))
                ((string= file ".") nil)
                (t (let ((dot (position #\. file :from-end t)))
                     (if (and dot (> dot 0))
                         (setq name (wild-word (subseq file 0 dot)) type (wild-word (subseq file (+ dot 1))))
                         (setq name (wild-word file))))))
          (build-pathname nil nil directory name type nil)))))

(defun logical-host-prefix (string)
  "Return the uppercase host before a colon if it has registered translations."
  (let ((colon (position #\: string)))
    (and colon
         (let ((host (string-upcase (subseq string 0 colon))))
           (and (nth-value 1 (gethash host *logical-hosts*)) host)))))

(defun parse-logical-namestring (string host)
  "Parse uppercase logical components for HOST, including semicolon directories and a version."
  (let* ((colon (position #\: string))
         (rest (string-upcase (if colon (subseq string (+ colon 1)) string)))
         (parts (split-string rest #\;))
         (file (car (last parts)))
         ;; no directory is the root, as for any directory without a leading ; (CLHS 19.3.1)
         (directory (list :absolute)))
    (when (cdr parts)
      (setq directory (if (string= (first parts) "") (list :relative) (list :absolute)))
      (dolist (d (butlast parts))
        (unless (string= d "")
          (setq directory (append directory (list (wild-word d t)))))))
    (let* ((fields (split-string file #\.))
           (name (if (string= (first fields) "") nil (wild-word (first fields))))
           (type (and (cdr fields) (wild-word (second fields))))
           (version (and (cddr fields)
                         (let ((v (third fields)))
                           (cond ((string= v "*") :wild)
                                 ((string-equal v "NEWEST") :newest)
                                 (t (parse-integer v)))))))
      (make-logical-pathname host nil directory name type version))))

(defun parse-namestring (thing &optional host (defaults *default-pathname-defaults*) &key (start 0) end junk-allowed)
  "Return the pathname designated by THING and the index following the parsed input."
  (declare (ignore defaults junk-allowed))
  (cond ((pathnamep thing) (values thing start))
        ((streamp thing) (values (pathname thing) start))
        (t (let* ((string (string thing))
                  (end (or end (length string)))
                  (part (subseq string start end))
                  (logical (or (and host (stringp host) (string-upcase host))
                               (logical-host-prefix part))))
             (values (if logical (parse-logical-namestring part logical) (parse-physical-namestring part))
                     end)))))

(defun pathname (designator)
  "Resolve a pathname, namestring, file stream or synonym stream to a pathname."
  (cond ((pathnamep designator) designator)
        ((typep designator 'file-stream) (pathname (file-stream/pathname designator)))
        ((typep designator 'synonym-stream) (pathname (symbol-value (synonym-stream-symbol designator))))
        ((stringp designator) (values (parse-namestring designator)))
        (t (error 'type-error :datum designator :expected-type '(or pathname string file-stream)))))

(defun logical-pathname (designator)
  "Parse a host-qualified logical name or require DESIGNATOR to denote a logical pathname."
  (let ((p (if (stringp designator)
               (let ((host (subseq designator 0 (or (position #\: designator)
                                                    ;; no host: not a logical pathname namestring
                                                    (error 'type-error :datum designator :expected-type 'logical-pathname)))))
                 (parse-logical-namestring designator (string-upcase host)))
               (pathname designator))))
    (unless (logical-pathname? p) (error 'type-error :datum designator :expected-type 'logical-pathname))
    p))

;;; ---- namestrings

(defun component-string (x)
  "Render wildcard and parent directory markers as namestring text, leaving strings unchanged."
  (cond ((eq x :wild) "*")
        ((eq x :wild-inferiors) "**")
        ((member x '(:up :back)) "..")
        (t x)))

(defun namestring (pathname)
  "Combine the directory and file namestrings, prefixing the host for a logical pathname."
  (let ((p (pathname pathname)))
    (if (logical-pathname? p)
        (concatenate 'string (pathname-host p) ":" (directory-namestring p) (file-namestring p))
        (concatenate 'string (directory-namestring p) (file-namestring p)))))

(defun directory-namestring (pathname)
  "Render just the directory, using semicolons for logical and slashes for physical paths."
  (let* ((p (pathname pathname)) (d (pathname-directory p)) (logical (logical-pathname? p))
         (separator (if logical ";" "/")))
    (with-output-to-string (s)
      (when d
        (when (eq (car d) (if logical :relative :absolute)) (write-string separator s))
        (dolist (c (cdr d)) (write-string (component-string c) s) (write-string separator s))))))

(defun file-namestring (pathname)
  "Render the name and type, including the version when present on a logical pathname."
  (let ((p (pathname pathname)))
    (with-output-to-string (s)
      (when (pathname-name p) (write-string (component-string (pathname-name p)) s))
      (when (pathname-type p) (write-char #\. s) (write-string (component-string (pathname-type p)) s))
      (when (and (logical-pathname? p) (pathname-version p))
        (write-char #\. s)
        (let ((v (pathname-version p)))
          (write-string (cond ((eq v :wild) "*") ((eq v :newest) "NEWEST") (t (princ-to-string v))) s))))))

(defun host-namestring (pathname)
  "Return the logical host name or an empty string for a physical pathname."
  (let ((p (pathname pathname))) (if (logical-pathname? p) (pathname-host p) "")))

(defun enough-namestring (pathname &optional (defaults *default-pathname-defaults*))
  "Use a relative directory when DEFAULTS supplies a matching absolute prefix on the same host."
  (let* ((p (pathname pathname)) (d (pathname defaults))
         (pd (pathname-directory p)) (dd (pathname-directory d)))
    (if (and (eq (car pd) :absolute) (eq (car dd) :absolute)
             (<= (length dd) (length pd)) (equal dd (subseq pd 0 (length dd)))
             (equal (pathname-host p) (pathname-host d)))
        (namestring (make-pathname :directory (cons :relative (nthcdr (length dd) pd)) :defaults p))
        (namestring p))))

;;; ---- construction and merging

(defun normalize-directory (d)
  "Expand a string or :WILD directory shorthand into an absolute directory list."
  (cond ((stringp d) (list :absolute d))
        ((eq d :wild) (list :absolute :wild-inferiors))
        (t d)))

(defun case-convert (x case)
  "For :COMMON, swap uniform upper and lower case in pathname components and retain mixed case."
  ;; :COMMON: all-uppercase means the customary (lower) case of this file system, and conversely
  (cond ((not (eq case :common)) x)
        ((stringp x) (cond ((every (lambda (c) (not (lower-case-p c))) x) (string-downcase x))
                           ((every (lambda (c) (not (upper-case-p c))) x) (string-upcase x))
                           (t x)))
        ((consp x) (mapcar (lambda (c) (case-convert c case)) x))
        (t x)))

(defun make-pathname (&key (host nil host-p) (device nil device-p) (directory nil directory-p)
                        (name nil name-p) (type nil type-p) (version nil version-p)
                        defaults (case :local))
  "Construct a physical or logical pathname, taking unspecified components from DEFAULTS."
  (let* ((defaults (if defaults (pathname defaults) nil))
         (host (if host-p host (and defaults (pathname-host defaults))))
         (logical (or (and (stringp host) (nth-value 1 (gethash (string-upcase host) *logical-hosts*)))
                      (and (not host-p) defaults (logical-pathname? defaults))))
         (make (if logical #'make-logical-pathname #'build-pathname)))
    (funcall make
             (if (and logical (stringp host)) (string-upcase host) host)
             (if device-p device (and defaults (pathname-device defaults)))
             (case-convert (normalize-directory (if directory-p directory (and defaults (pathname-directory defaults)))) case)
             (case-convert (if name-p name (and defaults (pathname-name defaults))) case)
             (case-convert (if type-p type (and defaults (pathname-type defaults))) case)
             (if version-p version (and defaults (pathname-version defaults))))))

(defun pathname-host (pathname &key (case :local))
  "Return the host component of a pathname designator in the requested case."
  (case-convert (pathname/host (pathname pathname)) case))
(defun pathname-device (pathname &key (case :local))
  "Return :UNSPECIFIC for a logical path or the physical device in the requested case."
  ;; a logical pathname has no device (CLHS 19.3.2.1)
  (let ((p (pathname pathname)))
    (if (logical-pathname? p) :unspecific (case-convert (pathname/device p) case))))
(defun pathname-directory (pathname &key (case :local))
  "Return the directory component with its strings converted to the requested case."
  (case-convert (pathname/directory (pathname pathname)) case))
(defun pathname-name (pathname &key (case :local))
  "Return the file name component without its type, in the requested case."
  (case-convert (pathname/name (pathname pathname)) case))
(defun pathname-type (pathname &key (case :local))
  "Return the file type component in local or common case."
  (case-convert (pathname/type (pathname pathname)) case))
(defun pathname-version (pathname)
  "Return the version component of a pathname designator."
  (pathname/version (pathname pathname)))

(defun merge-directories (directory default)
  "Extend DEFAULT by a relative DIRECTORY, cancelling a preceding named directory for :BACK."
  (if (and (consp directory) (eq (car directory) :relative) (consp default))
      (nreverse (fold-left (lambda (reversed component)
                             (if (and (eq component :back) (rest reversed) (stringp (first reversed)))
                                 (rest reversed)
                                 (cons component reversed)))
                           (reverse default) (rest directory)))
      (or directory default)))

(defun merge-pathnames (pathname &optional (defaults *default-pathname-defaults*) (default-version :newest))
  "Fill missing components from DEFAULTS, resolving relative directories and defaulting the version."
  (let* ((defaults (pathname defaults))
         (p (if (pathnamep pathname)
                pathname
                (parse-namestring pathname (and (logical-pathname? defaults) (pathname-host defaults)) defaults)))
         (make (if (or (logical-pathname? p) (and (null (pathname-host p)) (logical-pathname? defaults)))
                   #'make-logical-pathname
                   #'build-pathname)))
    (funcall make
             (or (pathname-host p) (pathname-host defaults))
             (or (pathname-device p) (pathname-device defaults))
             (merge-directories (pathname-directory p) (pathname-directory defaults))
             (or (pathname-name p) (pathname-name defaults))
             (or (pathname-type p) (pathname-type defaults))
             ;; a pathname with a name keeps its own version; DEFAULT-VERSION fills a gap (CLHS)
             (or (pathname-version p)
                 (and (null (pathname-name p)) (pathname-version defaults))
                 default-version))))

;;; ---- wildcards

(defun wild-pathname-p (pathname &optional field-key)
  "Test the selected pathname field or the pathname as a whole for wildcard components."
  (let ((p (pathname pathname)))
    (flet ((wild (x) (or (member x '(:wild :wild-inferiors)) (and (stringp x) (find #\* x)))))
      (if field-key
          (let ((v (ecase field-key
                     (:host (pathname-host p)) (:device (pathname-device p)) (:name (pathname-name p))
                     (:type (pathname-type p)) (:version (pathname-version p))
                     (:directory (pathname-directory p)))))
            (if (eq field-key :directory) (and (consp v) (some #'wild (cdr v)) t) (and (wild v) t)))
          (or (wild-pathname-p p :name) (wild-pathname-p p :type) (wild-pathname-p p :directory)
              (wild-pathname-p p :version))))))

(defun match-wildcard (sequence start match-rest)
  "Try the longest capture first, including an empty one. Copy only a winning capture."
  (let try ((end (length sequence)))
    (multiple-value-bind (matched pieces) (funcall match-rest end)
      (cond (matched (values t (cons (subseq sequence start end) pieces)))
            ((> end start) (try (1- end)))))))

(defun glob-match (pattern string)
  "Match STRING case-insensitively and return success and the substrings captured by stars."
  (let walk ((p-index 0) (si 0))
    (cond ((= p-index (length pattern)) (when (= si (length string)) (values t nil)))
          ((char= (char pattern p-index) #\*)
           (match-wildcard string si (lambda (end) (walk (1+ p-index) end))))
          ((and (< si (length string)) (char-equal (char pattern p-index) (char string si)))
           (walk (1+ p-index) (1+ si))))))

(defun component-match (component pattern)
  "Match one component and return success and wildcard captures, treating NIL as unrestricted."
  ;; (values matched pieces)
  (cond ((or (null pattern) (eq pattern :wild)) (values t (if (null pattern) '() (list component))))
        ((and (stringp pattern) (stringp component)) (glob-match pattern component))
        (t (values (equal component pattern) '()))))

(defun directory-match (directory pattern)
  "Match directory lists and return captured components, including sequences for :WILD-INFERIORS."
  (cond ((null pattern) (values t '()))
        ((null directory) (values (equal pattern '(:absolute :wild-inferiors)) '()))
        ((not (eq (car directory) (car pattern))) nil)
        (t (let walk ((ds (cdr directory)) (ps (cdr pattern)))
             (cond ((null ps) (when (null ds) (values t nil)))
                   ((eq (car ps) :wild-inferiors)
                    (match-wildcard ds 0 (lambda (end) (walk (nthcdr end ds) (cdr ps)))))
                   ((null ds) nil)
                   (t (multiple-value-bind (ok captures) (component-match (car ds) (car ps))
                        (when ok
                          (if (null captures)
                              (walk (cdr ds) (cdr ps))
                              (multiple-value-bind (matched rest) (walk (cdr ds) (cdr ps))
                                (when matched (values t (append captures rest)))))))))))))

(defun pathname-match-p (pathname wildcard)
  "Check directory, name, type and version against WILDCARD without comparing host or device."
  (let ((p (pathname pathname)) (w (pathname wildcard)))
    (and (directory-match (pathname-directory p) (pathname-directory w))
         (component-match (pathname-name p) (pathname-name w))
         (component-match (pathname-type p) (pathname-type w))
         (or (null (pathname-version w)) (member (pathname-version w) '(:wild :newest))
             (eql (pathname-version p) (pathname-version w)))
         t)))

(defun fill-wild (pattern pieces)
  "Substitute successive PIECES into wildcard positions and return the result and unused pieces."
  ;; PATTERN with each * (or :WILD) replaced by the next of PIECES; (values result rest)
  (cond ((eq pattern :wild) (values (if pieces (car pieces) nil) (cdr pieces)))
        ((and (stringp pattern) (find #\* pattern))
         (let ((out (make-string-output-stream)))
           (dotimes (i (length pattern))
             (if (char= (char pattern i) #\*)
                 (let ((piece (pop pieces))) (when (stringp piece) (write-string piece out)))
                 (write-char (char pattern i) out)))
           (values (get-output-stream-string out) pieces)))
        (t (values pattern pieces))))

(defun translate-pathname (source from-wildcard to-wildcard &key)
  "Transfer wildcard captures from matching SOURCE against FROM-WILDCARD into TO-WILDCARD."
  (let* ((s (pathname source)) (from (pathname from-wildcard)) (to (pathname to-wildcard)))
    (multiple-value-bind (ok dir-pieces) (directory-match (pathname-directory s) (pathname-directory from))
      (unless ok (error "~S does not match ~S." source from-wildcard))
      (multiple-value-bind (ok1 name-pieces) (component-match (pathname-name s) (pathname-name from))
        (multiple-value-bind (ok2 type-pieces) (component-match (pathname-type s) (pathname-type from))
          (unless (and ok1 ok2) (error "~S does not match ~S." source from-wildcard))
          (let ((directory
                  (let ((to-dir (pathname-directory to)))
                    (cond ((null to-dir) (pathname-directory s))
                          (t (cons (car to-dir)
                                   (let ((pieces dir-pieces) (result '()))
                                     (dolist (c (cdr to-dir) (nreverse result))
                                       (cond ((eq c :wild-inferiors)
                                              (let ((piece (pop pieces)))
                                                (dolist (x (if (listp piece) piece (list piece))) (push x result))))
                                             (t (multiple-value-bind (v rest) (fill-wild c pieces)
                                                  (setq pieces rest) (push v result))))))))))))
            (funcall (if (logical-pathname? to) #'make-logical-pathname #'build-pathname)
                     (pathname-host to) (pathname-device to) directory
                     (if (pathname-name to) (fill-wild (pathname-name to) name-pieces) (pathname-name s))
                     (if (pathname-type to) (fill-wild (pathname-type to) type-pieces) (pathname-type s))
                     (let ((v (pathname-version to))) (if (member v '(nil :wild)) (pathname-version s) v)))))))))

;;; ---- logical pathname translations

(defun logical-pathname-translations (host)
  "Return the registered translation pairs for HOST or signal a type error for an unknown host."
  (multiple-value-bind (translations found) (gethash (string-upcase (string host)) *logical-hosts*)
    (unless found (error 'type-error :datum host :expected-type 'logical-host))
    translations))

(defun (setf logical-pathname-translations) (translations host)
  "Register HOST and replace its translation rules with parsed source and target pathnames."
  (let ((host (string-upcase (string host))))
    (setf (gethash host *logical-hosts*) '())
    (setf (gethash host *logical-hosts*)
          (mapcar (lambda (entry)
                    (list (if (stringp (first entry)) (parse-logical-namestring (first entry) host) (first entry))
                          (pathname (second entry))))
                  translations))))

(defun load-logical-pathname-translations (host)
  "Return NIL for an already registered host and signal an error if no translations are available."
  (if (nth-value 1 (gethash (string-upcase host) *logical-hosts*))
      nil
      (error "No logical pathname translations for ~S." host)))

(defun translate-logical-pathname (pathname &key)
  "Apply the first matching host rule recursively and lowercase translated physical file components."
  (let ((p (pathname pathname)))
    (if (logical-pathname? p)
        (let ((entry (find-if (lambda (e) (pathname-match-p p (first e)))
                              (logical-pathname-translations (pathname-host p)))))
          (unless entry (error 'file-error :pathname p))
          (let ((q (translate-pathname p (first entry) (second entry))))
            (if (logical-pathname? q)
                (translate-logical-pathname q)
                ;; logical components are upper case; a physical file system's customary case is lower
                (flet ((down (x) (if (stringp x) (string-downcase x) x)))
                  (build-pathname (pathname/host q) (pathname/device q)
                                  (mapcar #'down (pathname/directory q))
                                  (down (pathname/name q)) (down (pathname/type q))
                                  (pathname/version q))))))
        p)))

;;; ---- the volume in memory

(defvar *files* (make-hash-table :test 'equal) "namestring -> (contents . write-date)")
(defvar *file-clock* 3900000000
  "Counter supplying successive write dates for files on the in-memory volume.")

(defun resolve-parent-directories (path)
  "Resolve :UP only at filesystem lookup, not when merging pathname components."
  (let ((dir (pathname-directory path)))
    (if (and (consp dir) (member :up dir))
        (let next ((parts (cdr dir)) (stack nil))
          (cond ((null parts)
                 (make-pathname :directory (cons (car dir) (nreverse stack)) :defaults path))
                ((eq (car parts) :up)
                 (unless (stringp (car stack)) (error 'file-error :pathname path))
                 (next (cdr parts) (cdr stack)))
                (t (next (cdr parts) (cons (car parts) stack)))))
        path)))

(defun file-key (pathname)
  "Merge and translate PATHNAME into a physical namestring, rejecting wildcard paths."
  (let ((p (translate-logical-pathname (merge-pathnames pathname))))
    (when (wild-pathname-p p) (error 'file-error :pathname pathname))
    (namestring (resolve-parent-directories p))))

;;; Mounted volumes (mounts.lisp, D50): a key under a mount point, such as "/djos/src/a.lisp" under
;;; "/djos/", belongs to the volume, whose handler is called with an operation and the rest of the
;;; key ("src/a.lisp"; a directory ends in "/", the root is ""):
;;;   :ENTRY rest            -> (contents . write-date) of a file, or NIL
;;;   :STORE rest contents   -> creates or replaces the file (contents a string or a vector of bytes)
;;;   :STORE-CHUNKS rest size producer -> replaces the file from sector-padded chunks (octets, count)
;;;   :DELETE rest           -> T, or NIL when there is no such file
;;;   :RENAME rest new-rest  -> moves a file within the volume
;;;   :DIRECTORY-P rest      -> true when the directory exists
;;;   :MAKE-DIRECTORY rest   -> makes one directory, whose parent exists
;;;   :FILES rest recursive  -> the rests of the files in a directory (and its subdirectories)
;;;   :OPERATIONS rest       -> the operations below the volume does itself (D90; REST is ignored)
;;;   :DIRECTORY-ENTRIES rest -> immediate file and directory rests (trailing slash for directories)
;;; and, files by range (D90), done by the volume when :OPERATIONS names them, else here over :ENTRY
;;; and :STORE (FILE-SIZE and the functions after it), so that callers see one protocol:
;;;   :SIZE rest                      -> the file's length in bytes, or NIL when there is no such file
;;;   :READ-RANGE rest offset count   -> an octet vector of the COUNT bytes from OFFSET (fewer at the
;;;                                      end of the file, none past it), or NIL when there is no file
;;;   :WRITE-RANGE rest offset octets -> writes OCTETS at OFFSET, making the file longer if they reach
;;;                                      past its end (a gap reads as zeros) and creating it if absent
;;;   :TRUNCATE rest size             -> makes the file SIZE bytes long (zeros added); NIL when there
;;;                                      is no such file
;;; Everything else is the volume in memory.

(defvar *mounts* '() "The mounted volumes: (mount-point . handler), longest mount point first.")

(defun mount-of (key)
  "The mount (mount-point . handler) KEY lies under, or NIL."
  (find-if (lambda (m) (let ((point (car m)))
                         (and (>= (length key) (length point)) (string= point key :end2 (length point)))))
           *mounts*))

(defvar *file-change-hooks* '()
  "Functions (or their names) of a file key, called before the file changes: written, truncated,
replaced, deleted or renamed (D93: the page cache forgets its pages).")

(defvar *file-commit-lock* nil "Installed by threads.lisp before concurrent file operations.")
(defvar *file-revision* 0 "Skip snapshot comparisons when no file has changed since OPEN.")

(defun call-with-file-commit (thunk)
  "Serialize snapshot validation and publication, including nested range and rename operations.
An error is signalled again once the lock is free (CALL-WITH-IO-MUTEX)."
  (if (or (null *file-commit-lock*) (holding-mutex? *file-commit-lock*))
      (funcall thunk)
      (call-with-io-mutex *file-commit-lock* thunk)))

(defun file-changing (key)
  "Notify each registered pre-change hook with the full file key."
  (incf *file-revision*)
  (dolist (hook *file-change-hooks*) (funcall hook key)))

(defun mount-call (mount operation key &rest arguments)
  "Notify change hooks for mutating operations and call the volume handler with a mount-relative key."
  (flet ((dispatch () (apply (cdr mount) operation (subseq key (length (car mount))) arguments)))
    (if (member operation '(:store :store-changed :store-chunks :write-range :truncate :delete :rename))
        (call-with-file-commit
         (lambda ()
           (file-changing key)
           (when (and (eq operation :rename) (stringp (first arguments)))
             (file-changing (concatenate 'string (car mount) (first arguments))))
           (dispatch)))
        (dispatch))))

(defun file-entry (pathname)
  "Retrieve the contents and write-date pair for PATHNAME from its volume, or NIL if absent."
  (let* ((key (file-key pathname)) (mount (mount-of key)))
    (if mount (mount-call mount :entry key) (gethash key *files*))))

(defun file-date (pathname)
  "The write date of the file PATHNAME, or NIL if there is none; a mounted volume does not read the
file for it."
  (let* ((key (file-key pathname)) (mount (mount-of key)))
    (if mount (mount-call mount :date key) (cdr (gethash key *files*)))))

(defun store-file (key contents)
  "Creates or replaces the file KEY with CONTENTS (a string, or a vector of bytes)."
  (let ((mount (mount-of key)))
    (if mount
        (mount-call mount :store key contents)
        (call-with-file-commit
         (lambda ()
           (file-changing key)
           (setf (gethash key *files*) (cons contents (incf *file-clock*))))))))

;;; Files by range (D90): a volume's own operations, or the same done over :ENTRY and :STORE

(defun native-operation? (mount operation)
  "True when the volume of MOUNT does OPERATION (:SIZE, :READ-RANGE, ...) itself."
  (and mount (member operation (funcall (cdr mount) :operations "")) t))

(defun octet-subseq (octets start end)
  "A fresh octet vector of the bytes of OCTETS from START to END (copied by REPLACE, not by SUBSEQ's
list of the elements)."
  (replace (make-array (- end start) :element-type '(unsigned-byte 8)) octets :start2 start :end2 end))

(defun entry-octets (key mount)
  "The bytes of the file KEY on MOUNT (NIL: the volume in memory), an octet vector, or NIL when there
is no such file."
  (let ((entry (if mount (mount-call mount :entry key) (gethash key *files*))))
    (and entry (contents-octets (car entry)))))

(defun file-size (key)
  "The length in bytes of the file KEY, or NIL when there is none."
  (let ((mount (mount-of key)))
    (if (native-operation? mount :size)
        (mount-call mount :size key)
        (let ((octets (entry-octets key mount))) (and octets (length octets))))))

(defun file-read-range (key offset count)
  "The COUNT bytes of the file KEY from OFFSET, an octet vector (shorter at the end of the file), or
NIL when there is no such file."
  (let ((mount (mount-of key)))
    (if (native-operation? mount :read-range)
        (mount-call mount :read-range key offset count)
        (let ((octets (entry-octets key mount)))
          (and octets
               (let* ((start (min offset (length octets))) (end (min (length octets) (+ offset count))))
                 (octet-subseq octets start end)))))))

(defun file-write-range (key offset octets)
  "Writes the octet vector OCTETS into the file KEY at OFFSET, making the file longer when they reach
past its end (zeros in a gap) and creating it when there is none."
  (call-with-file-commit (lambda () (%write-file-range key offset octets))))

(defun %write-file-range (key offset octets)
  "With the commit lock held, include any fallback read in the write transaction."
  (let ((mount (mount-of key)))
    (if (native-operation? mount :write-range)
        (mount-call mount :write-range key offset octets)
        (let* ((old (or (entry-octets key mount) (make-array 0 :element-type '(unsigned-byte 8))))
               (end (+ offset (length octets)))
               (new (if (> end (length old))
                        (replace (make-array end :element-type '(unsigned-byte 8) :initial-element 0) old)
                        (octet-subseq old 0 (length old)))))
          (replace new octets :start1 offset)
          (store-file key new)))
    t))

(defun file-set-date (key date)
  "Give the file KEY the write date DATE (a universal time): T, or NIL when there is no such file or its volume
dates files only as it stores them (NTFS)."
  (call-with-file-commit
   (lambda ()
     (let ((mount (mount-of key)))
       (cond ((null mount) (let ((entry (gethash key *files*))) (and entry (progn (setf (cdr entry) date) t))))
             ((native-operation? mount :set-date) (and (mount-call mount :set-date key date) t))
             (t nil))))))

(defun file-truncate (key size)
  "Makes the file KEY SIZE bytes long, cutting it or adding zeros; NIL when there is no such file."
  (call-with-file-commit (lambda () (%truncate-file key size))))

(defun %truncate-file (key size)
  "With the commit lock held, truncate natively or replace from a consistent snapshot."
  (let ((mount (mount-of key)))
    (if (native-operation? mount :truncate)
        (mount-call mount :truncate key size)
        (let ((old (entry-octets key mount)))
          (when old
            (let ((new (make-array size :element-type '(unsigned-byte 8) :initial-element 0)))
              (replace new old)
              (store-file key new)
              t))))))

(defun probe-file (pathspec)
  "Return a resolved pathname for an existing file or directory, otherwise NIL."
  ;; a directory exists on the volume in memory once it is made or holds a file (Quicklisp's setup
  ;; asks whether its dists/ exists); a mounted volume knows its own
  (let ((p (resolve-parent-directories (translate-logical-pathname (merge-pathnames pathspec)))))
    (cond ((file-date p) (parse-namestring (file-key p)))
          ((and (null (pathname-name p)) (null (pathname-type p)) (not (wild-pathname-p p)))
           (if (directory-exists? (namestring p)) p nil))
          (t nil))))

(defun truename (pathspec)
  "Resolve an existing file or directory or signal FILE-ERROR if it cannot be found."
  (or (probe-file pathspec) (error 'file-error :pathname pathspec)))

(defun file-write-date (pathspec)
  "Return the recorded write date, checking existence if no date is available."
  (or (file-date pathspec) (progn (truename pathspec) nil)))

(defun file-author (pathspec)
  "Check that PATHSPEC exists and return NIL because authorship is not recorded."
  (truename pathspec)
  nil)

(defun delete-file (filespec)
  "Remove the designated file from its volume and return T, signaling FILE-ERROR if absent."
  (let* ((key (file-key filespec)) (mount (mount-of key)))
    (if mount
        (unless (mount-call mount :delete key) (error 'file-error :pathname filespec))
        (call-with-file-commit
         (lambda ()
           (unless (nth-value 1 (gethash key *files*)) (error 'file-error :pathname filespec))
           (file-changing key)
           (remhash key *files*))))
    t))

(defun rename-file (filespec new-name)
  "Move a file, copying across volumes, and return the merged destination and old and new physical paths."
  (call-with-file-commit (lambda () (%rename-file filespec new-name))))

(defun %rename-file (filespec new-name)
  "With the commit lock held, invalidate snapshots of both names."
  (let* ((old (file-key filespec))
         (entry (gethash old *files*))
         (new-pathname (merge-pathnames new-name (truename filespec)))
         (new (file-key new-pathname))
         (from (mount-of old)) (to (mount-of new)))
    (cond ((and from (eq from to)) (mount-call from :rename old (subseq new (length (car to)))))
          ((or from to)                 ; between volumes: copied, then deleted
           (store-file new (car (file-entry old)))
           (delete-file old))
          (t (file-changing old)
             (file-changing new)
             (remhash old *files*)
             (setf (gethash new *files*) entry)))
    (values new-pathname (parse-namestring old) (parse-namestring new))))

(defvar *directories* (make-hash-table :test 'equal) "directory namestrings made by ENSURE-DIRECTORIES-EXIST")

(defun directory-exists? (key)
  "Ask the owning volume about KEY or check for an explicit or implicit in-memory directory."
  ;; the root, a directory made, or one that holds a file; a mounted volume knows its own
  (let ((mount (mount-of key)))
    (when mount (return-from directory-exists? (mount-call mount :directory-p key))))
  (or (string= key "/") (gethash key *directories*)
      (block found
        (maphash (lambda (file entry)
                   (declare (ignore entry))
                   (when (and (> (length file) (length key)) (string= key file :end2 (length key)))
                     (return-from found t)))
                 *files*)
        nil)))

(defun ensure-directories-exist (pathspec &key verbose)
  "Create missing parent directories and return PATHSPEC and whether any directory was made."
  (when (wild-pathname-p (pathname pathspec)) (error 'file-error :pathname pathspec))
  (let* ((p (resolve-parent-directories (translate-logical-pathname (merge-pathnames pathspec))))
         (directory (pathname-directory p))
         (created nil))
    (when (consp directory)
      (do ((end 2 (+ end 1))) ((> end (length directory)))
        (let ((key (namestring (make-pathname :host (pathname-host p) :device (pathname-device p)
                                              :directory (subseq directory 0 end)
                                              :name nil :type nil :version nil))))
          (unless (directory-exists? key)
            (let ((mount (mount-of key)))
              (if mount
                  (mount-call mount :make-directory key)
                  (setf (gethash key *directories*) t)))
            (setq created t)
            (when verbose (format *standard-output* "~&Creating directory: ~A~%" key))))))
    (values pathspec created)))

(defun directory (pathspec &key)
  "List matching files from memory and mounted volumes in namestring order."
  ;; :UP or :BACK after :ABSOLUTE or :WILD-INFERIORS names no directory (CLHS 19.2.2.4.3)
  (let ((dir (pathname-directory (merge-pathnames pathspec))))
    (when (and (consp dir)
               (some (lambda (a b) (and (member a '(:absolute :wild-inferiors)) (member b '(:up :back))))
                     dir (cdr dir)))
      (error 'file-error :pathname pathspec)))
  (let ((pattern (resolve-parent-directories (translate-logical-pathname (merge-pathnames pathspec)))) (result '()))
    (maphash (lambda (key entry)
               (declare (ignore entry))
               (when (pathname-match-p key pattern) (push (parse-namestring key) result)))
             *files*)
    ;; a mounted volume lists the directory the pattern starts in (its subdirectories too, when a
    ;; directory component is wild); a pattern above the mount point lists the whole volume
    (let* ((directory (pathname-directory pattern))
           (fixed (if (consp directory)
                      (ldiff (cdr directory)
                             (member-if (lambda (c) (not (and (stringp c) (not (find #\* c)) (not (find #\? c)))))
                                        (cdr directory)))
                      '()))
           (start (format nil "/~{~A/~}" fixed))
           (recursive (and (consp directory) (< (length fixed) (length (cdr directory))))))
      (dolist (mount *mounts*)
        (let ((point (car mount)))
          (cond ((and (>= (length start) (length point)) (string= point start :end2 (length point)))
                 (dolist (rest (mount-call mount :files start recursive))
                   (let ((key (concatenate 'string point rest)))
                     (when (pathname-match-p key pattern) (push (parse-namestring key) result)))))
                ((and (> (length point) (length start)) (string= start point :end1 (length start)))
                 (dolist (rest (funcall (cdr mount) :files "" t))
                   (let ((key (concatenate 'string point rest)))
                     (when (pathname-match-p key pattern) (push (parse-namestring key) result)))))))))
    (sort result #'string< :key #'namestring)))

(defun user-homedir-pathname (&optional host)
  "Return the data disk's root directory /data/ regardless of HOST."
  (declare (ignore host))
  (build-pathname nil nil '(:absolute "data") nil nil nil))

;;; ---- file streams

;;; A file of integers other than octets holds each in the same number of bytes, the low one first:
;;; 1, 2, 4 or 8, or as many as it takes from 9 up, as SBCL writes it on this machine.  The stream's
;;; data are the integers; OPEN decodes the file and the commit encodes it, so every volume has bytes.

(defun file-element-codec (element-type)
  "NIL if a file of ELEMENT-TYPE holds characters or octets as they are, else (bytes . signed?).
UNSIGNED-BYTE and SIGNED-BYTE without a size are 8 bits wide; a type without bounds is an error."
  (cond ((member element-type '(character base-char :default t)) nil)
        ((eq element-type 'unsigned-byte) '(1 . nil))
        ((eq element-type 'signed-byte) '(1 . t))
        ((subtypep element-type '(unsigned-byte 8)) nil)
        ((not (subtypep element-type 'integer)) nil)
        (t (let ((signed? (not (subtypep element-type 'unsigned-byte))))
             (let next ((bytes 1))
               (cond ((subtypep element-type (list (if signed? 'signed-byte 'unsigned-byte) (* 8 bytes)))
                      (cons bytes signed?))
                     ((>= bytes 128)
                      (error 'simple-error :format-control "A file cannot hold elements of type ~S: at most 1024 bits."
                                           :format-arguments (list element-type)))
                     (t (next (if (< bytes 8) (* 2 bytes) (+ bytes 1))))))))))

(defun check-file-element (element codec)
  "Return ELEMENT if it is an integer that CODEC's bytes hold, else signal a type error."
  (destructuring-bind (bytes . signed?) codec
    (let* ((bits (* 8 bytes)) (high (ash 1 (if signed? (- bits 1) bits))))
      (if (and (integerp element) (<= (if signed? (- high) 0) element) (< element high))
          element
          (error 'type-error :datum element :expected-type (list (if signed? 'signed-byte 'unsigned-byte) bits))))))

(defun decode-file-elements (octets codec)
  "The integers that the octet vector OCTETS holds under CODEC; an incomplete last one is left out."
  (destructuring-bind (bytes . signed?) codec
    (let* ((result (make-array (floor (length octets) bytes)))
           (modulus (ash 1 (* 8 bytes))))
      (dotimes (i (length result) result)
        (let next ((k (- bytes 1)) (value 0))
          (if (>= k 0)
              (next (- k 1) (+ (* 256 value) (aref octets (+ (* i bytes) k))))
              (setf (svref result i) (if (and signed? (>= (* 2 value) modulus)) (- value modulus) value))))))))

(defun encode-file-elements (elements codec)
  "The octet vector that holds the integers ELEMENTS under CODEC."
  (let* ((bytes (car codec))
         (octets (make-array (* bytes (length elements)) :element-type '(unsigned-byte 8))))
    (dotimes (i (length elements) octets)
      (let next ((k 0) (value (aref elements i)))
        (when (< k bytes)
          (setf (aref octets (+ (* i bytes) k)) (logand value 255))
          (next (+ k 1) (ash value -8)))))))

(defun utf-8-decode-at (data start end)
  "The character whose UTF-8 encoding starts at START in DATA, a vector of bytes, and the number of
bytes it takes; a byte that does not start a complete sequence is the character of its code."
  (let* ((b (aref data start))
         (n (cond ((< b #x80) 1) ((= (logand b #xE0) #xC0) 2) ((= (logand b #xF0) #xE0) 3)
                  ((= (logand b #xF8) #xF0) 4) (t 1))))
    (if (or (= n 1) (> (+ start n) end)
            (do ((k (+ start 1) (+ k 1))) ((>= k (+ start n)) nil)
              (let ((x (aref data k))) (unless (and (integerp x) (= (logand x #xC0) #x80)) (return t)))))
        (values (code-char b) 1)
        (let ((code (logand b (ash #xFF (- (+ n 1))))))
          (do ((k (+ start 1) (+ k 1))) ((>= k (+ start n)))
            (setq code (logior (ash code 6) (logand (aref data k) #x3F))))
          (values (code-char code) n)))))

(defun file-stream-contents (data)
  "What closing a file stream stores of its DATA: a string if it holds characters only, an octet vector
if bytes only (a mounted volume takes it as it is), else a simple vector."
  (cond ((%octet-data data)                ; a byte stream's data: its octets, copied
         (replace (make-array (length data) :element-type '(unsigned-byte 8)) data))
        ((and (array-header? data) (eq (array-header/element-type data) 'character)) ; a text stream's
         (replace (make-string (length data)) data))
        ((every #'characterp data) (coerce (subseq data 0) 'simple-string))
        ((every (lambda (e) (and (integerp e) (<= 0 e 255))) data)
         (replace (make-array (length data) :element-type '(unsigned-byte 8)) data))
        (t (coerce data 'simple-vector))))

(defun range-input-stream (mount key pathname size element-type external-format)
  "Keep one 16 KiB window on the original mount; a sequence that wants more than a window gets it in reads
of up to 1 MiB, straight into it where the volume and the sequence allow (D231). SIZE bounds seeks and reads; an unexpected short read (e.g. concurrent
truncation) is a file error."
  (let ((s (make-file-stream)) (base 0) (window #()) (into? (native-operation? mount :read-into)))
    (labels ((check-count (read count)
               (unless (eql read count) (error 'file-error :pathname pathname)))
             (read-range (i count)
               (let ((bytes (mount-call mount :read-range key i count)))
                 (check-count (length bytes) count)
                 bytes))
             (read-into (sequence at i count)
               (if (and into? (%octet-data sequence))
                   (check-count (mount-call mount :read-into key i sequence at count) count)
                   (replace sequence (read-range i count) :start1 at)))
             (in-window? (i) (and (<= base i) (< i (+ base (length window)))))
             (window-index ()
               (let ((i (file-stream/position s)))
                 (when (< i size)
                   (unless (in-window? i) (setf window (read-range i (min 16384 (- size i))) base i))
                   (- i base)))))
      (setf (file-stream/pathname s) pathname
            (file-stream/length s) size
            (file-stream/external-format s) external-format
            (stream/etype s) element-type
            (stream/in s)
            (lambda ()
              (let ((index (window-index)))
                (when index
                  (incf (file-stream/position s))
                  (aref window index))))
            (stream/sequence-in s)
            (lambda (sequence start end)
              (let next ((at start))
                (let* ((i (file-stream/position s)) (wanted (min (- end at) (- size i))))
                  (cond ((<= wanted 0) at)
                        ((and (> wanted 16384) (not (in-window? i)))
                         (let ((n (min wanted 1048576)))
                           (read-into sequence at i n)
                           (incf (file-stream/position s) n)
                           (next (+ at n))))
                        (t
                         (let* ((index (window-index)) (n (min wanted (- (length window) index))))
                           (replace sequence window :start1 at :start2 index :end2 (+ index n))
                           (incf (file-stream/position s) n)
                           (next (+ at n))))))))))
    s))

(defun common-prefix-length (left right)
  "How many bytes the octet vectors LEFT and RIGHT have in common at the start."
  (let ((a (%octet-data left)) (b (%octet-data right)) (end (min (length left) (length right))))
    (let next ((i 0))
      (if (and (< i end) (= (%octet-ref a i) (%octet-ref b i))) (next (+ i 1)) i))))

(defun common-suffix-length (left right limit)
  "How many bytes, at most LIMIT, the octet vectors LEFT and RIGHT have in common at the end."
  (let ((a (%octet-data left)) (b (%octet-data right)) (i (- (length left) 1)) (j (- (length right) 1)))
    (let next ((n 0))
      (if (and (< n limit) (= (%octet-ref a (- i n)) (%octet-ref b (- j n)))) (next (+ n 1)) n))))

(defun store-changed-file (key mount original octets)
  "Store OCTETS as the contents of the file KEY on MOUNT, whose entry is ORIGINAL (NIL when it is new).  A volume with
the operation :STORE-CHANGED is told how many bytes at the start and at the end are the old file's, so that it can write
the part between them only (D221); a crash leaves the old file or the new one, as replacing it does."
  (if (and original (native-operation? mount :store-changed))
      (let* ((old (contents-octets (car original)))
             (prefix (common-prefix-length old octets)))
        (mount-call mount :store-changed key octets prefix
                    (common-suffix-length old octets (- (min (length old) (length octets)) prefix))))
      (store-file key octets)))

(defun file-snapshot-current? (key mount original revision)
  "Compare under the commit lock. Memory entries are replaced, never edited.
Mounted timestamps can collide, even for different writes to the same name."
  (and (eq mount (mount-of key))
       (if mount
           (or (= revision *file-revision*)
               (let ((current (mount-call mount :entry key)))
                 (or (eq original current)
                     (and original current
                          (let ((left (contents-octets (car original))) (right (contents-octets (car current))))
                            (= (length left) (length right) (common-prefix-length left right)))))))
           (eq original (gethash key *files*)))))

(defun file-committer (key mount original revision data codec)
  "Commit DATA, encoded by CODEC, only if KEY still names the snapshot read at OPEN or our last flush."
  (lambda ()
    (let* ((contents (if codec (encode-file-elements data codec) (file-stream-contents data)))
           (stored (if mount (contents-octets contents) contents)))
      (unless (call-with-file-commit
               (lambda ()
                 (when (file-snapshot-current? key mount original revision)
                   (if mount (store-changed-file key mount original stored) (store-file key stored))
                   (setq original (if mount (cons stored nil) (gethash key *files*))
                         revision *file-revision*)
                   t)))
        (error 'simple-file-error :pathname (parse-namestring key) :format-control "File changed since open or flush: ~A"
               :format-arguments (list key))))))

(defun open (filespec &key (direction :input) (element-type 'character)
                           (if-exists nil if-exists-p) (if-does-not-exist nil if-does-not-exist-p)
                           (external-format :default))
  "Open a buffered file stream under the requested direction and existence policies, or NIL when specified."
  (let* ((pathname (merge-pathnames filespec))
         (key (file-key pathname))
         (mount (mount-of key))
         (writing (member direction '(:output :io)))
         (codec (file-element-codec element-type))
         (ranges (and (eq direction :input) (equal element-type '(unsigned-byte 8))
                      (native-operation? mount :size) (native-operation? mount :read-range)))
         (size (and ranges (mount-call mount :size key)))
         (revision nil)
         (original (cond (writing
                          (call-with-file-commit
                           (lambda ()
                             (setq revision *file-revision*)
                             (file-entry pathname))))
                         ((not ranges) (file-entry pathname))))
         (entry original)
         ;; the default for version :NEWEST is :NEW-VERSION (CLHS OPEN)
         (if-exists (cond (if-exists-p if-exists)
                          ;; as given: merging supplies :NEWEST to any name
                          ((eq (pathname-version (pathname filespec)) :newest) :new-version)
                          (t :error)))
         (if-does-not-exist (cond (if-does-not-exist-p if-does-not-exist)
                                  ((eq direction :probe) nil)
                                  ((and (member direction '(:output :io)) (not (member if-exists '(:overwrite :append))))
                                   :create)
                                  (t :error))))
    (when size
      (return-from open
        (range-input-stream mount key (if (logical-pathname? pathname) (pathname filespec) (parse-namestring key))
                            size element-type external-format)))
    (when (and entry (member direction '(:output :io)))
      (case if-exists
        ((:error) (error 'file-error :pathname pathname))
        ((nil) (return-from open nil))
        ((:rename :rename-and-delete :new-version :supersede) (setq entry nil))))
    (when (null entry)
      (case if-does-not-exist
        ((:error) (error 'file-error :pathname pathname))
        ((nil) (return-from open nil))
        ((:create) nil)))
    ;; the contents: characters, or the integers of a binary file
    (let* ((contents (when entry
                       (if codec
                           (let ((octets (contents-octets (car entry))))
                             (when (and writing (plusp (mod (length octets) (car codec))))
                               (error 'simple-file-error :pathname pathname
                                      :format-control "~A ends within an element of type ~S."
                                      :format-arguments (list key element-type)))
                             (decode-file-elements octets codec))
                           (car entry))))
           (data (make-array (length contents)
                             :fill-pointer (length contents)
                             :adjustable t
                             ;; bytes in an octet vector (a byte stream, or reading a file of bytes: a
                             ;; text stream decodes them as UTF-8); characters in a string; else anything
                             :element-type (let ((bytes (and (not codec) (not (eq element-type :default))
                                                             (subtypep element-type '(unsigned-byte 8))))
                                                 (text (or (eq element-type :default) (subtypep element-type 'character))))
                                             (cond ((and contents (%octet-data contents) (or bytes (eq direction :input)))
                                                    '(unsigned-byte 8))
                                                   ((and (null contents) bytes) '(unsigned-byte 8))
                                                   ((and text (or (null contents) (stringp contents))) 'character)
                                                   (t t)))))
           (s (make-file-stream)))
      (when entry (replace data contents))
      (setf (file-stream/pathname s) (if (logical-pathname? pathname) (pathname filespec) (parse-namestring key)) ; as given
            (file-stream/data s) data
            (file-stream/codec s) codec
            (file-stream/direction s) direction
            (file-stream/external-format s) external-format
            (stream/etype s) element-type
            (file-stream/position s) (if (and entry (eq if-exists :append) (member direction '(:output :io))) (length data) 0))
      (unless (eq direction :output)
        ;; a file holds what was written to it, characters or bytes: a character stream decodes
        ;; bytes as UTF-8, a binary stream reads a character as its code
        (let ((text (or (eq element-type :default) (subtypep element-type 'character)))
              (last 1))                 ; elements the last character read took, for UNREAD-CHAR
          (setf (stream/in s)
                (lambda ()
                  (let ((i (file-stream/position s)))
                    (if (< i (array-header/fill-pointer data))
                        (let ((e (aref data i)))
                          (cond ((and text (integerp e))
                                 (multiple-value-bind (c n) (utf-8-decode-at data i (array-header/fill-pointer data))
                                   (setf (file-stream/position s) (+ i n) last n)
                                   c))
                                (t (setf (file-stream/position s) (+ i 1) last 1)
                                   (if (and (not text) (characterp e)) (char-code e) e))))
                        nil))))
          (setf (stream/unread-fn s)
                (lambda (c) (declare (ignore c)) (setf (file-stream/position s) (- (file-stream/position s) last))))))
      (when (member direction '(:output :io))
        (setf (stream/out s)
              (lambda (c)
                (when codec (check-file-element c codec))
                (let ((i (file-stream/position s)))
                  (if (< i (array-header/fill-pointer data))
                      (setf (aref data i) c)
                      (vector-push-extend c data))
                  (setf (file-stream/position s) (+ i 1)
                        (file-stream/dirty s) t))))
        ;; Creation and truncation are pending writes even with an empty body.
        (unless entry (setf (file-stream/dirty s) t)))
      ;; :IF-DOES-NOT-EXIST :CREATE makes an empty file for a probe as well
      (when (and (eq direction :probe) (null entry))
        (store-file key ""))
      (when (eq direction :probe) (seal-stream s))
      (when writing
        (setf (stream/close-fn s) (file-committer key mount original revision data codec)))
      s)))

;;; ---- loading and compiling files

(defvar *load-pathname* nil
  "Merged pathname dynamically bound while loading a named file.")
(defvar *load-truename* nil
  "Resolved physical pathname of the file currently being loaded.")
(defvar *load-verbose* nil
  "Default for the LOAD option that announces each named file.")
(defvar *load-print* nil
  "Default for printing the values of evaluated source forms during LOAD.")
(defvar *compile-file-pathname* nil
  "Merged input pathname dynamically bound during file compilation.")
(defvar *compile-file-truename* nil
  "Physical truename of the source file being compiled.")
(defvar *compile-verbose* nil
  "Default for announcing the source pathname when COMPILE-FILE starts.")
(defvar *compile-print* nil
  "Default PRINT argument of COMPILE-FILE, ignored by the source-preserving compiler.")

(defun load (filespec &key (verbose *load-verbose*) (print *load-print*) (if-does-not-exist t) external-format)
  "Evaluate forms from a stream or file, or link and run a named native FASL."
  (declare (ignore external-format))
  (if (streamp filespec)
      (progn
        (when verbose (format t "~&; loading ~A~%" filespec))
        (load-stream filespec print))
      (let* ((pathname (merge-pathnames filespec))
             (true (probe-file pathname)))
        (when (and (not true) (null (pathname-type pathname)))
          (let ((source (make-pathname :type "lisp" :defaults pathname)))
            (when (setq true (probe-file source)) (setq pathname source))))
        (if (not true)
            (if if-does-not-exist (error 'file-error :pathname pathname) nil)
            (let ((*load-pathname* pathname) (*load-truename* true))
              (when verbose (format t "~&; loading ~A~%" (namestring *load-truename*)))
              (let ((contents (car (file-entry pathname))))
                (if (native-fasl? contents)
                    ;; a native FASL (the compiler's COMPILE-FILE writes one): linked and run
                    (funcall 'fasload-octets contents)
                    ;; text (bytes are decoded as UTF-8 by the file stream)
                    (with-open-file (s pathname) (load-stream s print)))))))))

(defun native-fasl? (contents)
  "Whether a file's CONTENTS are a native FASL: bytes beginning with the bundle magic LFB1."
  (let ((octets (%octet-data contents)))
    (and octets (>= (length contents) 4)
         (= (%octet-ref octets 0) 76) (= (%octet-ref octets 1) 70)
         (= (%octet-ref octets 2) 66) (= (%octet-ref octets 3) 49))))

(defun load-stream (stream print)
  "Read and evaluate successive forms with local package, readtable and OPTIMIZE qualities, optionally printing values."
  (let ((*package* *package*) (*readtable* *readtable*) (*safety* *safety*) (*speed* *speed*) (eof (list nil)))
    (do () (nil)
      (let ((form (read stream nil eof)))
        (when (eq form eof) (return t))
        (let ((values (multiple-value-list (eval form))))
          (when print (format t "~&~{~S~^ ~}~%" values)))))))

(defun compile-file-pathname (input-file &key output-file &allow-other-keys)
  "Derive the output pathname by merging OUTPUT-FILE or replacing the input type with fasl."
  (if output-file
      (merge-pathnames output-file (merge-pathnames input-file))
      (make-pathname :type "fasl" :defaults (merge-pathnames input-file))))

(defvar *load-refs* nil
  "Per-compilation EQ table mapping literal objects to their shared load references.")        ; object -> its LOAD-REF, for the file being compiled
(defvar *in-progress* '()
  "Literal objects currently being created or initialized, innermost first.")      ; objects being created or initialized, innermost first
(defvar *deferred* nil
  "Cell holding initializations that must wait for the current literal object.")         ; a cell: initializations waiting for the innermost of those

(defun compile-file (input-file &key output-file (verbose *compile-verbose*) (print *compile-print*) external-format)
  "Process compile-time effects and write loadable source forms, returning the output truename and status flags."
  ;; the output keeps the source (evaluated when loaded); compiling reads every form and does its
  ;; compile-time work: EVAL-WHEN (:COMPILE-TOPLEVEL) bodies, macro, package and special definitions
  (declare (ignore print external-format))
  (let* ((input (merge-pathnames input-file))
         (output (compile-file-pathname input :output-file output-file))
         (*compile-file-pathname* input)
         (*compile-file-truename* (truename input))
         (*package* *package*) (*readtable* *readtable*)
         (eof (list nil)) (warnings? nil) (failure? nil)
         ;; each literal object is created once per file
         (*load-refs* (make-hash-table :test 'eq)))
    (when verbose (format t "~&; compiling ~A~%" (namestring *compile-file-truename*)))
    (with-open-file (in input)
      (with-open-file (out output :direction :output :if-exists :supersede)
        (format out ";;; DJOS FASL~%")
        (do () (nil)
          (let ((form (read in nil eof)))
            (when (eq form eof) (return))
            (handler-bind ((warning (lambda (w)
                                      (setq warnings? t)
                                      (unless (typep w 'style-warning) (setq failure? t)))))
              (handler-case (compile-time-effects form)
                (error (e) (warn "~A" e))))
            (write-compiled-form (load-time-form form) out)))))
    (values (truename output) warnings? failure?)))

;;; ---- literal objects in compiled files (CLHS 3.2.4.4, MAKE-LOAD-FORM)
;;; An object MAKE-LOAD-FORM describes is written as its creation form, then its initialization
;;; form; its uses read back as #.(LOADED-OBJECT n), the object the creation form made.  Each
;;; initialization form follows its creation form at once unless it refers to an object still being
;;; created or initialized: then it waits until that object is done.

(defstruct (load-ref (:conc-name load-ref/) (:predicate load-ref?) (:constructor make-load-ref (index))
                      (:print-function (lambda (r s d) (declare (ignore d))
                                         (format s "#.(DJOS-SYSTEM::LOADED-OBJECT ~D)" (load-ref/index r)))))
  "Index of a saved object printed as a read-time reference for the loader."
  (index nil :read-only t))

(defvar *loaded-objects* (make-hash-table)
  "Table mapping load reference indices to reconstructed literal objects.")
(defvar *load-ref-counter* 0
  "Counter used to assign distinct indices to serialized literal objects.")
(defun load-object (index object)
  "Register and return OBJECT under INDEX for subsequent references during loading."
  (setf (gethash index *loaded-objects*) object))
(defun loaded-object (index)
  "Look up a reconstructed literal by INDEX and return it and its presence flag."
  (gethash index *loaded-objects*))

(defun needs-load-form? (x)
  "Identify instances whose reconstruction requires MAKE-LOAD-FORM rather than ordinary printing."
  (and (instance? x) (not (packagep x)) (not (array-header? x))
       (or (standard-object? x)
           (and (structure? x)
                (not (typep x '(or hash-table random-state stream readtable restart pathname load-ref)))))))


(defun write-compiled-form (form out)
  "Emit FORM with shared literal references, scheduling creation and initialization in dependency order."
  (let ((*load-refs* (or *load-refs* (make-hash-table :test 'eq))))
    (flet ((emit (x)
             (let ((*print-circle* t) (*print-readably* nil))
               (prin1 x out) (terpri out))))
      (labels ((walk (x seen)
                 (cond ((needs-load-form? x) (externalize x))
                       ((consp x)
                        (if (gethash x seen)
                            x
                            (progn (setf (gethash x seen) t)
                                   (let ((a (walk (car x) seen)) (d (walk (cdr x) seen)))
                                     (if (and (eq a (car x)) (eq d (cdr x))) x (cons a d))))))
                       ((and (simple-vector-p x) (not (gethash x seen)))
                        (setf (gethash x seen) t)
                        (let ((new (map 'vector (lambda (e) (walk e seen)) x)))
                          (if (every #'eq new x) x new)))
                       (t x)))
               (walk-form (x) (walk x (make-hash-table :test 'eq)))
               (mentions? (x objects seen)
                 (cond ((member x objects :test #'eq) t)
                       ((consp x) (unless (gethash x seen)
                                    (setf (gethash x seen) t)
                                    (or (mentions? (car x) objects seen) (mentions? (cdr x) objects seen))))
                       ((simple-vector-p x) (some (lambda (e) (mentions? e objects seen)) x))
                       (t nil)))
               (initialize (x init)
                 (let ((*deferred* (list '())))
                   (let ((*in-progress* (cons x *in-progress*)))
                     (emit (walk-form init)))
                   (dolist (d (reverse (car *deferred*))) (initialize (car d) (cdr d)))))
               (externalize (x)
                 (or (gethash x *load-refs*)
                     (progn
                       (when (member x *in-progress* :test #'eq)
                         (error "The creation form of ~S needs ~S itself." x x))
                       (multiple-value-bind (create init) (make-load-form x)
                         (let ((ref (make-load-ref (setq *load-ref-counter* (+ *load-ref-counter* 1))))
                               (outer *deferred*)
                               (mine (list '())))
                           ;; objects the creation form needs come first; their waiting
                           ;; initializations go on MINE
                           (let ((*in-progress* (cons x *in-progress*)) (*deferred* mine))
                             (emit `(load-object ,(load-ref/index ref) ,(walk-form create))))
                           (setf (gethash x *load-refs*) ref)
                           (cond ((null init))
                                 ((and outer (mentions? init *in-progress* (make-hash-table :test 'eq)))
                                  ;; it refers to an object still in the making: after that one
                                  (push (cons x init) (car outer)))
                                 (t (initialize x init)))
                           ;; what waited for X runs now, unless it still waits for an object in the making
                           (dolist (d (reverse (car mine)))
                             (if (and outer (mentions? (cdr d) *in-progress* (make-hash-table :test 'eq)))
                                 (push d (car outer))
                                 (initialize (car d) (cdr d))))
                           ref))))))
        (emit (walk-form form))))))


(defun load-time-form (form)
  "Keep load-time EVAL-WHEN bodies and discard other ones in top-level PROGN and EVAL-WHEN forms."
  ;; what loading the compiled file evaluates of a top-level FORM: an EVAL-WHEN without
  ;; :LOAD-TOPLEVEL is gone, one with it is its body (CLHS 3.2.3.1)
  (cond ((and (consp form) (eq (car form) 'eval-when))
         (if (or (member :load-toplevel (second form)) (member 'load (second form)))
             `(progn ,@(mapcar #'load-time-form (cddr form)))
             '(progn)))
        ((and (consp form) (eq (car form) 'progn))
         `(progn ,@(mapcar #'load-time-form (cdr form))))
        (t form)))

(defun compile-time-effects (form)
  "Evaluate compile-time EVAL-WHEN bodies and definitions needed by subsequent source forms."
  (when (consp form)
    (case (car form)
      ((eval-when) (when (or (member :compile-toplevel (second form)) (member 'compile (second form)))
                     (dolist (f (cddr form)) (eval f))))
      ((in-package defpackage defmacro defvar defparameter defconstant deftype defstruct defclass
        define-condition defsetf define-setf-expander define-symbol-macro define-modify-macro declaim)
       (eval form))
      ((progn locally) (dolist (f (cdr form)) (compile-time-effects f))))))
