;;; -*- mode: lisp; -*-
;;; The memory disk (DATA-DISK.md 2.5): a data disk whose partition is named DJOS-MEMORY, with the chatbot's
;;; vector store, the states of its minions and its personas, copied from the host's directories.

(in-package "DJOS-DISK-IMAGE")

(defparameter *memory-disk-guid* "5D4A4F53-0000-4000-8000-444A4F530008")
(defparameter *memory-partition-guid* "5D4A4F53-0000-4000-8000-444A4F530009")
(defparameter *memory-volume-serial* #x444A4F4D
  "The memory disk's FAT32 volume serial number: DJOM.")

(defun file-octets (pathname)
  "The octets of the file PATHNAME."
  (with-open-file (stream pathname :element-type '(unsigned-byte 8))
    (let ((octets (make-octets (file-length stream))))
      (subseq octets 0 (read-sequence octets stream)))))

(defun native-name (pathname)
  "The last component of PATHNAME, a file or a directory, without the escapes of a namestring."
  (let ((name (string-right-trim "/\\" (uiop:native-namestring pathname))))
    (subseq name (1+ (or (position-if (lambda (c) (find c "/\\")) name :from-end t) -1)))))

(defun repository? (directory)
  "Whether DIRECTORY is the top of a git checkout."
  (or (uiop:directory-exists-p (merge-pathnames ".git/" directory))
      (uiop:file-exists-p (merge-pathnames ".git" directory))))

(defun tree-files (directory path)
  "The files below DIRECTORY as MAKE-DATA-DISK takes them, named from PATH, in the order of their names: a collection's
records.log is read before its vectors.f32, so that a chatbot adding records meanwhile leaves no record without its
vector.  Left out are a store's lock, what git and Python keep, and git checkouts below DIRECTORY."
  (flet ((named (pathnames)
           (sort (mapcar (lambda (p) (cons (native-name p) p)) pathnames) #'string< :key #'car)))
    (append
     (loop for (name . file) in (named (uiop:directory-files directory))
           unless (string= name "store.lock")
             collect (cons (format nil "~A/~A" path name) (file-octets file)))
     (loop for (name . subdirectory) in (named (uiop:subdirectories directory))
           unless (or (member name '(".git" "__pycache__") :test #'string=) (repository? subdirectory))
             append (tree-files subdirectory (format nil "~A/~A" path name))))))

(defun write-memory-disk (pathname &key vectors minions personas)
  "Writes the memory disk PATHNAME with the directories VECTORS, MINIONS and PERSONAS, those that exist, as VECTORS/,
MINIONS/ and PERSONAS/.  The volume has at least 1 GiB, and as much room again as the files take.  Returns PATHNAME and
the number of files."
  (let* ((files (loop for (directory path) in `((,vectors "VECTORS") (,minions "MINIONS"))
                      when (and directory (uiop:directory-exists-p directory))
                        append (tree-files directory path)))
         (files (append files
                        ;; each persona may be a checkout itself
                        (when (and personas (uiop:directory-exists-p personas))
                          (loop for persona in (uiop:subdirectories personas)
                                append (tree-files persona (format nil "PERSONAS/~A" (native-name persona)))))))
         (bytes (loop for (nil . octets) in files sum (length octets))))
    (values (write-data-disk pathname :files files :size-mib (max 1024 (* 2 (ceiling bytes +block-bytes+)))
                                      :label "MEMORY" :partition-name "DJOS-MEMORY"
                                      :serial *memory-volume-serial* :disk-guid *memory-disk-guid*
                                      :partition-guid *memory-partition-guid*)
            (length files))))
