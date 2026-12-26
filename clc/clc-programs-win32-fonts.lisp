;;; -*- mode: lisp; -*-
;;; Win32 drawing and fonts on the target (split from clc-programs-win32.lisp), and the font files, pinned or made here,
;;; which other tests' programs use too.

(in-package "DJOS-CLC-TEST")

(in-suite clc-qemu)

(defparameter *inconsolata*
  '(:version "2.012"
    :files (("Inconsolata-Regular.ttf" 110488 "97eca229383a03d8e3746f37ec93d70262a505e81bde10375feae87a331058b1")
            ("Inconsolata-Bold.ttf" 120140 "66efef1fdaa1b2728d997abf817121be5331dca9e8ba1bf1fef18057dd23bdce")))
  "Raph Levien's Inconsolata, the TrueType files of Google Fonts' release 2.012 (SIL Open Font License), the
fonts D160's Win32 programs draw text with: name, size and SHA-256 of each.")

(defun inconsolata-files ()
  "The pathnames of *INCONSOLATA*'s files, fetched into build/inconsolata/VERSION/ with the host's curl when
missing, and checked against their sizes and SHA-256 every time."
  (let ((version (getf *inconsolata* :version)))
    (mapcar (lambda (pin)
              (destructuring-bind (name size sha) pin
                (let ((path (djos-build-file (format nil "build/inconsolata/~A/~A" version name))))
                  (unless (probe-file path)
                    (ensure-directories-exist path)
                    (uiop:run-program (list "curl" "-sSfL" "--max-time" "120" "-o" (uiop:native-namestring path)
                                            (format nil "https://github.com/googlefonts/Inconsolata/releases/download/v~A/~A"
                                                    version name))
                                      :error-output t))
                  (let* ((bytes (read-octets-file path)) (found (sha256-hex bytes)))
                    (unless (and (= (length bytes) size) (string= found sha))
                      (delete-file path)
                      (error "~A has ~D bytes and SHA-256 ~A; the pin says ~D and ~A." path (length bytes) found size sha)))
                  path)))
            (getf *inconsolata* :files))))

(defun inconsolata-extra-files (directory)
  "*INCONSOLATA*'s files as extra files in DIRECTORY (\"/w/\": beside the programs; \"/w/Windows/Fonts/\": the
system's fonts)."
  (mapcar (lambda (path) (cons (concatenate 'string directory (file-namestring path)) (read-octets-file path)))
          (inconsolata-files)))

(defparameter *inconsolata-cff*
  '("https://levien.com/type/myfonts/Inconsolata.otf" "build/inconsolata/levien/Inconsolata.otf" 58464
    "1561e616c414a1b82d6e6dfbd18e5726fd65028913ade191e5fa38b6ec375a1a")
  "Raph Levien's own Inconsolata (2006, SIL Open Font License): an OpenType font of PostScript (CFF) outlines, the
URL, the file under the repository, its size and SHA-256 (D161).")

(defun inconsolata-cff-file ()
  "The pathname of *INCONSOLATA-CFF*'s file, fetched with the host's curl when missing and checked every time."
  (pinned-file *inconsolata-cff*))

(defparameter *variable-fonts*
  '(("https://github.com/google/fonts/raw/0f203e3740b5eb77e0b179dff1e5869482676782/ofl/inconsolata/Inconsolata%5Bwdth,wght%5D.ttf"
     "build/fonts-d163/Inconsolata-wdth-wght.ttf" 347180
     "23ded25b447074d00659392bf9b1123d89df55cb07b0ad9bfef3366d199b5fcb")
    ("https://github.com/adobe-fonts/source-code-pro/raw/2.042R-u/1.062R-i/1.026R-vf/VF/SourceCodeVF-Upright.otf"
     "build/fonts-d163/SourceCodeVF-Upright.otf" 150744
     "05a8c47f02c197ce909ede7a86566925b98a7a983e6d8790af14b3a030e8412c"))
  "Two variable fonts (SIL Open Font License) for D163, as *INCONSOLATA-CFF* pins a file: Inconsolata's TrueType one
from Google Fonts (axes wght and wdth, 74 named instances; gvar, avar, HVAR) and Adobe's Source Code CFF2 one (wght,
7 named instances).")

(defun variable-font-files ()
  "The pathnames of *VARIABLE-FONTS*' files (PINNED-FILE)."
  (mapcar #'pinned-file *variable-fonts*))

(defun pinned-file (pin)
  "The pathname of the file PIN names, (url path size sha256), PATH under the repository: fetched with the host's
curl when missing, checked against its size and SHA-256 every time."
  (destructuring-bind (url name size sha) pin
    (let ((path (djos-build-file name)))
      (unless (probe-file path)
        (ensure-directories-exist path)
        (uiop:run-program (list "curl" "-sSfL" "--max-time" "120" "-o" (uiop:native-namestring path) url) :error-output t))
      (let* ((bytes (read-octets-file path)) (found (sha256-hex bytes)))
        (unless (and (= (length bytes) size) (string= found sha))
          (delete-file path)
          (error "~A has ~D bytes and SHA-256 ~A; the pin says ~D and ~A." path (length bytes) found size sha)))
      path)))

(defun octets-builder ()
  "A function of (KIND VALUE) that appends to a byte buffer: KIND :u8 :u16 :u32 (little-endian), :b16 :b32
(big-endian), :bytes (a sequence) or :zeros (a count); with no arguments the bytes so far, as an octet vector;
with :length their count."
  (let ((buffer (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
    (lambda (&optional kind value)
      (flet ((put (v) (vector-push-extend (ldb (byte 8 0) v) buffer)))
        (case kind
          ((nil) (coerce buffer '(simple-array (unsigned-byte 8) (*))))
          (:length (length buffer))
          (:u8 (put value))
          (:u16 (put value) (put (ash value -8)))
          (:u32 (dotimes (k 4) (put (ash value (* -8 k)))))
          (:b16 (put (ash value -8)) (put value))
          (:b32 (dotimes (k 4) (put (ash value (* -8 (- 3 k))))))
          (:bytes (map nil #'put value))
          (:zeros (dotimes (k value) (put 0))))))))

(defun console-fon-octets ()
  "A Windows bitmap font file (.fon: an NE module holding a FONTDIR and one version 2 FONT resource, laid out as
System32's coure.fon is) of the face \"DJOS Console\", the kernel's 8 by 16 font (DJOS-FONT), characters 32-126."
  (let* ((face "DJOS Console") (first 32) (last 126) (count (+ (- last first) 2))
         (bits-offset (+ 118 (* 4 count))) (face-offset (+ bits-offset (* 16 count)))
         (size (+ face-offset (length face) 1))
         (font (octets-builder)))
    ;; the FONT resource: its header, the character table, the bitmaps (a byte column of 16 rows each) and the name
    (flet ((header (out entry?)
             (funcall out :u16 #x200) (funcall out :u32 size)
             (let ((notice "DJOS console font, from Inconsolata"))
               (funcall out :bytes (map 'vector #'char-code notice)) (funcall out :zeros (- 60 (length notice))))
             (funcall out :u16 0) (funcall out :u16 12) (funcall out :u16 96) (funcall out :u16 96)   ; type, points, resolutions
             (funcall out :u16 12) (funcall out :u16 0) (funcall out :u16 0)                       ; ascent, leadings
             (funcall out :u8 0) (funcall out :u8 0) (funcall out :u8 0) (funcall out :u16 400) (funcall out :u8 0)
             (funcall out :u16 8) (funcall out :u16 16) (funcall out :u8 #x30)                     ; fixed, FF_MODERN
             (funcall out :u16 8) (funcall out :u16 8)
             (funcall out :u8 first) (funcall out :u8 last) (funcall out :u8 (- 63 first)) (funcall out :u8 0)
             (funcall out :u16 count) (funcall out :u32 0) (funcall out :u32 face-offset)
             (if entry?
                 (funcall out :u32 0)
                 (progn (funcall out :u32 0) (funcall out :u32 bits-offset) (funcall out :u8 0)))))
      (header font nil)
      (dotimes (k count) (funcall font :u16 8) (funcall font :u16 (+ bits-offset (* 16 k))))
      (dotimes (k count)
        (let ((code (+ first k)))
          (dotimes (row 16)
            (funcall font :u8 (if (<= code last) (aref djos-font:*glyphs* (+ (* 16 (- code first)) row)) 0)))))
      (funcall font :bytes (map 'vector #'char-code face)) (funcall font :u8 0)
      (let* ((font (funcall font))
             (directory (let ((out (octets-builder)))
                          (funcall out :u16 1) (funcall out :u16 1) (header out t)
                          (funcall out :u8 0) (funcall out :bytes (map 'vector #'char-code face)) (funcall out :u8 0)
                          (funcall out)))
             (description (format nil "FONTRES 100,96,96 : ~A 12" face))
             (module "DJOSCON")
             (out (octets-builder)))
        (labels ((units (n) (ceiling n 16)))
          (let* ((ne #x80) (resources #x40)
                 ;; resource table: shift, FONTDIR (1, named), FONT (1, ID 1), end, names
                 (names-at (+ resources 2 8 12 8 12 2))
                 (resident (+ names-at 1 7 1))
                 (modules (+ resident 1 (length module) 2 1))
                 (entry modules) (imports modules)
                 (nonresident-at (+ ne entry 2))
                 (directory-at (* 16 (units (+ nonresident-at 1 (length description) 2 1))))
                 (font-at (* 16 (units (+ directory-at (length directory))))))
            ;; MZ header pointing at the NE header
            (funcall out :bytes #(#x4D #x5A)) (funcall out :zeros 22) (funcall out :u16 #x40) (funcall out :zeros 34)
            (funcall out :u32 ne) (funcall out :zeros (- ne 64))
            ;; NE header
            (funcall out :bytes #(#x4E #x45)) (funcall out :u8 5) (funcall out :u8 1)
            (funcall out :u16 entry) (funcall out :u16 2) (funcall out :u32 0) (funcall out :u16 #x8300)
            (funcall out :zeros 14)                                               ; data segment, heap, stack, CS:IP, SS:SP
            (funcall out :u16 0) (funcall out :u16 0) (funcall out :u16 (+ 1 (length description) 2 1))
            (funcall out :u16 resources) (funcall out :u16 resources) (funcall out :u16 resident)
            (funcall out :u16 modules) (funcall out :u16 imports) (funcall out :u32 nonresident-at)
            (funcall out :u16 0) (funcall out :u16 4) (funcall out :u16 0) (funcall out :u8 2) (funcall out :u8 0)
            (funcall out :zeros 6) (funcall out :u16 #x30a)
            ;; resource table
            (funcall out :u16 4)
            (funcall out :u16 #x8007) (funcall out :u16 1) (funcall out :u32 0)
            (funcall out :u16 (units directory-at)) (funcall out :u16 (units (length directory))) (funcall out :u16 #xC50)
            (funcall out :u16 (- names-at resources)) (funcall out :u32 0)
            (funcall out :u16 #x8008) (funcall out :u16 1) (funcall out :u32 0)
            (funcall out :u16 (units font-at)) (funcall out :u16 (units (length font))) (funcall out :u16 #x1C30)
            (funcall out :u16 #x8001) (funcall out :u32 0)
            (funcall out :u16 0)
            (funcall out :u8 7) (funcall out :bytes (map 'vector #'char-code "FONTDIR")) (funcall out :u8 0)
            ;; resident names, module references and imported names (none), entry table (empty)
            (funcall out :u8 (length module)) (funcall out :bytes (map 'vector #'char-code module)) (funcall out :u16 0)
            (funcall out :u8 0)
            (funcall out :zeros 2)
            ;; the description, which Windows reads as FONTRES
            (funcall out :u8 (length description)) (funcall out :bytes (map 'vector #'char-code description))
            (funcall out :u16 0) (funcall out :u8 0)
            (funcall out :zeros (- directory-at (funcall out :length))) (funcall out :bytes directory)
            (funcall out :zeros (- font-at (funcall out :length))) (funcall out :bytes font)
            (funcall out :zeros (- (* 16 (units (funcall out :length))) (funcall out :length)))
            (funcall out)))))))

(defun kerned-font-octets ()
  "Inconsolata 2.012's regular face renamed \"Inconsolata Kern\" (as its license asks of a changed font), its
signature dropped (its name table must have IDs 1 to 6, or GDI refuses it) and a kern table (format 0) added with the pairs A V -100, T o -80 and V A -100 in font units: a
TrueType file whose kerning pairs GDI reports (D161)."
  (let* ((data (read-octets-file (first (inconsolata-files))))
         (count (tt-u16* data 4))
         (tables (mapcar (lambda (k)
                           (let ((at (+ 12 (* 16 k))))
                             (list (map 'string #'code-char (subseq data at (+ at 4)))
                                   (tt-u32* data (+ at 8)) (tt-u32* data (+ at 12)))))
                         (integer-range 0 count))))
    (flet ((table (tag) (let ((e (assoc tag tables :test #'string=))) (subseq data (second e) (+ (second e) (third e)))))
           (glyph (code)
             ;; format 4 of the Windows Unicode subtable
             (let* ((cmap (second (assoc "cmap" tables :test #'string=)))
                    (sub (let ((at (find-if (lambda (at) (and (= (tt-u16* data at) 3) (= (tt-u16* data (+ at 2)) 1)))
                                            (integer-range (+ cmap 4) (+ cmap 4 (* 8 (tt-u16* data (+ cmap 2)))) 8))))
                           (+ cmap (tt-u32* data (+ at 4)))))
                    (pairs (floor (tt-u16* data (+ sub 6)) 2)) (ends (+ sub 14)) (starts (+ ends (* 2 pairs) 2))
                    (deltas (+ starts (* 2 pairs))) (offsets (+ deltas (* 2 pairs))))
               (let ((k (find-if (lambda (k) (>= (tt-u16* data (+ ends (* 2 k))) code)) (integer-range 0 pairs))))
                 (let ((range (tt-u16* data (+ offsets (* 2 k)))) (delta (tt-u16* data (+ deltas (* 2 k)))))
                   (if (zerop range)
                       (ldb (byte 16 0) (+ code delta))
                       (ldb (byte 16 0) (+ delta (tt-u16* data (+ offsets (* 2 k) range
                                                                 (* 2 (- code (tt-u16* data (+ starts (* 2 k)))))))))))))))
      (let* ((names '((1 "Inconsolata Kern") (2 "Regular") (3 "InconsolataKern-Regular;1") (4 "Inconsolata Kern Regular")
                      (5 "Version 1.000") (6 "InconsolataKern-Regular")))
             (name (let ((strings (octets-builder)) (records (octets-builder)) (n 0))
                     (dolist (platform '(1 3))
                       (dolist (entry names)
                         (destructuring-bind (id text) entry
                           (let ((bytes (if (= platform 3)
                                            (mapcan (lambda (c) (list 0 (char-code c))) (coerce text 'list))
                                            (map 'list #'char-code text))))
                             (funcall records :b16 platform) (funcall records :b16 (if (= platform 3) 1 0))
                             (funcall records :b16 (if (= platform 3) #x409 0)) (funcall records :b16 id)
                             (funcall records :b16 (length bytes)) (funcall records :b16 (funcall strings :length))
                             (funcall strings :bytes bytes) (incf n)))))
                     (let ((out (octets-builder)))
                       (funcall out :b16 0) (funcall out :b16 n) (funcall out :b16 (+ 6 (* 12 n)))
                       (funcall out :bytes (funcall records)) (funcall out :bytes (funcall strings))
                       (funcall out))))
             (pairs (sort (list (list (glyph 65) (glyph 86) -100) (list (glyph 84) (glyph 111) -80) (list (glyph 86) (glyph 65) -100))
                          #'< :key (lambda (p) (+ (* 65536 (first p)) (second p)))))
             (kern (let ((out (octets-builder)))
                     (funcall out :b16 0) (funcall out :b16 1)
                     (funcall out :b16 0) (funcall out :b16 (+ 14 (* 6 (length pairs)))) (funcall out :b16 1)
                     (funcall out :b16 (length pairs)) (funcall out :b16 12) (funcall out :b16 1) (funcall out :b16 6)
                     (dolist (p pairs)
                       (funcall out :b16 (first p)) (funcall out :b16 (second p)) (funcall out :b16 (ldb (byte 16 0) (third p))))
                     (funcall out)))
             (contents (sort (append (list (cons "kern" kern) (cons "name" name))
                                     (mapcar (lambda (tag)
                                               (let ((bytes (copy-seq (table tag))))
                                                 (when (string= tag "head") (fill bytes 0 :start 8 :end 12))
                                                 (cons tag bytes)))
                                             (remove-if (lambda (tag) (member tag '("name" "DSIG") :test #'string=)) (mapcar #'first tables))))
                             #'string< :key #'car))
             (n (length contents)) (out (octets-builder)))
        (flet ((checksum (bytes)
                 (flet ((octet (i) (if (< i (length bytes)) (aref bytes i) 0)))
                   (fold-left (lambda (sum at)
                                (ldb (byte 32 0) (+ sum (ash (octet at) 24) (ash (octet (+ at 1)) 16) (ash (octet (+ at 2)) 8) (octet (+ at 3)))))
                              0 (integer-range 0 (length bytes) 4))))
               (padded (length) (* 4 (ceiling length 4))))
          (let ((shift (floor (log n 2))))
            (funcall out :b32 #x00010000) (funcall out :b16 n) (funcall out :b16 (* 16 (expt 2 shift)))
            (funcall out :b16 shift) (funcall out :b16 (- (* 16 n) (* 16 (expt 2 shift)))))
          (let ((at (+ 12 (* 16 n))))
            (dolist (entry contents)
              (funcall out :bytes (map 'vector #'char-code (car entry))) (funcall out :b32 (checksum (cdr entry)))
              (funcall out :b32 at) (funcall out :b32 (length (cdr entry)))
              (incf at (padded (length (cdr entry))))))
          (dolist (entry contents)
            (funcall out :bytes (cdr entry)) (funcall out :zeros (- (padded (length (cdr entry))) (length (cdr entry)))))
          (let* ((file (funcall out))
                 (head (tt-u32* file (+ 8 (find-if (lambda (at) (string= (map 'string #'code-char (subseq file at (+ at 4))) "head"))
                                                   (integer-range 12 (+ 12 (* 16 n)) 16)))))
                 (adjust (ldb (byte 32 0) (- #xB1B0AFBA (checksum file)))))
            (dotimes (b 4) (setf (aref file (+ head 8 b)) (ldb (byte 8 (* 8 (- 3 b))) adjust)))
            file))))))

(defun tt-u16* (data at)
  "The big-endian 16-bit word at AT of the octets DATA."
  (logior (ash (aref data at) 8) (aref data (1+ at))))

(defun tt-u32* (data at)
  "The big-endian 32-bit word at AT of the octets DATA."
  (logior (ash (tt-u16* data at) 16) (tt-u16* data (+ at 2))))

(defun windows-variable-font-files ()
  "This Windows' Segoe UI Variable and Bahnschrift, when it has both (D164): fonts with STAT, cvar and MVAR tables
that no pinned font has, and which only Windows may give out, so they are taken from the host and the test skips
them elsewhere."
  (let ((files (mapcar #'probe-file '("C:/Windows/Fonts/SegUIVar.ttf" "C:/Windows/Fonts/bahnschrift.ttf"))))
    (and (every #'identity files) files)))

(defun font-test-files (directory)
  "The fonts of CLC-QEMU win32-fonts as extra files in DIRECTORY: Inconsolata 2.012, Levien's CFF Inconsolata, the
console font as a .fon file and the kerned Inconsolata (D161), *VARIABLE-FONTS* (D163) and, when the host has them,
Windows' own variable fonts (D164)."
  (append (inconsolata-extra-files directory)
          (mapcar (lambda (path) (cons (concatenate 'string directory (file-namestring path)) (read-octets-file path)))
                  (windows-variable-font-files))
          (mapcar (lambda (path) (cons (concatenate 'string directory (file-namestring path)) (read-octets-file path)))
                  (variable-font-files))
          (list (cons (concatenate 'string directory "Inconsolata.otf") (read-octets-file (inconsolata-cff-file)))
                (cons (concatenate 'string directory "djos-console.fon") (console-fon-octets))
                (cons (concatenate 'string directory "inconsolata-kern.ttf") (kerned-font-octets)))))

(test win32-drawing
  "D160: GDI's dashed pens, geometric pens' caps and joins, pies, arcs and chords, and TrueType text in Inconsolata
(regular, bold, italic) that the program adds for itself (clc-tests/win32/drawing.cpp).  The program reads its own
pixels back; every line it prints is the one Windows 11 printed."
  (let ((output (boot-split
                 '((in-package "DJOS-CL-USER")
                   (djos-system::load-warm-modules :verbose nil)
                   (handler-case (djos-system::run-initrd-script "/drawing.lisp")
                     (error (e) (format t "~&DRAWING-ERROR ~A~%" e))))
                 :extra-files (append (list (cons "/drawing.lisp" (uiop:read-file-string
                                                                   (asdf:system-relative-pathname "djos-clc" "programs/win32-drawing-test.lisp"))))
                                      (win32-fixture-files '("drawing"))
                                      (inconsolata-extra-files "/w/"))
                 :memory 1024 :timeout 300)))
    (dolist (line '("ADDED 2" "DASH 1" "CAPS 1 1 1 1" "JOINS 1 1 1" "PIE 1 1 1" "ARC 1 0" "CHORD 1 1"
                    "FONT Inconsolata 60 13 35 60" "TEXT 1 1 1" "DRAWING-EXIT" "DRAWING-END 0 0"))
      (is (search line output) "Missing ~A: ~A" line (subseq output (max 0 (- (length output) 3000)))))
    (dolist (bad '("DRAWING-ERROR" "DRAWING-TIMEOUT" "DJOS lacks" " failed: "))
      (is (not (search bad output)) "~A" output))))

(test win32-fonts
  "D161: fonts besides TrueType outlines and how GDI draws them (clc-tests/win32/fonts.cpp): Raph Levien's own
Inconsolata (PostScript outlines in a CFF table), Inconsolata 2.012 hinted (the H's crossbar on whole rows) and
drawn antialiased, with ClearType and not antialiased, the kerning pairs of a renamed Inconsolata with a kern table,
and a bitmap font (.fon) made from the console font, at its size and twice it; D163: two variable fonts' named
instances (TrueType with gvar, CFF2), and dropout control in non-antialiased text.  The program adds the fonts itself,
reads its pixels back and prints what it found; every line is the one Windows 11 printed."
  (let ((output (boot-split
                 '((in-package "DJOS-CL-USER")
                   (djos-system::load-warm-modules :verbose nil)
                   (handler-case (djos-system::run-initrd-script "/fonts.lisp")
                     (error (e) (format t "~&FONTS-ERROR ~A~%" e))))
                 :extra-files (append (list (cons "/fonts.lisp" (uiop:read-file-string
                                                                 (asdf:system-relative-pathname "djos-clc" "programs/win32-fonts-test.lisp"))))
                                      (win32-fixture-files '("fonts"))
                                      (font-test-files "/w/"))
                 :memory 1024 :timeout 300)))
    (dolist (line (append '("CFF 1 Inconsolata 100 40 33 20" "CFF-INK 1 1 1" "REMOVED 1" "TT 1 22 15 8" "HINT 0 1" "GRAY 1 0"
                    "CLEARTYPE 1" "MONO 1 0"
                    ;; D162: the font's own instructions hint x and y in non-antialiased text, as Windows does
                    "MONO-H15 #...##/#...##/#...##/#...##/######/#...##/#...##/#...##/#...##"
                    "MONO-n15 #.###/##..#/#...#/#...#/#...#/#...#/#...#"
                    "MONO-H24 ##......##/##......##/##......##/##......##/##......##/##......##/##......##/##########/##......##/##......##/##......##/##......##/##......##/##......##/##......##"
                    "MONO-n24 #..####./#.##.###/##....##/##.....#/#......#/#......#/#......#/#......#/#......#/#......#/#......#"
                    "KERN 1 Inconsolata Kern 3 3 AV-5 To-4 VA-5"
                    "FON 1 DJOS Console 16 12 8 0 40 26 0" "FON32 32 80 104 0"
                    ;; D163: each named instance a face; its outlines, advances and hinting at its coordinates
                    "VAR-ADD 74 7" "VAR Inconsolata 400 80 2" "VAR Inconsolata 700 80 4" "VAR Inconsolata Condensed 700 64 4"
                    "VAR Inconsolata ExtraLight 200 80 1" "VAR Inconsolata UltraExpanded Black 900 160 6"
                    "VAR SourceCodeVF 400 96 3" "VAR SourceCodeVF Black 900 96 6" "VAR SourceCodeVF ExtraLight 200 96 1"
                    "VAR-MONO 700 n15 #.##/##.#/#..#/#..#/#..#/#..#/#..#"
                    "VAR-MONO 200 n20 .####./#....#/#....#/#....#/#....#/#....#/#....#/#....#"
                    "VAR-MONO 200 o20 ..####../.#....#./#......#/#......#/#......#/#......#/#......#/.#....#./..####.."
                    "VAR-MONO 900 a15 ...########../.###########./....########./.############/###.......###/#############/..#######.###"
                    "FONTS-EXIT" "FONTS-END 0 0"
                    ;; D164: MVAR's x-heights at SourceCodeVF's instances, as DirectWrite gives them
                    "MVAR SourceCodeVF-Upright.otf 478 480 486 489 491 496 500")
                  ;; D164: Windows' own variable fonts, when the host has them (lines Windows 11 printed; the x-heights
                  ;; DirectWrite's)
                  (if (windows-variable-font-files)
                      '("WIN-MONO 300 n20 #.####../##....#./#.....##/#......#/#......#/#......#/#......#/#......#/#......#/#......#/#......#"
                        "WIN-MONO 700 o24 ....######.../..#########../.###########./.####...#####/####.....####/####.....####/####.....####/####.....####/####.....####/.####...#####/.###########./..#########../....#####...."
                        "WIN-MONO 700 e15 .####../######./##..###/#######/##...../##...#./#######/.####.."
                        "WIN-MONO 600 R16 ######./#######/##...##/##...##/#######/######./##.##../##..##./##..##./##...##/##...##"
                        "MVAR SegUIVar.ttf 1049 1049 1049 1049 1049 1024 1024 1024 1024 1024 1024 1024 1024 1024 1024")
                      '("WIN-FONTS-ABSENT"))))
      (is (search line output) "Missing ~A: ~A" line (subseq output (max 0 (- (length output) 3000)))))
    (dolist (bad '("FONTS-ERROR" "FONTS-TIMEOUT" "DJOS lacks" " failed: "))
      (is (not (search bad output)) "~A" output))))
