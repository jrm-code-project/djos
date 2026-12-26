;;; -*- mode: lisp; -*-
;;;; The clipboard of Win32 programs (D163, D164, D165; split from win32-images.lisp): user32's, one for every
;;;; program (*W-CLIPBOARD*), bytes kept in Lisp and an HGLOBAL made for each reader, text formats made from each
;;;; other, registered formats and atoms, delayed rendering and clipboard viewers; and OLE's clipboard over it.

(in-package "DJOS-SYSTEM")

;;; ---- the clipboard (D163): user32's, shared by every program, and OLE's over it

(defstruct (w-clipboard (:conc-name w-clipboard/) (:constructor make-w-clipboard ()) (:copier nil))
  "The clipboard every Win32 program shares (D163): its FORMATS, (format . data) in the order they were set, DATA
the bytes (kept here, each program having its own address space) or, for CF_BITMAP, the W-BITMAP; the OWNER window
EmptyClipboard named; the PROCESS that has it open and the WINDOW it opened it for, and the HGLOBALs SetClipboardData
was given meanwhile (GIVEN, freed at CloseClipboard); its SEQUENCE number, moved by each change, and whether it
CHANGED since it was opened; the IDataObject OleSetClipboard put on it, (process . address); the windows
AddClipboardFormatListener named; and the copies GetClipboardData made, (process format sequence address) each.
D164: a format set for delayed rendering has the DATA :DELAYED until its owner renders it; the first window of the
clipboard viewer chain (VIEWER, 0 for none); while the owner renders a format for another program (WM_RENDERFORMAT),
RENDERING, (gui . format), which lets the owner put it without having the clipboard open; and the formats OLE got
in a stream (STREAMS), which its IDataObject offers as TYMED_ISTREAM too.  D165: the formats OLE's object offers in
media it is asked for anew each time (LIVE, (format . tymeds), TYMED_FILE's), while it is on the clipboard."
  (formats '()) (owner 0) (process nil) (window 0) (given '()) (sequence 1) (changed nil)
  (data-object nil) (listeners '()) (copies '())
  (viewer 0) (rendering nil) (streams '()) (live '()))

(defvar *w-clipboard* (make-w-clipboard) "The clipboard of every Win32 program (D163).")
(defvar *w-clipboard-lock* (make-mutex :name "win32 clipboard") "Guards *W-CLIPBOARD* and *W-ATOMS*.")
(defvar *w-atoms* '()
  "The names RegisterClipboardFormat and RegisterWindowMessage registered, (id . name) each from #xC000: one table
for both, as Windows' global atoms are (D163).")

(defun call-with-w-clipboard (function)
  "Call FUNCTION holding the clipboard's lock."
  (call-with-mutex *w-clipboard-lock* function))

(defun w-atom (name)
  "The number of the registered NAME (case ignored), registered now when it is new."
  (call-with-w-clipboard
    (lambda ()
      (or (car (find name *w-atoms* :key #'cdr :test #'string-equal))
          (let ((id (+ #xC000 (length *w-atoms*))))
            (push (cons id name) *w-atoms*)
            id)))))

(defun w-clipboard-mine? ()
  "Whether the current program has the clipboard open."
  (eq (w-clipboard/process *w-clipboard*) *w-process*))

(defun w-clipboard-free? ()
  "Whether the current program may open the clipboard: no other program that is still running has it open."
  (let ((holder (w-clipboard/process *w-clipboard*)))
    (or (null holder) (eq holder *w-process*) (process-ended? holder))))

(defparameter +w-text-formats+ '(13 1 7)
  "CF_UNICODETEXT, CF_TEXT and CF_OEMTEXT: each is made from another when only that one is on the clipboard.")

(defun w-clipboard-text (octets format)
  "The text of the clipboard bytes OCTETS of the text FORMAT, up to its NUL; CF_TEXT and CF_OEMTEXT are UTF-8, the
system's code page (W-NARROW-TEXT), whatever the program's own, as on Windows."
  (if (= format 13)
      (let ((out (make-string-output-stream)))
        (do ((k 0 (+ k 2))) ((>= (1+ k) (length octets)))
          (let ((unit (logior (aref octets k) (ash (aref octets (1+ k)) 8))))
            (when (zerop unit) (return))
            (write-char (code-char unit) out)))
        (get-output-stream-string out))
      (w-narrow-text (subseq octets 0 (or (position 0 octets) (length octets))))))

(defun w-text-clipboard-octets (text format)
  "TEXT as clipboard bytes of the text FORMAT, with its NUL: UTF-16 for CF_UNICODETEXT, else UTF-8."
  (if (= format 13)
      (w-wide-octets text)
      (let ((octets (w-units-octets text)))
        (replace (make-array (1+ (length octets)) :element-type '(unsigned-byte 8) :initial-element 0) octets))))

(defun w-clipboard-entries ()
  "The clipboard's formats, (format . data) each, without those set for delayed rendering whose owner window is
gone (D164)."
  (let ((formats (w-clipboard/formats *w-clipboard*)))
    (if (and (rassoc :delayed formats) (not (lookup-w-window (w-clipboard/owner *w-clipboard*))))
        (remove :delayed formats :key #'cdr)
        formats)))

(defun w-clipboard-data (format)
  "What the clipboard has of FORMAT: its bytes (or a CF_BITMAP's W-BITMAP); a text format not there itself made
from another, and CF_LOCALE (US English) beside any text; :DELAYED for one its owner has yet to render (D164); NIL
when there is none."
  (let ((formats (w-clipboard-entries)))
    (or (cdr (assoc format formats))
        (let ((text (find-if (lambda (f) (assoc f formats)) +w-text-formats+)))
          (and text
               (cond ((and (member format +w-text-formats+) (eq (cdr (assoc text formats)) :delayed)) :delayed)
                     ((member format +w-text-formats+)
                      (w-text-clipboard-octets (w-clipboard-text (cdr (assoc text formats)) text) format))
                     ((= format 16) (let ((v (make-array 4 :element-type '(unsigned-byte 8) :initial-element 0)))
                                      (setf (aref v 0) #x09 (aref v 1) #x04)
                                      v))))))))

(defun w-clipboard-formats ()
  "The formats on the clipboard as EnumClipboardFormats gives them: those set, in their order, then those made from
them (CF_LOCALE and the other text formats)."
  (let* ((set (mapcar #'car (w-clipboard-entries)))
         (text? (some (lambda (f) (member f set)) +w-text-formats+)))
    (append set
            (and text? (remove-if (lambda (f) (member f set)) '(16 13 1 7))))))

(defun w-clipboard-changed! ()
  "Count a change of the clipboard: its sequence number moves, and its listeners hear of it when it is closed."
  (incf (w-clipboard/sequence *w-clipboard*))
  (setf (w-clipboard/changed *w-clipboard*) t))

(defun w-clipboard-notify ()
  "Post WM_CLIPBOARDUPDATE to every listening window that is still there, and send WM_DRAWCLIPBOARD to the first
window of the viewer chain, which passes it on (D164; queued for its program, as SendNotifyMessage does)."
  (let ((viewer (lookup-w-window (w-clipboard/viewer *w-clipboard*))))
    (when viewer
      (w-ask (w-window/gui viewer) (lambda () (w-send viewer #x308 0 0)) :wait? nil)))
  (setf (w-clipboard/listeners *w-clipboard*) (remove-if-not #'lookup-w-window (w-clipboard/listeners *w-clipboard*)))
  (dolist (handle (w-clipboard/listeners *w-clipboard*))
    (let* ((window (lookup-w-window handle)) (gui (and window (w-window/gui window))))
      (when gui
        (call-with-mutex (w-gui/lock gui)
          (lambda () (setf (w-gui/posted gui) (append (w-gui/posted gui) (list (list handle #x31D 0 0))))))))))

(defun w-clipboard-copy (format)
  "A copy of the clipboard's FORMAT for the current program: an HGLOBAL in its heap (made again only when the
clipboard changed), or a new handle of a CF_BITMAP's bitmap; 0 when it has none."
  (let ((data (w-clipboard-data format)))
    (cond ((or (null data) (eq data :delayed)) 0)
          ((w-bitmap? data) (w-new-handle data))
          ((not (vectorp data)) 0)                                                  ; D165: a storage OLE took
          (t (let* ((clipboard *w-clipboard*) (sequence (w-clipboard/sequence clipboard))
                    (old (find-if (lambda (c) (and (eq (first c) *w-process*) (= (second c) format))) (w-clipboard/copies clipboard))))
               (if (and old (= (third old) sequence))
                   (fourth old)
                   (let ((address (w-allocate (length data))))
                     (when old
                       (setf (w-clipboard/copies clipboard) (remove old (w-clipboard/copies clipboard)))
                       (remhash (fourth old) (win32/global-sizes *w*))
                       (w-free (fourth old)))
                     (unless (zerop address)
                       (w-write address data)
                       (setf (gethash address (win32/global-sizes *w*)) (length data))
                       (setf (w-clipboard/copies clipboard)
                             (cons (list *w-process* format sequence address)
                                   (remove-if (lambda (c) (process-ended? (first c))) (w-clipboard/copies clipboard)))))
                     address)))))))

(defun w-global-octets (handle)
  "The bytes of the HGLOBAL HANDLE of the current program: as many as GlobalAlloc was asked for (else its block's)."
  (let ((size (or (gethash handle (win32/global-sizes *w*)) (gethash handle (win32/blocks *w*)) 0)))
    (w-read handle size)))

(defun w-clipboard-put! (format data)
  "Put DATA (bytes, a W-BITMAP, or :DELAYED) on the clipboard as FORMAT, in place of what it had of it; rendering a
delayed format (D164) is no change of the clipboard."
  (let* ((clipboard *w-clipboard*) (entry (assoc format (w-clipboard/formats clipboard))))
    (setf (w-clipboard/streams clipboard) (remove format (w-clipboard/streams clipboard)))
    (if (and entry (eq (cdr entry) :delayed))
        (setf (cdr entry) data)
        (progn (setf (w-clipboard/formats clipboard)
                     (append (remove format (w-clipboard/formats clipboard) :key #'car) (list (cons format data))))
               (w-clipboard-changed!)))))

;;; delayed rendering (D164)

(defun w-clipboard-delayed-source (format)
  "The format set for delayed rendering that FORMAT comes from (itself, or the text format a text format is made
from), or NIL."
  (let ((formats (w-clipboard-entries)))
    (cond ((eq (cdr (assoc format formats)) :delayed) format)
          ((and (member format +w-text-formats+) (not (assoc format formats)))
           (let ((text (find-if (lambda (f) (assoc f formats)) +w-text-formats+)))
             (and text (eq (cdr (assoc text formats)) :delayed) text))))))

(defun w-clipboard-render (format)
  "When FORMAT, or the text format it is made from, was set for delayed rendering: have the clipboard's owner render
it, WM_RENDERFORMAT sent to its window, in whichever program (it puts the data with SetClipboardData meanwhile, the
clipboard open or not).  Not holding the clipboard's lock; from a Win32 function that calls the program."
  (let* ((source (call-with-w-clipboard (lambda () (w-clipboard-delayed-source format))))
         (window (and source (lookup-w-window (w-clipboard/owner *w-clipboard*)))))
    (when window
      (call-with-w-clipboard (lambda () (setf (w-clipboard/rendering *w-clipboard*) (cons (w-window/gui window) source))))
      (unwind-protect (w-send-across window #x305 source 0)                                 ; WM_RENDERFORMAT
        (call-with-w-clipboard (lambda () (setf (w-clipboard/rendering *w-clipboard*) nil)))))))

(defun w-clipboard-rendering? (format)
  "Whether the current program is rendering FORMAT for another (WM_RENDERFORMAT): it may put it without having the
clipboard open."
  (let ((rendering (w-clipboard/rendering *w-clipboard*)))
    (and rendering (w-own-gui? (car rendering)) (= (cdr rendering) format))))

(defun w-clipboard-destroy-notice ()
  "Tell the clipboard's owner window, when it is still there, that its data goes: WM_DESTROYCLIPBOARD, sent to it in
whichever program (D164).  Before emptying the clipboard, not holding its lock."
  (let ((window (lookup-w-window (w-clipboard/owner *w-clipboard*))))
    (when window (w-send-across window #x307 0 0))))

(defun w-clipboard-owner-going (window)
  "Before WINDOW is destroyed: when it owns the clipboard and formats wait for rendering, it renders them all
(WM_RENDERALLFORMATS: it opens the clipboard and puts each); those it leaves go (D164)."
  (when (and (= (w-window/handle window) (w-clipboard/owner *w-clipboard*))
             (call-with-w-clipboard (lambda () (rassoc :delayed (w-clipboard/formats *w-clipboard*)))))
    (w-send window #x306 0 0)
    (call-with-w-clipboard
      (lambda ()
        (setf (w-clipboard/formats *w-clipboard*) (remove :delayed (w-clipboard/formats *w-clipboard*) :key #'cdr))))))

(defun w-process-gui (process)
  "The GUI state of the first thread with windows of the Win32 PROCESS, else of its first, or NIL (D165)."
  (let ((guis (and process (process/win32 process) (win32/guis (process/win32 process)))))
    (or (find-if (lambda (gui) (find gui *w-windows* :key #'w-window/gui)) guis) (first guis))))

(defun w-clipboard-release-object ()
  "Let go of the IDataObject OleSetClipboard put on the clipboard (Release: now when it is the current program's,
else queued in its own, D165) and of the formats only it gives (LIVE)."
  (let ((object (w-clipboard/data-object *w-clipboard*)))
    (setf (w-clipboard/data-object *w-clipboard*) nil (w-clipboard/live *w-clipboard*) '())
    (when object
      (destructuring-bind (process . data) object
        (if (eq process *w-process*)
            (w-com-call data 2)
            (let ((gui (w-process-gui process)))
              (when (and gui (not (w-gui-ended? gui)))
                (w-ask gui (lambda () (w-com-call data 2)) :wait? nil))))))))

(define-win32 w-open-clipboard ("user32.dll" "OpenClipboard") (hwnd)
  "Open the clipboard for the program (its window HWND, which EmptyClipboard makes the owner): 1, or 0 with
ERROR_ACCESS_DENIED when another program has it open."
  (call-with-w-clipboard
    (lambda ()
      (if (w-clipboard-free?)
          (let ((clipboard *w-clipboard*))
            (setf (w-clipboard/process clipboard) *w-process* (w-clipboard/window clipboard) hwnd
                  (w-clipboard/given clipboard) '() (w-clipboard/changed clipboard) nil)
            1)
          (w-fail 5 0)))))

(define-win32 w-close-clipboard ("user32.dll" "CloseClipboard") ()
  "Close the clipboard the program opened, freeing the HGLOBALs it gave SetClipboardData; its listeners hear of a
change (WM_CLIPBOARDUPDATE) and its viewers (WM_DRAWCLIPBOARD, D164).  0 with ERROR_CLIPBOARD_NOT_OPEN when it had
not."
  (call-with-w-clipboard
    (lambda ()
      (if (w-clipboard-mine?)
          (let ((clipboard *w-clipboard*))
            (dolist (handle (w-clipboard/given clipboard))
              (remhash handle (win32/global-sizes *w*))
              (w-free handle))
            (setf (w-clipboard/process clipboard) nil (w-clipboard/given clipboard) '())
            (when (w-clipboard/changed clipboard)
              (setf (w-clipboard/changed clipboard) nil)
              (w-clipboard-notify))
            1)
          (w-fail 1418 0)))))

(define-win32 w-empty-clipboard ("user32.dll" :callback "EmptyClipboard") ()
  "Empty the clipboard the program has open and make the window it opened it for its owner, the owner before told
(WM_DESTROYCLIPBOARD, D164): 1, or 0 with ERROR_CLIPBOARD_NOT_OPEN."
  (when (call-with-w-clipboard #'w-clipboard-mine?) (w-clipboard-destroy-notice))
  (call-with-w-clipboard
    (lambda ()
      (if (w-clipboard-mine?)
          (let ((clipboard *w-clipboard*))
            (w-clipboard-release-object)
            (setf (w-clipboard/formats clipboard) '() (w-clipboard/owner clipboard) (w-clipboard/window clipboard))
            (w-clipboard-changed!)
            1)
          (w-fail 1418 0)))))

(define-win32 w-set-clipboard-data ("user32.dll" "SetClipboardData") ((format :uint) handle)
  "Put the HGLOBAL HANDLE (an HBITMAP for CF_BITMAP) on the clipboard the program has open as FORMAT: its bytes
are copied, and the handle is the system's until CloseClipboard frees it (a bitmap's stays the program's).
HANDLE; 0 with ERROR_CLIPBOARD_NOT_OPEN.  A NULL HANDLE sets FORMAT for delayed rendering (D164): the owner renders
it when a program asks for it (WM_RENDERFORMAT), and puts it then without having the clipboard open (its handle
freed at once, the clipboard being another program's)."
  (call-with-w-clipboard
    (lambda ()
      (let ((rendering? (and (/= handle 0) (w-clipboard-rendering? format))))
        (cond ((not (or (w-clipboard-mine?) rendering?)) (w-fail 1418 0))
              ((zerop handle) (w-clipboard-put! format :delayed) 0)
              ((= format 2)
               (let ((bitmap (w-object handle)))
                 (if (w-bitmap? bitmap) (progn (w-clipboard-put! 2 bitmap) handle) (w-fail 6 0))))
              (t (w-clipboard-put! format (w-global-octets handle))
                 (if (and rendering? (not (w-clipboard-mine?)))
                     (progn (remhash handle (win32/global-sizes *w*)) (w-free handle))
                     (pushnew handle (w-clipboard/given *w-clipboard*)))
                 handle))))))

(define-win32 w-get-clipboard-data ("user32.dll" :callback "GetClipboardData") ((format :uint))
  "What the clipboard the program has open holds of FORMAT (CF_TEXT, CF_OEMTEXT and CF_UNICODETEXT made from each
other; one set for delayed rendering rendered by its owner first, D164): an HGLOBAL in the program's heap, the
system's (valid until the clipboard changes), or an HBITMAP; 0 when it has none or the program has not opened the
clipboard (the last error left as it was, as Windows does)."
  (if (call-with-w-clipboard #'w-clipboard-mine?)
      (progn (w-clipboard-render format)
             (call-with-w-clipboard (lambda () (if (w-clipboard-mine?) (w-clipboard-copy format) 0))))
      0))

(define-win32 w-is-clipboard-format-available ("user32.dll" "IsClipboardFormatAvailable") ((format :uint))
  "Whether the clipboard has FORMAT, made or not."
  (call-with-w-clipboard (lambda () (w-truth (w-clipboard-data format)))))

(define-win32 w-count-clipboard-formats ("user32.dll" "CountClipboardFormats") ()
  "How many formats the clipboard has, those made from others included."
  (call-with-w-clipboard (lambda () (length (w-clipboard-formats)))))

(define-win32 w-enum-clipboard-formats ("user32.dll" "EnumClipboardFormats") ((format :uint))
  "The clipboard's format after FORMAT (0: its first), of the clipboard the program has open; 0 at the end (with
ERROR_SUCCESS), or with ERROR_CLIPBOARD_NOT_OPEN."
  (call-with-w-clipboard
    (lambda ()
      (if (w-clipboard-mine?)
          (let ((formats (w-clipboard-formats)))
            (or (if (zerop format) (first formats) (second (member format formats)))
                (w-fail 0 0)))
          (w-fail 1418 0)))))

(define-win32-both w-register-clipboard-format ("user32.dll" ("RegisterClipboardFormatA" "RegisterWindowMessageA")
                                                             ("RegisterClipboardFormatW" "RegisterWindowMessageW"))
    ((name :text))
  "The number of the clipboard format or window message NAME, from #xC000, the same for every program and for the
same name (case ignored); 0 for no name."
  (if (or (null name) (zerop (length name))) (w-fail 87 0) (w-atom name)))

(define-win32-both w-get-clipboard-format-name ("user32.dll" ("GetClipboardFormatNameA") ("GetClipboardFormatNameW"))
    ((format :uint) buffer (size :int))
  "The name of the registered clipboard FORMAT into BUFFER of SIZE characters: its length, or 0."
  (let ((name (call-with-w-clipboard (lambda () (cdr (assoc format *w-atoms*))))))
    (if (and name (plusp size))
        (w-control-text-out name buffer size wide?)
        (w-fail 87 0))))

(define-win32 w-get-clipboard-owner ("user32.dll" "GetClipboardOwner") ()
  "The window that owns the clipboard (EmptyClipboard's), or 0."
  (let ((owner (w-clipboard/owner *w-clipboard*))) (if (lookup-w-window owner) owner 0)))
(define-win32 w-get-open-clipboard-window ("user32.dll" "GetOpenClipboardWindow") ()
  "The window the clipboard is open for, or 0."
  (if (w-clipboard/process *w-clipboard*) (w-clipboard/window *w-clipboard*) 0))
(define-win32 w-get-clipboard-sequence-number ("user32.dll" "GetClipboardSequenceNumber") ()
  "The clipboard's sequence number, which each change moves."
  (w-clipboard/sequence *w-clipboard*))

(define-win32 w-add-clipboard-format-listener ("user32.dll" "AddClipboardFormatListener") (hwnd)
  "Have the window HWND hear of each change of the clipboard (WM_CLIPBOARDUPDATE, posted when it is closed)."
  (if (lookup-w-window hwnd)
      (call-with-w-clipboard (lambda () (pushnew hwnd (w-clipboard/listeners *w-clipboard*)) 1))
      (w-fail 1400 0)))
(define-win32 w-set-clipboard-viewer ("user32.dll" :callback "SetClipboardViewer") (hwnd)
  "Put the window HWND first in the clipboard viewer chain (D164): it hears of each change (WM_DRAWCLIPBOARD, at
once too) and passes it on to the window that was first, which this returns (0 for none)."
  (let ((window (lookup-w-window hwnd)))
    (if (null window)
        (w-fail 1400 0)
        (let ((next (call-with-w-clipboard
                      (lambda ()
                        (let ((next (if (lookup-w-window (w-clipboard/viewer *w-clipboard*)) (w-clipboard/viewer *w-clipboard*) 0)))
                          (setf (w-clipboard/viewer *w-clipboard*) hwnd)
                          next)))))
          (w-send window #x308 0 0)                                                    ; WM_DRAWCLIPBOARD
          next))))

(define-win32 w-get-clipboard-viewer ("user32.dll" "GetClipboardViewer") ()
  "The first window of the clipboard viewer chain, or 0 (D164)."
  (let ((viewer (w-clipboard/viewer *w-clipboard*))) (if (lookup-w-window viewer) viewer 0)))

(define-win32 w-change-clipboard-chain ("user32.dll" :callback "ChangeClipboardChain") (remove next)
  "Take the window REMOVE out of the clipboard viewer chain, NEXT the window after it (D164): when it is first, NEXT
is first now; else the first window hears of it (WM_CHANGECBCHAIN, sent in whichever program; each passes it on
until the window before REMOVE takes NEXT for its next).  1 when REMOVE was first (as Wine does), else the message's
result, as Windows 11 gives it (usually 0)."
  (let ((first (call-with-w-clipboard
                 (lambda ()
                   (if (= (w-clipboard/viewer *w-clipboard*) remove)
                       (progn (setf (w-clipboard/viewer *w-clipboard*) next) nil)
                       (lookup-w-window (w-clipboard/viewer *w-clipboard*)))))))
    (cond ((null first) 1)
          (t (ldb (byte 32 0) (w-send-across first #x30D remove next))))))                      ; WM_CHANGECBCHAIN

(define-win32 w-remove-clipboard-format-listener ("user32.dll" "RemoveClipboardFormatListener") (hwnd)
  "Stop the window HWND hearing of the clipboard's changes."
  (call-with-w-clipboard
    (lambda ()
      (if (member hwnd (w-clipboard/listeners *w-clipboard*))
          (progn (setf (w-clipboard/listeners *w-clipboard*) (remove hwnd (w-clipboard/listeners *w-clipboard*))) 1)
          (w-fail 87 0)))))

;;; text to and from the clipboard, for DJOS's own controls (an edit field's copy and paste)

(defun w-clipboard-set-text (text)
  "Put TEXT on the clipboard as CF_UNICODETEXT, in place of what it had, as a program's copy does (its owner told
first, from a function that may call the program, D164); whether it could (no other program had it open)."
  (when (and *w-invokes* (call-with-w-clipboard #'w-clipboard-free?)) (w-clipboard-destroy-notice))
  (call-with-w-clipboard
    (lambda ()
      (when (w-clipboard-free?)
        (let ((clipboard *w-clipboard*))
          (when (w-clipboard/data-object clipboard)
            (if *w-invokes* (w-clipboard-release-object) (setf (w-clipboard/data-object clipboard) nil (w-clipboard/live clipboard) '())))
          (setf (w-clipboard/formats clipboard) (list (cons 13 (w-text-clipboard-octets text 13)))
                (w-clipboard/owner clipboard) 0 (w-clipboard/streams clipboard) '())
          (w-clipboard-changed!)
          (setf (w-clipboard/changed clipboard) nil)
          (w-clipboard-notify)
          t)))))

(defun w-clipboard-get-text ()
  "The clipboard's text (CF_UNICODETEXT, made from another text format if need be; from a function that may call the
program, rendered by its owner first when it was delayed, D164), or NIL."
  (when *w-invokes* (w-clipboard-render 13))
  (call-with-w-clipboard
    (lambda () (let ((data (w-clipboard-data 13))) (and (vectorp data) (w-clipboard-text data 13))))))

(defun w-forget-clipboard-programs ()
  "When an image starts: keep what the clipboard holds, but nothing of the programs that used it, which are over."
  (let ((clipboard *w-clipboard*))
    (setf (w-clipboard/formats clipboard) (remove :delayed (w-clipboard/formats clipboard) :key #'cdr)
          (w-clipboard/owner clipboard) 0 (w-clipboard/process clipboard) nil (w-clipboard/window clipboard) 0
          (w-clipboard/given clipboard) '() (w-clipboard/data-object clipboard) nil (w-clipboard/listeners clipboard) '()
          (w-clipboard/copies clipboard) '() (w-clipboard/viewer clipboard) 0 (w-clipboard/rendering clipboard) nil
          (w-clipboard/live clipboard) '())))

(push 'w-forget-clipboard-programs *init-hooks*)
