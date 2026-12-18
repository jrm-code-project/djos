;;; -*- mode: lisp; -*-
(in-package "DJOS-SYSTEM")

;;; Hyper-V integration services (D134): the shutdown and heartbeat channels of the VMBus, so that
;;; Stop-VM (and the host's own shutdown) ends the guest gracefully: volumes are unmounted and the
;;; machine powers off through UEFI's ResetSystem.  Each packet is a pipe header (8 bytes), an ICMSG
;;; header (20 bytes) and the message; a reply keeps the packet and sets the status and flags.

(defparameter +hv-shutdown-class+ '(#x31 #x60 #x0B #x0E #x13 #x52 #x34 #x49 #x81 #x8B #x38 #xD9 #x0C #xED #x39 #xDB)
  "The shutdown service's interface class 0E0B6031-5213-4934-818B-38D90CED39DB, as bytes.")

(defparameter +hv-heartbeat-class+ '(#x39 #x4F #x16 #x57 #x15 #x91 #x78 #x4E #xAB #x55 #x38 #x2F #x3B #xD5 #x42 #x2D)
  "The heartbeat service's interface class 57164F39-9115-4E78-AB55-382F3BD5422D, as bytes.")

(defvar *hv-util-started* nil "The integration channels once opened (HV-UTIL-START).")

(defvar *hv-shutdown-hook* nil
  "A function of the request's kind (:SHUTDOWN or :RESTART) HV-UTIL-REQUEST calls once it has
answered the host, instead of leaving the machine; tests set it.")

(defun hv-util-version-max (base count)
  "The highest (major . minor) of COUNT version pairs of 4 bytes from BASE, as one integer, major
in the high half."
  (let ((best 0))
    (dotimes (i count best)
      (let ((v (logior (ash (%mem-ref16 (+ base (* 4 i))) 16) (%mem-ref16 (+ base (* 4 i) 2)))))
        (when (> v best) (setq best v))))))

(defun hv-util-negotiate (p)
  "Answers a version negotiation in the ICMSG packet at P with the highest framework and message
versions the host offered."
  (let* ((frames (%mem-ref16 (+ p 28))) (messages (%mem-ref16 (+ p 30)))
         (frame (hv-util-version-max (+ p 36) frames))
         (message (hv-util-version-max (+ p 36 (* 4 frames)) messages)))
    (%mem-set16 (+ p 28) 1) (%mem-set16 (+ p 30) 1)
    (%mem-set16 (+ p 36) (ash frame -16)) (%mem-set16 (+ p 38) (logand frame #xFFFF))
    (%mem-set16 (+ p 40) (ash message -16)) (%mem-set16 (+ p 42) (logand message #xFFFF))
    (%mem-set16 (+ p 18) 16)
    (%mem-set32 (+ p 20) 0)))

(defun hv-util-power-off (kind)
  "Ends the guest after a shutdown request: unmounts the volumes, then powers off (:SHUTDOWN) or
restarts (:RESTART) through the firmware.  Does not return, unless a test hook takes over."
  (format t "~&DJOS: the host asked for a ~A~%" (if (eq kind :restart) "restart" "shutdown"))
  (if *hv-shutdown-hook*
      (funcall *hv-shutdown-hook* kind)
      (progn
        (when (fboundp 'sync-store!) (funcall 'sync-store!))
        (when (fboundp 'unmount)
          (handler-case (funcall 'unmount)
            (error (e) (format t "~&DJOS: unmounting: ~A~%" e))))
        (%reset-system (if (eq kind :restart) 0 2)))))

(defun hv-util-request (ch)
  "Takes the next packet of the integration channel CH, answers it and returns the power request it
carried (:SHUTDOWN or :RESTART), else NIL; the second value is true when a packet was handled."
  (let ((type (vmbus-read ch)))
    (if (not (= type 6))
        (values nil (/= type 0))
        (let* ((to (+ (vmbus-channel/packet ch) 4096))
               (transaction (+ (%mem-ref32 (+ to 8)) (ash (%mem-ref32 (+ to 12)) 32)))
               (payload (+ to (* 8 (%mem-ref16 (+ to 2)))))
               (size (- (* 8 (%mem-ref16 (+ to 4))) (* 8 (%mem-ref16 (+ to 2)))))
               (reply (+ (vmbus-channel/packet ch) 16))
               (request nil))
          (if (or (< size 28) (> size 4000))
              (values nil t)
              (progn
                (%mem-move reply payload size)
                (let ((kind (%mem-ref16 (+ reply 12))))
                  (%mem-set32 (+ reply 20) 0)
                  (case kind
                    (0 (hv-util-negotiate reply))
                    (1 (when (>= size 36)
                         (%mem-set64 (+ reply 28) (+ 1 (%mem-ref32 (+ reply 28)) (ash (%mem-ref32 (+ reply 32)) 32)))))
                    (3 (let ((flags (%mem-ref32 (+ reply 36))))
                         (if (or (= flags 0) (= flags 1))      ; Stop-VM sends 1; as Linux's hv_util, both shut down
                             (setq request :shutdown)
                             (%mem-set32 (+ reply 20) #x80004005))))
                    (otherwise (%mem-set32 (+ reply 20) #x80004005))))
                (%mem-set8 (+ reply 25) 5)                  ; transaction (1) and response (4)
                (vmbus-send ch 6 16 size 0 transaction)
                (values request t)))))))

(defun hv-util-run (ch)
  "Serves the integration channel CH for ever; a power request is carried out after its answer."
  (let ((in (channel-in ch)))
    (do () (nil)
      (let ((seen (%mem-ref32 in)))
        (multiple-value-bind (request handled) (hv-util-request ch)
          (cond (request (hv-util-power-off request))
                ((not handled) (%wait-word in seen 100))))))))

(defun hv-util-start ()
  "Under Hyper-V, opens the shutdown and heartbeat channels and serves each on a thread of its own;
the channels, or NIL elsewhere.  Never signals."
  (handler-case
      (when (and (null *hv-util-started*) (vmbus-start))
        (dolist (class (list +hv-shutdown-class+ +hv-heartbeat-class+))
          (let* ((offer (find-if (lambda (o) (and (equal (first o) class) (zerop (fourth o)))) *hv-offers*))
                 (rings (and offer (hv-open (second offer)))))
            (when rings
              (let ((ch (make-vmbus-channel (second offer) (third offer) rings)))
                (push ch *hv-util-started*)
                (make-thread (lambda () (hv-util-run ch)) :name "Hyper-V integration")))))
        *hv-util-started*)
    (error (e) (format t "~&DJOS: Hyper-V integration services: ~A~%" e) nil)))
