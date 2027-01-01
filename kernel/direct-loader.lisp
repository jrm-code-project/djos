;;; -*- mode: lisp; -*-

(in-package "DJOS-KERNEL")

;;; The direct loader (D239): starts the kernel of a boot disk in QEMU without UEFI firmware, which takes over a second.
;;; QEMU's qboot.rom enters it as a PVH kernel (-bios qboot.rom -kernel djos-loader.elf).  It reads
;;; \EFI\BOOT\BOOTX64.EFI from the first disk that has it, as the firmware would, and gives it the boot services the
;;; kernel uses, and no others: memory, block devices, FAT32 files, graphics, the ACPI tables, LoadImage and reset.
;;; Only virtio-blk disks on bus 0 of a q35 machine are seen.  The kernel is the same as under real firmware.
;;;
;;; Everything but the entry and the services' calling convention is restricted CLC (RESTRICTED-KERNEL-CODE).  Addresses
;;; are fixed: the loader has the second MiB to itself, which the memory map reports as EfiRuntimeServicesCode, since
;;; ResetSystem stays there.

(defconstant +loader-code+ #x101000 "Where the loader is loaded and entered.")
(defconstant +loader-start+ #x100000)
(defconstant +loader-end+ #x200000)
(defconstant +loader-zeroed+ #x140000 "The loader clears its tables from here to +LOADER-ZEROED-END+.")
(defconstant +loader-zeroed-end+ #x148000)
(defconstant +loader-disks+ 8 "The most disks the loader drives.")
(defconstant +loader-queue+ 8 "Descriptors in a disk's virtqueue.")
(defconstant +loader-ecam+ #xB0000000 "Where the loader maps PCI configuration space if qboot has not.")
(defconstant +loader-memory-window+ #xC0000000 "Where the memory BARs are assigned from, upwards.")
(defconstant +loader-port-window+ #xC000 "Where the I/O BARs are assigned from, upwards.")
(defconstant +loader-regions+ 800 "The most entries in the memory map; an allocation can add two.")
(defconstant +loader-run-bytes+ (* 32 1024 1024) "The most one request of a file read takes.")

(defparameter *loader-layout*
  '(:pml4 #x140000 :pdpt #x141000 :state #x142000 :disks #x144000 :volumes #x144800 :files #x144C00
    :handles #x144E80 :block-handles #x145000 :file-handles #x145080 :long-name #x145200 :short-name #x145500
    :system-table #x146000 :runtime #x146100 :configuration #x146200 :boot-services #x146400 :images #x146800
    :graphics #x147000
    :map #x148000 :queues #x150000 :sector #x158000 :fat #x159000 :directory #x160000 :stack #x1A0000)
  "Addresses of the loader's tables.  From :MAP on they are not cleared; :STACK is the stack's top.")

(defparameter *loader-state*
  '(:ecam 8 :regions 16 :disk-count 24 :volume-count 32 :next-file 40 :fat-disk 48 :fat-sector 56
    :next-memory 64 :next-port 72 :graphics 80 :image-count 88 :scratch 96 :room 104 :long-name? 112)
  "Offsets of the loader's variables from :STATE, a word each.")

(defun loader-at (name &optional (offset 0))
  "The address OFFSET bytes into the table NAME."
  (+ (or (getf *loader-layout* name) (error "No loader table ~S" name)) offset))

(defun loader-state (name)
  "The address of the loader's variable NAME."
  (loader-at :state (or (getf *loader-state* name) (error "No loader variable ~S" name))))

(defun loader-memory ()
  "Restricted CLC: the memory map, in EFI_MEMORY_DESCRIPTORs of 40 bytes, and its services."
  `((defun region (index) (%fx+ ,(loader-at :map) (%fx* index 40)))
    (defun region-end (region)
      (%fx+ (%mem-ref-word (%fx+ region 8)) (%fx-ash (%mem-ref-word (%fx+ region 24)) ,+hw-page-shift+)))
    (defun add-region (type start end)
      (let* ((count (%mem-ref-word ,(loader-state :regions))) (region (region count)))
        (%mem-set-word region type)
        (%mem-set-word (%fx+ region 8) start)
        (%mem-set-word (%fx+ region 16) 0)
        (%mem-set-word (%fx+ region 24) (%fx-ash (%fx- end start) ,(- +hw-page-shift+)))
        (%mem-set-word (%fx+ region 32) 15)
        (%mem-set-word ,(loader-state :regions) (%fx+ count 1))
        0))
    (defun retype (region start end type)
      "Give [START, END), a part of REGION, a TYPE of its own."
      (let* ((old (%mem-ref32 region)) (low (%mem-ref-word (%fx+ region 8))) (high (region-end region)))
        (if (%fx< end high) (add-region old end high) 0)
        (if (%fx< low start)
            (progn (%mem-set-word (%fx+ region 24) (%fx-ash (%fx- start low) ,(- +hw-page-shift+)))
                   (add-region type start end))
            (progn (%mem-set-word region type)
                   (%mem-set-word (%fx+ region 24) (%fx-ash (%fx- end start) ,(- +hw-page-shift+)))))
        0))
    (defun allocate-pages (kind type pages where)
      "EFI AllocatePages: KIND 0 takes any pages below 4 GiB, 1 the highest up to the address at WHERE, 2 those there."
      (let* ((bytes (%fx-ash pages ,+hw-page-shift+)) (asked (%mem-ref-word where))
             (limit (if (%fx= kind 0) #x100000000 (if (%fx= kind 1) (%fx+ asked 1) (%fx+ asked bytes))))
             (count (%mem-ref-word ,(loader-state :regions))))
        (cl:let next ((i 0) (best 0) (at 0))
          (if (%fx< i count)
              (let* ((region (region i)) (high (region-end region))
                     (start (%fx- (%fx-and (if (%fx< limit high) limit high) ,(- +hw-page-bytes+)) bytes)))
                (if (if (%fx= (%mem-ref32 region) 7)
                        (if (%fx< start (%mem-ref-word (%fx+ region 8))) nil
                            (if (%fx= kind 2) (%fx= start asked) (%fx< at start)))
                        nil)
                    (next (%fx+ i 1) region start)
                    (next (%fx+ i 1) best at)))
              (if (if (%fx= best 0) t (%fx< ,(- +loader-regions+ 2) count)) 9
                  (progn (retype best at (%fx+ at bytes) (%fx-and type 15))
                         (%mem-set-word where at)
                         0))))))
    (defun free-pages (address pages)
      (let ((count (%mem-ref-word ,(loader-state :regions))))
        (cl:let next ((i 0))
          (if (%fx< i count)
              (let ((region (region i)))
                (if (if (%fx< address (%mem-ref-word (%fx+ region 8))) nil (%fx< address (region-end region)))
                    (retype region address (%fx+ address (%fx-ash pages ,+hw-page-shift+)) 7)
                    (next (%fx+ i 1))))
              2))))
    (defun copy (from to bytes)
      "Copy BYTES, rounded up to a multiple of 4."
      (cl:let next ((i 0))
        (if (%fx< i bytes)
            (progn (%mem-set32 (%fx+ to i) (%mem-ref32 (%fx+ from i))) (next (%fx+ i 4)))
            0)))
    (defun get-memory-map (size map key descriptor-size)
      (let ((bytes (%fx* (%mem-ref-word ,(loader-state :regions)) 40)) (room (%mem-ref-word size)))
        (%mem-set-word size bytes)
        (%mem-set-word descriptor-size 40)
        (%mem-set-word key bytes)
        (if (%fx< room bytes) 5 (copy ,(loader-at :map) map bytes))))
    (defun memory-start (info)
      "The RAM of the PVH start INFO, from page 1 on, without the loader's own."
      (let ((entries (%mem-ref32 (%fx+ info 48))) (table (%mem-ref-word (%fx+ info 40))))
        (cl:let next ((i 0))
          (if (%fx< i entries)
              (let* ((entry (%fx+ table (%fx* i 24))) (low (%mem-ref-word entry))
                     (high (%fx+ low (%mem-ref-word (%fx+ entry 8))))
                     (start (if (%fx< low 1) ,+hw-page-bytes+ (%fx-and (%fx+ low ,+hw-page-mask+) ,(- +hw-page-bytes+))))
                     (end (%fx-and high ,(- +hw-page-bytes+))))
                (if (if (%fx= (%mem-ref32 (%fx+ entry 16)) 1) (%fx< start end) nil) (add-region 7 start end) 0)
                (next (%fx+ i 1)))
              (progn (%mem-set-word ,(loader-state :scratch) ,+loader-start+)
                     (allocate-pages 2 5 ,(ash (- +loader-end+ +loader-start+) (- +hw-page-shift+))
                                     ,(loader-state :scratch)))))))))

(defun loader-devices ()
  "Restricted CLC: the devices of PCI bus 0.  Their BARs are assigned here, since qboot leaves that to the kernel."
  `((defun configuration (function offset)
      (%fx+ (%fx+ (%mem-ref-word ,(loader-state :ecam)) (%fx-ash function 12)) offset))
    (defun window (bar) (if (%fx= (%fx-and bar 1) 1) ,(loader-state :next-port) ,(loader-state :next-memory)))
    (defun assign-bar (register bar)
      "Size the BAR at REGISTER, whose type bits are those of BAR, and assign it an address."
      (progn
        (%mem-set32 register #xFFFFFFFF)
        (let* ((ones (%mem-ref32 register)) (port? (%fx= (%fx-and bar 1) 1))
               (size (if (%fx= ones 0) 0
                         (if port? (%fx- #x10000 (%fx-and ones #xFFFC)) (%fx- #x100000000 (%fx-and ones #xFFFFFFF0)))))
               (window (window bar))
               (address (if (%fx= size 0) 0 (%fx-and (%fx- (%fx+ (%mem-ref-word window) size) 1) (%fx- 0 size)))))
          (%mem-set32 register address)
          (if (%fx= size 0) 0 (%mem-set-word window (%fx+ address size)))
          0)))
    (defun assign-bars (function)
      (cl:let next ((register (configuration function 16))
                    (left (if (%fx= (%fx-and (%mem-ref8 (configuration function 14)) 127) 0) 6 0)))
        (if (%fx< 0 left)
            (let* ((bar (%mem-ref32 register)) (wide? (%fx= (%fx-and bar 7) 4)))
              (assign-bar register bar)
              (if wide? (%mem-set32 (%fx+ register 4) 0) 0)
              (next (%fx+ register (if wide? 8 4)) (%fx- left (if wide? 2 1))))
            (let ((command (%mem-ref16 (configuration function 4))))
              ;; I/O and memory space and bus mastering on
              (%mem-set16 (configuration function 4) (%fx+ (%fx- command (%fx-and command 7)) 7))
              0))))
    (defun bar-address (function index)
      (let* ((register (configuration function (%fx+ 16 (%fx* index 4)))) (low (%mem-ref32 register)))
        (%fx+ (%fx-and low #xFFFFFFF0)
              (if (%fx= (%fx-and low 6) 4) (%fx-ash (%mem-ref32 (%fx+ register 4)) 32) 0))))
    (defun virtio-capability (function type)
      "The address of FUNCTION's virtio capability of TYPE in its configuration space, or 0."
      (cl:let next ((at (%mem-ref8 (configuration function 52))))
        (if (%fx= at 0) 0
            (let ((capability (configuration function at)))
              (if (if (%fx= (%mem-ref8 capability) 9) (%fx= (%mem-ref8 (%fx+ capability 3)) type) nil)
                  capability
                  (next (%mem-ref8 (%fx+ capability 1))))))))
    (defun virtio-registers (function type)
      (let ((capability (virtio-capability function type)))
        (if (%fx= capability 0) 0
            (%fx+ (bar-address function (%mem-ref8 (%fx+ capability 4))) (%mem-ref32 (%fx+ capability 8))))))
    (defun set-address (register address)
      (progn (%mem-set32 register (%fx-and address #xFFFFFFFF)) (%mem-set32 (%fx+ register 4) (%fx-ash address -32)) 0))
    (defun clear (address bytes)
      (cl:let next ((i 0))
        (if (%fx< i bytes) (progn (%mem-set32 (%fx+ address i) 0) (next (%fx+ i 4))) 0)))
    (defun disk-start (function)
      "Start a virtio-blk disk (VIRTIO 1.0, 3.1.1).  Its record begins with its EFI_BLOCK_IO_PROTOCOL: the protocol, then
at +48 the media, at +96 the virtio registers, at +104 the notification address and at +112 the queue's page."
      (let* ((count (%mem-ref-word ,(loader-state :disk-count)))
             (disk (%fx+ ,(loader-at :disks) (%fx-ash count 8)))
             (queue (%fx+ ,(loader-at :queues) (%fx-ash count ,+hw-page-shift+)))
             (common (virtio-registers function 1)) (notify (virtio-registers function 2))
             (device (virtio-registers function 4)))
        (if (if (%fx< count ,+loader-disks+) (if (%fx= common 0) t (if (%fx= notify 0) t (%fx= device 0))) t) 1
            (progn
              (%mem-set8 (%fx+ common 20) 0)
              (cl:let next () (if (%fx= (%mem-ref8 (%fx+ common 20)) 0) 0 (next)))
              (%mem-set8 (%fx+ common 20) 1)
              (%mem-set8 (%fx+ common 20) 3)
              (%mem-set32 common 0)
              (let ((read-only (%fx-and (%mem-ref32 (%fx+ common 4)) 32))) ; VIRTIO_BLK_F_RO
                (%mem-set32 (%fx+ common 8) 0)
                (%mem-set32 (%fx+ common 12) read-only)
                (%mem-set32 (%fx+ common 8) 1)
                (%mem-set32 (%fx+ common 12) 1)                            ; VIRTIO_F_VERSION_1
                (%mem-set8 (%fx+ common 20) 11)
                (%mem-set8 (%fx+ disk 55) (%fx-ash read-only -5)))
              (clear queue 1024)
              (%mem-set16 (%fx+ common 22) 0)
              (%mem-set16 (%fx+ common 24) ,+loader-queue+)
              (%mem-set16 (%fx+ common 26) #xFFFF)
              (set-address (%fx+ common 32) queue)
              (set-address (%fx+ common 40) (%fx+ queue 256))
              (set-address (%fx+ common 48) (%fx+ queue 512))
              (%mem-set16 (%fx+ queue 256) 1)                              ; no interrupts: the loader polls
              (%mem-set-word (%fx+ disk 96) common)
              (%mem-set-word (%fx+ disk 104)
                             (%fx+ notify (%fx* (%mem-ref16 (%fx+ common 30))
                                                (%mem-ref32 (%fx+ (virtio-capability function 2) 16)))))
              (%mem-set-word (%fx+ disk 112) queue)
              (%mem-set16 (%fx+ common 28) 1)
              (%mem-set8 (%fx+ common 20) 15)
              ;; the media: present, not removable, no partition, sectors of 512 bytes
              (%mem-set-word disk #x20001)
              (%mem-set-word (%fx+ disk 8) (%fx+ disk 48))
              (%mem-set8 (%fx+ disk 53) 1)
              (%mem-set32 (%fx+ disk 60) 512)
              (%mem-set32 (%fx+ disk 64) 1)
              (%mem-set-word (%fx+ disk 72)
                             (%fx- (%fx+ (%mem-ref32 device) (%fx-ash (%mem-ref32 (%fx+ device 4)) 32)) 1))
              (let ((handle (%fx+ ,(loader-at :handles) (%fx* count 32))))
                (%mem-set-word handle disk)
                (%mem-set-word (%fx+ ,(loader-at :block-handles) (%fx* count 8)) handle))
              (%mem-set-word ,(loader-state :disk-count) (%fx+ count 1))
              0))))
    (defun transfer (disk type sector bytes buffer)
      "Make one request of DISK, TYPE 0 a read and 1 a write, and wait for it; 0, or the device's error."
      (let* ((queue (%mem-ref-word (%fx+ disk 112))) (index (%mem-ref16 (%fx+ queue 258))))
        (%mem-set32 (%fx+ queue 768) type)
        (%mem-set32 (%fx+ queue 772) 0)
        (%mem-set-word (%fx+ queue 776) sector)
        (%mem-set8 (%fx+ queue 784) 255)
        (%mem-set-word queue (%fx+ queue 768))
        (%mem-set32 (%fx+ queue 8) 16)
        (%mem-set32 (%fx+ queue 12) #x10001)                               ; NEXT: descriptor 1
        (%mem-set-word (%fx+ queue 16) buffer)
        (%mem-set32 (%fx+ queue 24) bytes)
        (%mem-set32 (%fx+ queue 28) (if (%fx= type 0) #x20003 #x20001))    ; NEXT, and WRITE for a read: descriptor 2
        (%mem-set-word (%fx+ queue 32) (%fx+ queue 784))
        (%mem-set32 (%fx+ queue 40) 1)
        (%mem-set32 (%fx+ queue 44) 2)
        (%mem-set16 (%fx+ (%fx+ queue 260) (%fx* (%fx-and index ,(1- +loader-queue+)) 2)) 0)
        (%mem-set16 (%fx+ queue 258) (%fx+ index 1))
        (%mem-set16 (%mem-ref-word (%fx+ disk 104)) 0)
        (let ((done (%fx-and (%fx+ index 1) #xFFFF)))
          (cl:let next () (if (%fx= (%mem-ref16 (%fx+ queue 514)) done) 0 (next))))
        (%mem-ref8 (%fx+ queue 784))))
    (defun read-blocks (disk media sector bytes buffer) (transfer disk 0 sector bytes buffer))
    (defun write-blocks (disk media sector bytes buffer)
      (if (%fx= (%mem-ref8 (%fx+ disk 55)) 0) (transfer disk 1 sector bytes buffer) 8))
    (defun exit-boot-services ()
      "Stop the disks, whose queues are in memory that is the kernel's from now on."
      (let ((count (%mem-ref-word ,(loader-state :disk-count))))
        (cl:let next ((i 0))
          (if (%fx< i count)
              (progn (%mem-set8 (%fx+ (%mem-ref-word (%fx+ ,(loader-at :disks 96) (%fx-ash i 8))) 20) 0) (next (%fx+ i 1)))
              0))))
    (defun graphics-start (function)
      "Set QEMU's standard VGA to 1280x800 with 32 bits a pixel, by its Bochs registers in BAR 2, and fill in an
EFI_GRAPHICS_OUTPUT_PROTOCOL: its mode at +32, the mode's information at +80."
      (let ((registers (%fx+ (bar-address function 2) #x500)) (protocol ,(loader-at :graphics)))
        (%mem-set16 (%fx+ registers 8) 0)
        (%mem-set16 (%fx+ registers 2) 1280)
        (%mem-set16 (%fx+ registers 4) 800)
        (%mem-set16 (%fx+ registers 6) 32)
        (%mem-set16 (%fx+ registers 8) #x41)
        ;; the attribute controller shows the picture: reading #x3DA makes #x3C0 take an index
        (%mem-ref8 (%fx- registers #xE6))
        (%mem-set8 (%fx- registers #x100) #x20)
        (%mem-set-word (%fx+ protocol 24) (%fx+ protocol 32))
        (%mem-set32 (%fx+ protocol 32) 1)
        (%mem-set-word (%fx+ protocol 40) (%fx+ protocol 80))
        (%mem-set-word (%fx+ protocol 48) 36)
        (%mem-set-word (%fx+ protocol 56) (bar-address function 0))
        (%mem-set-word (%fx+ protocol 64) ,(* 1280 800 4))
        (%mem-set32 (%fx+ protocol 84) 1280)
        (%mem-set32 (%fx+ protocol 88) 800)
        (%mem-set32 (%fx+ protocol 92) 1)
        (%mem-set32 (%fx+ protocol 112) 1280)
        (%mem-set-word ,(loader-state :graphics) protocol)
        0))
    (defun devices-start ()
      (progn
        (%mem-set-word ,(loader-state :next-memory) ,+loader-memory-window+)
        (%mem-set-word ,(loader-state :next-port) ,+loader-port-window+)
        (cl:let next ((function 0))
          (if (%fx< function 256)
              (let* ((id (%mem-ref32 (configuration function 0))) (absent? (%fx= id #xFFFFFFFF)))
                (if absent? 0
                    (progn (assign-bars function)
                           ;; virtio-blk, modern or transitional
                           (if (if (%fx= id #x10421AF4) t (%fx= id #x10011AF4)) (disk-start function)
                               (if (%fx= id #x11111234) (graphics-start function) 0))))
                ;; function 0 says whether the device has others
                (next (%fx+ function
                            (if (%fx= (%fx-and function 7) 0)
                                (if absent? 8 (if (%fx< (%mem-ref8 (configuration function 14)) 128) 8 1))
                                1))))
              0))))))

(defun loader-files ()
  "Restricted CLC: FAT32 volumes, each the first partition of a GPT disk, read only."
  `((defun volume-start (disk handle)
      "Make DISK's volume an EFI_SIMPLE_FILE_SYSTEM_PROTOCOL of HANDLE: after the protocol the disk at +16, the sectors of
the FAT at +24 and the clusters at +32, a cluster's sectors at +40 and the root's cluster at +48."
      (let ((sector ,(loader-at :sector)) (count (%mem-ref-word ,(loader-state :volume-count))))
        (if (if (%fx= (transfer disk 0 1 512 sector) 0) (%fx= (%mem-ref32 sector) #x20494645) nil)       ; "EFI "
            (let ((entries (%mem-ref-word (%fx+ sector 72))))
              (transfer disk 0 entries 512 sector)
              (let ((start (%mem-ref-word (%fx+ sector 32))))
                (if (if (%fx= (%mem-ref32 sector) 0) nil (%fx= (transfer disk 0 start 512 sector) 0))
                    (if (if (%fx= (%mem-ref16 (%fx+ sector 510)) #xAA55)
                            (if (%fx= (%mem-ref16 (%fx+ sector 11)) 512) (%fx= (%mem-ref16 (%fx+ sector 22)) 0) nil)
                            nil)
                        (let* ((volume (%fx+ ,(loader-at :volumes) (%fx* count 64)))
                               (fat (%fx+ start (%mem-ref16 (%fx+ sector 14)))))
                          (%mem-set-word volume #x10000)
                          (%mem-set-word (%fx+ volume 16) disk)
                          (%mem-set-word (%fx+ volume 24) fat)
                          (%mem-set-word (%fx+ volume 32)
                                         (%fx+ fat (%fx* (%mem-ref8 (%fx+ sector 16)) (%mem-ref32 (%fx+ sector 36)))))
                          (%mem-set-word (%fx+ volume 40) (%mem-ref8 (%fx+ sector 13)))
                          (%mem-set-word (%fx+ volume 48) (%mem-ref32 (%fx+ sector 44)))
                          (%mem-set-word (%fx+ handle 8) volume)
                          (%mem-set-word (%fx+ ,(loader-at :file-handles) (%fx* count 8)) handle)
                          (%mem-set-word ,(loader-state :volume-count) (%fx+ count 1))
                          0)
                        1)
                    1)))
            1)))
    (defun volumes-start ()
      (let ((count (%mem-ref-word ,(loader-state :disk-count))))
        (cl:let next ((i 0))
          (if (%fx< i count)
              (let ((handle (%fx+ ,(loader-at :handles) (%fx* i 32))))
                (volume-start (%mem-ref-word handle) handle)
                (next (%fx+ i 1)))
              0))))
    (defun next-cluster (volume cluster)
      "The cluster after CLUSTER, from eight sectors of the FAT that are kept."
      (let* ((disk (%mem-ref-word (%fx+ volume 16))) (offset (%fx* cluster 4))
             (sector (%fx+ (%mem-ref-word (%fx+ volume 24)) (%fx* (%fx-ash offset -12) 8))))
        (if (if (%fx= disk (%mem-ref-word ,(loader-state :fat-disk)))
                (%fx= sector (%mem-ref-word ,(loader-state :fat-sector)))
                nil)
            0
            (progn (transfer disk 0 sector 4096 ,(loader-at :fat))
                   (%mem-set-word ,(loader-state :fat-disk) disk)
                   (%mem-set-word ,(loader-state :fat-sector) sector)))
        (%fx-and (%mem-ref32 (%fx+ ,(loader-at :fat) (%fx-and offset 4095))) #x0FFFFFFF)))
    (defun cluster-sector (volume cluster)
      (%fx+ (%mem-ref-word (%fx+ volume 32)) (%fx* (%fx- cluster 2) (%mem-ref-word (%fx+ volume 40)))))
    (defun upper (character)
      (if (if (%fx< character 97) nil (%fx< character 123)) (%fx- character 32) character))
    (defun same-name? (a b length)
      "Whether the CHAR16 string A, which ends with a 0, is the LENGTH characters at B but for their case."
      (cl:let next ((i 0))
        (if (%fx< i length)
            (if (%fx= (upper (%mem-ref16 (%fx+ a (%fx* i 2)))) (upper (%mem-ref16 (%fx+ b (%fx* i 2)))))
                (next (%fx+ i 1))
                nil)
            (%fx= (%mem-ref16 (%fx+ a (%fx* i 2))) 0))))
    (defun long-name-part (entry)
      "Put the 13 characters of the long name ENTRY in their place; the last part, which comes first, ends the name."
      (let* ((ordinal (%fx-and (%mem-ref8 entry) 31)) (to (%fx+ ,(loader-at :long-name) (%fx* (%fx- ordinal 1) 26))))
        (if (if (%fx< 0 ordinal) (%fx< ordinal 21) nil)
            (progn
              (if (%fx= (%fx-and (%mem-ref8 entry) 64) 0) 0 (%mem-set16 (%fx+ to 26) 0))
              (cl:let next ((i 0))
                (if (%fx< i 13)
                    (progn
                      (%mem-set16 (%fx+ to (%fx* i 2))
                                  (%mem-ref16 (%fx+ entry (%fx+ (%fx* i 2) (if (%fx< i 5) 1 (if (%fx< i 11) 4 6))))))
                      (next (%fx+ i 1)))
                    0)))
            0)))
    (defun short-name-part (from count to)
      "Write the COUNT bytes at FROM, without the spaces at their end, as CHAR16s at TO; the address after them."
      (cl:let next ((i 0))
        (if (if (%fx< i count) (if (%fx= (%mem-ref8 (%fx+ from i)) 32) nil t) nil)
            (progn (%mem-set16 (%fx+ to (%fx* i 2)) (%mem-ref8 (%fx+ from i))) (next (%fx+ i 1)))
            (%fx+ to (%fx* i 2)))))
    (defun short-name (entry)
      (let ((end (short-name-part entry 8 ,(loader-at :short-name))))
        (if (%fx= (%mem-ref8 (%fx+ entry 8)) 32) (%mem-set16 end 0)
            (progn (%mem-set16 end 46)
                   (%mem-set16 (short-name-part (%fx+ entry 8) 3 (%fx+ end 2)) 0)))
        ,(loader-at :short-name)))
    (defun search-cluster (end name length)
      "The entry of the LENGTH characters at NAME in the directory's cluster that was read, up to END; 0 when the directory
ends before it, and 1 when the cluster does.  Parts of a long name can be in the cluster before their entry."
      (cl:let next ((entry ,(loader-at :directory)))
        (if (%fx< entry end)
            (let ((first (%mem-ref8 entry)) (attributes (%mem-ref8 (%fx+ entry 11))))
              (if (%fx= first 0) 0
                  (if (if (%fx= first #xE5) nil (%fx= attributes 15))
                      (progn (long-name-part entry) (%mem-set-word ,(loader-state :long-name?) 1) (next (%fx+ entry 32)))
                      (if (if (if (%fx= first #xE5) nil (%fx= (%fx-and attributes 8) 0))
                              (if (if (%fx= (%mem-ref-word ,(loader-state :long-name?)) 1)
                                      (same-name? ,(loader-at :long-name) name length) nil)
                                  t
                                  (same-name? (short-name entry) name length))
                              nil)
                          entry
                          (progn (%mem-set-word ,(loader-state :long-name?) 0) (next (%fx+ entry 32)))))))
            1)))
    (defun find-entry (volume directory name length)
      "The entry of the LENGTH characters at NAME in the directory that begins with the cluster DIRECTORY, or 0."
      (let ((bytes (%fx* (%mem-ref-word (%fx+ volume 40)) 512)))
        (%mem-set-word ,(loader-state :long-name?) 0)
        (cl:let next ((cluster directory))
          (if (if (%fx< cluster 2) t (%fx< #x0FFFFFF7 cluster)) 0
              (let ((found (progn
                             (transfer (%mem-ref-word (%fx+ volume 16)) 0 (cluster-sector volume cluster) bytes
                                       ,(loader-at :directory))
                             (search-cluster (%fx+ ,(loader-at :directory) bytes) name length))))
                (if (%fx= found 1) (next (next-cluster volume cluster)) found))))))
    (defun name-length (name)
      (cl:let next ((i 0))
        (let ((character (%mem-ref16 (%fx+ name (%fx* i 2)))))
          (if (if (%fx= character 0) t (%fx= character 92)) i (next (%fx+ i 1))))))
    (defun make-file (volume cluster size)
      "An EFI_FILE_PROTOCOL; after it the volume at +88, the first cluster at +96, the size at +104 and the position at
+112.  There are four, used in turn: the kernel has at most two open."
      (let* ((index (%mem-ref-word ,(loader-state :next-file))) (file (%fx+ ,(loader-at :files) (%fx* index 128))))
        (%mem-set-word ,(loader-state :next-file) (%fx-and (%fx+ index 1) 3))
        (copy ,(loader-at :files 512) file 88)
        (%mem-set-word (%fx+ file 88) volume)
        (%mem-set-word (%fx+ file 96) cluster)
        (%mem-set-word (%fx+ file 104) size)
        (%mem-set-word (%fx+ file 112) 0)
        file))
    (defun open-volume (volume root)
      (progn (%mem-set-word root (make-file volume (%mem-ref-word (%fx+ volume 48)) 0)) 0))
    (defun file-open (directory file path)
      "PATH is from the root, whichever DIRECTORY is."
      (let ((volume (%mem-ref-word (%fx+ directory 88))))
        (cl:let next ((path path) (cluster (%mem-ref-word (%fx+ volume 48))) (size 0))
          (let ((character (%mem-ref16 path)))
            (if (%fx= character 0) (progn (%mem-set-word file (make-file volume cluster size)) 0)
                (if (%fx= character 92) (next (%fx+ path 2) cluster size)
                    (let* ((length (name-length path)) (entry (find-entry volume cluster path length)))
                      (if (%fx= entry 0) 14
                          (next (%fx+ path (%fx* length 2))
                                (%fx+ (%fx-ash (%mem-ref16 (%fx+ entry 20)) 16) (%mem-ref16 (%fx+ entry 26)))
                                (%mem-ref32 (%fx+ entry 28)))))))))))
    (defun file-close (file) 0)
    (defun file-position (file position) (progn (%mem-set-word position (%mem-ref-word (%fx+ file 112))) 0))
    (defun set-file-position (file position)
      (progn (%mem-set-word (%fx+ file 112) (if (%fx< position 0) (%mem-ref-word (%fx+ file 104)) position)) 0))
    (defun contiguous-bytes (volume cluster bytes)
      "How many of BYTES from CLUSTER on are in clusters that follow each other."
      (let ((cluster-bytes (%fx* (%mem-ref-word (%fx+ volume 40)) 512)))
        (cl:let next ((cluster cluster) (length cluster-bytes))
          (if (if (if (%fx< length bytes) (%fx< length ,+loader-run-bytes+) nil)
                  (%fx= (next-cluster volume cluster) (%fx+ cluster 1))
                  nil)
              (next (%fx+ cluster 1) (%fx+ length cluster-bytes))
              (if (%fx< length bytes) length bytes)))))
    (defun file-read (file size buffer)
      "Only from the start of the file.  Fills the last sector's rest too: BUFFER is whole pages."
      (let* ((volume (%mem-ref-word (%fx+ file 88))) (asked (%mem-ref-word size)) (length (%mem-ref-word (%fx+ file 104)))
             (bytes (if (%fx< asked length) asked length)) (sectors (%mem-ref-word (%fx+ volume 40))))
        (if (%fx= (%mem-ref-word (%fx+ file 112)) 0)
            (cl:let next ((done 0) (cluster (%mem-ref-word (%fx+ file 96))))
              (if (%fx< done bytes)
                  (let* ((run (contiguous-bytes volume cluster (%fx- bytes done)))
                         (error (transfer (%mem-ref-word (%fx+ volume 16)) 0 (cluster-sector volume cluster)
                                          (%fx-and (%fx+ run 511) -512) (%fx+ buffer done))))
                    (if (%fx= error 0)
                        (next (%fx+ done run)
                              (if (%fx< (%fx+ done run) bytes)
                                  (next-cluster volume
                                                (%fx+ cluster (%fx- (%fx-ash (%fx-ash run -9) (sector-shift sectors)) 1)))
                                  0))
                        7))
                  (progn (%mem-set-word size bytes) (%mem-set-word (%fx+ file 112) bytes) 0)))
            3)))
    (defun sector-shift (sectors)
      "The shift that divides by SECTORS, a power of two."
      (cl:let next ((shift 0)) (if (%fx< (%fx-ash 1 (%fx- 0 shift)) sectors) (next (%fx- shift 1)) shift)))))

(defun loader-images ()
  "Restricted CLC: handles, protocols and images."
  `((defun handle-protocol (handle guid interface)
      (let* ((name (%mem-ref32 guid))
             (found (if (%fx= name #x964E5B21) (%mem-ref-word handle)
                        (if (%fx= name #x964E5B22) (%mem-ref-word (%fx+ handle 8))
                            (if (%fx= name #x5B1B31A1) (%mem-ref-word (%fx+ handle 16)) 0)))))
        (if (%fx= found 0) 3 (progn (%mem-set-word interface found) 0))))
    (defun locate-handles (kind guid count handles)
      "LocateHandleBuffer: the volumes for the file system protocol, else the disks, which are all handles there are."
      (let* ((files? (if (%fx= kind 2) (%fx= (%mem-ref32 guid) #x964E5B22) nil))
             (found (if files? (%mem-ref-word ,(loader-state :volume-count)) (%mem-ref-word ,(loader-state :disk-count)))))
        (if (%fx= found 0) 14
            (progn (%mem-set-word count found)
                   (%mem-set-word handles (if files? ,(loader-at :file-handles) ,(loader-at :block-handles)))
                   0))))
    (defun locate-protocol (guid interface)
      (let ((graphics (if (%fx= (%mem-ref32 guid) #x9042A9DE) (%mem-ref-word ,(loader-state :graphics)) 0)))
        (if (%fx= graphics 0) 14 (progn (%mem-set-word interface graphics) 0))))
    (defun install-configuration-table (guid table)
      "Add a table, or with TABLE 0 remove the last one."
      (let* ((slot ,(loader-at :system-table #x68)) (count (%mem-ref-word slot))
             (entry (%fx+ ,(loader-at :configuration) (%fx* count 24))))
        (if (%fx= table 0) (%mem-set-word slot (%fx- count 1))
            (progn (copy guid entry 16)
                   (%mem-set-word (%fx+ entry 16) table)
                   (%mem-set-word slot (%fx+ count 1))))
        0))
    (defun load-image (source device image)
      "Lay out the PE file at SOURCE, which must not need relocation, as an image from the handle DEVICE, and put its handle
at IMAGE: its loaded-image protocol at +16 and its entry at +24."
      (let* ((header (%fx+ source (%mem-ref32 (%fx+ source 60)))) (optional (%fx+ header 24))
             (sections (%mem-ref16 (%fx+ header 6))) (size (%mem-ref32 (%fx+ optional 56))))
        ;; "PE", PE32+, and no relocations
        (if (if (if (%fx= (%mem-ref32 header) #x4550) (%fx= (%mem-ref16 optional) #x20B) nil)
                (%fx= (%mem-ref32 (%fx+ optional 156)) 0)
                nil)
            (let ((where ,(loader-state :scratch)))
              (if (%fx= (allocate-pages 0 1 (%fx-ash (%fx+ size ,+hw-page-mask+) ,(- +hw-page-shift+)) where) 0)
                  (let* ((base (%mem-ref-word where)) (table (%fx+ optional (%mem-ref16 (%fx+ header 20))))
                         (index (%mem-ref-word ,(loader-state :image-count)))
                         (handle (%fx+ ,(loader-at :images) (%fx* index 256))) (loaded (%fx+ handle 32)))
                    (clear base size)
                    (copy source base (%mem-ref32 (%fx+ optional 60)))
                    (cl:let next ((i 0))
                      (if (%fx< i sections)
                          (let ((section (%fx+ table (%fx* i 40))))
                            (copy (%fx+ source (%mem-ref32 (%fx+ section 20))) (%fx+ base (%mem-ref32 (%fx+ section 12)))
                                  (%mem-ref32 (%fx+ section 16)))
                            (next (%fx+ i 1)))
                          0))
                    (%mem-set-word ,(loader-state :image-count) (%fx-and (%fx+ index 1) 3))
                    (%mem-set32 loaded #x1000)
                    (%mem-set-word (%fx+ loaded 16) ,(loader-at :system-table))
                    (%mem-set-word (%fx+ loaded 24) device)
                    (%mem-set-word (%fx+ loaded 64) base)
                    (%mem-set-word (%fx+ loaded 72) size)
                    (%mem-set-word (%fx+ handle 16) loaded)
                    (%mem-set-word (%fx+ handle 24) (%fx+ base (%mem-ref32 (%fx+ optional 16))))
                    (%mem-set-word image handle)
                    0)
                  9))
            1)))
    (defun read-file (volume path address)
      "Read the file PATH of VOLUME into pages whose address goes to ADDRESS; its length, or 0."
      (let ((slot ,(loader-state :room)))
        (open-volume volume slot)
        (if (%fx= (file-open (%mem-ref-word slot) slot path) 0)
            (let* ((file (%mem-ref-word slot)) (size (%mem-ref-word (%fx+ file 104))))
              (if (if (%fx= size 0) nil
                      (%fx= (allocate-pages 0 4 (%fx-ash (%fx+ size ,+hw-page-mask+) ,(- +hw-page-shift+)) address) 0))
                  (progn (%mem-set-word slot size)
                         (if (%fx= (file-read file slot (%mem-ref-word address)) 0) size 0))
                  0))
            0)))
    (defun load-kernel (path)
      "Load PATH from the first volume that has it; the image's handle, or 0."
      (let ((count (%mem-ref-word ,(loader-state :volume-count))) (slot ,(loader-state :scratch)))
        (cl:let next ((i 0))
          (if (%fx< i count)
              (let ((handle (%mem-ref-word (%fx+ ,(loader-at :file-handles) (%fx* i 8)))))
                (if (%fx= (read-file (%mem-ref-word (%fx+ handle 8)) path slot) 0) (next (%fx+ i 1))
                    (if (%fx= (load-image (%mem-ref-word slot) handle slot) 0) (%mem-ref-word slot) (next (%fx+ i 1)))))
              0))))
    (defun load-system (info path)
      "With the PVH start INFO, set up the machine and load the kernel PATH; its handle, or 0."
      (progn
        (memory-start info)
        (devices-start)
        (volumes-start)
        (%mem-set-word ,(loader-at :configuration 16) (%mem-ref-word (%fx+ info 32)))
        (%mem-set-word ,(loader-at :system-table #x68) 1)
        (load-kernel path)))))

(defun loader-entry ()
  "The 32-bit entry, as bytes: EBX is the PVH start information.  Clears the tables, maps the first 512 GiB onto
themselves with pages of 1 GiB, switches to long mode with SSE on, and goes to the word after this at +LOADER-CODE+ + 256.
The GDT is at +LOADER-CODE+ + 224."
  (flet ((word32 (value) (list (ldb (byte 8 0) value) (ldb (byte 8 8) value) (ldb (byte 8 16) value) (ldb (byte 8 24) value))))
    (let* ((pdpt (loader-at :pdpt)) (gdt (+ +loader-code+ 224))
           (code `(#xFA                                                         ; cli
                   #xBC ,@(word32 (loader-at :stack))                           ; mov esp, stack
                   #x31 #xC0                                                    ; xor eax, eax
                   #xBF ,@(word32 +loader-zeroed+)                              ; mov edi, tables
                   #xB9 ,@(word32 (ash (- +loader-zeroed-end+ +loader-zeroed+) -2))
                   #xFC #xF3 #xAB                                               ; cld; rep stosd
                   #xC7 #x05 ,@(word32 (loader-at :pml4)) ,@(word32 (+ pdpt 3)) ; mov dword [pml4], pdpt + 3
                   #x31 #xC9                                                    ; xor ecx, ecx
                   #x89 #xC8 #xC1 #xE0 #x1E #x0D ,@(word32 #x83)                ; eax = ecx << 30 | 0x83
                   #x89 #x04 #xCD ,@(word32 pdpt)                               ; mov [ecx * 8 + pdpt], eax
                   #x89 #xC8 #xC1 #xE8 #x02                                     ; eax = ecx >> 2
                   #x89 #x04 #xCD ,@(word32 (+ pdpt 4))                         ; mov [ecx * 8 + pdpt + 4], eax
                   #x41 #x81 #xF9 ,@(word32 512)                                ; inc ecx; cmp ecx, 512
                   #x75 #xDA                                                    ; jne back to eax = ecx << 30
                   #x0F #x20 #xE0 #x0D ,@(word32 #x620) #x0F #x22 #xE0          ; CR4: PAE, OSFXSR, OSXMMEXCPT
                   #xB8 ,@(word32 (loader-at :pml4)) #x0F #x22 #xD8             ; CR3
                   #xB9 ,@(word32 #xC0000080) #x0F #x32 #x0D ,@(word32 #x900) #x0F #x30 ; EFER: LME, NXE
                   #x0F #x20 #xC0 #x25 ,@(word32 #x9FFFFFFB) #x0D ,@(word32 #x80000003) #x0F #x22 #xC0 ; CR0: PG, MP, PE
                   #x0F #x01 #x15 ,@(word32 (- gdt 8))                          ; lgdt
                   #xB8 ,@(word32 16)                                           ; the data selectors
                   #x8E #xD8 #x8E #xC0 #x8E #xD0 #x8E #xE0 #x8E #xE8
                   #xEA ,@(word32 (+ +loader-code+ 256)) 8 0)))                 ; jmp 8:the 64-bit part
      (assert (<= (length code) 216))
      `(,@code ,@(make-list (- 216 (length code)) :initial-element 0)
        23 0 ,@(word32 gdt) 0 0
        0 0 0 0 0 0 0 0
        #xFF #xFF 0 0 0 #x9A #xAF 0                                             ; 8: 64-bit code
        #xFF #xFF 0 0 0 #x92 #xCF 0                                             ; 16: data
        0 0 0 0 0 0 0 0))))

(defun loader-service (label name arity)
  "LAP for the firmware function LABEL: call the restricted function NAME with the first ARITY of its at most five
arguments, by the Microsoft convention.  Returns what NAME does: 0, or an error, of which callers only see that it is one."
  `((:label ,label)
    (push :rbx) (push :rsi) (push :rdi)
    (mov :r10 (@ (+ :rsp 64)))
    (mov :rbx :rcx)
    (mov :rsi :rdx)
    (cld)
    ,@(apply #'restricted-call name (subseq '(:rbx :rsi :r8 :r9 :r10) 0 arity))
    (mov :rax :rdx)
    (sar :rax 1)
    (pop :rdi) (pop :rsi) (pop :rbx)
    (ret)))

(defparameter *loader-services*
  '((:efi-allocate-pages allocate-pages 4 :boot-services #x28)
    (:efi-free-pages free-pages 2 :boot-services #x30)
    (:efi-get-memory-map get-memory-map 4 :boot-services #x38)
    (:efi-handle-protocol handle-protocol 3 :boot-services #x98)
    (:efi-install-table install-configuration-table 2 :boot-services #xC0)
    (:efi-exit-boot-services exit-boot-services 0 :boot-services #xE8)
    (:efi-open-volume open-volume 2 nil nil)
    (:efi-read-blocks read-blocks 5 nil nil)
    (:efi-write-blocks write-blocks 5 nil nil)
    (:efi-file-open file-open 3 :files #x208)
    (:efi-file-close file-close 1 :files #x210)
    (:efi-file-position file-position 2 :files #x230)
    (:efi-set-file-position set-file-position 2 :files #x238)
    (:efi-file-read file-read 3 :files #x220))
  "Firmware functions: label, restricted function, arguments, and the table and offset that point to it.  The template of
a file's protocol is after the four files.")

(defun loader-program ()
  "The loader as LAP, to be assembled at +LOADER-CODE+."
  (flet ((point (table offset label) `((lea :rax (@ ,label)) (mov :ecx ,(loader-at table offset)) (mov (@ :rcx) :rax))))
    `((:data :byte ,@(loader-entry))
      (:label :loader-64)
      (mov :r12d :ebx)
      ;; the 8259s masked, as firmware leaves them
      (mov :al #xFF) (mov :dx #x21) (out :dx :al) (mov :dx #xA1) (out :dx :al)
      ;; configuration space in memory: the q35 host bridge's PCIEXBAR, register #x60
      (mov :eax #x80000060) (mov :dx #xCF8) (out :dx :eax)
      (mov :dx #xCFC) (in :eax :dx)
      (test :eax 1)
      (jne :ecam-on)
      (mov :eax #x80000064) (mov :dx #xCF8) (out :dx :eax)
      (xor :eax :eax) (mov :dx #xCFC) (out :dx :eax)
      (mov :eax #x80000060) (mov :dx #xCF8) (out :dx :eax)
      (mov :eax ,(+ +loader-ecam+ 1)) (mov :dx #xCFC) (out :dx :eax)
      (:label :ecam-on)
      (and :eax #xF0000000)
      (mov :ecx ,(loader-state :ecam))
      (mov (@ :rcx) :rax)
      ;; the tables that point to code
      ,@(mappend (lambda (service)
                   (destructuring-bind (label name arity table offset) service
                     (declare (ignore name arity))
                     (when table (point table offset label))))
                 *loader-services*)
      ,@(point :boot-services #x48 :efi-nothing)          ; FreePool
      ,@(point :boot-services #xC8 :efi-load-image)
      ,@(point :boot-services #xD0 :efi-start-image)
      ,@(point :boot-services #x108 :efi-nothing)         ; ConnectController: every disk is started
      ,@(point :boot-services #x138 :efi-locate-handles)
      ,@(point :boot-services #x140 :efi-locate-protocol)
      ,@(point :runtime #x68 :efi-reset-system)
      ,@(mappend (lambda (i)
                   `(,@(point :disks (+ (* 256 i) 24) :efi-read-blocks)
                     ,@(point :disks (+ (* 256 i) 32) :efi-write-blocks)
                     ,@(point :volumes (+ (* 64 i) 8) :efi-open-volume)))
                 (integer-range 0 +loader-disks+))
      ,@(mappend (lambda (slot value) `((mov :ecx ,slot) (mov :eax ,value) (mov (@ :rcx) :rax)))
                 (list (loader-at :system-table #x58) (loader-at :system-table #x60) (loader-at :system-table #x70))
                 (list (loader-at :runtime) (loader-at :boot-services) (loader-at :configuration)))
      ;; the ACPI 2.0 table's GUID: 8868E871-E4F1-11D3-BC22-0080C73C8881
      (mov :ecx ,(loader-at :configuration))
      (mov :rax #x11D3E4F18868E871) (mov (@ :rcx) :rax)
      (mov :rax #x81883CC7800022BC) (mov (@ (+ :rcx 8)) :rax)
      (lea :rsi (@ :kernel-path))
      ,@(restricted-call 'load-system :r12 :rsi)
      (sar :rdx 1)
      (je :no-kernel)
      (mov :rcx :rdx)
      (sub :rsp 32)
      (call :efi-start-image)
      (:label :no-kernel)
      (lea :rsi (@ :no-kernel-message))
      (:label :message)
      (mov :al (@ :rsi))
      (test :al :al)
      (je :message-done)
      (mov :dx #x3F8) (out :dx :al)
      (add :rsi 1)
      (jmp :message)
      (:label :message-done)
      (mov :ecx 2)
      ;; ResetSystem(kind): 2 powers off through PM1a_CNT, others reset through the ICH9's reset control register
      (:label :efi-reset-system)
      (cmp :ecx 2)
      (je :power-off)
      (mov :al 6) (mov :dx #xCF9) (out :dx :al)
      (jmp :loader-halt)
      (:label :power-off)
      (mov :eax #x2000) (mov :dx #x604) (out :dx :ax)
      (:label :loader-halt)
      (hlt)
      (jmp :loader-halt)
      (:label :efi-nothing)
      (xor :eax :eax)
      (ret)
      ;; StartImage(handle): the image's entry, with its handle and the system table
      (:label :efi-start-image)
      (mov :edx ,(loader-at :system-table))
      (mov :rax (@ (+ :rcx 24)))
      (jmp :rax)
      ;; LoadImage(policy, parent, path, source, size, &image)
      (:label :efi-load-image)
      (push :rbx) (push :rsi) (push :rdi)
      (mov :rsi (@ (+ :rsp 72)))
      (mov :rbx (@ (+ :rdx 16)))                          ; the parent's device
      (mov :rbx (@ (+ :rbx 24)))
      (cld)
      ,@(restricted-call 'load-image :r9 :rbx :rsi)
      (mov :rax :rdx)
      (sar :rax 1)
      (pop :rdi) (pop :rsi) (pop :rbx)
      (ret)
      ;; LocateHandleBuffer(kind, guid, key, &count, &handles)
      (:label :efi-locate-handles)
      (push :rbx) (push :rsi) (push :rdi)
      (mov :r10 (@ (+ :rsp 64)))
      (mov :rbx :rcx)
      (mov :rsi :rdx)
      (cld)
      ,@(restricted-call 'locate-handles :rbx :rsi :r9 :r10)
      (mov :rax :rdx)
      (sar :rax 1)
      (pop :rdi) (pop :rsi) (pop :rbx)
      (ret)
      ;; LocateProtocol(guid, registration, &interface)
      (:label :efi-locate-protocol)
      (push :rbx) (push :rsi) (push :rdi)
      (cld)
      ,@(restricted-call 'locate-protocol :rcx :r8)
      (mov :rax :rdx)
      (sar :rax 1)
      (pop :rdi) (pop :rsi) (pop :rbx)
      (ret)
      ,@(mappend (lambda (service) (loader-service (first service) (second service) (third service))) *loader-services*)
      (:align 8)
      (:label :kernel-path) (:data :byte ,@(char16-bytes "\\EFI\\BOOT\\BOOTX64.EFI") 0 0)
      (:label :no-kernel-message)
      (:data :asciz ,(crlf "DJOS loader: no disk has a kernel that can be started as \\EFI\\BOOT\\BOOTX64.EFI"))
      (:align 16)
      ,@(djos-clc:compile-unit-to-lap (append (loader-memory) (loader-devices) (loader-files) (loader-images))
                                      :name "LOADER" :restricted-stack-bytes 4096))))

(defun direct-loader ()
  "The octets of the loader's file: an ELF executable whose note names the PVH entry, which QEMU looks for."
  (let* ((code (lap:assemble (loader-program) :origin +loader-code+))
         (file (make-array (+ 4096 (length code)) :element-type '(unsigned-byte 8) :initial-element 0)))
    (when (> (+ +loader-code+ (length code)) +loader-zeroed+) (error "The direct loader is too long: ~D bytes" (length code)))
    (flet ((put (offset &rest fields)          ; (bytes value)...
             (dolist (field fields)
               (destructuring-bind (size value) field
                 (dotimes (i size) (setf (aref file (+ offset i)) (ldb (byte 8 (* 8 i)) value)))
                 (incf offset size)))))
      (let ((header-address (- +loader-code+ 4096)))
        (put 0 '(4 #x464C457F) '(4 #x00010102) '(8 0)      ; ELF, 64-bit, little-endian
             '(2 2) '(2 62) '(4 1) (list 8 +loader-code+) '(8 64) '(8 0) '(4 0) '(2 64) '(2 56) '(2 2) '(6 0))
        ;; the program headers: the code, and the note
        (put 64 '(4 1) '(4 5) '(8 4096) (list 8 +loader-code+) (list 8 +loader-code+)
             (list 8 (length code)) (list 8 (length code)) '(8 4096))
        (put 120 '(4 4) '(4 4) '(8 512) (list 8 (+ header-address 512)) (list 8 (+ header-address 512))
             '(8 24) '(8 24) '(8 4))
        ;; XEN_ELFNOTE_PHYS32_ENTRY
        (put 512 '(4 4) '(4 8) '(4 18) '(4 #x006E6558) (list 8 +loader-code+))))
    (replace file code :start1 4096)))

(defun build-direct-loader! (pathname)
  "Write the direct loader to PATHNAME, which it returns."
  (with-open-file (out pathname :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede)
    (write-sequence (direct-loader) out))
  pathname)
