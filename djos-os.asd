;;; -*- mode: lisp; -*-

(defsystem "djos-os"
  :description "The bootable DJOS image: console kernel, OS session and GPT/FAT32 disk image"
  :author "Joe Marshall <eval.apply@gmail.com>"
  :license "MIT"
  :depends-on ("djos-kernel" "djos-let")
  :components ((:file "disk-image")
               (:file "elf-image")
               (:file "data-disk" :depends-on ("disk-image"))
               (:file "vhdx" :depends-on ("disk-image" "data-disk"))
               (:file "os" :depends-on ("disk-image" "vhdx"))
               (:file "vmbus" :depends-on ("os"))
               (:file "pathnames" :depends-on ("os"))
               (:file "fasl-loader" :depends-on ("os"))
               (:file "storage" :depends-on ("os" "vmbus" "pathnames" "fasl-loader"))))

(defsystem "djos-os/test"
  :description "Host checks of the disk image, and boots of the OS image in QEMU"
  :author "Joe Marshall <eval.apply@gmail.com>"
  :license "MIT"
  :depends-on ("djos-os" "fiveam")
  :components ((:file "os-test")
               (:file "data-disk-test" :depends-on ("os-test"))))
