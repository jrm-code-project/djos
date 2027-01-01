;;; -*- mode: lisp; -*-

(in-package "ASDF-USER")

(defsystem "djos-disk"
  :description "Host builders for DJOS's disks: GPT/FAT32 images, VHDX, the data, memory and model disks, ELF files"
  :author "Joe Marshall <eval.apply@gmail.com>"
  :license "MIT"
  :depends-on ("djos-let" "djos-constants" "uiop")
  :components
  ((:module "disk"
    :components ((:file "disk-image")
                 (:file "elf-image" :depends-on ("disk-image"))
                 (:file "data-disk" :depends-on ("disk-image"))
                 (:file "vhdx" :depends-on ("disk-image" "data-disk"))
                 (:file "memory-disk" :depends-on ("data-disk" "vhdx"))
                 (:file "model-disk" :depends-on ("vhdx"))))))
(defsystem "djos-disk/test"
  :description "Host checks of the disk builders, the keymaps and the font"
  :author "Joe Marshall <eval.apply@gmail.com>"
  :license "MIT"
  :depends-on ("djos-disk" "djos-kernel" "fiveam")
  :components ((:module "disk" :components ((:file "disk-test")))))
