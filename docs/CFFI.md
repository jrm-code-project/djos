# Calling foreign code in DJOS

DJOS provides an experimental **CFFI subset** for x86-64 ELF libraries and
Windows x64 DLLs ([below](#windows-dlls)).
Lisp runs in ring 0. A library runs in a private ring-3 address space.
Pass `:linux-root` to use a distribution's dynamic linker and libc, or
omit it for the smaller freestanding loader. Neither mode requires a
Linux kernel. This is not a drop-in replacement for upstream CFFI.

## Compress and decompress with zlib

The standard listener disk includes zlib. At the first `CL-USER>` prompt,
with **no** Linux disk, `load` or `use-foreign-library`:

```lisp
(let* ((bytes (make-array 8192 :element-type '(unsigned-byte 8) :initial-element 65))
       (packed (compress bytes)))
  (list (length packed)
        (equalp bytes (decompress packed (length bytes))))) ; (32 T)
(djos-zlib:version)                                         ; "1.3.1"
```

Other packages can call `djos-zlib:compress` and `djos-zlib:decompress`.
`djos-zlib:uncompress` is a synonym for `decompress`. Both operations take
non-displaced octet vectors and return just the bytes written. `compress`
asks `compressBound` for space. `decompress` requires an output limit; it
does not grow the buffer or trust the stream to size it. Input, output and
the length slot share the 64 MiB transfer window. Catch `djos-zlib:zlib-error`
and read `djos-zlib:get-status` for zlib's signed result, e.g. `-5` for
insufficient space or `-3` for invalid data.

The [native bindings](../clc-runtime/zlib.lisp) load immediately after CFFI,
before NT, the compiler and Quicklisp. The first call starts a ring-3
worker under `/zlib`, using the initrd's musl and `libz.so.1`. It does
not change the caller's default foreign library. Subsequent calls reuse
the worker. `(cffi:close-foreign-library 'djos-zlib:libz)` releases it;
the next call can start a fresh one. To use the optional Linux disk's
copy instead, close the bundled worker first if running, then call
`(cffi:use-foreign-library djos-zlib:libz :linux-root "/linux")`.

## Try stock Linux libraries

From the repository root on Windows, with the normal DJOS prerequisites
plus Clang, LLD, `curl` and `tar` on PATH:

```powershell
sbcl --dynamic-space-size 4096 --non-interactive --load build.lisp
sbcl --dynamic-space-size 4096 --non-interactive --load make-linux-library-disk.lisp
.\run-qemu.ps1 -DataDisk .\data\djos-linux.vhdx
# Or, instead of QEMU:
.\run-hyperv.ps1 -DataDisk .\data\djos-linux.vhdx
```

The second command builds a separate 128 MiB FAT32 volume labelled `LINUX`
from the pinned Alpine minirootfs and SQLite package. It verifies the
downloads and builds `programs/cffi-linux.S` against Alpine's own libc.
It also holds a static busybox, `/linux/bin/busybox`
([GETTING-STARTED.md](GETTING-STARTED.md#46-linux-programs) section 4.6).
It leaves an existing VHDX alone. For concurrent calls, preserve an older
VHDX under another name and rebuild the disk with the command above. The
older `/bin/djos-cffi` supports only one active caller per library.
The volume mounts at `/linux/` **instead
of the usual data disk**. Boot the new listener, not an older saved image.
These pinned binaries are compatibility fixtures, not a source of current
security updates.

At the listener:

```lisp
(cffi:define-foreign-library sqlite (:djos "libsqlite3.so.0"))
(cffi:use-foreign-library sqlite :linux-root "/linux" :writable-data t)
(cffi:defcfun ("sqlite3_libversion" sqlite-version) :string)
(sqlite-version)                     ; "3.48.0"
(cffi:close-foreign-library 'sqlite)

(cffi:load-foreign-library "libssl.so.3" :linux-root "/linux")
(cffi:foreign-funcall "OpenSSL_version" :int 0 :string)
;; "OpenSSL 3.3.3 11 Feb 2025"
(cffi:close-foreign-library "libssl.so.3")
```

`programs/cffi-linux-test.lisp` shows complete SQL, SHA-256, random byte
and TLS context calls. Its test volume is mounted at `/djos`, not `/linux`.

## Dexador HTTPS

The DJOS `cl+ssl` client adapter lets Dexador use the same request functions
for HTTP and HTTPS. For HTTPS, build the Linux disk as above and attach it
**alongside** the normal writable Quicklisp cache:

```powershell
.\run-qemu.ps1 -Build -LinuxDisk .\data\djos-linux.vhdx
```

The default 16 GiB guest uses high RAM for Lisp. On smaller guests where a
single build would exhaust the heap, compile the first group separately:

```lisp
(ql:use-volume "/data/")
(ql:quickload :fast-http)
(quit)
```

After that optional step, restart **without** `-Build`. At the listener:

```lisp
(ql:use-volume "/data/")
(ql:quickload :dexador)
(dex:get "https://example.org/")
```

The Linux disk supplies `/etc/ssl/certs/ca-certificates.crt` inside the
worker root. If an older disk lacks it, preserve that disk under another
name and rebuild with `make-linux-library-disk.lisp`. For a private CA,
pass `:ca-path "/etc/ssl/test.pem"` to Dexador for a PEM file installed at
`/linux/etc/ssl/test.pem` in DJOS. Use a current trust store and an accurate
guest clock. Chain and hostname/IP verification are mandatory. Client
certificates and `:insecure t` are not supported.

OpenSSL 3 runs in the Linux worker; it never receives a socket descriptor.
The binary stream pumps ciphertext between DJOS TCP and two memory BIOs.
`SSL_connect`, `SSL_read` and `SSL_write` retry on `WANT_READ` or
`WANT_WRITE`, draining output before waiting for input. The Lisp stream
waits synchronously with the TCP timeout. A TCP EOF without TLS
`close_notify` is an error. Closing frees the SSL object and both BIOs;
with `:abort t` it first sends neither the buffered bytes nor `close_notify`, so
Dexador can replace a kept connection that the server has reset;
the worker stays available for later connections. The local `cl+ssl`,
USOCKET, Gray and Flexi Streams ports implement subsets, not the full
upstream APIs.

## Files, locking and lifetime

* The helper at `/bin/djos-cffi`, the interpreter it names, the DSO and
  its dependencies all live under the selected root. Use one distribution
  and ABI per root. A soname follows that loader's search rules. An absolute
  path is **relative to the Linux root**, not the DJOS root. For example,
  `/usr/lib/libz.so.1` denotes `/linux/usr/lib/libz.so.1` in the example.
* The worker may read the contents of that root. Keep unrelated data out
  of it. By default writes are denied. `:writable-data t` grants creation,
  modification and deletion of files directly under the worker's `/data/`
  on a flush-capable volume. Thus SQLite's `/data/test.db` lives at
  `/linux/data/test.db` in DJOS. Use letters, digits, `-`, `_` and `.` in
  filenames. Use `":memory:"` without a write grant for an in-memory DB.
* Use SQLite's default rollback journal. Nonblocking POSIX byte-range
  locks use the shared open-file state for the exact normalized path.
  Use one spelling per file; FAT aliases and independent Lisp access do
  not coordinate locks. `fsync` and `fdatasync` flush the FAT32 device.
  WAL, writable shared file mappings and power-loss recovery are not verified.
* The Linux helper calls `dlopen` with immediate binding, resolves symbols
  with `dlsym` and shares handles and globals across its worker threads.
  Close database connections and free library resources before
  closing the library. Normal close exits through libc. A terminal fault
  ends the whole Linux process; recycling resets library state and preserves the root and
  write grant. Close libraries before checkpointing and reopen on restore.
* DJOS supplies `getrandom` and `AT_RANDOM` from its ChaCha20 generator.
  The syscall set is restricted: no process creation, device aliases or
  sockets. A successful `SSL_CTX_new` is not an end-to-end TLS connection.
  DJOS does not supply a trust store or automatically translate Linux
  sockets into Lisp streams.

### Concurrent calls in one library

Each call leases one of up to 32 slots. A slot has a 2 MiB stack with an
unmapped guard page below it and a private mailbox. The pool grows on
demand, keeps stacks until close and signals an error if all slots are busy.
The library must be thread-safe: the stacks and transfer buffers are separate
ranges in **one address space**, not protection boundaries between callers.

In Linux mode each slot uses a persistent pthread with its own libc TLS.
Nested calls inside `with-foreign-pointer` or `with-shared-foreign-buffer`
use the same slot until the outer scope exits. Use one scope for operations
that depend on thread-local state, such as an OpenSSL call and its
`SSL_get_error` check. Separate top-level calls can use different pthreads;
TLS belongs to the worker and is not cleared when a lease ends.
The helper can create workers, but a DSO cannot spawn arbitrary threads.

## Try a freestanding library

With Clang and LLD on the host's PATH, build the included example from the
repository root:

```powershell
clang --target=x86_64-linux-gnu -O1 -ffreestanding -fPIC -c programs\cffi-test.c -o fixture.o
ld.lld.exe -shared --hash-style=gnu fixture.o -o fixture.so
```

Put `fixture.so` on the guest's data volume. At the DJOS listener:

```lisp
(cffi:define-foreign-library fixture (:djos "/data/fixture.so"))
(cffi:use-foreign-library fixture)
(cffi:defcfun ("tick" next-count :library fixture) :int)
(next-count)                         ; 41
(next-count)                         ; 42
(cffi:with-foreign-pointer (out 16)
  (cffi:foreign-funcall "copy_string" :pointer out :string "hello" :int)
  (cffi:foreign-string-to-lisp out)) ; "hello"
```

`load-foreign-library` also accepts a guest pathname. Loading selects the
default library; loading the same path again reuses its globals. Use
`("tick" :library fixture)` as the `foreign-funcall` designator to select
an explicit library. Use pointers only in the library that owns them.
Call `(cffi:close-foreign-library 'fixture)` when finished. After image or
checkpoint restoration load the library again; machine mappings do not persist.

## Buffers and results

```lisp
(let ((bytes (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0)))
  (cffi:with-shared-foreign-buffer (p bytes)
    (cffi:foreign-funcall "copy_string" :pointer p :string "abc" :int)
    (setf (cffi:mem-ref p :uint8 1) 66))
  (subseq bytes 0 3))                 ; #(97 66 99)
```

The 64 MiB transfer window starts at `0x700000000000`. Temporary buffers
occupy dedicated, zeroed, non-executable pages. A non-displaced octet vector
is copied in once and copied back on normal exit from a healthy cage. Multiple
calls inside the scope use the same pages. This is **not zero-copy**: a moving
Lisp heap page can also hold unrelated objects. Both buffer forms unmap on
unwind. Each scope reserves its own page range. Nested scopes and scopes on
different threads can finish in any order. Mapping and cleanup defer thread
interrupts, but the Lisp body runs without the cage lock. Close refuses a
live range and recycling waits for the last release. Do not retain numeric
pointers; a later scope can reuse an address.
`mem-ref` offsets are in bytes. Strings are NUL-terminated UTF-8; input strings
live on the user stack for one call. Returned strings are copied, not freed.

## Recovering from a fault

```lisp
(handler-bind ((cffi:cffi-access-violation
                 (lambda (condition)
                   (format t "Fault at ~X~%" (cffi:fault-address condition))
                   (invoke-restart 'cffi:recycle-cage))))
  (cffi:foreign-funcall "peek" :pointer (cffi:null-pointer) :int))
```

The caller receives `cffi:cffi-foreign-fault` with library, cage, RIP,
vector, error code, signal name and fault address (CR2 for page faults).
Page faults and general protection faults are `cffi:cffi-access-violation`;
invalid opcodes are `cffi:cffi-illegal-instruction`. `cffi:abort-call`
returns NIL and leaves a faulted library unusable until closed.
`cffi:recycle-cage` reloads fresh state without retrying the call, after
enclosing buffer scopes release their mappings. Neither restart rolls back
side effects. Kernel faults and double faults are not recoverable CFFI errors.

## Windows DLLs

`load-foreign-library` of a PE file (one that begins with `MZ`) runs the DLL in
ring 3 in a Windows process of its own. The DLLs it needs load from beside it or
from DJOS's own system DLLs, its DllMain runs, and then the process waits for
calls. The calls follow Microsoft's x64 convention:

```lisp
(cffi:load-foreign-library "/data/library.dll")       ; C: is DJOS's /
(cffi:defcfun ("add" dll-add) :int (a :int) (b :int))
(dll-add 2 3)                                           ; 5
(cffi:foreign-funcall "scale" :double 2.5d0 :int 4 :double) ; 10.0d0
(cffi:foreign-funcall "greeting" :string)               ; "hello from a DLL"
(cffi:close-foreign-library "/data/library.dll")
```

- The DLL can do whatever a Windows program on DJOS can: allocate, read files
  (`C:\data\...`), start threads, and raise and catch C++ and structured exceptions.
- A string argument is copied into the DLL's heap for the call. A pointer the
  DLL returns is read with `mem-ref` and `foreign-string-to-lisp`. Free it with
  the DLL's own function, since the memory belongs to the DLL's heap.
- Each Lisp thread that calls has a thread of the DLL's own, so thread-local
  state and `GetLastError` stay with it, and calls from several Lisp threads run
  at once.
- An exception the DLL does not catch ends its process. The call signals
  `cffi-access-violation` (or another `cffi-foreign-fault`), and the library
  refuses calls until `recycle-cage` reloads it, as for ELF libraries.
- Structures by value are not supported. Callbacks are (below).

## Callbacks

A library that takes a function pointer can be given a Lisp function (D154), in an ELF cage, a Linux-mode library or
a DLL:

```lisp
(cffi:defcallback square :int ((x :int)) (* x x))
(cffi:foreign-funcall "apply_twice" :pointer (cffi:callback square) :int 3 :int)   ; => 81
```

- `defcallback` takes the result type and `(variable type)` arguments: integers, pointers, `:float`, `:double`,
  and `:string` arguments, which are copied out of the library's memory. A callback cannot return a `:string`.
- `(callback name)` is an address in the current library (`get-callback` takes the library): a small stub there,
  made the first time it is asked for. Pass it as a `:pointer`.
- The callback runs on the Lisp thread that called into the library, inside that call, so its specials, handlers
  and restarts are the caller's. It may call the library again: nested calls work.
- A callback from a thread the library started itself runs on that thread's Lisp side. An error there is reported
  and the callback returns 0.
- If a callback unwinds out of the call (an error handled outside it, a `throw`), the foreign call is abandoned
  and the library is marked failed, as after a fault. `recycle-cage` reloads it.

## Supported ABI and loader

* **Freestanding only:** AMD64 little-endian `ET_DYN`, up to 64 MiB of load segments, NX required.
  The loader reads `PT_DYNAMIC`, SysV or GNU hash tables, and eager RELA
  relocations (`RELATIVE`, `64`, `GLOB_DAT`, `JUMP_SLOT`). It rejects writable
  executable pages, ELF TLS, interpreters and unresolved strong imports.
  It does not load dependencies or run constructors. The available imports
  are `malloc`, `calloc`, `free`, `memcpy`, `memset` and `strlen`.
* Scalar SysV integers through 64 bits, pointers, strings, floats, doubles
  and void results; callbacks (D154), no by-value aggregates. Six integer and
  eight SSE register slots are independent; excess arguments go on the
  aligned user stack. The return stub saves RAX in RDI before loading
  syscall `0xCF01`; floating results come from the saved XMM0.
* Both modes require NX and use the existing
  split-CR3 entry path, not a mapping of the Lisp heap. Freestanding workers
  do not have Linux syscalls. The caller requests termination after 30 seconds and
  waits for exit. Isolation is not a guarantee against resource exhaustion.

The `CLC-QEMU` test `cffi-cages` builds both hash styles with Clang and LLD
and runs `programs/cffi-test.lisp` in a two-CPU guest. `linux-library-cages`
exercises Alpine musl, SQLite, zlib and OpenSSL. `glibc-library-cage` builds
the same helper with Ubuntu's libc and checks its versioned OpenSSL DSO.
