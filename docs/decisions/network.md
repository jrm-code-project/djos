# Decision D44: The Network

Part of the decision log; [DECISIONS.md](../DECISIONS.md) is the index and states the rules.

The network stack: its drivers (virtio-net, Hyper-V's NetVSC) and protocols, and where they live.

## D44. The network stack is Common Lisp in the CLC runtime, polled, built up to fetching Quicklisp (DRIVERS.md 11; OS.md 12; STRATEGY.md M9; D38, D43)
**Problem.** The goal is to download Quicklisp on the target and set it up after genesis loads the
compiler. That needs an outbound HTTP connection by host name: a NIC driver, Ethernet, ARP, IPv4,
UDP for DHCP and DNS, and TCP. OS.md 12 and DRIVERS.md 11 specify the stack only at interface
level, as part of the L2 OS (threads, interrupts and the driver framework of DRIVERS.md 2), none of
which exists yet. STRATEGY.md puts networking at M9, after USB and hardening.

**Decision.**
- **Where.** The stack is written in Common Lisp as CLC runtime files (`clc-runtime/net.lisp`
  first; its header lists the files later split from it), so it is a warm module on every genesis boot and in the listener. It is not in the
  compiled subset of the OS session. Its names live in `DJOS-SYSTEM`, and the user-facing ones are
  imported into `COMMON-LISP-USER`.
- **Polled.** The kernel still has no asynchronous interrupts, so the stack takes none, as with the
  Hyper-V keyboard (DRIVERS.md 7a). The device's INTx is disabled, no MSI-X vector is set, and the
  available rings carry NO_INTERRUPT. Whatever waits for the network calls `net-poll`, which takes
  every received frame and answers it (ARP requests, ICMP echo requests) or records it. Timeouts
  come from `get-internal-real-time`.
- **Device access.** New CLC primitives give the driver the PCI configuration space and MMIO:
  `%io-in16`/`%io-out16`, `%io-in32`/`%io-out32` (mechanism 1, ports CF8/CFC), and `%map-mmio`
  (kernel export `GENERIC-MAP-MMIO`, the uncached mapping the OS session's virtio-blk uses).
  `%mem-ref16`/`%mem-set16` became primitives so that 16-bit device registers are accessed in one
  access.
- **virtio-net first** (QEMU), on the modern transport only (VIRTIO_F_VERSION_1 required), devices
  1AF4:1041 and the transitional 1AF4:1000. Only MAC is negotiated; MRG_RXBUF, checksum offload and
  MQ are not. There are two queues of at most 64 entries, each in one DMA page (descriptors at 0,
  available ring at 1024, used ring at 2048), with a 2 KiB DMA buffer per descriptor. The receive
  queue is kept full, and each frame is copied out and its buffer handed back. Transmit is one frame
  at a time and waits for the device to take it. A Hyper-V NIC (netvsc over the VMBus client in
  `system.lisp`) comes later.
- **Addresses** are integers: an IPv4 address is the 32-bit number of its bytes, a MAC address the
  48-bit number of its six. `network-start` configures the interface by DHCP, or statically when it is
  given `:address` (and `:netmask`, `:gateway`, `:dns`).
- **UDP** has ports with receive queues: `udp-open` (a given or ephemeral port), `udp-send`,
  `udp-receive` (data, source address and source port as three values, or NIL on timeout) and
  `udp-close`. Datagrams to ports that are not open are dropped, with no ICMP port unreachable.
  Checksums use the pseudo-header, and a received checksum of 0 is accepted.
- **DHCP** is the four-message exchange from port 68, broadcast with the broadcast flag set. It asks
  for netmask, router, DNS server and lease time, retries until `:dhcp-timeout`, and does not renew
  the lease. While the interface has no address, every IPv4 datagram is taken as its own.
- **DNS:** `resolve-host` asks the interface's DNS server (or `:server`/`:port`) for A records over
  UDP. It retries three times, two seconds apart, reads compressed names, and caches the answer for
  its smallest TTL. It returns the first address and the list of all of them; for no address it
  returns NIL and `:not-found`, and NIL and `:no-answer` when no reply comes. A dotted quad is its
  own answer. `ping` and `udp-send` take host names through it.
- **TCP**, client side only. The API is `tcp-connect`, `tcp-write`, `tcp-read` (returns 0 at the end
  of the stream), `tcp-close`, `tcp-abort` and `tcp-connection-state`.
  - A connection is a `tcb` (named apart from the `%tcp-` functions, see the defstruct pitfall in
    CLAUDE.md). The SYN carries MSS 1460, and segments are sent at once: no Nagle, no delayed ACK.
  - Every segment that takes sequence space waits in a retransmission list. When its timeout passes
    (1 s, doubling to 16 s) the oldest is sent again, and the connection ends after 8 tries.
  - Data is taken in order only, into a 64 KiB buffer whose free space is the advertised window. An
    out-of-order segment is dropped and acknowledged again. When reading reopens a nearly closed
    window, a window update is sent.
  - `tcp-write` keeps at most 32 segments in flight within the peer's window.
  - Since D219 segments that arrive early are kept, the timeout is measured, a lost segment is sent again after three
    duplicate acknowledgments, windows are scaled and a closed window is probed.
  - There is no window scaling, SACK, timestamps, TIME-WAIT, zero-window probe or listening. A
    segment for no connection is answered with RST.
  - Connection failures signal errors (refused, reset, timed out). A peer that does not answer,
    send or take data in time signals `tcp-timeout`, which `usocket:timeout-error` names.
- **TCP streams.** `(open-tcp-stream host port)` is a binary stream of `(unsigned-byte 8)`, a
  `stream` struct with buffers both ways (64 KiB in, 16 KiB out). Output goes out on
  `finish-output`/`force-output`, which call a stream's new `flush-fn`, or when the buffer is
  full. `close` sends what is buffered, then closes the connection.
- **Quicklisp's network.** The Quicklisp client is downloaded on the host
  (`clc-quicklisp.lisp`): the release that `quicklisp.sexp` names, checked against client-info's size
  and MD5, cached in `build/quicklisp/VERSION/`. Its files are cross-compiled the way the target's
  `compile-file` would, with the target's `*features*`, each read form by form after the one before it
  is processed. Then each file is loaded into the host, as ASDF loads one file before compiling the
  next (Quicklisp's `definterface` expander records the interface in `*interfaces*`, and `http.lisp`
  reads a configuration value when it loads). The host's own Quicklisp packages are renamed out of
  the way meanwhile. On the target, Quicklisp's `define-implementation-package` finds no feature it
  knows, so it neuters every implementation. The DJOS port adds two files:
  - `ql-djos-setup.lisp` loads after `package.lisp`. It gives `QL-SETUP` its home, `/quicklisp/`,
    and `qmerge`/`qenough` (the client's `setup.lisp` is not used).
  - `ql-djos.lisp` loads last. It makes class `djos` the implementation and opens connections with
    `open-tcp-stream`; the defaults of the other four functions (`read-sequence`, `write-sequence`
    plus `finish-output`, `close`, and `host-address` passing the name through to `resolve-host`)
    are right for it.

  `quicklisp.asd` defines package `QL-INFO` (the client's version, sent in the User-Agent), so a
  generated unit defines it first. CLC's `defpackage` now has its compile-time effect (CLHS), which
  files that define a package and then use it need.
- **Order of work.** Done: virtio-net, Ethernet, ARP, IPv4 (no options, no fragments), ICMP echo
  (`ping`); UDP, DHCP and the DNS resolver; client-side TCP; TCP streams; Quicklisp's network and
  HTTP code (`ql-http:fetch`). Next: the rest of the client (gzip, tar, dists), and `:djos` port
  layers for ASDF/UIOP. Then putting them in the genesis initrd, and setting up Quicklisp after the
  compiler loads. Quicklisp needs no TLS (it fetches over `http://`).

**Consequences.** This moves networking ahead of M9, in a form that does not follow
DRIVERS.md 2's driver framework: there is no `OS::NETWORK-DEVICE` class, no deferred half and no
static receive ring. When the L2 OS and interrupts exist, the driver's queue code carries over and
its polling loop becomes the deferred half. Files written on the target live only in the volume in
memory (D42) until CLC can reach the data disk, so anything downloaded is lost at power-off.

## D56. The whole Quicklisp client on the target, with package ASDF stood in until ASDF loads (D44; M9)
**Problem.** D44 cross-compiled only the client's network files (`ql-http:fetch`). The rest of
the client installs dists and releases: gunzip (`deflate.lisp`), tar (`minitar.lisp`), CDB
indexes (`cdb.lisp`), dists (`dist.lisp`), `setup`, `quickload`. Several of its files read
`asdf:` symbols, and ASDF does not run on DJOS yet.
**Decision.**
- **The whole client.** `clc-quicklisp.lisp` cross-compiles the client's files in quicklisp.asd's
  order (`*quicklisp-client-files*`), with one exception: `bundle.lisp` (`bundle-systems`) reads
  `bundle-template.lisp`, which sits beside its source, when it loads. That makes 24 units with
  the port files, compiled once per session (`quicklisp-units`).
- **Package ASDF stood in** (until D57, which put ASDF itself in its place and removed the file).
  Port file `ql-djos-asdf.lisp`, loaded after QL-INFO, defined
  package `ASDF` with the names the client uses:
  - `find-system` finds only ASDF's own system, "asdf", which systems.txt lists as every
    system's dependency;
  - `load-system` signals "ASDF is not on DJOS yet";
  - `clear-system`, `map-systems` and `initialize-source-registry` do nothing;
  - the `missing-dependency` conditions are defined.

  While the client compiles, the host's ASDF is renamed aside with its QL-* packages, so
  `asdf:` symbols land in the stand-in's package (on the host, ASDF's symbols live in its
  `ASDF/...` subpackages, which the target lacks). The real ASDF replaces the stand-in.
- **CLC: compile-time defining forms.** In `(eval-when (:compile-toplevel :load-toplevel) ...)`,
  CLC hands `defvar`, `defparameter` and `defconstant` to the host as written, as it already
  did `defun` (CLHS 3.2.3.1). Their expansions are target code (`%symbol-set`), so the host
  cannot evaluate them. deflate.lisp defines its window size this way.
- **`probe-file` of a directory on the volume in memory** is true only once the directory is
  made or holds a file. Before, every directory existed, so `ql:setup` thought its `dists/`
  was installed.
**Result.** On the target, `ql:setup` installs the Quicklisp dist into `/quicklisp/`.
`find-system` builds its CDB indexes, and `ensure-installed` downloads a release's .tgz,
gunzips it and untars it. `quickload` resolves a system and its dependencies, installs them,
and stops at `asdf:load-system`.
**Limitation.**
- Building the CDB indexes needs more than a 512 MiB guest's heap (CLC-QEMU `quicklisp-setup`
  boots with 2 GiB).
- `/quicklisp/` is the volume in memory; nothing yet puts it on a mounted volume (FAT32 or
  LFS).
- No `bundle-systems`.
- Next: ASDF and UIOP on the target, with a `:djos` port layer (D57).

## D57. ASDF and UIOP on the target: Quicklisp's asdf.lisp, patched for DJOS, cross-compiled in sections (D56; M9)
**Problem.** `quickload` needs ASDF, and ASDF needs UIOP's implementation layer. UIOP knows its
implementations by feature: on one it does not know, it refuses to load, cannot name the operating
system, and leaves `getenv`, `getcwd` and the like unimplemented.
**Decision.**
- **The source** is the `asdf.lisp` the Quicklisp client's client-info names (3.2.1: ASDF and
  UIOP in one file). The host fetches it once into `build/quicklisp/asdf/VERSION/`, checking its
  size and MD5 (`cached-checked-file`).
- **Patched as text** (`*asdf-patches*` in clc-quicklisp.lisp; each patch must match exactly once,
  so a new release fails loudly):
  - `:djos` joins UIOP's supported implementations, `implementation-type`, `operating-system`, and
    the implementations whose `hostname` is `machine-instance`.
  - `os-unix-p` accepts `:djos`, since DJOS's pathnames are Unix's (no devices, `/`). DJOS gets
    `:os-unix`, not `:unix`: libraries' `#+unix` stays off.
  - Six `not-implemented-error` fallbacks get a `#+djos` form:
    - `getenv`: NIL;
    - `getcwd` and `chdir`: `*default-pathname-defaults*`, as on ABCL;
    - `delete-empty-directory`: fat.lisp's `delete-directory`, which now also handles the volume in
      memory;
    - `quit`: the listener's;
    - `raw-command-line-arguments`: NIL.

  `implementation-identifier` is `djos-0.2-djos-x64` since the D135 layout change.
- **In sections.** One unit for the whole file needs more than a COFF section's 65535
  relocations. `asdf-sections` cuts it at its `;;;; -----` lines, between the files it
  concatenates: 39 units, each prefixed with the last `in-package` before it. The units are not
  loaded into the host afterwards: compiling them gave the host what later files need. The host's
  ASDF and UIOP packages are renamed aside while they compile, so the host evaluates the fresh
  UIOP's compile-time definitions, not the running host's.
- **Macros for the target.** `cross-compile-source` binds `*dump-macros*`, as the target's
  `compile-file` does, so `defsystem` and UIOP's macros exist on the target.
- **CLC fixes found on the way:**
  - In compile-time-too mode, a form whose operator is a standard CL macro is evaluated by the
    host as written, with its own macro (`defun`, `defmacro`, `deftype`, `defconstant`, ...), and
    CLC compiles the expansion for the target (CLHS 3.2.3.1). This generalises D56's case for
    the defining forms.
  - `host-form`'s walker took any list headed by `function` for `(function name)`, including a
    lambda list whose first parameter is named `function`; that lost the parameters after it.
- **Quicklisp with ASDF.** The units are QL-INFO, ASDF, then the client and the port; D56's
  stand-in is gone. `ql-djos.lisp` adds what Quicklisp leaves to each implementation:
  - `directory-entries`: DJOS's `directory` lists files only, so subdirectories come from the
    files below the directory and the empty directories made in memory;
  - `directory-write-date`: the latest entry's write date, 0 for an empty directory;
  - `delete-directory`.
**Result.** On the target, ASDF loads a system from `*central-registry*`: `compile-file` writes
its FASLs under `/data/.cache/common-lisp/djos-0.2-djos-x64/` by default
(`user-homedir-pathname` returns `#P"/data/"`), and `load` loads them.
`(ql:quickload "alexandria")` installs the release, then compiles and loads it, and its functions
work.
**Limitation.**
- `compile-file` is the runtime's, unless the native compiler is loaded: FASLs keep the source,
  evaluated when loaded.
- `/quicklisp/` and the FASL cache are in the volume in memory (until D59's `ql:use-volume`).
- No `run-program`, `launch-program`, image dumping or `combine-fasls` (still
  `not-implemented-error`).
- The process and image functions of UIOP are unported.

## D59. Quicklisp's home and ASDF's FASL cache on a mounted volume; FORCE-OUTPUT and the CRC made fast enough for it (D55, D57)
**Problem.** What `quickload` installs and compiles lived in the volume in memory and was lost at
each boot. Put on an LFS volume, the first boot ran past 15 minutes and never reached the release.
Phase by phase timings found the cause: Quicklisp's CDB writer (`add-record`, cdb.lisp) calls
`force-output` after every record, about 10,000 per index file. A DJOS file stream wrote its whole
contents back on `force-output`, as on `finish-output`. Each record was a store of the growing file:
an LFS commit with two host fsyncs, and its CRC. Everything was quadratic in the index's size.
**Decision.**
- **`ql:use-volume`** (ql-djos.lisp; exported from QUICKLISP-CLIENT): `(ql:use-volume "/data/")`
  - sets Quicklisp's home to `ROOT/quicklisp/`;
  - sets UIOP's `*user-cache*` to `ROOT/cache/common-lisp/`, so ASDF's FASLs go to the volume;
  - clears ASDF's output translations;
  - runs `setup`, which installs the dist only when the volume has none.

  The listener does not call it by itself. The port's `export` names its package: when a FASL
  loads, `*package*` is not the file's.
- **`force-output` only initiates output** (CLHS 21.2):
  - a stream with its own flush function (a TCP stream) sends;
  - a file stream's contents are written back by `finish-output` and `close`;
  - `finish-output` writes back only when the stream was written to since it last did (its `dirty`
    flag, which nothing read before).
- **One CRC-32, the kernel's.**
  - New CLC primitives over the kernel's routine (export `GENERIC-CRC32`):
    - `%kernel-crc32` (address count);
    - `%octets-crc32` (octet vector, start, end), with the vector's data address taken inside one
      pseudo-atomic section.
  - Both save RDX, RSI and R8, which the routine clobbers.
  - The runtime's `crc32` uses `%octets-crc32` on the data of an `(unsigned-byte 8)` array that is
    not displaced, and keeps the table loop for any other vector.
  - fat.lisp's bit-at-a-time duplicate of `crc32`, which replaced the runtime's once `fat` loaded,
    is gone.
  - lfs.lisp's `lfs-crc32` calls `crc32` when it is defined; on the host, where the LFS core
    loads into DJOS-LFS, it keeps its loop.
  - On the target, a megabyte now takes 26 ms, against 450 ms (table) and 580 ms (bitwise).
**Result.** On an LFS volume, with WHPX:
- the dist installs in 19 s;
- the indexes build in 17 s (they had passed 13 minutes);
- alexandria is fetched, gunzipped and untarred in 20 s, and compiled and loaded in 65 s;
- after a reboot without network, `quickload` loads it from the volume without compiling (CLC-QEMU
  `quicklisp-volume`).
**Limitation.**
- Bulk byte handling is still slow: generic `aref` on an `(unsigned-byte 8)` array conses its
  subscripts, `replace` copies through a list, and file streams hold general vectors. Storing or
  reading a megabyte takes 1.5-2.5 s.
- A second `quickload` in the same session takes 20 s. ASDF checks every file's date, and each
  lookup walks LFS's directories from the root: nothing caches directory nodes between operations.
- ASDF still compiles with the runtime's `compile-file`, which writes source FASLs.

## D61. ASDF compiles with the native compiler: Quicklisp boots carry CLC, and LOAD links native FASLs (D42, D59, D60)
**Problem.** ASDF compiled with the runtime's `compile-file` (pathnames.lisp). It does each form's
compile-time work and writes the form back as text, a source FASL that `load` reads and evaluates
with the interpreter. Libraries ran interpreted, and compiling and loading alexandria took 65 s
(D59). The native `compile-file` (`native-compile-file`, clc-target.lisp, D42) is installed only
when the compiler is loaded, and Quicklisp boots did not load it.

**Decision.**
- `load` recognises a native FASL (contents that are octets beginning with the bundle magic `LFB1`,
  `native-fasl-p`) and links it with `fasload`, with `*load-pathname*` and `*load-truename*` bound.
  Any other file is still read as text, so source FASLs and `.lisp` files load as before.
- The Quicklisp boots (`quicklisp-initrd-files`, clc-quicklisp.lisp) put the stage-0 compiler
  `/warm/compiler.fasl` before the client's units. Genesis loads it, `compile-file` becomes native,
  and ASDF writes native FASLs with no change to ASDF.
- The boots get the self-host boot's 128 MiB DMA pool (`*selfhost-dma-pool-bytes*`): linked code
  lives in the DMA pool, the compiler's included.

**Result.**
- CLC-QEMU `asdf-load-system` checks that both FASLs begin with `LFB1`.
- `quicklisp-volume` checks that all 22 FASLs in `/data/cache/` are native.
- With WHPX, alexandria's `quickload` (download, gunzip, untar, compile, load) takes 43.5 s on the
  first boot, against D59's 20 s fetch plus 65 s compile and load. Loading it offline from the
  volume on the second boot takes 10.0 s.

**Limitation.**
- A native FASL's code stays in the DMA pool for the rest of the session: loading a system again
  links new code beside the old.
- The boot must load the compiler (several MB of code) to compile anything.
- A second `quickload` still checks every file's date through LFS's directory walks (D59).

## D66. NetVSC: the Hyper-V network adapter behind net.lisp's NIC, NVSP and RNDIS over the VMBus (D44, D53; DRIVERS.md 11a)
**Problem.** A Hyper-V generation 2 VM has no virtio-net: its network adapter is the synthetic
NetVSC, a VMBus device. The emulated "legacy network adapter" exists only in generation 1 VMs, which
boot by BIOS, not UEFI. So `network-start` found nothing under Hyper-V, and the Quicklisp disk could
download nothing there. The VMBus connection (system.lisp) and the channel code (StorVSC, D53) were
already there.

**Decision.**
- **net.lisp's NIC is no longer virtio-net only.**
  - A `nic` may carry `receive-fn` and `send-fn`, which `nic-receive` and `nic-send` call.
  - It also carries `wait-word`, the 32-bit word `net-wait` blocks on (D47): virtio-net's MSI-X
    counter, or a NetVSC channel's inbound write index.
  - `network-start` takes the first virtio-net function, else `netvsc-start` (through `fboundp`:
    netvsc.lisp loads after net.lisp).
- **Runtime file `clc-runtime/netvsc.lisp`** is a warm module after `storvsc`, on its channel code.
  `vmbus-send` takes optional flags and a transaction ID.
- **NVSP**, in-band messages of 40 bytes:
  - INIT is offered with versions #x60000, #x40000, #x30002 and 2, newest first.
  - From #x30002 on, the NDIS configuration follows: MTU 1514, VLAN capability.
  - Then the NDIS version: 6.1, or 6.30 above NVSP #x40000.
  - The receive buffer is a 2 MiB GPADL (id #xCAFE). The Windows 11 host divides it into 1170
    sections of 1792 bytes.
- **RNDIS** travels inside NVSP 107:
  - INITIALIZE (1.0, 16 KiB transfers);
  - a query of OID_802_3_PERMANENT_ADDRESS;
  - setting the packet filter to directed, multicast and broadcast.
- **The data path.**
  - **Sending.** A frame becomes an RNDIS PACKET_MSG in one of 256 send slots of 2 KiB, sent by a
    GPA-direct range with no send buffer. The host's completion frees the slot, in any order, and a
    send waits only when all are in flight (D213; at first 16, taken in turn).
  - **Receiving.** The host sends transfer-page packets that name ranges of the receive buffer.
    `netvsc-drain` queues their frames and keeps their control completions. It acknowledges each
    packet with NVSP 108 under the packet's own transaction ID, which gives its sections back, and
    signals the host once a drain has read anything.
  - The inbound interrupt stays masked, as StorVSC's.
- **One start per boot.** `*netvsc-nic*` keeps the started adapter and is part of `*boot-state*`
  (D65). A start that fails closes the channel (CLOSECHANNEL), so a later call starts afresh.
- **Debugging.** `*netvsc-trace*` (a count) has the drain describe the packets it takes.
- **Tooling.** `run-hyperv.ps1 -Network [-Switch NAME]` gives the VM an adapter (the Default Switch
  by default: NAT, DHCP and DNS). `test-hyperv-network.ps1` (elevated, opt-in) tests NetVSC.

**Result (Windows 11 host, Default Switch).**
- Every check of `test-hyperv-network.ps1` passes, 17 of 17. NVSP #x60000 is negotiated, the MAC is
  the VM's, DHCP gives an address, DNS resolves, and an HTTP request goes over a TCP stream.
- A 588 KB download takes 2.2 s (about 270 KB/s; QEMU's virtio-net managed 200-240 KB/s).
- On the Quicklisp disk with a StorVSC data disk: `network-start`, then `(ql:use-volume "/data/")`,
  which installs the dist. `(ql:quickload "alexandria")` downloads, compiles and loads alexandria in
  43.9 s on the VM's one CPU.

**Limitation.**
- **NVSP 6.1 (#x60001)** is accepted, then RNDIS INITIALIZE goes unanswered. Linux sends 6.1's
  capabilities (RSC), and DJOS doesn't, so DJOS stops at 6.0. Version #x50000 was not seen working:
  in the one boot that tried it, after several opens, the host refused the receive buffer's GPADL.
- **Reopening.** Opening the channel many times in one boot leaves GPADLs behind, and after five
  reopenings TCP received nothing. Only one start per boot is supported.
- **Not used:** the send buffer (chimney), sub-channels (vRSS), checksum and segmentation offload,
  and the per-packet information the host adds after a frame.
- **Polling.** The channel is polled: a thread waiting for frames wakes on the timer tick after the
  write index changes, as StorVSC's does.
- **Validation.** Like StorVSC's, the constants come from the Linux and FreeBSD drivers and were
  checked against one Windows 11 host.

**Amended (D68).** A GPADL body the host did not take was ignored, so a boot could lose its
receive buffer for good. `hv-post` now backs off on full message buffers, and `hv-gpadl` reports
why it failed (storage-and-images.md D68, "Also").

## D102. Server-side TCP: listeners, a backlog, accept (STRATEGY.md M9; D44)
**Problem.** M9's exit has the system serve a network request, but DJOS's TCP (D44) only opened
connections. Any server (an HTTP responder, a remote listener) needs passive opens.

**Decision.** net.lisp gains listeners on the same transmission control blocks as before.
- `(tcp-listen port &key (backlog 16))` makes a `tcp-listener-state` on the interface. A port already
  listened on is an error, and ephemeral ports for `tcp-connect` skip listened ones.
- **A SYN to a listened port** that belongs to no connection, without ACK or RST, makes a `tcb` in
  `:syn-received`: ISS from the TSC, RCV.NXT past the SYN, the peer's MSS and window. It answers
  SYN-ACK with DJOS's MSS option, kept for retransmission like any SYN.
  - A repeated SYN gets the SYN-ACK again.
  - An ACK of anything but SND.NXT gets a RST with that sequence number.
  - A RST forgets the connection, and the listener goes on.
  - The acceptable ACK makes the connection established and appends it to the listener's queue.
    The segment's data and FIN are then handled as in any synchronized state.
  - An acknowledged SYN now counts as one sequence number when unacknowledged segments are
    dropped.
- **Backlog.** A connection belongs to its listener (`tcb-listener`) until it is accepted. A SYN
  arriving while `backlog` connections, half-open or queued, wait is dropped silently, and the peer
  sends it again.
- `(tcp-accept listener &key timeout)` returns the oldest queued connection, waiting through
  `net-wait`; NIL when the timeout (NIL: for ever)
  passes. A connection the peer has since closed or reset is still returned, with what it sent.
- `(tcp-unlisten listener)` closes the port again (a later SYN gets a RST) and resets the
  connections not yet accepted. `tcp-accept` on a closed listener is an error.
- `tcp-connection-stream` makes the binary stream of `open-tcp-stream` over any connection, and
  `tcp-connection-peer` gives the other end's address and port.

**Departures.** No TIME-WAIT (a closed connection is forgotten once both FINs are acknowledged), and
no SYN cookies. The network had no lock yet, so one thread at a time had to use it (D104 adds it).

**Result.** See validation-os-and-devices.md, 2026-12-13.

## D103. A small HTTP server over the listeners (STRATEGY.md M9; D102)
**Problem.** M9's exit asks the system to serve a network request. A raw TCP exchange shows that
the stack works, but a request any browser or `curl` can make is a clearer check, both under QEMU
and on real machines.

**Decision.** net.lisp gains `(http-serve &key handler port count timeout backlog log)`.
- It listens on PORT (default 80) and serves one connection at a time. Each connection carries one
  request and gets one response with `Content-Length` and `Connection: close` (no keep-alive, no
  chunked bodies).
- **The request.** Its head, up to 16 KiB, is read up to the blank line. The request line and the
  header fields are split; names go to lower case and values are trimmed. A body is read by
  `Content-Length` (up to 64 MiB).
- **Refusals.**
  - 400: a malformed head, a bad length, or a client that closes early.
  - 408: a client that stops sending within TIMEOUT.
  - 431: a head over the limit.
  - 413: a body over 64 MiB.
  - 501: `Transfer-Encoding` (chunked bodies).
- **The handler** gets an `http-request` struct (method, target, version, headers, body, peer;
  `http-request-path`, `http-request-query`, `http-header`). It returns the body: a string, sent
  as UTF-8, or octets. Its second and third values may be the status and an alist of response
  headers. `Content-Type` defaults to `text/plain; charset=utf-8`.
  - A body of NIL is 404, and an error in the handler is 500 with the error's text.
  - HEAD sends the head only, with the body's length.
- The connection is closed after the response. An error on it (reset, timeout) aborts it, and
  the server goes on. LOG, a stream, gets a line per request (`peer method target status`). After
  COUNT connections (NIL: never) it stops listening and returns the count.
- `http-default-handler` says "Hello from DJOS.", with the Lisp, the address and the target.
- `run-qemu.ps1 -HttpPort N` (`run-qemu.sh --http-port N`) forwards the host's 127.0.0.1:N to
  the guest's port 80.

**Departures.** One thread serves the connections in turn (with D104, several threads may each run
`tcp-accept` on one listener instead). There is no TLS, no persistent connections, and no file serving.

**Result.** See validation-os-and-devices.md, 2026-12-13.

**Revision (D218).** Every connection has a thread of its own, a request has one deadline, and a body may be 16 MiB.

## D104. Interface and connection locks: the network from several threads (STRATEGY.md M9; D102, D103)
**Problem.** The stack's state (the NIC's queues, ARP, UDP ports, connections, listeners) was
changed by whichever thread called in, with nothing between them. Two threads at once could lose
a segment from a connection's chunk list, or both take descriptors from the NIC's ring. A server
that accepts on one thread and serves on others could not be written.

**Decision.** Every `current-interface` has a mutex (`lock`, threads.lisp's `make-mutex`).
- `call-with-net` runs a function holding it. A thread that already holds it just calls the
  function, so the entry points nest. The entry points that take it:
  - `net-poll`, `arp-resolve`, `ping`;
  - `udp-open`, `udp-close`, `udp-send`, `udp-receive`, `resolve-host`;
  - TCP registration, closing, packet transmission and receive dispatch;
  - `tcp-listen`, `tcp-accept`, `tcp-unlisten`.
- `net-wait` polls and calls its predicate holding the lock. It lets the lock go
  while the thread blocks on the NIC's wait word (or yields, without one), even when its caller
  held the lock, and returns with the lock as the caller had it. So a thread waiting on one
  connection never stops another's.
  - Callers already expect the state to change across a wait: polling changes it.
  - The wait word is sampled under the lock before the poll. A frame another thread takes later
    still moves the word, so no wakeup is lost.
- `http-serve` calls its handler without the lock.
- `tcp-accept` from several threads on one listener hands each connection to exactly one of them.

**Revision.** Each TCB owns a mutex for sequence numbers, windows, unacknowledged segments
and received chunks. A buffered read or construction of a segment needs only that mutex.
When both locks are needed take the interface first. `call-with-tcp` queues completed
segments, releases the TCB and drains the queue under the interface lock. Never enter IP
holding a TCB: ARP and neighbor discovery can wait and reenter packet dispatch.

The first registered connection starts a worker that sleeps 20 ms between passes. It polls
up to 64 frames for ACKs before checking retransmissions, skips busy TCBs and retires when
the registry empties. Registration and retirement use the same interface lock. Only kernels
without a scheduler still run timers from `net-wait`.

**Result.** See validation-os-and-devices.md, 2026-12-13.

## D105. An e1000 driver: Intel's 8254x and 82574L behind net.lisp's NIC (STRATEGY.md M9; DRIVERS.md 13)
**Problem.** The network ran on virtio-net (QEMU) and NetVSC (Hyper-V) only. M9 names e1000: it is
the NIC QEMU and many hypervisors emulate by default, and the 8254x and 82574 are common real cards.

**Decision.** A new warm module, **`clc-runtime/e1000.lisp`** (after `netvsc`), gives net.lisp's
`nic` a `receive-fn` and a `send-fn`, as NetVSC does (D66). `nic-start` tries it after virtio-net
and before NetVSC. DRIVERS.md 13 has the built subset:
- legacy descriptors only;
- 64 receive and 16 transmit descriptors in the DMA pool;
- the MAC from receive address 0 (EERD as a fallback);
- MSI where the function offers it, else its INTx line, level-triggered.

INTx follows D98 without a raw handler. The kernel masks the pin at each interrupt. When the receive
ring is empty, the driver's receive function reads ICR (the device stops asserting), unmasks the
pin, and looks at the ring once more, so a frame that came in between is not left waiting. The
wait word is the vector's counter, as for virtio-net.

**Also.** The HTTP test is now `check-http-server` over a QEMU NIC model. CLC-QEMU `http-server`
runs it on virtio-net, and `e1000-network` on `e1000` (an 82540EM: INTx) and `e1000e` (an 82574L:
MSI). Each run serves the eight requests (100 KB up, 200 KB down), then pings the gateway. The
ping comes after the serving: a host connection that reaches a guest not yet listening gets a
reset, which QEMU's user network on Windows does not always pass on to the host's socket.

**Departures.** One frame in flight on transmit, no link-change reporting, no MSI-X, and not the
PCH parts (I217-I219).

**Result.** See validation-os-and-devices.md, 2026-12-13.

## D210. A broken connection's error is heard outside the locks, and CLOSE :ABORT sends nothing (D104, D141, D209)

**Problem.** The chatbot hung at a prompt. Dexador keeps connections for reuse, and the server had reset one. Two faults:
1. `tcp-write` signalled the error holding the connection's lock (`tcp-check`, inside `call-with-tcp`). A handler runs on top of
   what signalled. Dexador's closes the connection there and opens another, and closing wants the same lock. D209's check would
   have made this an error, not a wait, and its rule for devices had left the network out.
2. `close` ignored `:abort` for all but file streams, so the TLS stream sent its buffered bytes and `close_notify` on the
   connection being closed because it was broken. Without the first fault, that write's error would have left Dexador's handler,
   and the request would have failed instead of being tried again.

**Decision.**
- **The connection's lock** is taken only through `call-with-tcb-lock`, which is `call-with-io-mutex`: interrupts wait, and a
  serious condition is signalled again outside. What runs under it never waits, so interrupts are held off only briefly.
- **The interface's lock**: `call-with-net`, where it takes the lock, and `net-wait` also signal errors again outside
  (`call-and-resignal`). Interrupts stay on, as both may wait for seconds.
- **Ctrl-C's debugger** starts without the handlers of the computation it interrupted. An error typed at its prompt would
  otherwise go to one of them, now also to `net-wait`'s, and end the debugger.
- **`close` with `:abort`** calls the stream's `abort-fn` if it has one. A TCP stream drops what is buffered, then closes as
  usual: a FIN after the data already sent. A TLS stream sends neither its buffer nor `close_notify`, as cl+ssl does. A flexi
  stream passes `:abort` on.

**Consequences.** The backtrace of a network error starts where the locks were left. A restart that an `interrupt-thread`
function establishes is gone if that function signals an error during a network wait and nothing in it handles the error.

**Not yet.** Ctrl-C in code that holds the interface's lock opens the debugger there, and other threads' connections wait until
the prompt is left.

## D211. A USB device of the host, over the network (DRIVERS.md 8; D66, D106)

**Problem.** The launchers were to give DJOS the PC's Elgato Facecam. Hyper-V passes a guest no USB device: Discrete Device
Assignment takes whole PCIe functions and is not supported on client Windows. QEMU's `usb-host` found the camera, but could not
set its configuration while Windows' own driver had it, and giving that driver up takes the camera from Windows.

**Decision.** USB/IP: the host shares the device with usbipd-win, and DJOS is the client (`clc-runtime/usbip.lisp`), over the
network it already has on both.
- **A transfer's number** carries its direction in its low bit. The answer repeats the number but not the direction, on which its
  size depends, so whoever reads the next answer needs no table of transfers shared with the threads that start them.
- **A message cut short** (an error, Ctrl-C) drops the device: what followed would be read from the middle.
- **Errors** are signalled outside the device's locks (D210).
- **Nothing attaches by itself.** A guest that took whatever its host shares would take it from another guest, or from a test.
  QEMU's launcher names the device in the setting `opt/djos/usb` (`-fw_cfg`), which the listener reads once the network is up.
  Its ports (#x510) are touched only if the host bridge is QEMU's own, as they may be another device's elsewhere. Hyper-V has
  nothing as simple, so its launcher types `(usbip-attach ...)` at the first prompt.
- **The launchers** call `share-usb.ps1`. It narrows the firewall rule of usbipd-win's installer, which lets the whole local
  network in, to the VM's switch. The rule holds the adapter's ID, so this is checked at every start.
- **Giving it back.** `(quit)` detaches. QEMU's end closes its connection. A Hyper-V VM that is turned off does not, so the
  launcher tells usbipd, once the VM is off.

**Alternatives.**
- *QEMU's `usb-host` with WinUSB.* No client to write, but no Hyper-V, and Windows loses the camera until its driver is put back.
- *Sending frames from a Windows program.* A picture sooner, but not the device.

**Not yet.** A device that disappears is noticed at the next transfer only. (The camera's driver is D212.)

## D212. A picture from the PC's camera (DRIVERS.md 8; D211)

**Problem.** The chatbot's `bossPeek` tool shows the model one picture from the PC's Facecam. Under SBCL it runs `ffmpeg` with
DirectShow; DJOS has neither.

**Decision.** `camera-snapshot` (`clc-runtime/camera.lisp`), a USB video class driver over D211's transfers that takes one
picture. The chatbot calls it when `:djos` is in `*features*`, and is otherwise unchanged.
- **Motion JPEG only.** Each of its pictures is a JPEG file, so nothing is decoded or encoded.
- **The camera is borrowed.** If it is not attached, it is attached for the picture and given back, so Windows' programs, and
  the chatbot under SBCL, can use it the rest of the time. One that `-Facecam` attached stays attached. This is the same on
  QEMU and Hyper-V: the host is the gateway. Hyper-V needs `-Network`.
- **120 ms of the stream at once.** Ten transfers wait on the host, so the network's speed and DJOS's scheduling do not decide
  whether a picture arrives whole. The first whole one is taken, after 1.5 s for the exposure.
- **Packets of at most 8191 bytes.** The camera asks for 33792, but usbipd-win passes packets on by eights only while the
  eighth's offset fits in 16 bits. With larger ones every packet comes back as full and holds zeros, with no error.
- **Errors a program can tell apart.** `camera-error`, with `camera-size-unsupported` (which lists the sizes there are),
  `camera-setting-unsupported`, `camera-stopped` and `camera-picture-incomplete` below it. A camera that cannot be attached is
  an error of `usbip-attach`'s, not one of these.
- **`go-qemu.ps1` and `go-hyperv.ps1`** share the camera but do not attach it; without a camera they warn and go on.

**Alternatives.**
- *A Windows program that runs `ffmpeg` and serves the picture.* No driver, but one more thing to start on the PC.
- *Keeping the camera attached.* It saves half a second for each picture and takes the camera from Windows for the whole session.

**Not yet.** Moving pictures, uncompressed formats, and the camera's controls (exposure, zoom).

## D213. A picture of the capture card's screen (DRIVERS.md 8, 11a; D66, D211, D212)

**Problem.** The chatbot's `narcPeek` shows the model the screen of another PC (the Narc), which arrives at the PC through an
Elgato 4K X capture card. Under SBCL a PowerShell script has PotPlayer save the frame it is showing. DJOS has no PotPlayer.

**Decision.** `camera-snapshot` reads the card itself, as it reads the camera (D212). The chatbot calls it when `:djos` is in
`*features*`; elsewhere `narcPeek` still uses the script.
- **Bulk streams.** The card's video interface has no alternate settings but one bulk endpoint. A payload is a transfer of
  16 KiB, a picture about 18 of them.
- **8 MB always asked for.** The card sends 8.5 MB a second and stops for good when nobody asks. So 512 transfers wait on the
  host at any time, and are asked for 32 at a time. The first 1.5 s are read and thrown away: the pictures are black for
  0.5 s, then broken for a moment. Sleeping through that would leave the black ones waiting.
- **The commit repeats the camera's offer.** By its class version (1.5) the card's should have 48 bytes; it has 26.
- **`-CaptureCard`** on `run-qemu.ps1` and `run-hyperv.ps1` attaches the card, alone or with `-Facecam`. `go-qemu.ps1` and
  `go-hyperv.ps1` lend both devices (`-LendUsb`): DJOS borrows them for a picture and Windows has them otherwise.
- **`usbip-attach-all`** attaches several devices with one form. The Hyper-V launcher types it, and two forms on one line do not
  work there: the listener runs the first as soon as it is complete, and COM1 loses what is typed meanwhile.
- **"Listen to this device" is switched off meanwhile.** With it Windows plays the card's sound, and then never lets go of
  the card. `share-usb.ps1` switches it off, notes that in `build\`, and switches it on again when the launcher ends. It uses
  the interface of Windows' own sound settings, which is undocumented.
- **256 send slots in the Hyper-V network driver, taken in any order.** Windows completes the send of a TCP segment only when
  the program on the host has read it. With 16 slots taken in turn, one unread segment stopped all sending, and with it the
  acknowledgments that usbipd was waiting for before it read on: both stood still for 4.7 s, until Windows gave in.
- **`go-hyperv.ps1` gives 32 GiB** (at first 20), as `go-qemu.ps1` does. With 8 GiB the chatbot, whose tool this is, could not be compiled.
- **The Hyper-V relay types at the pace of the echo.** It used to send a character every 10 ms, and on a busy PC the guest had
  not always read the last one.

**Alternatives.**
- *Asking for transfers in batches, each after the last.* Enough under QEMU; under Hyper-V, whose network brings 7.6 MB a
  second, the card had stopped before the next batch.
- *Asking for less.* The card's lowest rate is 29.97 pictures a second, and `narcClick` reckons in 1920x1080.

**Not yet.** More than 256 small segments that a program on the Windows host leaves unread can still stop a Hyper-V guest's
network for 5 s. PotPlayer must be closed by hand. With two guests that lend the card, the first to end switches "Listen to
this device" on again for both.

## D218. `http-serve` does not wait for one client (STRATEGY.md M9; D103, D104)

**Problem.** `http-serve` served one connection at a time, and its timeout started again with every byte. A client that sent a
byte now and then held the server for ever. A body could be 64 MiB, all in memory, and `Content-Length: +5` or `5 5` passed.

**Decision.**
- **A thread per connection** reads the request and sends the answer, at most `:connections` (16) of them. The caller's
  thread accepts, runs the handler and writes the log, one request after another, so a handler needs no locks of its own and
  its special bindings are the caller's.
- **One deadline per request**, `:timeout` seconds from the connection to the end of the body. A late one is answered 408.
- **`:body-limit`**, 16 MiB, is the caller's to choose. A longer body is refused with 413 before it is read.
- **`Content-Length` is digits only**, and two that differ are refused with 400.

**Alternatives.**
- *The handler in the connection's thread.* Faster for slow handlers, but every handler written so far would have to be made
  safe for several threads.
- *A pool of accepting threads* (D104 allows it). A slow client still holds one of them, so the deadline is needed anyway.

**Not yet.** A handler that never returns still stops the server. No connection is kept for a second request.

## D219. TCP recovers from loss as other systems do (DRIVERS.md 11; D44, D102)

**Problem.** DJOS dropped every segment that did not come in order, and sent a lost one again only when a fixed second had
passed. The window was 64 KiB, and nothing asked again once a peer had closed its own: if the segment that reopened it was
lost, the connection stood still.

**Measured** in a guest that talks to itself over a link made in Lisp, which delays every segment by 20 ms and loses or delays
some (CLC-QEMU `tcp-over-a-lossy-link`), with 600 KB sent:

| Path | Before | Now |
|---|---|---|
| Clean | 1.13 s | 1.00 s |
| 2% lost | 34.7 s | 1.7 s |
| 10% overtaken by later ones | 23.4 s | 2.8 s |
| The segment that opens a closed window lost | fails | 1.5 s |

**Decision.**
- **Early segments are kept**, up to 512 (`+tcp-early-limit+`) and within the window, and taken when the gap closes. Each is
  acknowledged at once, so that the peer sees the duplicates.
- **The timeout is measured** (RFC 6298): the smoothed round trip and its variation, from 200 ms to 16 s, never from a segment
  sent twice.
- **Fast retransmit and NewReno** (RFC 5681, 6582): three duplicates send the missing segment again, and the congestion window
  halves. It starts at 10 segments and replaces the fixed limit of 32.
- **Window scaling** (RFC 7323) by 4, so DJOS offers 262,140 bytes to a peer that scales too.
- **A closed window is probed** with one byte, at the timeout's pace.

**Alternatives.** *SACK* would save a round trip for each further loss in one window. The measurements above do not call for it,
and it needs a scoreboard on both sides.

**Not yet.** SACK, timestamps, TIME-WAIT, delayed acknowledgments.
