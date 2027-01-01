# Validation Record: The OS, Devices, Storage and Loading

Part of the decision log; [DECISIONS.md](../DECISIONS.md) is the index and states the rules. Each entry is one verified implementation step, newest first and dated.

The bootable OS and its console, Hyper-V, the data disk and its drivers, library FASLs and images,
the cold and warm loads, and the synthetic keyboard and mouse.

- A model disk (D241) (2027-01-01).
  - The bytes of Gemma 4 E2B (Q4_K_M, 3.4 GB) and Llama 3.1 8B (Q4_K_S, 4.7 GB), read through the window in QEMU, have the
    checksum of the host's files: Gemma with 16 GB of RAM; Llama with 8 GB, where at most 1877 MiB of it stay in memory, and again with a limit
    so high that the frames ran out first. The VHDX files hold the same bytes by a reader of their own in Python.
  - On Hyper-V one genesis disk, its hash unchanged, started Gemma and, after `make-model-disk.lisp` had replaced the disk, Llama.
    All of Gemma and the first GiB of Llama had the host's checksum. A sector DJOS wrote went to the differencing disk; the model disk's hash stayed.
  - Parsing the header takes 0.02 s (Llama) and 0.08 to 0.16 s (Gemma, 777,000 strings) once the header is in memory; `MOUNT-DISKS` was
    0.15 and 0.29 s in all. Reading all of a model on demand: 90 to 120 MB/s in QEMU and 67 on Hyper-V, checksum included. Of some 590 us
    a fault in QEMU, 120 to 160 are the disk's and 360 the first use of 16 pages of the guest's memory.
  - New tests: DISK `model-disk`; CLC-QEMU `model-disk` (metadata and tensors of every kind, four threads, stores, eviction, the disk's
    end, a sum of floats while pages come in) and `model-disk-swap` (one listener disk and seven boots: three architectures, a checkpoint
    resumed with another model, an unknown architecture, a missing tensor, a damaged header, no disk).
  - By hand: `run-qemu.ps1`, with `-FastBoot` too, `run-qemu.sh`, and a model disk that does not exist.
  - Passed besides: the source rules, CLC-SMOKE, the constants, SYSRAW and disk suites, `memory-regions`, `page-faults`, `mapped-files`,
    `single-level-store`, `sls-listener-checkpoint`, `direct-loader`, `kernel-probes` and all of CLC-SELFHOST. The full suite was still running,
    without a failure, when this was committed.
- COM1 on Hyper-V gets its characters back (D238) (2027-01-01).
  - Since D238 it lost the last of each 16 characters, so `run-hyperv.ps1` took `genesis: initrd of` for a failure and
    turned the VM off when the output paused. D238 had been tried in QEMU only. Now 15 characters go after one look at an empty transmitter.
  - Lost of 600,000 characters a run: 0, 0 and 1; with 15 at LSR bit 5: 6; one by one, before D238: 0 and 0.
  - `test-hyperv-genesis.ps1` and CLC-SMOKE pass.
- A direct loader for QEMU (D239) (2026-12-31).
  - `run-qemu.ps1 -Headless` with a data disk and a store, from starting the script to the prompt of a 372 MB checkpoint, in turns,
    seven of each on a busy machine: 1.88 to 1.99 s with `-FastBoot`, median 1.95; 3.04 to 3.44 s without, median 3.07. From QEMU's
    serial port being there: medians 1.04 and 2.17 s. Each ended with `(quit)`.
  - Test `direct-loader`: a cold boot, a checkpoint of over 512 MB saved and mapped again under the loader, the same one restored
    under OVMF, and a guest without a boot disk, which says so and powers off.
  - By hand: a checkpoint saved under OVMF (relocated, 4.0 s from QEMU's start), one whose kernel is older than the boot disk's, a read-only disk, a USB
    keyboard, 2 to 16 GB, and `run-qemu.sh --fast-boot`. The screen is the same 1280x800. 1 GB is too little for the listener disk under
    either. QEMU under WHPX cannot restart a guest that resets, under either; the run scripts end it (`-no-reboot`).
  - The source rules, `constants`, `direct-loader`, `checkpoint-in-place`, `sls-listener-checkpoint`, `kernel-probes` and
    `runtime-build-fixed-point` passed (490 checks). The full suite's last run was before this loader. `build.lisp` and `release.ps1`
    write and copy the loader's file, but have not been run since.
- A checkpoint mapped where it was read (D238) (2026-12-31).
  - From the EFI entry to the prompt with a 320 MB heap image, 16 GB, 6 CPUs, WHPX: 0.334, 0.334, 0.333 and 0.342 s in four restores;
    7.93 and 7.95 s before. A cold boot took 3.8 s, 6.64 s before. Beside another virtual machine and a video player, that build
    and the final one both take 0.47 to 0.51 s, in turns of three restores.
  - `(checkpoint!)` of 372 MB takes 3.1 to 3.5 s on a store like those of `tools/format-sls.lisp`, with VHDX blocks of 32 MiB. On
    the tests' disks, with blocks of 1 MiB, the first save to each bank takes 9 to 17 s, since QEMU needs some 18 ms to add a block.
  - The boot after `(quit)` right at the prompt takes 0.53 to 0.57 s on a busy machine, as any other; 4.5 to 4.7 s before a proper
    end cleared the note. The boot after a reset at the prompt, which checks the bank first: 0.93 s, 4.4 s when the image was
    checked where it lies.
  - From the start of QEMU to the prompt with the disks of `run-qemu.ps1`, medians of four: 1.73 s, and 2.18 s with the script as
    it was and the same kernel. Then `cache=unsafe` for the boot disk took off another 0.11 s, and no PS/2 controller, without a
    window, 0.22 s (medians of six, on a busy machine). No volume is left dirty or mounted read-only, and `NvVars` is on the boot disk only.
  - Where the time before the kernel goes, headless with 16 GB: QEMU is ready after 0.6 s (0.2 s with 1 GB, 0.4 to 0.5 s with 8 GB; under
    TCG 0.14 s with 1 GB or 8), then OVMF takes 1.2 to 1.3 s. A test kernel that `qboot.rom` starts runs 0.72 s after the launch. The
    kernel given with `-kernel` skips most of OVMF's boot manager and runs 0.16 s earlier, but then the boot disk no longer decides
    what boots, so the run scripts do not do it.
  - Text to COM1: 14 us a character in bursts of 16, 70 us one by one; a line of 80 characters from FORMAT 1.9 ms, 4.5 ms before.
  - By hand, on scratch disks: an LZ checkpoint of the older system (about 5 s), 8 GB instead of 16 (2.0 to 2.5 s), a damaged bank
    (discarded, and the machine restarted), a damaged bank with the note still set (not resumed), and a checkpoint of a restored system.
  - The first full suite found that `initrd-files` had nothing to read after a restore (`sls-listener-checkpoint`); it reads the boot
    volume now. `tcp-connections` got no answer from a web server, and `kernel-lock-contention` measured 1.13 million cycles a
    shootdown over four of them, the limit being a million; both passed alone and in the next full suite.
  - The full suite with `--selfhost` passed (5,864 checks) before the note was cleared at a proper end and the check moved before the
    read. With those, one check of 5,873 failed: `answers` made `sync-store!` fail, which a Hyper-V shutdown no longer calls itself. The
    test makes `store-shutdown!` fail now, which saves the store before it clears the note. The full
    suite with `--selfhost` passes on that final code: 5,873 checks.
  - `run-qemu.sh` was booted to its prompt once with the last options.
  - Not run: Hyper-V, real hardware.
- `XDG_CONFIG_HOME` is `/config` when the host's configuration directory is mounted (D233) (2026-12-30).
  - `host-configuration-directory` boots with such a disk: `getenv` and its SETF, a file found in `/config/` and one only in
    `/data/.config/`, and ASDF starting although the disk has a registry of the host's directories.
  - `asdf-load-system`, `genesis-disk-listener`, `chatbot-memory-disk`, the smoke test, four source rules and
    `image-state-is-declared` pass. The full suite was not run.
- A static busybox on the Linux disk (2026-12-30).
  - `linux-library-files` adds the pinned busybox 1.35.0 as `/bin/busybox`; `linux-library-cages` runs a pipeline with it.
  - The new disk, attached read-only to the listener under QEMU: busybox lists the disk and runs `sh`, both by its path and with
    `/linux` as its root, and `libssl.so.3` still loads. It was not run under Hyper-V.
- Faster scans of float files, and clock reads by several CPUs (D231) (2026-12-29).
  - The real chatbot under QEMU, 23,764 vectors: the searches of one turn take 0.7 s instead of 12.5 s, loading the store's logs
    on the first turn 2 to 5 s (once 9 s) instead of 6.8 s, and adding a record 0.05 s instead of 7.8 s.
  - Two threads that read the CMOS clock at once got each other's fields (month 18), which broke a chat turn. Each register is now
    read under the kernel lock; `threads-smp` has four CPUs read it 1,200 times, and fails without the lock.
  - `chatbot-memory-disk` checks the sums, reads across windows, string literals and UTF-8. CLC, smoke, 18 CLC-QEMU tests on files,
    threads and Quicklisp, and `runtime-build-fixed-point` pass. The full CLC-QEMU suite was not run.
  - Of `vector-db`'s own 151 checks 145 passed in DJOS, run before the clock fix. Deleting a collection, base strings, and two
    tests that also fail with the old code did not.
- The chatbot's memory disk (D229) and `SB-SYS` (D230) (2026-12-29).
  - `make-memory-disk.lisp` packs 5,359 files in 15 s. Windows' chkdsk finds no problems, and 5,320 files read back equal.
  - DISK's `memory-disk` and CLC-QEMU's `chatbot-memory-disk` check the builder, the mount, the directories and `SB-SYS`.
  - The real chatbot, loaded in DJOS under QEMU, finds its stores and personas on `/memory/`. A query by a stored embedding gives the
    host's four ids and distances for `V_Memory` (13,142 vectors, 13.6 s) and `V_Diary` (152, 0.2 s), without the network.
  - Under Hyper-V the disk was attached, mounted, listed and written to; no query was run there.
  - The store adds a collection in DJOS but cannot delete one: `store-delete-collection` needs UIOP's `run-program`.
  - `uiop:subdirectories` also returned files on DJOS; two more UIOP patches mend it.
  - `m8-exit` failed because the SBCL computing its host results died with `GC invariant lost, file "win32-os.c", line 752`.
    `call-with-host-stack` changes SBCL's thread stack size, and SBCL reuses a finished thread's memory without comparing
    sizes, so a page 1 GiB past a 2 MiB thread was protected. An init file that had run threads set it off. Finished threads'
    memory is now freed first (test `host-stack-after-finished-threads`).
  - The host suites, 18 affected CLC-QEMU tests and CLC-SELFHOST's `disk-fixed-point` and `runtime-build-fixed-point` pass; the
    whole CLC-QEMU suite was not run.
- TCP timeouts have a condition, and the USOCKET port its `timeout-error` (2026-12-28).
  - Dexador 0.9.16 did not compile, for want of `usocket:timeout-error`. After most errors on a kept connection it sends the
    request again, but not after a timeout, so the name alone would not do: `tcp-read`, `tcp-write` and `tcp-connect`
    signal `tcp-timeout` when the peer keeps them waiting, and `usocket:timeout-error` is that type.
  - `tcp-timeouts`: a slow read, a write to a closed window and an unanswered connect are timeouts; a reset is not.
  - On an empty data disk that Dexador is quickloaded, fetches a page over HTTP and tells `tcp-timeout` from another error.
- The console's 10x20 font (D225, 2026-12-27): 128 by 40 cells at 1280x800, the runlight in the last one.
  - The whole default run passes under WHPX: the host suites and CLC-QEMU (3,027 checks). `genesis-disk-listener` checks the
    grid, `graphics-bochs` the runlight's pixels, `console-unicode` glyphs bit for bit, DISK's `font-files` both font files.
  - A first `console.font` of 4.4 MB made `genesis-disk-image` run out of heap: its 2 GiB guest opens an 89 MB image with little
    to spare. Unifont's glyphs are now stored unpadded (2.0 MB); all 57,021 were compared and draw the same.
  - The runlight fills a cell exactly, so its S could read as text on a screendump; `screen-cells` leaves that cell out.
  - 200 lines of 90 characters took 2.7 s to print, against 2.4 s before; the time to the first prompt did not change.
  - CLC-SELFHOST's three fixed points hold (189 checks), and CLC-ANSI passes: 19,776 tests, 0 failed.
  - The elevated Hyper-V scripts pass: genesis 22 checks, network 29, PCID 11 (this host offers no PCID, so that path is
    skipped). Two first failed on the listener's colors (D224), which stood where they expected the start of a line.
  - `test-hyperv-genesis.ps1` typed on COM1 without waiting for echoes and lost the second character in 3 of 5 runs; it now
    types as `test-hyperv-network.ps1` does (3 of 3).
- Brighter listener colors (D224, 2026-12-27): green input is now bright (92) and output bright cyan (96).  `debugger-colors`
  then showed that the grid took a bright color for bold and brightened a program's own red; it keeps the two apart now.
- The listener's colors (D224, 2026-12-27): a yellow prompt, green input, magenta output.
  - CLC-QEMU `debugger-colors` compares the sequences on COM1 and the colors of pixels on screendumps, and sees none once
    `*debugger-colors*` and `*listener-colors*` are NIL.
  - The 29 tests that type at a listener pass under WHPX (853 checks), as do CLC-SMOKE and the host suites.
  - `build.lisp` rebuilt the disks; they were not booted.  Not run: the rest of CLC-QEMU and CLC-SELFHOST, CLC-ANSI and the
    elevated Hyper-V scripts, two of which now look for `CL-USER> ` without the newline.
- Seven faults that review turned up are fixed (2026-12-27), each first shown on the unfixed runtime.  New CLC-QEMU test
  `answers`; `lfs-volume` checks the mounts.
  - `epoll` called pipes always ready and terminal input never; it now reports what `poll` does.  An edge-triggered entry
    missed data that replaced as much data already read, eventfds included; arrivals are counted now (`fd-arrivals`).
  - `DbgPrint` ignored precisions, and `.*` shifted the later arguments.  A negative `*` width asked for four billion
    spaces, which stopped the guest; it now justifies to the left.
  - `disks` showed only FAT32 volumes as mounted, and `mount-disks` could mount a second volume at `/data/`.
  - A store that could not be written kept the end of the listener and a Hyper-V shutdown from unmounting and powering off.
  - A program killed while it waited for another's window thread (`w-ask`) waited on; `IStream::Seek` refused to go
    backwards; `stat` in a CFFI library's process found devices that `open` refuses.
  - Host suites, CLC-SMOKE and 50 affected tests pass.  Not run: the rest of CLC-QEMU, CLC-SELFHOST, CLC-ANSI and the
    elevated Hyper-V scripts (`answers` calls the shutdown's function under QEMU).
- A review of the runtime for reuse, simplicity and wasted work (2026-12-27), 124 lines net, no intended change of
  behaviour.  Private copies of `bytes.lisp`'s functions, `%word` and `int32` are gone, and `%user-leaf` and
  `%user-query` walk page tables through `%table-entry`.  Written once now: `boot-step`, `volume-mounted?`,
  `mount-directory`, `add-mount`, `register-task`, `unregister-thread`, `w-program-ended?`, `w-pump-idle`,
  `w-module-containing`, `tt-component`, `w-store-hglobal`.  Frames, pipes and TLS buffers are copied in blocks, and the
  TCP and UDP checksums sum in place (not timed).  `sha256.lisp` must do without `bytes.lisp`: the host loads it alone.
  All host, CLC-QEMU and CLC-SELFHOST suites pass, 5,453 checks.  Not run: CLC-ANSI and the elevated Hyper-V scripts,
  though NetVSC, StorVSC and the Hyper-V shutdown changed.
- Win32's numbers have Windows' names (2026-12-26): 85 constants, `+w-lvs-ownerdata+`, `+w-stg-e-access-denied+`,
  `+w-status-cancelled+`, `+w-wm-timer+` and so on, for the styles of windows and controls, the results of structured
  storage, asynchronous I/O and certificates, VARIANT type flags and the commonest messages, used 241 times in 29 files.  Each
  family is defined in the first file that needs it.  With the constants replaced by their values the 1,620 forms of those
  files are what they were, and the runtime's 183 units compile to the same bytes with names and with numbers.  CASE keys,
  tables of codes and most numbers used once keep their digits.  28 tests, nearly all of Win32 programs, and CLC-SMOKE
  pass.
- Duplicates, pointless wrappers and dead code are gone (2026-12-26), 280 lines net.  In the runtime: the parameters of `~F`,
  `~E` and `~G` are read in one place (`format-float`), a changed FAT entry is written by `vol-patch-dirent` alone,
  KeSetTimer and KeSetTimerEx share `nt-arm-timer`, calls into ring 3 with any number of arguments go through
  `w-call-words`, and the list and tree views share `w-call-with-custom-drawing` and `w-ask-display-info`.  The helpers of
  DEFCLASS's, DEFMETHOD's and DEFINE-METHOD-COMBINATION's expanders are defined once, for the host and the target
  (`eval-when` with all three situations), so the exception in `runtime-functions-defined-once` for one of them is gone.  In
  the tests: one loader of portable runtime files (`load-runtime-files`), one fetcher of pinned files (`fetch-pinned-file`,
  which now downloads beside the file and moves it in place), one Go build.  Host suites, the ANSI suite and 28 affected tests
  pass.
- Errors that work went on after are told of (2026-12-26).  New macro `reporting-errors` (macros.lisp): BODY's values, or NIL
  after an error, which `report-failure` tells of once a boot for its site and type.  It replaces `ignore-errors` where nobody
  else would hear of the error: reading a file's date and listing a volume (process-files.lisp), closing what a process left
  open, the mouse and its hooks, the last bytes of a TCP stream being closed, compound files, and the clock FAT stamps
  entries with (2026-01-01 when it cannot be read, as before).  Guards around code that cannot signal are gone.  Test
  `hidden-errors-are-reported` breaks a mount and a mouse hook on purpose.  Host suite CLC (1,678 checks), corpora and 13
  QEMU tests of storage, network, mouse and Win32 pass; no other failure is reported in their logs.
- A changed file is stored by the blocks that change, and the debugger talks on `*debug-io*` (D220, D221, 2026-12-26).
  - `binary-file-ranges`: one character overwritten in a file of 100,000 on FAT32 writes 6 sectors, not 207.
  - `changed-file-crashes` cuts the power in the middle of every write of six changes on FAT32: 75 runs, each leaving the old
    file or the new one. The same test on a version that writes in place finds a mixture in three of the six.
  - `lfs-changed-files` and `ntfs-changed-files` make 500 and 300 random edits on the host: contents, CRCs and free space are
    right after each. One byte changed on LFS writes three blocks. `lfs-crash-consistency` has such a change too.
  - `lfs-volume` and `ntfs-volume` change bytes inside a file on the target.
  - `debugger-with-redirected-streams` fails on the code before. A `quickload` with `:silent t` of a system that fails to load
    shows the debugger. The `stepper` test and a form of the corpora scripted the stepper through
    `*standard-input*`; they bind `*debug-io*` now.
  - `corpora` and `runtime-build-fixed-point` pass, and CLC-WINDOWS: `chkdsk` finds nothing wrong on the NTFS volumes that the
    host and the target changed. Nothing has checked a FAT32 volume with `chkdsk` after a crash. Not run: Hyper-V.
- TECHNICAL-DEBT.md 14-19 and 21-23: certificates, clocks, closed streams, HTTP, TCP and appends (D218, D219, 2026-12-26).
  - `certificate-constraints` makes chains with OpenSSL and compares its verdicts with `certificate-chain`'s. Before, five
    chains that OpenSSL refuses were `:ok`.
  - `image-save-and-boot` compares `realtime-ns` with the RTC in the restored system, which was 33.6 s slow after 25 s of
    uptime. The host test `image-state-is-declared` finds a variable that nobody declared.
  - `tcp-over-a-lossy-link`: 600 KB over 20 ms each way, before and after: 1.13 and 1.00 s clean, 34.7 and 1.7 s with 2% lost,
    23.4 and 2.8 s with 10% overtaken. With the segment that opens a closed window lost it failed; now 1.5 s.
  - `binary-file-ranges`: two appends to a 1 MiB FAT file read 2,050 sectors and write 6, where they wrote 4,236. On a
    100,000-character file a store writes 201 sectors, an append 2 and an overwrite 207.
  - `sls-listener-checkpoint` failed with the new default of 2,048 MiB, since it needs memory above 4 GiB; it asks for 16,384.
  - The full suite with `--selfhost` and `--ansi` under WHPX (5,410 checks) had
    four failing tests: `image-state-is-declared`, for want of an entry for `*system-calls*`, and `disk-fixed-point`,
    `genesis-disk-fixed-point` and `quicklisp-genesis-disk`, whose guests had too little memory. All four passed after that.
    Not run: CLC-WINDOWS and Hyper-V.
- The debugger's text is colored by ANSI escape sequences, which the framebuffer console now shows (D216, 2026-12-26).
  - CLC-QEMU `debugger-colors` compares the sequences on COM1, the colors of pixels on screendumps, also after scrolling back,
    what the grid makes of sequences it does not use, and the debugger's lines with colors and without, which are the same.
  - `genesis-disk-listener` found a mistake: `ESC [ 1;32 m > `, the selected frame's mark, passed for a prompt, so the harness
    typed a line too early, as a script on `run-hyperv.ps1` would have. The color now ends before the space.
  - `run-qemu.ps1 -Headless`, started in a console of its own: the console's mode goes from 3 to 7 once QEMU runs.
  - Passed: `genesis-disk-listener`, `debugger-commands`, `debugger-restarts`, `stepper`, `stepper-from-debugger`, `inspector`,
    `console-scrollback`, `image-save-and-boot`, `clc-smoke`, `ir-verifies-runtime`, `runtime-functions-defined-once`,
    `runtime-constants-before-use` and `runtime-build-fixed-point`; and, before that correction, `console-unicode`,
    `genesis-disk-console`, `console-held-at-start`, `console-under-windows`, `interactive-shell`, `shell-scripts`,
    `busybox-on-volumes` and `graphics-bochs`. The rest of CLC-QEMU and Hyper-V were not run.
- The listener prints the time since EFI entry before the first prompt of each boot (D138, 2026-12-26).
  - The entry's stamp is D138's, which the kernel takes in its first instructions; `*first-prompt-shown*` is boot state, so an
    image or a restored checkpoint reports once, for its own boot. `boot-timings` converts with the same `boot-elapsed`.
  - Under QEMU with six test processes side by side: 6.7-8.4 s for the listener disk's cold boot, 3.2-4.3 s for an image,
    10.9-14.2 s for cold boots of the checkpoint and Quicklisp tests, and 6.7 s to 23.5 s for a restored checkpoint, by its size.
  - CLC-QEMU `genesis-disk-listener`, `genesis-disk-image` and `sls-listener-checkpoint` check the line; these,
    `genesis-disk-console`, `image-save-and-boot`, `image-disk-on-target`, `quicklisp-genesis-disk`, `debugger-commands` and
    `clc-smoke`, CLC `ir-verifies-runtime`, `runtime-functions-defined-once`, `runtime-constants-before-use` and
    `every-test-has-a-suite`, and CLC-SELFHOST `runtime-build-fixed-point` pass. The rest and Hyper-V were not run.
- The debugger's table of code names is made in a tenth of the time (D115, 2026-12-26).
  - Old and new `code-names`, both compiled, in one boot of the listener under QEMU, three runs each with 11,052 entries:
    1,796-1,806 ms, of which `remove-duplicates` took 1,592-1,636 ms, against 159-166 ms. The tables are `equalp`. The first
    backtrace after a boot took 503 ms, with other guests running, against 1,533 ms before.
  - CLC-QEMU `debugger-commands`, `debugger-restarts`, `stepper`, `stepper-from-debugger`, `inspector` and `clc-smoke`, CLC
    `ir-verifies-runtime`, `runtime-functions-defined-once` and `compiler-source-is-portable`, and CLC-SELFHOST
    `runtime-build-fixed-point` pass. The other suites were not run.
- One `executable-kernel` for the target's saves and the host's image disks (D100, D215, 2026-12-26).
  - On the listener disk's kernel its output equals that of both functions it replaces, byte for byte, for images of 1, 511,
    512, 513, 4096, 70,001 and 5,000,000 bytes. New host test `executable-images` (12 checks) states the header fields.
  - All host suites and `clc-smoke` pass, and CLC-QEMU `image-disk-on-target`, `image-save-and-boot`, `m8-exit`,
    `genesis-disk-image`, `fat32-volume`, `nt-driver-entry`, `win32-forwarded-exports`, `elf-mapping-runs` and `cffi-cages`;
    CLC-SELFHOST `runtime-build-fixed-point` passes. The rest of CLC-QEMU and the Hyper-V tests were not run.
- Segments and errors shared by the ELF and PE readers, and one reader of ELF files (D215, 2026-12-26).
  - New host test `elf-headers-and-segments` (25 checks), the first of ELF parsing; the four host tests of D214 pass with only
    the condition's name changed. CLC-QEMU `elf-mapping-runs` now also runs a program that is cut short, whose error names it.
  - All host suites and `clc-smoke` pass, as do 23 CLC-QEMU tests of the loaders: Linux programs (static, dynamic, glibc,
    BusyBox, Go), cages and library processes, NT drivers, and Win32 programs and libraries. CLC-SELFHOST
    `runtime-build-fixed-point` passes. The rest of CLC-QEMU and the Hyper-V tests were not run.
- One reader of PE files under the loaders of NT drivers and Win32 programs (D214, 2026-12-25).
  - On the old loaders, `nt-driver-entry` loaded a driver whose relocations were stripped, and `win32-forwarded-exports` (new)
    ran a program whose DLL had a damaged relocation block and refused DLLs without a table. On the new ones both pass:
    a program calls exports forwarded by name, by ordinal, through a second forwarder and to KERNEL32, imported, by
    `GetProcAddress` and from Lisp by CFFI; circles and absent targets are no exports.
  - New host tests `pe-relocations`, `pe-exports`, `pe-imports`, `pe-headers-and-sections`.
  - The refusals left one frame in use: a refused program stayed among those that map KUSER_SHARED_DATA, whose frame and clock
    thread then never went. `w-start` now lets go of it.
  - The whole suite passes with `--selfhost`.
- The run scripts run `chkdsk` on every dirty disk before DJOS starts (D197, 2026-12-25).
  - `run-qemu.ps1` with the boot image, the data disk and the Linux disk marked dirty, and `run-hyperv.ps1` with the data disk
    and the Linux disk marked: each was repaired, `/data/` was mounted read-write, and `(quit)` unmounted everything.
  - `repair-data-disk.ps1` on copies: a raw image with a cluster chain that no file owned got it back as a file. Clean disks were
    only read, an image open in another program was left alone, a missing one was a warning. The four real disks, all clean,
    take about 1.3 s. Without administrator rights it warns, and still tells whether a raw image is dirty.
- The capture card's screen in DJOS, for the chatbot's `narcPeek`, on QEMU and Hyper-V (D213, 2026-12-25).
  - The chatbot's tools, called in the listener with the chatbot loaded from a copy of the data disk and both devices lent
    (`-LendUsb`): `narcPeek` twice and `bossPeek` once, a whole JPEG each time (285 KB and 170 KB). Under QEMU 3.1-3.6 s, under
    Hyper-V 2.6-2.7 s. No device stayed attached, and Windows listened to the card again after the launcher ended.
  - With the card in use on Windows `narcPeek` fails with a message that says so, the prompt goes on, and the next call works
    once the card is free. At first that error halted the machine: see `fboundp` under D115. CLC-QEMU `debugger-commands` now
    checks that naming the frames adds no symbol; before, it added 18,148 to a fresh listener's 19,539 each time.
  - 8 GiB are too little to compile the chatbot's libraries (`heap-exhausted` in cl-unicode), so `go-hyperv.ps1` now gives
    20 GiB, as `go-qemu.ps1` does; the Hyper-V run above had that and an empty FASL cache. The `go-` scripts themselves were
    not run: they use the real data disk.
  - `camera-snapshot` alone under Hyper-V: 1.7-1.8 s with the card attached, 2.5 s borrowed; before the NetVSC change 6-18 s, or no
    picture. From Windows a prototype had good pictures from 0.6 s on.
  - CLC-QEMU `usbip-capture-card` (7/7): the host thread plays a card that answers only while 450 more transfers are asked for;
    all 1536 left over are taken back. `usbip-client` (18/18) attaches two devices from the setting.
  - The chatbot's suite passes under SBCL (2606 checks). There the real tool ran PowerShell with a stand-in for PotPlayer's
    script; PotPlayer itself was closed.
  - `test-hyperv-network.ps1` 29/29, after two expectations older than the boot volume (D98) were corrected. `usbip-camera`,
    `ir-verifies-runtime`, `genesis-disk-listener`, `debugger-restarts`, `stepper`, `stepper-from-debugger`, `inspector`,
    `lexical-environments`, `corpora`, `runtime-build-fixed-point` (139/139) and smoke pass. The full suite was not run.
- The camera's errors have types, and its transfers clean up after themselves (D212, 2026-12-25).
  - CLC-QEMU `usbip-camera` (12/12) now also has the camera stop in the middle of a stream: `camera-stopped`, and the seven
    transfers it left unanswered, no others, are taken back; the stream is stopped and the camera stays attached. A width of 0 is
    a `type-error`, and each error's text is checked.
  - The real Facecam MK.2, twice under QEMU (3.2-3.3 s) and twice under Hyper-V (2.8-2.9 s): whole JPEGs as before. 800x600 is a
    `camera-size-unsupported` that lists the five sizes it has. Windows had the camera back each time.
  - `usbip-client`, `genesis-disk-listener`, `ir-verifies-runtime`, `runtime-build-fixed-point` (139/139) and smoke pass. The full
    suite was not run.
- A picture from the PC's camera, on QEMU and Hyper-V (D212, 2026-12-25).
  - CLC-QEMU `usbip-camera` (6/6): the host thread of `usbip-client` plays a camera. The stream begins in the middle of a
    picture, then has one with an error; the third, which spans two transfers and is padded, is the one returned. The setting with
    16384-byte packets is not chosen, the stream is stopped, a borrowed camera is given back and an attached one stays, and a
    size the camera lacks is an error that names those it has.
  - The real Facecam MK.2, 1280x720: whole JPEGs of 117-126 KB in 2.6-3.3 s, borrowed and given back under both, and attached
    under QEMU.
  - From Windows with a prototype of the driver: 6144- and 9216-byte packets gave whole pictures; with 12288, 15360 and 33792
    every packet came back as full and zero, without an error. The mean brightness fell from 90 to 64 in the first 1.5 s, then held.
  - The chatbot's `bossPeek`, called in the listener with the chatbot loaded from a copy of the data disk: a JPEG each time,
    twice under QEMU (3.4 s) and twice under Hyper-V (2.9 s), the camera back on Windows after each. Its suite passes under SBCL
    (2595 checks), with the `ffmpeg` command unchanged.
  - `usbip-client`, `usb-keyboard`, `network-threads`, `tcp-connections`, `genesis-disk-listener`, `ir-verifies-runtime`,
    `runtime-build-fixed-point` (139/139) and smoke pass. The full suite was not run.
- The PC's camera in DJOS over USB/IP, from both launchers (D211, 2026-12-25).
  - CLC-QEMU `usbip-client` (17/17): a host thread plays usbipd. The list, QEMU's setting, attaching and detaching, a control
    stall, an isochronous transfer, two bulk answers out of order, 100000 bytes out, a silent endpoint cancelled, and an
    answer that breaks off, after which the device is gone and no lock is held.
  - The real Elgato Facecam MK.2 through usbipd-win 5.3.0, `run-qemu.ps1 -Facecam` and `run-hyperv.ps1 -Facecam`: named in
    `(usb-devices)`, back on Windows after `(quit)`. Under QEMU also its HID report descriptor, 32 isochronous packets
    (empty: no stream was started) and a cancelled interrupt transfer.
  - A control transfer takes 51 ms from QEMU, 50 ms from Hyper-V and 52 ms from Windows itself: the camera or usbipd, not DJOS.
  - A VM turned off without `(quit)` left the camera attached: the launcher looked at the VM's state while it was still
    stopping. It now waits; two cut-offs gave the camera back.
- A broken connection's error is heard outside the network's locks, and `close` with `:abort` sends nothing (D210, 2026-12-25).
  - The hang was found in the memory of a chatbot's guest, read from the host: the listener's thread owned a connection's
    mutex and waited for it, in Dexador's handler for "reset by the peer", on top of the `tcp-write` that signalled it.
  - CLC-QEMU `tcp-reset-while-kept` (9/9): a kept connection gets a RST segment. A write, a read, a write waiting for the
    window and a refused connect are heard with neither lock held; the handler closes the stream with `:abort`, opens another
    and is answered. An aborted `close` sends 1 sequence number, the FIN, and a plain one 16. Before the change
    one or both locks were held in all four cases, and the handler's close was refused.
  - `tls-reset-while-kept` (6/6): the same through the `cl+ssl` client and Alpine's OpenSSL, against `s_server` on the host.
    It fails before D210, and before D209 it hangs where the chatbot did. With only the client's `close` undone, the abort
    signals the reset again.
  - `ctrl-c-listener` (9/9) also types an error at Ctrl-C's prompt inside a computation that handles errors: the debugger goes
    to level 2 and back, and the computation continues. With the handlers left in place, the debugger ends.
  - `ir-verifies-runtime` had been passing with 1 MB of SBCL's 63 MB for symbols to spare, and this change's 697 labels (on
    446,440) used it up. It now compiles the single unit before `split-runtime`, not after: the peak was both units' labels.
  - 47 affected CLC-QEMU tests passed under WHPX: the network, HTTP, Win32 sockets and TLS; threads, interrupts and
    checkpoint locks; library cages; FAT32, LFS and NTFS; the debugger; ASDF and Quicklisp, whose overrides changed; images.
    So did smoke, `ir-verifies-runtime` (64/64) and `runtime-build-fixed-point` (137/137). The full suite was not run, nor
    anything on Hyper-V, nor Dexador itself against a server that resets it.
- A checkpoint the save accepts can be restored (D207, 2026-12-25).
  - A checkpoint of 1,082,181,395 bytes, 791 MiB of it vectors, was refused with 16 GiB, where 2.5U is 775 MiB. A copy of it
    resumed with 20 GiB. It carries its own kernel, so the change does not help it with 16 GiB.
  - CLC-QEMU `checkpoint-full-heap` (9/9), 6 GiB: a heap at 2.75U is saved, restored intact, churned and verified; one over
    3U is refused by the save, and the previous checkpoint still resumes. With 4 GiB the heap lies below 4 GiB and U fell
    to 27 MiB on the restore, which was refused. The full suite passed.
- The heap a checkpoint returns to (D206, 2026-12-24).
  - CLC-QEMU `sls-listener-checkpoint` (82/82) also compares the heap's size on cold and restored boots of one machine: equal,
    10,401,873,920 bytes with 16 GiB and 10,804,527,104 with 1.5 GiB of it below 4 GiB. `image-save-and-boot`,
    `checkpoint-locks` and smoke passed, and the full suite with D204-D206 in it.
  - The chatbot answered, was saved (687,559,187 bytes) and answered twice after the restore, its first HTTPS call after
    one retry. No image near the limit has been restored by the new kernel yet.
- Threads and TCP connections across an image (D205, 2026-12-24).
  - CLC-QEMU `checkpoint-locks` (8/8): a thread holds the network's lock and another mutex when the listener is saved.
    Before the change a new thread with its id made it look alive after the restore, and both stayed locked; now both
    can be taken, the old connection fails at once and closes, and a new one opens.
  - Smoke and the thread, image, checkpoint and network tests passed; the full suite was not run.
- Large checkpoints above 4 GiB (D204, 2026-12-24).
  - CLC-QEMU `sls-listener-checkpoint` (70/70) resumes its 778 MB checkpoint also with 1.5 GiB of RAM below 4 GiB. Before
    the change that boot halted with `insufficient contiguous RAM for DMA pool and Lisp arena`, as a listener with
    the chatbot loaded had (1.08 GB, QEMU's usual 2 GiB). Asking EFI only for the highest pages did not cure it.
  - The same disk also resumed with 1 and 2 GiB below 4 GiB. A guest with 3.5 GiB, all of it below, stages the image there
    and stops at `generation 3 has no room for the image`, as before the change. Smoke passed; the full suite was not run.
- A program's windows hear when another of them becomes active (D201, 2026-12-24).
  - CLC-QEMU `win32-activation` (5/5): activate.c prints Windows 11's lines, for SetActiveWindow, SetFocus, BringWindowToTop,
    SetWindowPos, showing, hiding, destroying, an owned window, a modal dialog and a window that refuses. The clicks, inside a
    window and on a caption, were not recorded on Windows; WA_CLICKACTIVE is from its documentation.
  - A click on a caption first hung the program: the request was queued under the lock of the queue it goes to.
- Programs hear when they get and lose the keyboard (D200, 2026-12-24).
  - CLC-QEMU `win32-keyboard` (53/53): two copies of `keys.c` list what their windows and a subclassed edit control heard, with
    GetFocus's answer each time, as Scroll Lock, Alt+Tab and clicks moved the keyboard. The expected order is from Windows'
    documentation; it was not compared with Windows.
  - The 20 other GUI tests, `win32-library`, `console-under-windows`, `genesis-disk-listener` and smoke pass; attach.c and
    raise.c, whose lines are Windows 11's, among them. The full suite, with LAP's and the self-hosting tests, passes with D201
    and the fix of inline calls (validation-clc.md).
  - On the listener disk the caret of an edit control goes when the listener gets the keyboard, and comes back with it.
- The console's text is the desktop under the windows (D199, 2026-12-24).
  - CLC-QEMU `console-under-windows` (7/7), by screendumps of the listener disk: 60 lines scroll by under a window whose pixels do
    not change, and show beside it; every line is whole once it is closed; Page Up works after that.
  - `genesis-disk-console`, `genesis-disk-listener`, `console-scrollback`, `console-unicode`, `graphics-bochs`,
    `image-save-and-boot`, `win32-keyboard`, 10 other GUI tests and smoke pass. The full suite was not run.
  - 2000 lines at the listener, which COM1 gets too: 14.3 s through the canvas, 14.8 s straight to the framebuffer.
  - Not tried: Hyper-V.
- The keyboards type at Win32 windows (D198, 2026-12-24).
  - CLC-QEMU `win32-keyboard` (51/51): two copies of `keys.c` typed at on QEMU's PS/2 keyboard, through its monitor: keys,
    characters, accelerators, an edit control, both layouts, Alt+F4, and the keyboard moved by Scroll Lock, Alt+Tab and clicks.
    The expected lines are from Windows' documentation; `keys.exe` was not run on Windows.
  - The other 20 GUI tests of clc-programs-win32.lisp, `genesis-disk-listener`, `genesis-disk-console`, `usb-keyboard`,
    `console-scrollback`, `console-unicode`, the Ctrl-C tests, `debugger-restarts` and smoke pass. The full suite was not run.
  - On the listener disk a program from Microsoft's compiler took digits in its edit control, in the foreground and in the
    background, and the listener took what was typed between and after.
  - Not tried: a USB or a Hyper-V keyboard at a window (they share the decoder), and a hand on a real one.
- The listener's init file, and a boot that ends with the chatbot listening (D197, 2026-12-24).
  - CLC-QEMU `listener-init-file` (5/5): a good init file, and one whose error leaves the listener and what it had done.
    `genesis-disk-listener` 83/83. Smoke passed; the full suite was not run.
  - On copies of a data disk whose `.djosrc` loads `chatbot` and a persona, under WHPX: 14 minutes with an empty FASL
    cache, 41 to 46 s after launch with a full one (7 of 7 boots, one without a network), and a chat message answered.
    `go-qemu.ps1` on the real disks: 53 and 35 s.
  - Before, a checkpoint on the store disk resumed on every boot, with an older runtime and no chatbot.
  - A guest killed while compiling left `/data/` read-only, and the next boot compiled everything again into memory.
    `repair-data-disk.ps1` repaired that disk with chkdsk, and the boot after it compiled only what was missing.
  - Not tried: `run-hyperv.ps1` with the init file.
- Owned windows destroyed with their owner (D195, 2026-12-24).
  - CLC-QEMU `win32-owned-windows`: `owned.c` prints the messages each window hears, what is left and the focus when
    windows with owned windows, theirs and children are destroyed, by DestroyWindow, WM_CLOSE or from another's WM_DESTROY,
    with a modal dialog and another thread's window among them. Every line is Windows 11's.
  - `user-memory-steps` takes the best of 64 rounds for its shortest operation, not 8, its limit still 10%: 1% in 13 of 13
    runs, 8 of them two at once; before, 2 of 44 runs were at 10% or more.
  - Smoke and the 21 related Win32 tests passed; the full suite was not run.
- Windows raised when activated, and combo boxes' lists over all windows (D194, 2026-12-24).
  - CLC-QEMU `win32-raised-windows-and-lists`: `raise.c` prints the order of its windows, the focus and the paints after
    SetFocus, SetActiveWindow, BringWindowToTop, SetForegroundWindow, SetWindowPos and ShowWindow, with an owned and a disabled
    window among them, and a combo box's messages, state and paints as its list comes and goes. Every line is Windows
    11's. Then a click raises a window below another, and one picks a row of a list that hangs over the desktop.
  - `attach.c` failed at first: with SetFocus raising, the topmost window no longer tells which thread was in the
    foreground, so that is recorded now (`w-foreground`).
  - Smoke and the 20 related Win32 tests passed. Two full runs with CLC-SELFHOST, 4,227 checks each, had a different
    failure each, neither from this change: `user-memory-steps` measured 10% where it wants less (main does so too, 1
    run in 24), and `genesis-disk-listener` typed on the PS/2 keyboard faster than QEMU passes keys on, so that a Return
    came in the middle of the next line on COM1. `listener-session` now types at QEMU's pace: 12 of 12 runs under
    load, 11 of 12 before.
- `AttachThreadInput`, and only what is new painted (D193, 2026-12-24).
  - CLC-QEMU `win32-paints-and-attached-input`: `paints.c` reports each WM_PAINT and its rectangle as windows are shown,
    covered, moved, sized, renamed, disabled and destroyed, and reads pixels drawn while covered; `attach.c` the
    focus, capture and keys of two threads apart, attached either way, attached twice and parted. Every line is
    Windows 11's.
  - Also new: `ValidateRect`, `GetKeyboardState`, `SetKeyboardState`; SetFocus on another thread's window fails with
    error 5.
  - Still different: the entry below's messages from WM_USER up, and what D194 did.
  - The full suite with CLC-SELFHOST passed, 4,220 checks.
- A message queue for each thread, and the other differences from Windows the two entries below name (2026-12-24).
  - A `w-gui` is now a thread's (`w-thread/gui`): its queue, timers, focus, capture and keys; the program's first
    (`w-gui/main`) holds what threads share (window classes, procedure handles, the pointer) and one handle table serves
    all. `w-send` and `w-send-control` have the thread that made the window run its procedure (`w-ask`), so a thread that
    does not look for messages makes a sender from another wait, as on Windows.
  - Only the thread that made a window destroys it (error 5) or gives it the capture. A thread's windows go when it
    ends, without WM_DESTROY. New: `PostThreadMessage`, `GetWindowThreadProcessId`, `InSendMessage`, `GetCapture`,
    `SetRect`; ShowWindow sends WM_SHOWWINDOW and EnableWindow WM_ENABLE.
  - EM_GETSEL, EM_GETLINE, LB_GETITEMRECT and others with addresses in them, and WM_COPYDATA, are carried to another
    program's window and its answers back (`w-carried-memory`); EM_GETSEL stores its two results.
  - A single-line edit made with a text sends EN_UPDATE and EN_CHANGE, in a dialog before WM_INITDIALOG.
  - `process-wait` removes a Win32 program's windows itself, so none is left when it returns.
  - CLC-QEMU `win32-message-wait` also runs `queues.c`; every line of it and of the longer `othertext.c` is the one
    Windows 11 printed, and 20 programs that end with a window open leave none.
  - Still different: `AttachThreadInput` is missing; messages from WM_USER up that carry addresses (list and tree views')
    are answered in the sender for another program's control, where Windows would misread them; DJOS paints a window
    again when others change, where Windows keeps its pixels.
  - The full suite with CLC-SELFHOST passed, 4,216 checks.
- Text messages between programs, control IDs that change, and EN_UPDATE (2026-12-24).
  - SendMessage of a text message (WM_SETTEXT, WM_GETTEXT, LB_ADDSTRING and the like) to another program's window or
    control runs its procedure in that program, the text carried between the two memories (`w-send-carried`). A
    subclassed control of another program was called in the sender before.
  - SetWindowText and GetWindowText of another program's window still go around its procedure: Windows 11 does the same.
    Of an edit control they see a name of its own (`w-control/name`), the text it was made with, not what is in it.
  - `SetWindowLongPtr(GWLP_ID)` changes a control's ID. An edit control sends EN_UPDATE before EN_CHANGE, and both when
    a program changes its text, except WM_SETTEXT to a multi-line one.
  - Not done: the EN_UPDATE and EN_CHANGE that Windows sends while an edit is created with a text; messages with other
    addresses in them (EM_GETSEL, LB_GETITEMRECT) to another program's control skip its subclass.
    A program that ends without destroying its windows may leave them listed for a moment after `process-wait` returns:
    its Lisp thread removes them.
  - CLC-QEMU `win32-message-wait` also runs `othertext.c`, whose every line is the one Windows 11 printed.
- `MsgWaitForMultipleObjects`, its Ex form, `GetQueueStatus` and `WaitMessage` (2026-12-24).
  - A message ends the wait only if it came since the program last looked at its queue (PeekMessage, GetMessage or
    GetQueueStatus), as on Windows; MWMO_INPUTAVAILABLE counts the others too. `w-gui/seen` holds what was queued at
    the last look (`w-look`), so whatever queues a message need not mark it; `w-queued` gives each its QS_ bits.
  - `w-wait-for` takes the queue as one more object, after the handles: it comes before them, and MWMO_WAITALL waits for
    it too. The wait looks at the queue every 10 ms at most, as GetMessage does.
  - Differences: a program has one queue, which any of its threads waits for (Windows has one a thread); a posted input or
    timer message counts as both posted and input or timer.
  - CLC-QEMU `win32-message-wait` runs `msgwait.c`, whose every line is the one Windows 11 printed, then ends waits by a
    key, a click and another program's SendMessage.
- Window text goes through window procedures, and clipboard text is UTF-8 (2026-12-24), the two gaps the narrow text
  entry below left.
  - `SetWindowText`, `GetWindowText`, `GetWindowTextLength`, the dialog items' text and numbers, and SendMessage send
    WM_SETTEXT, WM_GETTEXT and WM_GETTEXTLENGTH to the window's procedure, a control's subclass or a DLGPROC;
    `DefWindowProc` and `DefDlgProc` do the work (`w-default-text`). A dialog made by an A function is narrow
    (`w-dialog/wide`). Another program's window is still read and set directly, since its procedure could not reach the
    text. `SetWindowText` answers 1 even for no such window (error 1400), as Windows 11 does.
  - CF_TEXT and CF_OEMTEXT are made as UTF-8 and read as it. Windows takes the system's code page there, not the
    manifest's; DJOS's is UTF-8.
  - CLC-QEMU `win32-callbacks` also runs `title.c`, whose every line is the one Windows 11 printed, and `cliptext.c`.
  - Found on the way and not done: `MsgWaitForMultipleObjects` is missing, and `SetWindowLongPtr(GWLP_ID)` does not
    change a control's ID.
  - The full suite with CLC-SELFHOST passed, 4,203 checks.
- A smoke suite for the inner loop, CLC-SMOKE (`run-tests.lisp --smoke`, `smoke.ps1`, `smoke.sh`; 2026-12-24): one
  compile and one QEMU boot for three tests. `smoke-kernel`: the warm modules load, 20,000 lists survive three
  collections, GC-VERIFY finds nothing, and the guest powers off (QEMU's exit code 0). `smoke-elf`: HELLO-ELF exits with
  42. `smoke-win32`: `narrow.exe` prints Windows 11's lines through its window procedures. 41-46 s under WHPX, 10.8 s of
  it the boot, and the same after an edit to the compiler. Each area broken on purpose turned it red: the collector not
  scanning copied conses (a hang, 55 s), `write` returning one byte less, and a callback resuming at a wrong address.
  Dynamic ELF files are left to CLC-QEMU, since theirs come from Alpine.
- The gaps the entries below left in narrow window text (2026-12-24).
  - A control has a narrow and a wide class procedure (`DjosWindowProcA`, `DjosWindowProcW`), and one that
    `SetWindowLongPtrA` or W replaced gets the text that function says. `w-call-procedure` converts a message's text
    between a sender and a procedure that differ, there and back: WM_SETTEXT, WM_GETTEXT and its length, EM_REPLACESEL,
    the LB_ and CB_ string messages, WM_CHAR. The controls of a dialog that an A function made are narrow.
  - `GetClassLongPtrA` gives a handle for a class whose procedure takes wide text, and W for a narrow one.
  - Narrow text of USER32 and GDI32 is UTF-8, the code page DJOS reports, and lengths are in bytes; text that is no
    UTF-8 is read a character a byte. WM_CHAR stays one byte with `?` for others, as Windows has it in UTF-8 too.
  - The clicks of `win32-callbacks` come from QEMU's PS/2 mouse (`boot-with-mouse`, shared with `ps2-mouse-winemine`).
  - `win32-callbacks` also runs `codepage.c`, with UTF-8 in its manifest, whose every line is the one Windows 11
    printed. Two things of Windows' are not copied: it cuts wide text for a narrow procedure to as many bytes as there
    were characters, and WM_GETTEXT answers more bytes than it copied. GDI is not compared, since on Windows it ignores
    the manifest.
  - Not done: `SetWindowText`, `GetWindowText` and WM_SETTEXT to a program's own window do not go through its
    procedure (the text itself is right), and CF_TEXT on the clipboard is still a byte a character.
  - The full suite with CLC-SELFHOST passed, 4,201 checks.
- `PeekMessageA`, `UnregisterClassA`, `IsWindowUnicode`, and `SetWindowLongPtrA` and W deciding which text a window's
  procedure takes (2026-12-24). When a procedure and the function asked for it differ, `GetWindowLongPtr` and
  `SetWindowLongPtr` give a handle instead of the address, as Windows does; `CallWindowProc` calls through it with
  WM_CHAR's character as the procedure takes it, and setting it back restores the window's text too. A subclassed
  control's procedure still always gets wide text, and `GetClassLongPtrA` gives the plain address. CLC-QEMU
  `win32-callbacks` also runs `subclass.c`, whose every line is the one Windows 11 printed. The full suite with
  CLC-SELFHOST passed, 4,197 checks.
- USER32's A functions for a program's own windows (2026-12-24): `RegisterClassExA`, `RegisterClassA`, `GetMessageA`,
  `DefWindowProcA`, and `CreateWindowExA` for classes the program registered (it refused them with 1407). As on
  Windows, how a class was registered decides which text its procedure takes, whichever function made the window or the
  message: the CREATESTRUCT's strings are converted when caller and class differ, and so is WM_CHAR. Narrow text in
  windows is one byte a character, as before, and others become `?`. Not done: `SetWindowLongPtrA` does not make a
  window's procedure narrow, and `PeekMessageA` and `UnregisterClassA` are still missing. CLC-QEMU `win32-callbacks`:
  `win_callback_test.c`, built by cl and by tcc, has the pixels and exit code it had on Windows 11 (both builds ended at
  `RegisterClassExA` before), and `narrow.c` prints the same lines. The clicks are injected, not the mouse's.
  The full suite with CLC-SELFHOST passed, 4,196 checks, the stress tests among them for the first time.
- Region faults that no longer hold are retried (D175, 2026-12-22). `page-faults` now runs 600 rounds of four threads
  after the same pages (4 and 6 false faults before, none after) and holds each half-changed state for 50 ms: a fault
  already answered, an entry closed while the page is filled, a page unmapped but still marked populated. A first
  fix, which compared the entry with the populated mark, passed three runs of the races and failed in the full run
  (one false fault; one in about 15,000 rounds of a stress run); the held states fail on it every time. All 13
  groups then passed in one run.
- The PS/2 mouse by IRQ 12 (D174, 2026-12-22). CLC-QEMU `ps2-mouse-interrupts` (two CPUs, QEMU's monitor moving the
  mouse): single moves, a burst of 40 and a button add up to the motion sent; 13-15 packets took three interrupts
  each and called the hook once each, within one 1 ms clock tick of a packet's first interrupt; none while idle; a
  restart keeps the vector; without a vector the driver polls. At a listener the mouse moved while forms were typed
  on COM1 and by `sendkey`. `ps2-mouse-winemine` still passes. Not tried on real PS/2 hardware.
  - The full run had two failures, both in tests that never start the mouse; each passed when run again.
    `quicklisp-genesis-disk`: QEMU found its serial port taken, by what is not known. `page-faults`: an older race
    in `%region-fault`. A thread whose fault arrives just after another thread filled the page gets a
    MEMORY-FAULT-ERROR instead of a retry (56 of about 10,600 threads in a stress run). Fixed by D175.
- 4 GiB listener checkpoint banks (D168, 2026-12-22): the V2 arena layout (bank A at 320 MiB, bank B at 4416 MiB,
  mapped pages from window address 9 GiB), the `DJOSRSM2` descriptor with u64 lengths, EFI staging up to a 4 GiB
  image in 64 MiB reads, `checkpoint-banks`.
  - CLC-QEMU `sls-listener-checkpoint` (44/44, on a 10 GiB arena disk): the small image (91,138,283 bytes, LZ to
    30,645,439) resumed from bank A; the large one, a 640 MiB array of repeated COFF data (760,947,347 bytes, LZ to
    247,272,544: past both D144's 512 MiB staging limit and its 192 MiB bank), from bank B. Each restored session
    prints `(checkpoint-banks)`: 4294967296 bytes, LBAs 655360 and 9043968, first page sector 18350144.
  - CLC-QEMU `orthogonal-sls-pages` (4/4): pages at 9 GiB on an 11 GiB disk; an explicit mount below 9 GiB is refused.
  - CLC-SELFHOST `runtime-build-fixed-point` (134/134), `genesis-disk-fixed-point` (3/3), `disk-fixed-point` (2/2);
    CLC `assembler-matches-lap-for-the-kernel` (3/3); CONSTANTS (159/159).
  - `disk-fixed-point` had failed before this change too ("The files do not fit in a 64 MiB image", also on a clean
    checkout of 48819d5); host and target now share `*disk-fixed-point-mib*`, 128.
  - EFI's fallback and the V1 refusal, in the same test (70/70, six boots): restored on `q35,max-ram-below-4g=1G`,
    the large image (760,948,755 bytes, 247,287,255 packed) was staged at #x483E78000, above 4 GiB, and resumed;
    the small one at #x74747000 and the large one again, with the default machine, at #x3F9E4000. With the
    anchor's revision byte rewritten to `1` by qemu-io, the boot ignored the published checkpoint (no restore,
    a fresh listener) and printed `DJOS: mounting SLS: This SLS disk has D144's layout ...`; set back to `2`,
    the checkpoint resumed and was discarded.
- D167's and D166's remainders: VT_DECIMAL, VT_ARRAY and OLE Automation's SAFEARRAYs and VARIANTs, stream and
  storage properties, sets on a program's own IStream, Windows' unshrunk streams and deletion room; a file root's
  SetElementTimes and SetFileTime (D166, D167, 2026-12-22).
  - CLC-QEMU `win32-storage` (5/5): all 236 lines of `storage.cpp` and 259 of `properties.cpp` are those Windows 11
    printed from a FAT32 volume (two runs alike). `storage.cpp` adds ROOT-SETTIMES (a root's times set, then a
    Release after a write: the file dated by the flush; a reopen's SetElementTimes keeps; read-only 80030005) and
    FILE-TIME. `properties.cpp` adds DELETE-ROOM (two of six deleted: room for one more), SHRINK-OPEN/-REOPEN/
    -COMMIT, DECIMAL-BYTES (version 1), a 2-D I4 array, BSTR, VARIANT and I2 arrays with the SafeArray API's
    answers (DISP_E_BADINDEX, DISP_E_ARRAYISLOCKED, E_UNEXPECTED), PropVariantCopy and VariantCopy of arrays,
    INDIRECT (streams copied from their position, the program's own through its CopyTo; storages; the elements
    `propN` listed, deleted with their properties; STG_E_PROPSETMISMATCHED in a simple set) and OWN
    (StgCreatePropStg and StgOpenPropStg on the program's own IStream class). FRAMES 0.
  - CLC-QEMU `win32-clipboard` (33/33), `fat32-volume` (31/31); `lfs-volume` ran its DMA pool out (AHCI "The DMA pool
    is exhausted": one more 2 MiB code page), so test boots get 48 MiB (`+test-dma-pool-bytes+`, clc-test.lisp).
  - Host suites: CONSTANTS, GC-SIM, GC-GEN-SIM, SYSRAW, DISK (553 checks) and CLC in four parts (1129), no failures.
    The whole CLC-QEMU suite and CLC-SELFHOST `runtime-build-fixed-point` ran after this commit (next entry).
- A GUI-subsystem DLL through CFFI (D153, 2026-12-22). CLC-QEMU `win32-gui-library` (14/14): clc-tests/win32/guilib.cpp,
  linked `/SUBSYSTEM:WINDOWS` (its own header reads subsystem 2), registers a class, opens a window on DJOS's screen,
  takes SendMessage, PeekMessage (PM_NOREMOVE, a window and range filter), a timer through GetMessage, GDI in a memory
  DC, EnumWindows into a Lisp callback, FindWindow without case, a MessageBox shown as a dialog that another Lisp
  thread answers (a console DLL's would answer at once), DestroyWindow's WM_QUIT once, UnregisterClass twice (the
  second 1411); every line is what a driver calling the same DLL printed on Windows. New: PeekMessageW, EnumWindows,
  FindWindowW, UnregisterClassW (win32-dialog-items.lisp); WM_QUIT is taken off once retrieved, and a modal loop
  posts it again for the loop outside, as Windows does. `win32-library` (23/23), `win32-dialogs` (38/38),
  `winemine-program` (21/21), `win32-child-windows` (30/30) unchanged.
- Quicklisp's FASL cache key (2026-12-22). `quicklisp-volume` failed since at least 214d0a4 (validation-clc.md):
  the key (ql-djos.lisp `build-fingerprint`) folded every linked unit's CRC, the boot's own program unit too,
  so the online and offline boots, running different forms, had keys `units-dx6cm9` and `units-4uymwq` and ASDF
  compiled alexandria again into the second (22 FASLs became 44). The key now covers the units linked when the
  client's last file loads (`*build-unit-count*`). CLC-QEMU `quicklisp-volume` (16/16: 22 FASLs on both boots,
  the offline quickload 0.54 s against 25.2 s), `quicklisp-genesis-disk` (34/34), `asdf-load-system` (10/10).
  CLC-SELFHOST `runtime-build-fixed-point` 134/134 with `ntfs-set-date`.
- NTFS file dates; the last listener-disk tests (D166, 2026-12-22, third step).
  - `ntfs-set-date` (ntfs-write.lisp, the NTFS mount's `:set-date`): $STANDARD_INFORMATION's write time, and the
    four times in the directory's index entries, which Windows' listings read (a first try that left the index
    showed Windows the time of the change). CLC `ntfs-writes-volume` (19/19: the date read back, again by a new
    session, a missing file an error); CLC-WINDOWS `ntfs-windows-accepts-host-writes` (515/515: chkdsk clean,
    Windows reads `made/inner.txt` as 2022-07-08 09:10:12 UTC) and `-target-writes` (473/473); CLC-QEMU
    `ntfs-volume` (24/24). tools/check-ntfs-image.ps1 never reached chkdsk on this Windows build: listing
    System Volume Information is refused, which ErrorActionPreference Stop made fatal; the top level is now
    listed without it, and the script prints each file's write time.
  - The rest of the listener-disk rerun: `job-control` (8/8), `usb-keyboard` (15/15), `image-disk-on-target`
    (24/24, after its blank disk went from 128 to 192 MiB: the boot that saves a 68.7 MB executable over its own
    file needs room for both, and said "the volume is full").
- VT_VERSIONED_STREAM, Windows' refusals of other types, and non-simple sets on a program's own IStorage (D167,
  2026-12-22, second step); listener disks sized by what they hold.
  - CLC-QEMU `win32-storage` (5/5): all 271 lines of `properties.cpp` are Windows 11's (FAT32, two runs alike):
    VERSIONED (written from the stream's position, read back as a VERSIONEDSTREAM with its GUID, PropVariantCopy
    of it), VT_UNKNOWN 80070032, VT_DISPATCH 8007000D, arrays of VT_UNKNOWN and VT_RECORD 80070032, a versioned
    stream in a simple set 800300F0, VERSIONED-BYTES (version 1), and OWN-STORAGE (a delegating IStorage class:
    CONTENTS, `prop3` and `prop4` made through it, read back, a deleted stream's element destroyed, a missing set
    STG_E_FILENOTFOUND, every reference given back). `w-com-call` calls a DJOS object (which such a storage hands
    back) through its method's Lisp function; `win32-clipboard` (33/33) and `win32-shell` (51/51) unchanged. New:
    StringFromGUID2, StringFromCLSID, StringFromIID. `*w-error-backtrace*` printed nothing when the stack was
    shorter than 24 frames (its SUBSEQ failed inside IGNORE-ERRORS).
  - The whole CLC-QEMU suite in 5 shards with the 48 MiB pool: 979 checks; 12 tests failed on the host before
    booting, every one building a listener disk: the 64 MiB disk no longer held the runtime, and disk-image.lisp
    wrote past its FAT before saying so. The check now comes first, and `build-genesis-disk!` sizes the disk by
    its files (`genesis-disk-mib`, at least 64 MiB, 128 with Quicklisp; the listener disk is 85 MiB). Rerun:
    `genesis-disk-listener` 83, `genesis-disk-console` 10, `genesis-disk-image` 41, `interactive-cmd` 6,
    `sb-thread` 2, `ctrl-c-listener` 7, `m8-exit` 18, `ctrl-c-spinning-program` 3, `interactive-shell` 7, no
    failures; `image-disk-on-target`, `job-control` and `usb-keyboard` were still running at this commit. `quicklisp-volume` still recompiles on its second boot, as on 214d0a4 (validation-clc.md).
    CLC-SELFHOST `runtime-build-fixed-point` 134/134 with `win32-automation`.
- OLE property sets; the rest of D166 (D167, 2026-12-21).
  - CLC-QEMU `win32-storage` (5/5). `storage.cpp` adds CopyTo with every exclusion (none, IID_IStream,
    IID_IStorage, an SNB, another IID) merging into an existing substorage, a priority open (mode 40040) and a
    reopen through it, a priority open for writing (800300FF), seven formats created, opened and tried on a plain
    file, and a file root's times. All 234 lines are those Windows 11 printed from a FAT32 volume.
  - `properties.cpp` covers element names both ways, a Unicode set of every kept type and a set of 17 types
    (both dumped byte for byte), an ANSI set, 22 name and ID rules, a case-sensitive set, a set without names,
    the sets of a storage, a set opened to read, a non-simple set, the user-defined properties beside the
    document's (dumped), a set in a file and through StgOpenStorageEx, a set on a stream (dumped), PROPVARIANTs
    and BSTRs. It then reads `windows-props.stg`, which Windows wrote with `properties make`. All 167 lines are
    Windows', the same in two runs there; `FRAMES 0`.
  - The pair table's room first differed in one dump (464 bytes on Windows, 472 on DJOS). Three probes on
    Windows gave the growth rule of D167, and the dump then matched.
  - `win32-clipboard` (33/33). CLC host suite in four parts (1128 checks). CLC-SELFHOST
    `runtime-build-fixed-point` (133/133), with the new warm module.
- Compound files; a file medium's keeper (D166, 2026-12-21).
  - CLC-QEMU `win32-storage` (3/3). `storage.cpp` is a console program. It makes a docfile (20 small streams, a
    5000-byte stream, a nested storage holding a stream of exactly 4096 bytes) and closes it without a Commit.
    It checks it with StgIsStorageFile, is refused without STGM_CREATE, and opens it. It destroys, renames,
    appends and adds elements, then transacts (Revert, Commit, a change dropped at Release). It also uses an
    ILockBytes on an HGLOBAL (copied into a second one and opened there) and an ILockBytes of its own. Its
    changes are refused where it opened to read, it uses StgCreateStorageEx, StgOpenStorageEx and
    STGM_DELETEONRELEASE, makes a temporary docfile (named, kept, deleted on release), sets element times
    (storage, stream, missing, root) and opens with an SNB exclusion. It reads `windows.stg`, which Windows 11
    wrote with `storage make`. All 219 lines are those Windows printed, the same in two runs there.
  - On the host, `cfb-node` reads `windows.stg` and `cfb-octets` writes it back. Windows' `storage show` lists the
    copy as it lists the original, and reads a 7.6 MB file of 300 streams (117 FAT sectors, one DIFAT sector).
  - CLC-QEMU `win32-clipboard` (33/33), with clip.cpp's file medium keeper. Windows 11 printed `T-FILE
    clipfile.txt Banana` in 5 runs of 5, where it was empty in 1 run of 3 before. Also `win32-shell` (51/51),
    `genesis-disk-listener` (83/83), and the CLC host suite in four parts (1126 checks).
  - CLC-SELFHOST: `disk-fixed-point` (2/2) and `genesis-disk-fixed-point` (3/3) pass. `runtime-build-fixed-point`
    first passed 130 of 132: the target's `win32-run` and `win32-gui` were 613 and 679 bytes shorter. A probe
    compared the units' COFF symbols, and the host's had extra `BOUND` labels, which are special-variable reads.
    Two constants were used before their DEFCONSTANT. With them moved it passes 132/132. The new CLC test
    `runtime-constants-before-use` passes. The host suite passes again in four parts (1127 checks), as do
    `win32-drawing` (15), `win32-exceptions` (7) and `win32-subprograms` (29).
- Storage, files and bitmaps between programs; GDI's order for gvar and its scaler's rounding (D165, 2026-12-21).
  - CLC-QEMU `win32-clipboard` (33/33). `clip.cpp` now offers five formats: text (HGLOBAL), a stream, a storage
    (on CreateILockBytesOnHGlobal: class, state bits 5, streams Kiwi, Inner/Pulp and Ab), an 8x4 bitmap and a
    file. The target puts its object on OLE's clipboard, and both programs read every medium back, as Windows 11
    printed:
    - `S-STORAGE type 1 class 1 bits 5 Ab:2:2 Kiwi:2:6 Inner:1:0 kiwi Seeds pulp Juice again 80030050`.
    - `S-BITMAP 8 4 0000ff 00ff00`, `S-FILE clipfile.txt Banana`, `S-FILE-GONE 1`.
    - In the drag: `T-DRAGENTER formats 5 bitmap 1 file 1`, `T-STORAGE ...` (as above), `T-BITMAP 8 4 0000ff
      00ff00`, `T-FILE clipfile.txt Banana`, `T-FILE-GONE 1`.
    - `T-OLESET 00000000`. `T-DESTROYCLIPBOARD` is gone, since OLE now owns the clipboard.
    - Windows printed an empty T-FILE in 1 run of 3.
  - On the host, against GDI on Windows 11 (Segoe UI Variable and Bahnschrift, 30 instances, sizes 9-24, "naoHRe"):
    - Unhinted outlines at 2048 ppem: 180 of 180 match to the unit (99 before), with gvar's deltas scaled
      before inference, inferred ones truncated, and halves rounded up.
    - Hinted outlines: 1914 of 1980 match GDI's GGO_NATIVE to the 64th. Before: 517. Rounding the scaling halves
      away gave 918, then original distances from units 1154, then IUP halves away 1187, then the gvar order
      1914.
    - Mono bitmaps: 270 of 1980 differ (327 before). GDI's outlines through DJOS's rasterizer match 1768 (1760
      before the stub's extent rule).
    - Inconsolata: 9 of 45 cases and 52 of 276 ExtraLight glyphs (53 before) differ. D162's static MONO lines and
      win32-fonts' four VAR-MONO and four WIN-MONO lines are still Windows'.
  - No change elsewhere: CLC-QEMU `win32-shell` 51, `win32-fonts` 40, `win32-library` 23, `win32-drawing` 15,
    `winemine-program` 21, `win32-dialogs` 38, `win32-controls` 14, `win32-explorer` 26, `win32-views` 39,
    `win32-common-controls` 38, `win32-child-windows` 30 and `win32-family` 24 all pass, and the CLC host suite
    (four parts, 1105 checks) passes.
- Requests between programs: delayed rendering, clipboard viewers, streams and drags between programs; MVAR; mono
  variable fonts (D164, 2026-12-21).
  - CLC-QEMU `win32-clipboard` (25/25, new): `clip.cpp` runs as "clip target" and then "clip source", and
    `programs/win32-clipboard-test.lisp` drives them as `clipdrive.cpp` does on Windows. The programs' lines are
    those Windows 11 printed:
    - `T-VIEWER first 1`, `T-REGISTER 1`, `S-VIEWER next 1 first 1`, `T-DESTROYCLIPBOARD`,
      `S-DELAYED owner 1 text 1 fruit 1`.
    - `S-RENDER text`, `T-PASTE Mango fruit 1`: the target pastes from its WM_DRAWCLIPBOARD, which the source
      passed on, and the source renders while the target waits.
    - `T-DRAGENTER formats 2 bitmap 0`, `T-DROP Papaya tymed 1`, `T-STREAM Kiwi stream tymed 4 size 12`,
      `S-DRAGDROP drop effect 1`: the drag between the programs.
    - `S-CHANGECBCHAIN removes-next 1`, `T-CHANGED 0`, `S-RENDERALL`, `S-RENDER fruit`, `S-END`, `T-END`.
    - On DJOS: `CLIP-DRAG (24 16 12 8)` (the source's image over the target), `CLIP-DROPPED T`,
      `CLIP-FRUIT Guava "Mango"` (rendered at the source's DestroyWindow; Windows' driver read `Guava` too) and
      `CLIP-END 0 0` (no windows left, no frames lost).
  - CLC-QEMU `win32-fonts` (40/40):
    - `MVAR SourceCodeVF-Upright.otf 478 480 486 489 491 496 500` and the SegUIVar line (1049 for Small, 1024
      for the others): x-heights varied by MVAR, as DirectWrite gives them on Windows.
    - `VAR-MONO 200 n20` replaces `200 a12`, which still differs.
    - When the host has Windows' SegUIVar.ttf and bahnschrift.ttf, they are copied in and four `WIN-MONO`
      bitmaps checked against Windows' (Segoe UI Variable Small Light 300 n20, Small 700 o24, Text 700 e15,
      Bahnschrift SemiBold SemiConden 600 R16); else `WIN-FONTS-ABSENT`.
  - On the host, against GDI on Windows 11:
    - Mono differences in 276 ExtraLight Inconsolata glyphs went from 125 to 53 (fine flattening 110, the
      joins rule 93, the stub's extent 61, the stub's reach 53). Inconsolata and Source Code's 45 cases went
      from 24 to 9, and D162's static MONO lines still match.
    - Segoe UI Variable and Bahnschrift: 327 of 1980 bitmaps differ. Without cvar it is 364: cvar fixes 37 and
      breaks none. Neither font executes GETVARIATION.
    - All 88 named instances' names match EnumFontFamiliesEx.
  - No change elsewhere: CLC-QEMU `win32-shell` 51, `win32-controls` 14, `win32-library` 23, `win32-explorer` 26,
    `win32-dialogs` 38, `win32-child-windows` 30, `win32-drawing` 15, `win32-family` 24, `win32-views` 39,
    `win32-common-controls` 38, `winemine-program` 21, `win32-subprograms` 29 and `win32-sockets` 5 all pass, and
    the CLC host suite (four parts) passes.
- The clipboard and OLE's; the Shell's drag image helper; collapsible list view groups; variable fonts and CFF2
  (D163, 2026-12-21).
  - CLC-QEMU `win32-shell` (51/51): `shell.cpp` gained start-up lines, each as Windows 11 printed them:
    - `CLIP-SET 1 1 1 1 1`, `CLIP-CLOSED 1 0 1 1`, `CLIP-TEXT Pear Pear 1 1 0` (CF_TEXT made from
      CF_UNICODETEXT), `CLIP-FORMATS 4 13 16 1 7`, `CLIP-REGISTERED 1 1 15 DjosShellFormat xyz 0 1`.
    - `EDIT-CUT [] Plum`, `EDIT-PASTE [PlumPlum]`, `EDIT-PASTE-LINE [Fig]` (Windows printed `[]` in 2 of 5 runs,
      when a clipboard history had the clipboard open just then), `EDIT-CLEAR []`.
    - `OLE-CLIP 0 0 Apple 1`, `OLE-GET 0 0 Apple 0`, `OLE-ENUM 1`, `OLE-FLUSH 0 1 Apple 1` (the data object's count
      back to 1).
    - `HELPER 80040154 0 0 1`, `HELPER-DRAG 0 0 0 0 0`, `GROUP-COLLAPSE 8 9 1 9`, `GROUP-EXPAND 8 1`,
      `GROUP-METRICS 3 4`.
  - Then on DJOS (`programs/win32-shell-test.lisp`):
    - `SHELL-HELPER (220 200 24 24 12 12 176 255 0)`: the helper's image at DragOver's point, its hotspot, drawn
      at 176, its orange column opaque and its green keyed out. A right click calls DragLeave: `HELPER-LEAVE 0`,
      `SHELL-HELPER-GONE T`.
    - Ctrl+A and Ctrl+C in the field "Kiwi" give `SHELL-COPIED "Kiwi"`, and Ctrl+V twice `EDIT-END [KiwiKiwi]`.
    - A click on the header of the collapsible group "Far" collapses it: `GROUP-END 8 9`.
    - D162's drags and lines are unchanged.
  - shell.exe is built with /O1. Windows Defender's machine learning took the /O2 build for a trojan
    (Trojan:Win32/Bearfoos.A!ml) after it ran natively, quarantined it, and refused to let the test read it.
  - CLC-QEMU `win32-fonts` (34/34): Inconsolata's variable font (wdth and wght, TrueType, avar, gvar, HVAR) and
    Source Code's CFF2 font (`*variable-fonts*`), as Windows 11 printed them:
    - `VAR-ADD 74 7`: AddFontResourceEx's face counts.
    - Eight `VAR face weight extent stem` lines, e.g. `VAR Inconsolata Condensed 700 64 4`,
      `VAR Inconsolata UltraExpanded Black 900 160 6`, `VAR SourceCodeVF ExtraLight 200 96 1`.
    - Four `VAR-MONO` bitmaps without antialiasing.
    - On the host, the varied outlines (TrueType points and CFF2's on-curve points) and advances equal GDI's
      unhinted GetGlyphOutline at em 1000 for every case tried. The mono bitmaps match in 21 of 45 cases (see D163,
      Not yet). D162's `MONO-H15`/`n15`/`H24`/`n24` still match after dropout control.
  - No change elsewhere: CLC-QEMU `win32-controls` 14, `win32-library` 23, `win32-explorer` 26, `win32-dialogs` 38,
    `win32-child-windows` 30, `win32-drawing` 15, `win32-family` 24, `win32-views` 39, `win32-common-controls` 38,
    `winemine-program` 21, all passing; the CLC host suite (49 tests in four parts) passes.
- TrueType's own instructions; LVS_ALIGNLEFT and groups in the icon views; OLE drag and drop; a translucent drag
  image; animated cursors; GCLP_HCURSOR (D162, 2026-12-21).
  - CLC-QEMU `win32-fonts` gained four lines, Inconsolata's H and n at 15 and 24 pixels without antialiasing, pixel
    for pixel as Windows 11 drew them (`MONO-H15 #...##/...`, `MONO-n15`, `MONO-H24`, `MONO-n24`): the font's fpgm,
    prep and glyph programs run by the interpreter, x and y. The earlier lines (`HINT 0 1`, `GRAY 1 0`,
    `CLEARTYPE 1`, `MONO 1 0`) still match. 21/21 checks.
  - CLC-QEMU `win32-shell`: `shell.exe` (`clc-tests/win32/shell.cpp`, `shell.rc`, `shell.ani`, made by a Python
    script of two RIFF frames) and `programs/win32-shell-test.lisp`.
    - Start-up lines as Windows 11 printed them: `ANI 1 1 1 0 5 6` (the ANICURSOR resource, the file by
      LoadCursorFromFile and by LoadImage; GetIconInfo's hotspot), `ANI-STEPS ff0000 ffff00` (DrawIconEx's two
      steps), `GLOBAL 1 1 100 0`, `CLASS 1 1 1 1 1` (GCLP_HCURSOR read, changed and read back; GCW_ATOM,
      GCLP_HBRBACKGROUND), `OLE 0 0 80040101`, `ALIGNLEFT 1 1 1`, `ICONGROUPS 1 1 1 1`, `SHOWN`.
    - Then on DJOS: `SHELL-ANI T T` (both frames on the pointer within a second); a drag of the red square:
      `SHELL-NO T` (IDC_NO off the target), `ENTER 1 1 3`, `OVER 3`, `SHELL-DRAG T 176 (39 39 215)` (the blue
      drag image blended over the gray target), `DROP Apple 0 1` (GetData, ReleaseStgMedium),
      `DODRAGDROP 40100 1 1 1`, `SHELL-DROPPED T`; Escape over the target: `LEAVE`, `DODRAGDROP 40101 0 1 1`;
      let go off the target: `SHELL-NOTHING T`, `DODRAGDROP 40100 0 1 1`; `REVOKE 0`, `SHELL-EXIT`,
      `SHELL-END 0 0 0 0`. 27/27 checks.
    - Windows' DoDragDrop asks nothing until the mouse or keyboard moves, so a drag the source cancels at once
      cannot be a start-up line.
  - The first run's two failures: GetDC(NULL) answered 0, so the screen-compatible bitmap was never made
    (GetDC(NULL) is now a DC on the screen canvas's pixels), and GlobalSize gave the heap's rounded size (112);
    it now keeps the size asked for.
  - Also passed: `win32-explorer` 26/26, `win32-views` 39/39, `win32-drawing` 15/15, `win32-common-controls`
    38/38, `win32-dialogs` 38/38, `win32-family` 24/24, `win32-child-windows` 30/30, `win32-controls` 14/14,
    `winemine-program` 21/21, `win32-library` 23/23, `ps2-mouse-winemine` 13/13, `graphics-bochs` 25/25,
    `win32-subprograms` 29/29; the CLC host suite in 4 chunks, 49 tests, no failures.

- Hinting, kerning, CFF and bitmap fonts, ClearType; list view groups, tiles and work areas; dragging; cursors from
  resources; tooltip links and SysLink (D161, 2026-12-21).
  - CLC-QEMU `win32-fonts`: `fonts.exe` (`clc-tests/win32/fonts.cpp`) adds its fonts itself, draws, reads its
    pixels back with GetPixel and prints what it found. Every line is the one Windows 11 printed:
    - `CFF 1 Inconsolata 100 40 33 20`, `CFF-INK 1 1 1`: Raph Levien's Inconsolata.otf, pinned in
      `*inconsolata-cff*`.
    - `REMOVED 1`, `TT 1 22 15 8`.
    - `HINT 0 1`: the H's crossbar on whole rows, its columns not.
    - `GRAY 1 0`, `CLEARTYPE 1`, `MONO 1 0`.
    - `KERN 1 Inconsolata Kern 3 3 AV-5 To-4 VA-5`: a renamed copy with a kern table, `kerned-font-octets`.
    - `FON 1 DJOS Console 16 12 8 0 40 34 0` and `FON32 32 80 136 0`: an NE .fon made from the console font,
      `console-fon-octets`.
    - `FONTS-EXIT`, `FONTS-END 0 0`.
    17/17 checks.
  - CLC-QEMU `win32-explorer`: `explorer.exe` (`clc-tests/win32/explorer.cpp`, `explorer.rc`, `explorer.cur`) and
    `programs/win32-explorer-test.lisp`.
    - Start-up lines as Windows 11 printed them: `CURSOR 1 1 0 16 16 1`, `GROUPVIEW 1 0 1 1`,
      `GROUPS 2 1 1 1` (Apple, Pear, then Hammer, Saw, a row apart), `GROUP Tools`, `TILE 1 1 1 4 196 48`,
      `WORKAREAS 2 220 420`, `TIP 1`, `LINK 1 two 1`.
    - Then the script:
      - `OVER 1`: WM_SETCURSOR gave the class's cursor.
      - `EXPLORER-POINTER (255 0 255) (0 0 0)`: the pointer drawn from it, at its hotspot and 4 pixels out.
      - Apple dragged onto Tool shed: `BEGINDRAG 0 1`; `EXPLORER-DRAG T T` (the drag image, and the drop
        highlight in navy); `DROP Apple Tool shed`; `EXPLORER-DROPPED T`.
      - `TV BEGINDRAG Fruit bin`.
      - `EXPLORER-TIP "Read the manual first"`, then `TIP LINK` and `EXPLORER-TIP-GONE T`.
      - `SYSLINK 1 - two`.
      - The close box: `EXPLORER-EXIT`, `EXPLORER-END 0 0 0 0`.
    26/26 checks.
  - The same day: `win32-views` 39/39, `win32-common-controls` 38/38, `win32-dialogs` 38/38, `win32-family`
    24/24, `win32-child-windows` 30/30, `win32-controls` 14/14, `win32-drawing` 15/15, `winemine-program` 21/21,
    `win32-library` 23/23, `ps2-mouse-winemine` 13/13, `graphics-bochs` 25/25.
- Image lists, the list view's views, label editing, virtual and owner-drawn lists, custom drawing, tree lines,
  tooltip delays and balloons, and GDI's pens, arcs and TrueType text (D160, 2026-12-21).
  - CLC-QEMU `win32-drawing`: `drawing.exe` (`clc-tests/win32/drawing.cpp`) adds Inconsolata 2.012 for itself,
    draws, and reads its pixels back with GetPixel. Every line it prints is the one Windows 11 printed:
    `ADDED 2`, `DASH 1`, `CAPS 1 1 1 1` (flat and round caps of 10-pixel pens), `JOINS 1 1 1` (miter and
    bevel), `PIE 1 1 1`, `ARC 1 0`, `CHORD 1 1`, `FONT Inconsolata 60 13 35 60` (GetTextFace, the extent of
    "Hello", tmAveCharWidth, tmHeight, the bold extent) and `TEXT 1 1 1` (ink, bold heavier, italic slanted).
  - CLC-QEMU `win32-views`: `views.exe` (`clc-tests/win32/views.cpp`, comctl32 6 by its manifest; script
    `programs/win32-views-test.lisp`). Its start-up lines up to `SHOWN` are those Windows 11 printed:
    `IMAGES 3 3`, `VIEW-START 1`, `ITEMCOUNT 1000`, `TV ASKED`, `DELAYS 300 160`, `CD PREPAINT`, `LV ASKED`,
    `CD ITEM`, `HINT 0 1`, `OD 0 1`, `TAB DRAW 0 1`. Then:
    - The screen shows the list view's red, green and blue images and item 1's text in red (NM_CUSTOMDRAW).
      The owner-drawn tab is yellow, and the tree view has dotted lines.
    - A click on item 0's checkbox gives `CHECK 0 2`.
    - F2 on item 1, "zed" and Enter give `BEGIN 1` and `END 1 zed`; F2, "q" and Escape give `END 1 (null)`.
      The item keeps "zed".
    - The View button turns the list view to icons (each large image under its cell's middle), small icons
      (cells 112 pixels apart across), list (16 pixels apart down) and report again.
    - The virtual list: a click on row 2 gives `VSEL 2`, and the program paints the row cyan (WM_DRAWITEM). End
      gives `VSEL 999` and `OD 999`.
    - The tree view: Cat checked by Space, then renamed "Dog" by F2 (`TV END Dog`). "Called" is shown from
      TVN_GETDISPINFO.
    - Hovering View for 0.7 s shows the balloon, with the title "View" and several lines.
    - Escape ends the program, and no window, dialog, control or frame is left. No Win32 function failed.
  - `win32-common-controls` (its hover now waits for the tip's initial delay), `win32-family`,
    `win32-child-windows`, `win32-controls`, `win32-dialogs`, `winemine-program`, `win32-library`,
    `ps2-mouse-winemine` and `graphics-bochs` pass.
  - On the host, the TrueType reader and rasterizer read Inconsolata's faces (ascent plus descent 1458 units,
    average width 522) and draw "H", "g" and an italic "@" legibly at 24 pixels.
- Common controls, controls inside controls and GDI's shapes, fonts and regions (D159, 2026-12-21). CLC-QEMU
  `win32-common-controls`: `common.exe` (`clc-tests/win32/common.cpp`, built by Microsoft's compiler; script
  `programs/win32-common-test.lisp`). Its lines `CREATED 2 3 5 2`, `RGN 3 1 2 5 5 10 10 3 0` (CombineRgn's
  types, PtInRegion, GetRgnBox), `PIXELS 0000ff 00ff00 ff0000 00ffff ffffff` (GetPixel on the ellipse, the
  triangle, the thick line, the clipped fill and outside it) and `TM 1` are those Windows 11 printed.
  - The screen: the ellipse, triangle, line and fill, and the large text in magenta. The lower panel's frame
    leaves out the panel above it.
  - Tooltips: hovering the Inner button (inside the tab control) shows "Press me", with TTN_SHOW to the tab
    control. Hovering the tree view asks with TTN_GETDISPINFO and shows "Tree tip". Elsewhere no tip shows.
  - The Inner button's BN_CLICKED goes to the tab control, which the program subclasses.
  - The tree view: Fruits' button expands it, a click selects Pear, Left goes to Fruits and collapses it, and a
    double click on Veg selects and expands it.
  - Shift+Tab goes from the tree view back to the Inner button, then to the tab control, whose Right key turns to
    page Two (TCN_SELCHANGE; the program hides the button and shows the list view).
  - The list view inside the tab control: a click (LVN_ITEMCHANGED), a double click (LVN_ITEMACTIVATE), a header
    click (LVN_COLUMNCLICK) and Up, all heard by the tab control; the selected row is navy across its columns.
  - Escape ends the program, and nothing is left. 38/38.
  - Fixed on the way: win32-gdi.lisp had no `in-package`, so DEFSTRUCT interned its accessors in another package
    (the constructors and predicates, named explicitly, worked).
  - With the same runtime: `win32-family` 24/24, `win32-child-windows` 30/30, `win32-controls` 14/14,
    `win32-dialogs` 38/38, `winemine-program` 21/21, `win32-library` 23/23, `ps2-mouse-winemine` 13/13,
    `graphics-bochs` 25/25.
- Clipping, GDI colors, SetParent and the dialog manager over child windows (D158, 2026-12-21). CLC-QEMU
  `win32-family`: `family.exe` (`clc-tests/win32/family.cpp`, built by Microsoft's compiler). Its start-up line
  `CREATED 41 42 00ffffff` and paint order (main, A, B) are those Windows 11 printed. The script reads the screen:
  red main window outside its children (WS_CLIPCHILDREN), green panel A, blue where panel B overlaps it
  (WS_CLIPSIBLINGS) and beyond, "Hi" drawn in blue by TextOut on A, and yellow behind A's label and check box from
  A's WM_CTLCOLORSTATIC. Through IsDialogMessageW, Tab goes from A's field to its check box (A is
  WS_EX_CONTROLPARENT), Space checks it, and Tab and Enter press the main window's Adopt button. SetParent puts B
  into A at (150, 60), where it is clipped: blue inside A, red where it used to stick out. Alt+O reaches the check
  box inside A. A modal dialog from a memory template makes its first item, a panel of the program's class, a
  child window (DIALOG INIT finds it), which paints magenta on the dialog's cyan from WM_CTLCOLORDLG and gets a
  click at (60, 30). Enter ends the dialog and Escape sends IDCANCEL to the main window. Nothing is left
  afterwards. 24/24. With the same runtime: `win32-child-windows` 30/30, `win32-controls` 14/14,
  `win32-dialogs` 38/38, `winemine-program` 21/21, `win32-library` 23/23, `ps2-mouse-winemine` 13/13.
- Child windows of registered classes (D157, 2026-12-21). CLC-QEMU `win32-child-windows`: `children.exe`
  (`clc-tests/win32/children.cpp`, built by Microsoft's compiler) makes two panels of its class DjosPanel in its
  window, a third inside the first and a BUTTON inside the second. Its start-up line, `CREATED 23 1 1 1 1 20 20 4`
  (ID, parent, GetDlgItem, IsChild, GetAncestor, the inner panel's position by ScreenToClient, four descendants by
  EnumChildWindows), and its paint order (main, 21, 23, 22) are those Windows 11 printed for the same program. The
  script clicks the inner panel (its client point arrives as such), types "q" into it, clicks the outer panel
  (WM_KILLFOCUS, then WM_SETFOCUS) and clicks the button, which takes the focus from the panel. The button's
  WM_COMMAND moves the outer panel to (10, 120) with MoveWindow, and the inner panel moves along: it is still at
  (20, 20) in its parent. A click lands on the inner panel at its new place. Escape destroys the window: its
  WM_DESTROY comes first, then the panels'. Nothing is left afterwards. 30/30. `win32-controls` 14/14,
  `win32-dialogs` 38/38, `winemine-program` 21/21, `win32-library` 23/23 and `ps2-mouse-winemine` 13/13 pass with it.
- Controls as windows (D156, 2026-12-21). CLC-QEMU `win32-controls`: `controls.exe` (`clc-tests/win32/controls.cpp`,
  built by Microsoft's compiler) makes a label, an edit field, a check box, a list box and two push buttons with
  `CreateWindowExW` in its window's WM_CREATE. It subclasses the field with `SetWindowLongPtrW` and reads back its
  ID, its parent and both procedures. The script types "ab!c", which reaches the subclass: it swallows the "!" and
  passes the rest on through `CallWindowProcW`. Tab and Space check "Loud" through `IsDialogMessageW`. A click into
  the field and "de" add "DE", upper case because of the subclass. A click picks "green" (LBN_SELCHANGE).
  Alt+H clicks "Hide list", whose `ShowWindow(SW_HIDE)` takes the list out of view. Enter presses the default
  button: the program reads "abcDE", 6 characters typed, Loud checked and a 90x28 client rectangle, then destroys
  its window. In WM_DESTROY the child still exists; after it, it does not. Nothing is left afterwards: windows,
  hosts, controls, frames. 14/14. `win32-dialogs` 38/38, `winemine-program` 21/21 and `win32-library` 23/23 also
  pass with the new input path.
- Modal windows of Win32 programs (D155, 2026-12-21). CLC-QEMU `win32-dialogs`: `dialog.exe` (from
  `clc-tests/win32/dialog.cpp` and `dialog.rc`, a GUI program built by Microsoft's compiler) runs a DIALOGEX
  resource. Its WM_INITDIALOG sets the name and count fields and a radio button through the dialog item functions.
  The script then clicks the check box and the other radio button by their text, clicks into the name field, types
  " DJOS" and clicks OK. The DLGPROC sees BN_CLICKED and reads back "Lisp DJOS" (wide, and narrow cut to 5), 42,
  and the check states, and EndDialog's 42 comes back from DialogBoxParamW. A Yes/No/Cancel MessageBoxW with
  MB_DEFBUTTON2 is answered by Enter with IDNO, and an OK MessageBoxA by Escape with IDOK. A
  DialogBoxIndirectParamW template built in memory gets its title and parameter and ends by Enter on its default
  button, returning 5. A missing template gives -1 with error 1813.

  A second resource dialog has a list box filled by LB_ADDSTRING and LB_INSERTSTRING with item data, a CB_ADDSTRING
  drop-down list, a multi-line field, a progress bar, a trackbar and an up-down control with UDS_AUTOBUDDY,
  UDS_SETBUDDYINT, UDS_ALIGNRIGHT and UDS_ARROWKEYS. It is driven as follows:
  - `win32-choose` clicks "Apple" in the list (LBN_SELCHANGE 2).
  - Alt+S and Down select "Large" (CBN_SELCHANGE 2).
  - `win32-choose` drops the combo box down (CBN_DROPDOWN) and clicks "Small" (CBN_SELCHANGE 0).
  - Alt+N, Enter and typing give "first line\r\nsecond" in two lines.
  - A click on the trackbar's middle (TRACK 5), then Right (6).
  - Two clicks on the up-down control's upper half and one on its lower half, then Alt+Q and Up in the buddy
    (SPIN 6 7 6 7). The buddy refuses an "x" (ES_NUMBER).
  - Alt+A opens a message box owned by the dialog. Meanwhile the dialog is disabled and a click on its Done button
    is lost. Enter answers IDOK, and the dialog is enabled again.
  - Alt+D ends it. The DLGPROC reads back Apple, 77 and Small, the notes, 2 lines, progress 40 after PBM_STEPIT,
    track 6, qty 7 and spin 7, and the dialog returns 7.

  The program exits 0, and no windows, dialogs, controls or frames are left (38 checks). `winemine-program` (21
  checks) and `win32-library` (23) pass after the change.
- Callbacks from foreign libraries into Lisp (D154, 2026-12-21). CLC-QEMU `cffi-cages`: an ELF cage calls
  `defcallback`s that square an int (81 through `apply_twice`) and call the library again from inside the callback
  (201). One takes five mixed integer and double arguments (13.0d0), another a seventh, stacked long (7654321), and
  another C strings ("one" "two"). A callback's error that unwinds out of the call fails the cage (`refused 5`), and
  `recycle-cage` recovers it (16). `linux-library-cages` (17 checks) does the same in Linux mode through a musl `.so`.
  `win32-library` (23 checks) does it with `library.dll`, Microsoft's convention, plus a callback from a thread
  the DLL started (49).
- Foreign PE libraries (D153, 2026-12-21). CLC-QEMU `win32-library`, on two processors: `library.dll` (from
  `clc-tests/win32/library.cpp`, built by Microsoft's compiler) through CFFI. Integer, `double`, `float` and stack
  arguments; a UTF-8 string; a string the DLL allocated, freed by its `free`; `with-foreign-pointer` and a shared
  buffer; a C++ exception and an access violation caught by `__try` in the DLL; a thread of the DLL's own; a
  file read with `CreateFileA`; static TLS. Two Lisp threads each sleep a second in the DLL at once, on two of
  its threads, in under 1.8 s. DllMain counts three attaches; a crash is vector 14; `recycle-cage` reloads the
  library; closing it gives every frame back.
- Asynchronous I/O and Windows' own TLS (D152, 2026-12-21). Host: `crypto-vectors` (14 checks against published
  vectors), `crypto-curves-and-rsa` (11), and `tls-against-openssl` (40: the Lisp client against `openssl s_server`
  with TLS 1.3 and 1.2, RSA and P-256 keys, a HelloRetryRequest to P-384, a wrong name, an untrusted root, and a
  1.2-only client against a 1.3 server). CLC-QEMU `win32-async`, on two processors: `async.exe`'s 54 checks
  (completion ports, AcceptEx/ConnectEx/WSARecv/WSASend, cancelling, an overlapped named pipe, ReadFileEx,
  alertable sleeps and APCs, a waitable timer's routine, overlapped files, the thread pool's work, timers, waits
  and I/O, timer queues, registered waits, and named events, mutexes and semaphores shared with a child, one of
  them abandoned), as on Windows 11. `win32-tls`: `tls.exe`'s 17 SSPI checks against `s_server` with TLS 1.3/RSA and
  1.2/P-256, Go's `net/http` client (`programs/go-net/`), and Windows' own `curl.exe`, which fetches the page and
  refuses a wrong name with `SEC_E_WRONG_PRINCIPAL`. Every test checks that no frame is left.
- Threads, exceptions and sockets of Win32 programs (D151, 2026-12-21). The test programs, in
  `clc-tests/win32/`, are built by Microsoft's C++ compiler, and their expected output is what they print on Windows 11.
  CLC-QEMU `win32-threads`, on four processors: `threads.exe` three times, `ending.exe` (it exits, or is interrupted,
  while six threads spin, wait, fault and map memory; no thread, port or frame is left) and `rg -j4`. `win32-exceptions`: SEH, C++ exceptions,
  `longjmp`, and the four ways a program ends by one. `win32-c++-library`: the same programs on
  Microsoft's own `vcruntime140.dll` and `msvcp140.dll`, and C++ streams. `win32-sockets`: the checks of a program with
  itself, without a network. `win32-network`: a client of a server on the host, and a server the host connects to.
- Windows console programs as subprograms (D150, 2026-12-21). CLC-QEMU `win32-subprograms`: `run-program`
  runs a program that the guest's `tcc.exe` compiled. It reads stdin with `fgets` and `scanf`, uses
  `longjmp` and `atexit`, starts itself with `_spawnv` and with `CreateProcess` over two pipes, returns 9,
  and ends on Ctrl-C only once it stops ignoring it. Wine 8.0's `cmd.exe` runs commands from `/c` and from
  stdin, starts `find` and `hostname`, redirects and pipes. No frames were left in use. `win32-ripgrep`:
  ripgrep 15.1.0's official MSVC build searches a tree and its stdin, with exit codes 0 and 1.
  `interactive-cmd`: `cmd.exe` on the listener's console, with Ctrl-D and Ctrl-C. This work also found that
  `win32-printf` had dropped out of `*runtime-files*` in `cb2e9b4`; `tcc-program` failed until it was back.
- All listener checkpoints compressed (D149, 2026-12-20). CLC-QEMU
  `sls-listener-checkpoint` passed 38 checks across four boots. The two
  codec 1 records held 64,843,794 bytes in 22,101,227 and 378,345,842 bytes
  in 125,031,484. Both resumed inside the saved evaluation, including the
  CRC check on 300 MiB of repeated COFF data. On a disposable store the
  rebuilt listener also resumed a pre-change raw checkpoint, preserved a
  new checkpoint after an empty write failed, and booted cold for both
  an unknown codec with a valid descriptor CRC and a damaged LZ stream.

- Early zlib (D98, D141, 2026-12-20). CLC-QEMU `early-zlib` booted only
  through `zlib.fasl`, compressed 8,192 bytes, closed libz and decompressed
  with a fresh worker. `genesis-disk-listener` called both names in CL-USER;
  `genesis-disk-image` reopened libz on an image-only disk without an initrd.
  On the rebuilt Quicklisp listener disk alone, `zlib.fasl` loaded after
  CFFI and before NT and the compiler. The first form returned `(32 T)`
  for the compressed length and byte comparison. Both functions were native
  and the worker used `/zlib`.

- Ring-3 zlib (D141, 2026-12-20). All 16 `linux-library-cages` checks
  passed on two QEMU CPUs. With SQLite selected, Alpine zlib 1.3.1
  round-tripped 8,193 binary bytes and empty input, returned `Z_BUF_ERROR`
  and `Z_DATA_ERROR`, and left zero GC errors and no net pool frames
  after close. The listener loaded `/linux/zlib.lisp` from a read-only
  VHDX, compressed 8,192 repeated bytes to 32 and restored them, then
  decoded a Python zlib stream to `(0 255 128 0 65)`.

- Ctrl-C in Lisp (2026-12-20). `ctrl-c-listener` on two CPUs interrupted
  a busy listener over COM1, inspected the thread in `break`, continued
  the computation, then observed a pending interrupt inside
  `without-interrupts` before the debugger opened outside it. A worker
  reading the console received the next break and resumed its read;
  PS/2 Ctrl-C then reached the listener again. All 203 checks passed
  across this test, `ctrl-c-spinning-program`, `interactive-shell`,
  `job-control`, `genesis-disk-console`, `genesis-disk-listener`,
  `usb-keyboard`, `genesis-disk-image` and `sls-listener-checkpoint`.

- VT-d register writes (2026-12-20). All 16 `iommu` checks passed
  with `(setf (%iommu-ref32 u offset) value)` expanding to `%iommu-set32`.
  The setter lives in `macros.lisp` because `iommu.lisp` loads before
  the target's setter registry.

- Package prompt (2026-12-20). `genesis-disk-listener` and
  `genesis-disk-console` passed 78 checks. The listener showed `CL-USER>`,
  switched to `PT>` (shortest of three nicknames) and `CHATBOT>` (no
  nickname), then returned to `CL-USER>`. The framebuffer showed it too.

- Listener chat input (2026-12-20). `genesis-disk-listener` and
  `genesis-disk-console` passed 76 checks. An offline `CHATBOT:CHAT` stand-in
  received a greeting and a line containing double spaces, quotes and literal
  `#.(error "oops")`. `*` recalled the result, and numeric input and a
  multiline `let` stayed in Lisp.

- Listener automatic submission (2026-12-20). `genesis-disk-listener` and
  `genesis-disk-console` passed 72 checks. COM1 sent `(+ 1 2)` and a multiline
  form without Return, waiting for a fresh prompt after each. The latter
  included `)` in comments, a string and a character literal. The PS/2
  edit of an inner list and synthetic keyboard `read-line` still worked.

- Console line editing (2026-12-20). `genesis-disk-listener` and
  `genesis-disk-console` passed 70 checks. COM1 edits exercised cursor
  motion, deletion, cut and yank, recall and restoring a draft and its
  cursor. PS/2 Left, Delete, insertion and End corrected a form before
  Enter; the framebuffer showed the edited form and its result. The
  Hyper-V relay's key translations were checked with synthetic console
  keys, not a live Hyper-V session.

- QEMU launchers (2026-12-19). Both default to six virtual CPUs, raise
  smaller counts to six and preserve eight. The PowerShell launch booted
  to the listener with `DJOS: 6 CPUs online` and shut down with `(quit)`.

- Listener compression (D145, 2026-12-19). On a disposable 8 GiB store,
  a 373,981,905-byte image including 300 MiB of repeated CLC unit objects
  occupied 120,286,918 bytes. A fresh QEMU process resumed the evaluation,
  matched the sample CRC and returned zero from `gc-verify`. Kernel
  assembler parity and `sls-listener-checkpoint` passed 35 checks,
  including raw and compressed restore, discard and cold boot.
- Dexador checkpoint (D144, 2026-12-18). A fresh Quicklisp compilation
  on a 16 GiB QEMU guest produced a 269,077,007-byte listener checkpoint
  packed into 158,529,447 bytes on a temporary 8 GiB store. A new guest
  resumed the saved evaluation with `dex:get` bound and `gc-verify` zero.
- Packed checkpoints (D144, 2026-12-18). `sls-listener-checkpoint` passed
  32 checks across four QEMU boots: save raw, restore and save with a
  200 MiB vector, resume with both sentinel bytes intact, discard and
  boot cold. The temporary store retained the original bank layout.
- Serial regression (D143, 2026-12-18). `run-tests.lisp --serial` passed
  1,560 host and 998 QEMU checks in one run, including weak pointers, SLS
  recovery and both USB keyboard configurations. One fresh SBCL per shard
  avoided the host immobile-page exhaustion seen in the single-process run.
- Compiler bootstrap (D143, 2026-12-18). `genesis-disk-fixed-point`
  passed all three checks under `-m 16384` in 2673 s. Stage 1 matched
  the host's 6,336,769-byte compiler FASL byte for byte; after loading it,
  Stage 2 reproduced Stage 1 exactly.
- Disk bootstrap (D143, 2026-12-18). The isolated `disk-fixed-point`
  rerun passed both checks in 118 s: the rebuilt disk matched the host's
  length and every MiB CRC. The first guest exited with an empty transcript;
  the unattended runner now stops polling when QEMU exits.
- Cold Dexador build (D143, 2026-12-18). A 16 GiB QEMU listener using
  a fresh ASDF cache on a data disk overlay quickloaded Dexador, fetched
  `DJOS-OK` (HTTP 200) with `:read-timeout 5`, reported `gc-verify` zero
  and unmounted cleanly. `runtime-build-fixed-point` passed all 90 checks.
- SLS remount (D143, 2026-12-18). `orthogonal-sls-pages` passed all four
  boots after correcting the test's stale slot-zero addresses on discovery.
  Pages written through an explicit mount were readable in slot one, including
  after replaying an interrupted commit with a torn primary anchor.
- Canonical heap (D143, 2026-12-18). All 66 focused checks passed across
  `canonical-heap`, `image-snapshot-lease`, `cffi-cages`, `linux-library-cages`,
  `glibc-library-cage` and `sls-listener-checkpoint`. On two CPUs with 16 GiB,
  the heap was backed above 4 GiB, first-touch faults occurred, and an 8 MiB
  vector survived a full collection above heap offset 4 GiB with `gc-verify`
  returning zero. Automatic SLS mounts no longer overlap the identity map.
- QEMU memory and Dexador (2026-12-18). With `-m 16384`, `genesis-disk-listener`
  and `quicklisp-genesis-disk` passed 58 checks, including replacing a stale
  same-length USOCKET setter and round-tripping its receive timeout. The old
  port reproduced undefined `(SETF TCP-STREAM-TIMEOUT)` on a data disk overlay.
  A cold 8 GiB build exhausted the Lisp arena; after checking the private copy
  with chkdsk, a 16 GiB boot reused the compiled dependencies, quickloaded
  Dexador and got HTTP 200 and `DJOS-OK` from a local server with `:read-timeout 5`.
- QEMU launcher (2026-12-18). Captured `go-qemu.ps1` arguments from another
  working directory: DJOS, 8192 MiB, graphical console, user networking,
  writable data and store disks and a read-only Linux disk. The plain headless
  launcher retained its defaults. No guest was started.
- Listener networking (2026-12-18). `sls-listener-checkpoint` saw DHCP before
  the cold prompt and before the restored evaluation. Removing the NIC before
  the next restore and cold boot left both usable offline. Together with
  `quicklisp-genesis-disk` and `genesis-disk-listener`, 89 QEMU checks passed.
- Hyper-V launcher (2026-12-18). From another working directory, `go-hyperv.ps1`
  with mocked Hyper-V commands selected DJOS, 8 GiB static RAM, the Default
  Switch and VMConnect, with boot, store, data and Linux in SCSI slots 0-3.
  This checked the launch configuration, not a live boot.
- Streaming heap snapshots (D142, 2026-12-18). `image-save-and-boot` saved
  and restored twice with a live 1.3U octet array, too large to duplicate
  below the 2.5U trigger. `image-snapshot-lease` checked a post-capture
  mutation against the original vector CRC, minor GC, major revocation and
  reacquisition on two CPUs. `sls-listener-checkpoint` and `image-disk-on-target`
  booted the streamed checkpoint and executable. The full `--selfhost` run
  passed 2,645 checks (1,558 host, 992 QEMU, 95 self-host), none skipped.
  The target reproduced the disk, runtime and compiler, including a second
  byte-identical native compiler build.
- TCP locking and timers (D104, 2026-12-18). `tcp-background-timers` retransmitted
  on a silent NIC while a second TCB was locked and no thread called `net-wait`;
  the worker retired after deregistration. `network-threads` served four connections
  concurrently. The TCP client, server and IPv6 network tests passed.
- Streaming snapshots and checkpoint dispatch (2026-12-18). `sls-listener-checkpoint`
  resumed a Quicklisp listener from a VHDX written in 64 KiB chunks. The FAT32
  `image-save-and-boot`, `genesis-disk-image` and executable `m8-exit` boots passed.
  `hypervisor-agnostic` observed the TCG serial request after a save hook;
  `orthogonal-sls-pages` forced the unregistered-backend path and verified a durable
  generation. This tests the guest signal, not host VM snapshot creation.

- Default HTTPS trust (2026-12-17). The rebuilt listener booted with the
  Linux VHDX read-only. Its Alpine CA bundle was 222,597 bytes. With no CA
  override, `cl+ssl:make-ssl-client-stream` verified `example.org` and the
  guest received `HTTP/1.1 200 OK` for `GET /`.

- Dexador HTTPS (D44, D141, 2026-12-17). On QEMU q35 with 3584 MiB,
  Quicklisp compiled `fast-http` on FAT32 and `dexador` after a clean reboot
  (one cold compilation exhausted the heap). HTTP GET and POST returned 200.
  The DJOS `cl+ssl` adapter drove Alpine OpenSSL 3 memory BIOs over DJOS TCP.
  With the test CA, the loopback server recorded TLS 1.3 GET and POST; Dexador
  returned 200 and `ok:` / `ok:hello`. A cached boot echoed 40,000 bytes
  across multiple records with the expected header and all 40,003 response
  bytes. An untrusted certificate and a wrong hostname failed verification
  (18 and 62). `quicklisp-genesis-disk`, `tcp-connections` and
  `linux-library-cages` passed 32 checks.

- Linux CFFI services (D141, 2026-12-17). `linux-library-cages` on Alpine musl returned zlib CRC 3421780262, SQL sum 42, denied a write without a grant, reported `SQLITE_BUSY` to a second writer and read 73 after closing and reopening the database in a fresh process. Stock OpenSSL matched SHA-256 of `abc`, returned random bytes and created a TLS context. A missing DSO, missing symbol and #UD left no pool-frame or GC verification delta. `glibc-library-cage` loaded Ubuntu libssl. The focused run including freestanding CFFI, Linux programs, large files, FAT32, RNG, ring 3 and runtime IR passed 134 checks. The normal QEMU listener mounted `data/djos-linux.vhdx` at `/linux/`, printed SQLite 3.48.0 and OpenSSL 3.3.3 and powered off. The self-host build reproduced all changed modules; only the same four D140 baseline differences remained.

- Isolated CFFI (D140, 2026-12-17). `cffi-cages` passed 12 checks on two QEMU CPUs with Clang/LLD DSOs using GNU and SysV hashes: invalid input, separate globals, integer and SSE overflow arguments, strings, allocation, scoped buffers, #PF/recycle inside a buffer and #UD/abort. After close, `gc-verify` and the change in pool frames were both zero. `ring3-thread`, `elf-program` and `ir-verifies-runtime` passed. `runtime-build-fixed-point` reproduced both CFFI modules and the initrd; the four differences in keystate, ps2-keyboard, hv-util and hypervisor also occurred on unmodified `cb2e9b4`.

- Large DMA reservation (D139, 2026-12-17). A 2 GiB Hyper-V listener had 603,279,360 bytes free after startup, allocated 500 MiB in one request and returned 0 from `gc-verify`. QEMU `sls-listener-checkpoint` measured 603,922,432 bytes free cold and 638,074,880 after both restores. `kernel-probes`, `assembler-matches-lap-for-the-kernel`, `m8-exit` (2 and 1.5 GiB) and `disk-fixed-point` passed.

- Checkpoint creation (D138, 2026-12-17). On the same disposable 8 GiB arena and 2 GiB Hyper-V VM, two `(checkpoint!)` calls took 34.456 and 34.096 s before, 1.000 and 0.993 s after. The writer copies heap and object payloads directly into the reserved image buffer in bounded pseudo-atomic sections, reuses unit CRCs, reserves sector padding up front and copies whole words to DMA. Both bank and descriptor flushes remain. A fresh boot restored the second checkpoint and its benchmark function. CLC-QEMU `virtio-blk`, `sls-listener-checkpoint`, `image-save-and-boot`, `genesis-disk-image` and `image-disk-on-target` passed 136 checks.

- Faster boot and restore (2026-12-17). The kernel uses slicing-by-eight IEEE CRC-32 for every existing check, `block-read` copies a DMA chunk in one pseudo-atomic `rep movs`, and the warm loader reuses parsed read-only FAT directories for the duration of the load. Same setup as below: Hyper-V cold 8.033 → 3.962 s, checkpoint 9.367 → 0.571 s (9.763 → 1.399 s from `Start-VM`); the five image checks took 139 ms combined. QEMU cold 9.391 → 5.293 s, checkpoint 11.092 → 2.439 s, saved image from the handed-off kernel's entry 5.956 → 1.798 s. These are individual runs, not guarantees. `kernel-probes` compared unaligned, empty, whole-word and tail CRCs with the Lisp implementation. `assembler-matches-lap-for-the-kernel`, `virtio-blk`, `fat32-volume`, `sls-listener-checkpoint`, `genesis-disk-image` and `disk-fixed-point` passed.

- Boot timing (D138, 2026-12-17). `(boot-timings)` on a 2 GiB Hyper-V VM with a disposable 8 GiB arena measured 8.033 s from EFI entry to cold listener readiness (5.357 s in volume modules). Restore took 9.367 s from EFI entry, 9.763 s from `Start-VM`: 13 ms reading the bank, 8.378 s across the five image checksum/validation stages, 540 ms computing the bundle CRC, 25 ms relinking, 73 ms installing the heap and 36 us restoring the stack. CLC-QEMU `sls-listener-checkpoint` and `genesis-disk-image`: stage deltas were nonnegative and summed to the final elapsed time on two cold, two resumed and one saved-image boot. The latter measured 5.956 s from the handed-off kernel's entry. `layouts` and `assembler-matches-lap-for-the-kernel` passed.
- QEMU listener shutdown (2026-12-17). After syncing the store and unmounting volumes, the listener requests UEFI shutdown on QEMU's `BOCHS BXPC` FADT, including under WHPX where CPUID reports Hyper-V. `genesis-disk-listener` checked a clean data disk and QEMU exit status zero without host termination. `run-qemu.ps1 -Headless -NoDataDisk` also returned to the host on `(quit)`.
- Hyper-V checkpoint timing (D138, 2026-12-17). On a disposable arena the relay reported `Boot to checkpoint restore: 9.704 s` before a resumed form slept for two seconds and printed 42. With the previous runtime it reported `Boot to restored REPL: 12.903 s` after the result. Neither initial boot printed a timing line. CLC-QEMU `sls-listener-checkpoint` checked marker ordering on two restores and absence on initial boot and after discard.
- Hyper-V restore relay (D138, 2026-12-17). `run-hyperv.ps1` mistook `DJOS: genesis: heap moved by ...` for a halt and powered off after one quiet second. Match complete genesis lines only and exclude relocation progress. Checked every prefix of the four progress messages and verified fatal messages still match. A fresh Hyper-V boot returned `T` from `(checkpoint!)`, slept silently for five seconds, printed `42` and returned to the prompt before `(quit)`.
- Native Hyper-V listener recovery (D138, 2026-12-17). A 2 GiB generation 2 VM with a disposable fixed 8 GiB arena on SCSI 0:1 printed `SAVED 89` and then slept in another form. After `Stop-VM -TurnOff` without `quit`, an ordinary launch staged the 59,373,647-byte image from disk and printed `RESUMED 89` using the saved lexical list and dynamic `*print-base*`. No Hyper-V saved state was used. Discarding the checkpoint restored a fresh listener. The same sequence passed with a clean shutdown. Paced redirected COM1 input to prevent losing the beginning of long forms.
- Cold listener checkpoints (D138, 2026-12-16). CLC-QEMU `sls-listener-checkpoint` booted the Quicklisp listener four times with one 8 GiB arena disk. A lexical value and dynamic binding gave `SAVED 89`, then `RESUMED 89` in a fresh process; the next checkpoint superseded the first and recovered a list (`latest 101`). Discarding it restored a fresh listener. `corpora`, `assembler-matches-lap-for-the-kernel`, `page-faults`, `orthogonal-sls-pages` and `single-level-store` also passed. Native listener resumption was not tested on Hyper-V.
- Arena checkpoint recovery and Hyper-V saved state (D138, 2026-12-16). CLC-QEMU `orthogonal-sls-pages` discarded uncommitted evictions, recovered a partially replayed generation with a torn primary, then committed again. `sha256-matches-fips` passed. Hyper-V `-Suspend` and `-Resume` preserved a lexical list across a sleeping expression (result 104); an ordinary launch refused to replace the saved VM. After a separate page checkpoint, a cold boot recovered generation 1 and byte 185. Windows independently verified the guest's SHA-256 anchor digest.
- Orthogonal arena pager (D138, 2026-12-16). CLC-QEMU `orthogonal-sls-pages` rejected an out-of-range interval and a boot mapping, evicted through two frames on two CPUs, and recovered three bytes after discovery on a second boot. On Hyper-V, `tools/format-sls.lisp` created an 8 GiB fixed VHDX; two listener boots with 2 GiB RAM found SCSI LUN 1 and recovered 185 at the last byte after quit. This checks persistence of pages, not CPU resumption.
- Single-level store checkpoint anchor (D137, 2026-12-16). Sector zero now holds a root address, generation and open flag (`store-root`, `store-checkpoint!`, `store-shutdown!`). CLC-QEMU `single-level-store` committed generation 1 with a root, rejected a root outside a segment, restored root and generation after a boot that never shut down (reporting the unclean end), then mounted again after `store-shutdown!`.
- Single-level store (D137, 2026-12-16). CLC-QEMU `single-level-store` on two CPUs forced three pages through two frames, checked a shared write, a guard fault, eviction, re-dirtying and a pointer across boots, then rejected a damaged directory. On the verified zero-filled 500 GiB fixed VHDX, a listener wrote 87 through `>root` into `>scratch` + 4121, evicted and read it back, then wrote 93 and quit. A fresh listener discovered both segments and followed the saved pointer to 93. Both probe values were cleared. With a disposable qcow2 overlay, a segment spanning the remaining space recovered byte 201 at the disk's last address after eviction and a cold boot with 2 GiB RAM.
- Ctrl-C on the listener's programs (2026-12-16). `run-program` now defaults `:terminal` to true when the listener calls it (`*debugger-interactive*`), the call waits and `:output`/`:error-output` are not given, so the console's input thread delivers Ctrl-C as SIGINT to any foreground program, not only those started with `:terminal t`. Programs run elsewhere (tests, `:wait nil`, redirected streams) keep the old behaviour (stdin at end of file). CLC-QEMU `ctrl-c-spinning-program` (busybox `sh -c 'while :; do :; done'`, a ring-3 loop that never reads or yields, started without `:terminal`) ends with `(NIL 2)` and the listener answers again; `interactive-shell` still passes. `interrupt-thread` stays for Lisp threads (D135), which skips ring-3 threads by design.
- IPv6 (2026-12-16): dual stack in clc-runtime/net6.lisp: link-local by EUI-64 with DAD, SLAAC plus default router and RDNSS from router advertisements, Neighbor Discovery, ICMPv6 echo, UDP, TCP and AAAA over IPv6 sharing the IPv4 code. CLC-QEMU `ipv6-network` (ping of fec0::2, UDP echo through the host's ::1) and CLC-QEMU `ipv6-addresses` pass; `udp-dhcp-dns`, `tcp-connections`, `tcp-server`, `http-server` and `kernel-probes` still pass (`virtio-net-ping`'s NIC-VECTOR checks call a `%nic-vector` that no longer exists: stale before this change). No DHCPv6, privacy addresses or lifetime expiry.
- Cryptographically strong random numbers (2026-12-15): clc-runtime/random.lisp (warm module after `threads`) adds a ChaCha20 CSPRNG with fast key erasure, seeded and reseeded (every MiB) from a sponge pool over ChaCha's permutation fed by RDSEED/RDRAND (CPUID-gated; a hypervisor may hide them) and TSC jitter; `secure-random-octets`, `secure-random-integer` (rejection sampling), `secure-random-bits`, `add-entropy`, `random-reseed`, `random-entropy-source` (:NONE, :JITTER or :HARDWARE; jitter alone carries no strength proof). `make-random-state t` and the boot's `*random-state*` now take random seeds (`random-initialize`, called by the listener and as an init hook); the generator's state is per boot (`*boot-state*`) and thread safe (a mutex). CLC-QEMU `secure-random` (ChaCha20 all-zero known-answer, TCG and default accelerator).
- Hypervisor abstraction (2026-12-15): clc-runtime/hypervisor.lisp detects the hypervisor and dispatches to registered backends (hyperv.lisp, hypervisor-qemu.lisp for KVM and TCG), so the runtime runs on bare metal, QEMU or Hyper-V alike; CLC-QEMU `hypervisor-agnostic` boots under TCG and the default accelerator. Hypervisor detection and Hyper-V enlightenment (clc-runtime/hyperv.lisp; kernel.lisp `:hv-crash-report`). `detect-hypervisor` reads CPUID 1 ECX bit 31 and the leaf #x40000000 signature; `hypervisor-start` (the listener calls it) logs `[DJOS-HAL] ...`, registers the guest OS ID and the hypercall page under Hyper-V. The fatal-exception panic writes the crash MSRs #x40000100-#x40000105 when CPUID offers them (EDX bit 10 of leaf #x40000003). Feature bits follow the TLFS/Linux values (EAX bit 5 hypercall MSRs, bit 9 reference TSC). Verified: WHPX boot reports :HYPER-V, TCG reports :UNKNOWN with no-op reporting, kernel-stops passes.
- Graceful shutdown under Hyper-V (2026-12-15, D134). clc-runtime/hv-util.lisp serves the heartbeat and shutdown integration channels. On the Hyper-V VM: both channels open, Get-VMIntegrationService shows Heartbeat and Shutdown OK (they were No Contact while replies carried icflags 3 instead of 5), and Stop-VM DJOS -Force (no -TurnOff) returned in 0.6 s with the VM Off and no error; before the fix it failed with 'failed to change state'. A request with flags 1 (Stop-VM) is a shutdown, not a restart. Not covered by a test: there is no Hyper-V under QEMU.

- Doom on Hyper-V (2026-12-15, D133). A statically linked doomgeneric (`doom_djos`, 640x400 at scale 1, stride from `line_length`, raw terminal mode, non-blocking stdin, real `nanosleep` and `clock_gettime`) runs from `/data/doomgeneric/` with `run-program ... :terminal t`: the picture is clean, and Escape, Enter and arrows driven through the VM's synthetic keyboard (WMI) work, also with `:wait nil` after `console-held?`. `busybox od -c` on the terminal still reports a read error (open).
- `/dev/fb0` (D133). CLC-QEMU `fb0-device` (clc-test.lisp, `fb0-elf`) runs a ring-3 program that opens it, reads both screen structures, maps the framebuffer shared and writable, stores and reads back a pixel, gets -ENOTTY for another ioctl and unmaps; `elf-program`, `process-lifetime`, `threads-and-signals` and `busybox-on-volumes` still pass.
- Structured keyboard events (D132). Host CLC tests (clc-keyboard.lisp) cover the chorded events, the set-1 decoder with E0/E1 keys, the VT100 transcoder and a golden check of every layout against the keymap tables; CLC-QEMU `interactive-shell`, `genesis-disk-listener` and `usb-keyboard` pass. Hyper-V is untested.
- Data disk paths (2026-12-13). With the process directory different from
  PowerShell's location, both launchers resolved relative `-DataDisk` paths
  in the latter, including a nonexistent file, and preserved absolute paths.
  A read-only Windows mount confirmed the WineMine executable's pinned hash.

- Hyper-V mouse (D127, 2026-12-13). `test-hyperv-genesis.ps1` passed 22 checks.
  `Msvm_SyntheticMouse` moved the pointer and clicked left and right; guest
  hooks saw the coordinates, presses and releases. After stop and restart at
  half size, the next move scaled correctly without replaying a stopped click.
  CLC-QEMU `ps2-mouse-winemine` passed all 13 checks.

- A PS/2 mouse (D124, 2026-12-13). CLC-QEMU `ps2-mouse-winemine` (13 checks): QEMU's PS/2 mouse
  plays Wine's Minesweeper.
  - The guest asks for moves and buttons on its serial line. The host's poll sends them through the
    monitor (`mouse_move`, `mouse_button`).
  - The pointer starts at (320 240) and reaches each target exactly.
  - A left click opens cell (4,4); a right click flags the first covered cell; a click on the close
    box ends the program with exit code 0, its windows gone.
  - The screendump has the pointer's black tip and white inside where the guest says it is.
  - `winemine-program` parks the pointer outside the mine field before its checksum.
  - The keyboards still work: `genesis-disk-console`, `usb-keyboard`, `interactive-shell` pass.
  - Full run with `--selfhost` (WHPX): exit 0, no failures. CLC 291; CLC-QEMU 34 + 303 + 225 + 219
    + 215; self-host 2/3/56.
- Win32 GUI programs in ring 3 (D123, 2026-12-13). CLC-QEMU `winemine-program` (21 checks): Wine
  8.0's Minesweeper (`winemine.exe` from Debian's libwine 8.0~repack-4, both pinned by SHA-256;
  MinGW-built against ucrtbase; 41 USER32, 6 GDI32, 5 ADVAPI32 functions) runs on a 640x480 Bochs
  screen.
  - CreateWindowExW calls its window procedure back (WM_NCCREATE, then WM_CREATE). Inside that it
    loads its three bitmaps, string table (English chosen) and menu, then calls MoveWindow and
    RedrawWindow, which call back again.
  - The window stands at the registry's position: "WineMine" on the screen's text grid, the menu
    bar "Game Help".
  - The guest reads the board by matching screen tiles against the mines bitmap: 81 covered cells
    and the smiling face. A click on cell (4,4) opens it; a right click flags a covered cell; F2
    (the accelerator) starts a new game with all cells covered again.
  - A click on the close box ends the program with exit code 0. Its windows leave the screen, and
    the registry holds what SaveBoard wrote (Xpos 248, Difficulty 0, Name1 "Nobody").
  - The host's screendump after the click has the title and the same mine field, pixel for pixel
    (a checksum over 144x144 pixels).
  - Full run with `--selfhost` (WHPX): exit 0, no failures. CLC 291; CLC-QEMU 34 + 303 + 212 + 219
    + 215; self-host 2/3/55.
- Win32 console programs in ring 3 (D122, 2026-12-13). CLC-QEMU `tcc-program` (6 checks): the Tiny C
  Compiler 0.9.27's official win64 build (`tcc.exe` and `libtcc.dll`, both MinGW-built with TLS
  directories; pinned by SHA-256, its include/ and lib/ in the initrd under `/w/tcc/`, which is
  `C:\tcc`) runs on the Win32 personality.
  - `tcc -v` prints "tcc version 0.9.27 (x86_64 Windows)".
  - `tcc -run C:\hello.c world` compiles the program in memory and runs it. The headers come from
    `C:\tcc\include`; `libtcc1-64.a` and `msvcrt.def` from `C:\tcc\lib`. LoadLibraryA and
    GetProcAddress give msvcrt's functions, and VirtualProtect makes the code executable. Output:
    "hello from tcc: argc 2, sorted 1 3 5 7 9, 0.667, world" (qsort calls the program's comparison
    function, `%.3f`); exit code 42.
  - `tcc -o C:\hello.exe C:\hello.c` writes a PE file, which `run-windows-program` then runs with
    the same output.
  - Afterwards the frame pool is back to 0.

  The first boots found:
  - the initrd's files were read as UTF-8 (`w-file-octets` reads byte characters as bytes);
  - tcc's own C runtime imports msvcrt's `__argc`, `__argv` and `_environ` as data.

  CLC `win32-ring3-golden-bytes`, `assembler-matches-lap-for-the-kernel`, `elf-program`,
  `ring3-state-preserved`, `process-lifetime`, `threads-and-signals`, `busybox-on-volumes`,
  `go-program`, `system-call-cost`, `shell-scripts`, `dynamic-programs`, `glibc-programs`,
  `job-control`, `nt-bridge` and `nt-edu` pass with the kernel writing ring 3's GS base.

  Full run with `--selfhost` (WHPX): no failures. CLC-QEMU 962 checks in 5 shards; CLC 291; the
  self-host fixed points 2, 3 and 54 checks (win32.lisp is a warm module the target rebuilds).
- NT drivers, N2: IRQL, DPCs, timers and interrupts (D121, 2026-12-13). CLC-QEMU `nt-edu` (10
  checks) runs a WDM driver LAP assembles against QEMU's `-device edu` (PCI 1234:11E8) on one CPU.
  The test routes the device's MSI to a vector of its own.
  - ATTACH maps BAR 0 with MmMapIoSpace, connects the interrupt with IoConnectInterrupt and reads
    the identification register #x10000ED.
  - FACTORIAL 5 and 10 give 120 and 3628800. The edu device raises the interrupt; the ISR runs at
    the vector's IRQL (CR8 = vector >> 4), acks and queues the DPC; the DPC runs at IRQL 2 and
    sets the synchronization event that KeWaitForSingleObject waits for.
  - A 20 ms KeSetTimer fires its DPC once, and the wait on the timer succeeds.
  - KeAcquireSpinLockRaiseToDpc and KeReleaseSpinLock: CR8 reads 0, 2, 0.
  - The liveness register inverts #x12345678.
  - HOLD: a driver spinning about 60 million TSC counts at DISPATCH_LEVEL leaves another thread's
    counter unchanged (no preemption). At PASSIVE_LEVEL the counter moves.
  - Unload disconnects the interrupt and deletes the device.

  The first boot found that an interrupt arriving before the interrupt thread first ran was
  missed: the baseline count is now taken at connect time. `nt-bridge-golden-bytes` (24 checks
  now), `nt-driver-entry`, `nt-bridge`, `threads`, `threads-smp`, `kernel-stops`, `stack-guards`,
  `process-lifetime`, `threads-and-signals`, `shell-scripts`, `completion-ports`,
  `driver-failures`, `kernel-lock-sections` and `assembler-matches-lap-for-the-kernel` pass.

  Full run with `--selfhost` (WHPX): no failures. CLC-QEMU 956 checks in 5 shards; CLC 289; the
  self-host fixed points 2, 3 and 53 checks.
- NT drivers, N1: the bridge (D120, 2026-12-13).
  - CLC `nt-bridge-golden-bytes`: the 9 stubs in nt.lisp equal their LAP source.
  - CLC-QEMU `nt-bridge` (11 checks), with `-smp 2` and a driver LAP assembles:
    - DriverEntry's DbgPrint, with five arguments (one on the stack), formats `%s %d %x %wZ` into
      "DjosTest: entry N1 -5 beef \Registry\...\Services\DjosBridge".
    - IoCreateDevice, with seven arguments, makes `\Device\DjosTest`.
    - An IOCTL comes back completed with each byte plus 1. The pool block holds the input over its
      #x5A fill.
    - An unknown IOCTL gives STATUS_INVALID_DEVICE_REQUEST.
    - A driver loop of 40 rounds (pool allocate and free, DbgPrint, a Lisp export that collects)
      leaves the pool as it was, with at least 40 collections.
    - KeBugCheckEx unwinds the caller as `nt-bugcheck` #xDEAD (1 2 3 4). The next IOCTL is served.
    - Five full collections run, and `gc-verify` finds nothing, while another thread spins in the
      driver. That thread then returns 7.
    - A driver writing its own `.text` ends only its thread. The byte stays #x48.
    - DriverUnload frees the block and deletes the device: the pool is back to its count.
  - `nt-driver-entry`, `page-faults`, `memory-regions`, `memory-regions-smp`, `mapped-files`,
    `threads`, `threads-smp`, `stack-guards`, `kernel-stops`, `stack-exhausted`,
    `completion-ports`, `driver-failures` and `assembler-matches-lap-for-the-kernel` pass.
  - Full run with `--selfhost` (WHPX): no failures. CLC-QEMU 946 checks in 5 shards; CLC 274; the
    self-host fixed points 2, 3 and 53 checks.
- NT drivers, N0: the PE loader (D119, 2026-12-13). CLC-QEMU `nt-driver-entry` (11 checks)
  builds a driver with LAP. LAP gained the NATIVE subsystem: `write-pe-image :native`, with
  `build-import-section` for ntoskrnl.exe and a `.reloc` section with one DIR64 entry. The test
  loads the driver on the target. It checks:
  - the protections: headers read, `.text` read and execute, `.rdata` read, `.data` and `.idata`
    read and write, `.reloc` read;
  - that DriverEntry returns STATUS_SUCCESS, after DbgPrint's message, a UNICODE_STRING made by
    RtlInitUnicodeString (10 and 12 bytes, its buffer), KeGetCurrentIrql's PASSIVE_LEVEL, the
    relocated pointer, and DriverUnload set;
  - that the default dispatch routine answers STATUS_INVALID_DEVICE_REQUEST;
  - that writing `.text` from Lisp is a `memory-fault-error`;
  - that a driver importing `NoSuchExport` is refused with the name and leaves no region.

  Full run with `--selfhost --lap` (WHPX): no failures. CLC-QEMU 935 checks in 5 shards; the
  self-host fixed points 2, 3 and 53 checks (`nt.fasl` among the warm modules).
- Boot heap layout and free regions (D118, 2026-12-13): `test-hyperv-pcid.ps1` (elevated), in a
  Hyper-V generation 2 VM with 4 processors and 2 GiB.
  - Before the change:
    - the boot heap ran to #xF404000, past its limit #xF000000 (static space): thread 0's stack top
      and the per-CPU page lay inside static space;
    - no frames and no thread area were left: `run-program` failed with "No memory left for an
      address space".
  - The memory map (a temporary probe): conventional memory at #x72A000-#x4400000 (61 MiB), unused;
    #x490B000-#x7D2C5000 holds the boot heap, then static space and the arena.
  - After the change:
    - the boot heap ends at #xEA04000, with a DMA pool of about 123 MiB;
    - regions #x800000-#x4400000 and #x7EC00000-#x7EE00000 are recorded;
    - busybox `sh` ran CLC-QEMU `shell-scripts`'s script 6 times, then 4 processes ran at once 4
      times over (a loop of 20 `true`, then `sha256sum`), and the frame pool came back where it
      started: 11 of 12 checks. The twelfth is PCID, which Hyper-V on this host does not offer (see
      validation-kernel-and-compiler.md, D90).
  - CLC-QEMU under WHPX: `high-frames`, `threads`, `threads-smp`, `tlb-generation-smp`,
    `stack-guards`, `kernel-stops`, `memory-regions-smp`, `process-lifetime`, `shell-scripts`,
    `busybox-on-volumes`, `kernel-lock-contention` and `shared-file-pages` passed (139 checks).
  - Full run with `--selfhost` (WHPX): no failures. CLC-QEMU 924 checks in 5 shards, the 3 self-host
    fixed points, CLC 265.
- Kernel lock measured (D117, 2026-12-13): CLC-QEMU `kernel-lock-contention` (17 checks, WHPX, 19 s,
  `-smp 4`). Four threads ran each workload at once. Percentages are of four CPUs' time; "held" is
  of one CPU's.
  - Before the polling shootdown:
    - regions: 49% of acquisitions waited, and waits outside collections took 27.6%;
    - processes: 47% waited, 34.5% outside collections;
    - shootdowns took 1.2-1.35 million cycles each, 82% and 63% of the time the lock was held.
  - After:
    - small objects: 8.6% waited, 5.8% outside collections;
    - large vectors: 4.2% waited, 0.03% outside collections (their waits are collections: 87);
    - regions: 19.9% waited, 3.7% outside collections, shootdowns 25,000 cycles;
    - processes: 14.4% waited, 2.5% outside collections, shootdowns 50,000 cycles.
  - The lock stays whole.
  - Full run with `--selfhost` (WHPX): no other failure. CLC-QEMU's 5 shards ran 918 checks, the
    3 self-host fixed points passed, and CLC passed 265 checks. The test itself failed once: fiveam's
    `is` evaluates both arguments of an `or`, so `(/ 0 0)` was computed; it passed on rerun once fixed.
- Guard unmaps shot down synchronously (D116, 2026-12-13): CLC-QEMU `tlb-generation-smp` (6 checks, WHPX, 11 s, `-smp 4`).
  - 6 threads on new areas made 6 unmaps and 6 shootdowns, and 6 more on reused areas none.
  - With the unmaps returned, every one of the 4 CPUs was at the generation: `(0 0 0 0)`. Under
    D64 one CPU could stay behind until its next switch.
  - Also passed: `threads-smp` 14, `memory-regions-smp` 29, `stack-guards` 11 and
    `kernel-lock-sections` 8.
- APPLY checks the stack limit (D115, 2026-12-13): CLC-QEMU `stack-exhausted` (10 checks, WHPX, 15 s).
  - `(apply #'list (make-list 2000000))` (16 MB of arguments) signals CONTROL-STACK-EXHAUSTED and is
    caught on thread 0 and on another thread, and the limit is armed again afterwards.
  - Before, the pushes ran into the guard: the thread ended, and thread 0 halted. 400,000 arguments
    fit in thread 0's 8 MiB stack.
  - Also passed: the whole run (`--selfhost`), with no failures in any suite. CLC-QEMU had 906 checks
    in 5 shards, `genesis-disk-listener` and `image-save-and-boot` among them. CLC-SELFHOST
    `disk-fixed-point`, `genesis-disk-fixed-point` and `runtime-build-fixed-point` 52 passed, and so
    did the host suites.
- Stack overflow signals CONTROL-STACK-EXHAUSTED (D115, 2026-12-13): CLC-QEMU `stack-exhausted` (10 checks, WHPX, 10 s, `-smp 2`).
  - On thread 0 and on another thread, the same sequence gave
    `(T (:CAUGHT "CONTROL-STACK-EXHAUSTED" 0) T (:CAUGHT ...) :CLEANED (:CAUGHT ...) :GLOBAL T)`:
    - the limit was armed, and HANDLER-CASE caught the overflow;
    - the limit was armed again after the unwind;
    - an UNWIND-PROTECT cleanup ran;
    - a recursion that binds a special at every level was caught, and the special was back to
      `:GLOBAL`.
  - Unhandled, the overflow ended its thread ("failed: Control stack exhausted"). A HANDLER-BIND
    handler that recursed again ended its thread too (`:DIED`).
  - Afterwards an overflow was still caught, a thread still ran, `gc-verify` gave 0, and one
    thread was left.
  - `genesis-disk-listener` (45 checks): `(deep 0)` at the listener, with DEEP compiled from a file,
    entered the debugger, and its backtrace named DEEP. `:a` returned to the listener, where a second
    overflow was caught.
  - The debugger's table of code names was made once and kept. Functions linked after the first
    backtrace were named after older ones (DEEP showed as `PROCLAIM-SPECIAL`). It is made again when
    the number of linked units changes, and at an image's start (`*boot-state*`).
  - Also passed:
    - `kernel-stops`: thread 0's unhandled overflow is reported.
    - `threads`, `stack-guards` (its edge cases now switch the soft limit off) and
      `image-save-and-boot` 34.
    - The whole run (`--selfhost`): CLC 265, CLC-QEMU 906 checks with one failure (this test's
      first backtrace check, fixed above), and CLC-SELFHOST `disk-fixed-point`,
      `genesis-disk-fixed-point` and `runtime-build-fixed-point` 52, with every function's new
      entry check.
- Guard-page audit (D114, 2026-12-13; M9 hardening): CLC-QEMU `stack-guards` (11 checks, WHPX, 13 s, `-smp 2`).
  - Threads recursed to a set distance above their stack's end, then called `(%gc 0)`. 64 KiB above
    the end the collection ran (`:OK`). At 4096, 512, 128 and 32 bytes each thread ended alone.
    Before the change, a collection 192 bytes above the end faulted in the guard inside the collector
    and the machine hung with the world stopped.
  - `make-list` of 300,000 conses near the end gives `(300000 :DIED :DIED)`.
  - A thread that spins 18 KiB above the end (between the two reserves, so only the timer's
    interrupts arrive) ends: `:DIED`. The unchanged kernel let it finish (`:OK`).
  - Lisp overflows end the thread too: plain recursion, consing recursion, and APPLY of a
    400,000-element list.
  - 30 overflows in 10 rounds all ended their threads. Afterwards the timer ticked, four threads
    worked, `gc-verify` gave 0 and one thread was left.
  - Also passed: the whole run (`--selfhost`), CLC-QEMU 891 checks in 5 shards with no failures,
    `kernel-stops`, `threads`, `threads-smp`, `threads-and-signals` and `network-threads` among them,
    and CLC-SELFHOST `disk-fixed-point`, `genesis-disk-fixed-point` and `runtime-build-fixed-point`.
- VT-d tables outside the domain (D113, 2026-12-13; M9 hardening): CLC-QEMU `iommu` (16 checks, WHPX, 17 s).
  - The root table lies outside the DMA pool (`TABLES-OUTSIDE T`).
  - An AHCI read with the root table as its buffer left the table as it was, and gave one fault
    naming it (`ROOT-KEPT T (T)`); the disk read again (`ROOT-AGAIN 55`).
  - Also passed: `usb-keyboard` 15 (the listener under `intel-iommu`) and CLC-SELFHOST
    `runtime-build-fixed-point` 52.
- The listener starts VT-d (D112, 2026-12-13; M9 hardening): CLC-QEMU `usb-keyboard` (15 checks, WHPX, 30 s).
  - The hub session's machine has `intel-iommu`. The listener printed "DJOS: IOMMU: 1 VT-d unit ...",
    typing came through the xHCI controller's translated DMA, and
    `(list :faults (iommu-faults) (getf (iommu-status) :translating))` gave `(:FAULTS NIL T)`.
  - The first session, without an IOMMU, printed no IOMMU message and gave `(:FAULTS NIL NIL)`.
  - Also passed: `genesis-disk-listener` 41, `interactive-shell` 7, `genesis-disk-image` 37 and
    CLC-SELFHOST `runtime-build-fixed-point` 52.
- Virtio through the IOMMU (D111, 2026-12-13; M9 hardening): CLC-QEMU `iommu` (13 checks, WHPX, 17 s).
  - The test adds virtio-blk and virtio-net with `iommu_platform=on`.
  - The virtio-blk disk wrote 2 sectors and read them back through the domain.
  - A virtio-blk read into a frame outside the pool left `12345678` and was recorded as a write fault
    from the virtio function, naming that frame; the disk read again.
  - virtio-net got 10.0.2.15 by DHCP and 2 of 2 pings answered, with no faults.
  - Without an IOMMU nothing changed: `virtio-blk` 14, `virtio-blk-intx` 14, `virtio-net-ping` 10,
    `udp-dhcp-dns` 9, `tcp-connections` 9, CLC-SELFHOST `runtime-build-fixed-point` 52.
- VT-d DMA remapping (D110, 2026-12-13; M9 hardening): CLC-QEMU `iommu` (7 checks, WHPX, 15 s,
  `-device intel-iommu,intremap=off`).
  - "1 VT-d unit (FED90000), 3-level tables, 5374 pages of DMA pool from 1B02000 to 3000000 mapped;
    translation on".
  - The AHCI disk read through the domain.
  - With the port's buffer swapped for a frame of the frame pool, a read left the frame's
    `12345678` as it was, and `iommu-faults` gave `(("0:31.2" T T))`: the AHCI function, that frame,
    a write.
  - The disk read again afterwards.
  - QEMU's AHCI reports the blocked command as done, so the test does not expect an error.
  - Full suite with `--selfhost` passed, 0 failures: CONSTANTS 152, GC-SIM 28, GC-GEN-SIM 192,
    SYSRAW 47, DISK 127, CLC 265; CLC-QEMU 34 + 213 + 187 + 247 + 186; CLC-SELFHOST
    disk-fixed-point 2, genesis-disk-fixed-point 3, runtime-build-fixed-point 52.
- USB hubs (D109, 2026-12-13; M9): CLC-QEMU `usb-keyboard` (11 checks, WHPX, 31 s).
  - The first session, keyboard and mouse on root ports, is as in D106.
  - The second puts both behind `usb-hub` on root port 1 (mouse on its port 1, keyboard on port 2):
    "3 devices; HUB; MOUSE; KEYBOARD", and `usb-devices` gave
    `((:HUB :FULL 0 NIL) (:MOUSE :FULL 1 NIL) (:KEYBOARD :FULL 2 T))`.
  - `(* 6 7)` and `(length "Hello, USB")` typed with `sendkey` gave 42 and 10 through the keyboard
    behind the hub.
  - QEMU's hub is full speed, so the TT fields stay 0 here: the high-speed hub path is untested.
  - The hub session first printed nothing: both sessions used port 45970, and it now has 45972.
  - Also passed: `genesis-disk-listener` 41 and CLC-SELFHOST `runtime-build-fixed-point` 51.
- Code read-only and executable (D108, 2026-12-13; M9 hardening): CLC-QEMU `data-no-execute` (7 checks, WHPX).
  - A RET in code memory (`%code-allocate`, 16-byte-aligned), written through the alias, runs and
    returns; a write at the code's own address ends its thread with exception 14.
  - A RET in a DMA buffer, in a heap octet vector and in NIL's words each end their thread with
    exception 14.
  - The first full run failed in 7 tests, from two faults:
    - The alias's tables were taken from the boot heap after `:heap-next` had been recorded, so thread
      areas reused them. Listener and Quicklisp disks panicked writing through the alias at boot-volume
      load.
    - Under WHPX the guest sees Hyper-V's CPUID leaves, so StorVSC's probe made the hypercall page with
      `%dma-allocate` and called it: a panic executing a page-aligned DMA address in `virtio-blk`,
      `large-files`, `shared-file-pages` and the Quicklisp tests. It is now code memory
      (`hv-code-page`).
  - A probe printing the pool's bounds (dma-next 1CF2000, limit 3000000, code from 30E8240 up) placed
    the faulting page in the DMA buffers allocated while block devices attached.
  - After both fixes the full suite with `--selfhost` passed, 0 failures: CONSTANTS 152, GC-SIM 28,
    GC-GEN-SIM 192, SYSRAW 47, DISK 127, CLC 265; CLC-QEMU 34 + 209 + 242 + 189 + 181; CLC-SELFHOST
    disk-fixed-point 2, genesis-disk-fixed-point 3, runtime-build-fixed-point 51.
- Heap no-execute (D107, 2026-12-13; M9 hardening): CLC-QEMU `data-no-execute` (5 checks, WHPX, 14 s).
  - A RET in the DMA pool returns.
  - The same byte in a heap octet vector, called on another thread, and a call to NIL's words in static
    space each end their thread with exception 14; thread 0 goes on.
  - Against the kernel before D107 the test fails as it should: the heap's RET returns, and NIL's words
    are exception 6.
  - The first draft jumped into `make-array`'s array header rather than its octet vector.
  - Full suite with `--selfhost` passed, 0 failures: CONSTANTS 152, GC-SIM 28, GC-GEN-SIM 192,
    SYSRAW 47, DISK 127, CLC 265; CLC-QEMU 34 + 209 + 242 + 187 + 181; CLC-SELFHOST
    disk-fixed-point 2, genesis-disk-fixed-point 3, runtime-build-fixed-point 51.
- USB keyboards (D106, 2026-12-13; M9): CLC-QEMU `usb-keyboard` (6 checks, WHPX, 16 s).
  - The listener disk booted with `qemu-xhci`, `usb-kbd` and `usb-mouse`, and the listener said
    "xHCI at 0:2.0, 8 ports, 2 devices; KEYBOARD; MOUSE".
  - `(* 6 7)` and `(length "Hello, USB")`, typed with the monitor's `sendkey`, reached the listener
    through the USB keyboard's boot reports, Shift included: 42 and 10.
  - `usb-devices` gave `((:KEYBOARD :HIGH T) (:MOUSE :HIGH NIL))`: QEMU attaches both at high speed,
    and the keyboard counted reports.
  - The first run failed: a `defun xhci-command` had replaced the accessor of the struct's `command`
    slot, so `usb-start` signalled "Wrong number of arguments". The slot is now `command-ring`.
  - Also passed: `genesis-disk-listener` 41 and CLC-SELFHOST `runtime-build-fixed-point` 51.
- e1000 driver (D105, 2026-12-13; M9): CLC-QEMU `e1000-network` (52 checks, WHPX, 49 s).
  - `check-http-server` ran on `-device e1000`: "e1000 100e at 0:2.0 (INTx)", an 82540EM on its
    level-triggered line.
  - It ran on `-device e1000e`: "e1000 10d3 at 0:2.0 (MSI)", an 82574L.
  - Each run: DHCP, the eight HTTP requests (100,000 bytes up, 200,000 down) and two pings, all
    answered.
  - `http-server` (virtio-net, 26) still passes.
  - The ping now follows the serving. Put first, the host's first connection reached a guest not
    yet listening; the reset did not close QEMU's end, and the host waited out its 60 s timeout.
    With a 5 s timeout instead, an abandoned attempt was later accepted and took one of the eight
    connections.
  - CLC-SELFHOST `runtime-build-fixed-point` 50 (the new module adds a check).
- Network lock (D104, 2026-12-13; M9): CLC-QEMU `network-threads` (4 checks, `-smp 2`, WHPX, 18 s).
  - Four guest threads accepted from one listener and served twelve host connections made at once.
    Each connection uploaded 50,000 bytes and got `GOT 50000 0` back, and each worker served 3.
  - A fifth thread meanwhile got all 8 of its pings to the gateway answered.
  - Up to 4 connections were being served at once.
  - Also passed: `http-server` 24, `tcp-server` 15, `tcp-connections` 9, `udp-dhcp-dns` 9 and
    `virtio-net-ping` 10.
  - The full suite with `--selfhost` passed: CONSTANTS 152, GC-SIM 28, GC-GEN-SIM 192, SYSRAW 47,
    DISK 127, CLC 265, CLC-QEMU 34 + 202 + 194 + 150 + 208, and CLC-SELFHOST `disk-fixed-point` 2,
    `genesis-disk-fixed-point` 3, `runtime-build-fixed-point` 49.
- HTTP server (D103, 2026-12-13; M9): CLC-QEMU `http-server` (24 checks, WHPX, 21 s).
  - `http-serve` on the guest's port 8080, forwarded from a free host port, answered a host
    thread's eight requests, one per connection.
  - Its answers:
    - the default page ("Hello from DJOS.", "You asked for /", `Connection: close`);
    - a POST of 100,000 bytes echoed with the handler's 201, `Content-Type` and two headers of its
      own (the query; the request's `Content-Length`, looked up in another case);
    - a 200,000-byte body;
    - an error in the handler as 500 with its text;
    - an unknown path as 404;
    - HEAD with the length and no body;
    - a malformed request as 400;
    - "λx" as the UTF-8 bytes 206 187 120.
  - The guest's log had a line per request, then `HSERVED 8`.
  - The first run answered every request 400, because the blank line ending the head was taken
    for a header without a colon.
  - Also passed: `tcp-server` 15 and CLC-SELFHOST `runtime-build-fixed-point` 49.
- Server-side TCP (D102, 2026-12-13; M9): CLC-QEMU `tcp-server` (15 checks, WHPX, 41 s).
  - QEMU forwards a free host port to the guest's port 7000, and a host thread connects.
  - A line was echoed. The guest saw the peer as 10.0.2.2, a second `tcp-listen` on the port was
    refused, and the connection ended `(:CLOSED NIL)`.
  - 300,000 bytes went to the guest, ending with the host's FIN, and arrived with no bad byte. The
    guest's 300,000 bytes reached the host intact.
  - Three connections waited in the listener's queue before any was accepted.
  - After `tcp-unlisten`, `tcp-accept` was refused and the host's next connection got no answer
    but the reset.
  - Also passed: `tcp-connections` 9 and CLC-SELFHOST `runtime-build-fixed-point` 49.
- M8's exit (D101, 2026-12-13): CLC-QEMU `m8-exit` (18 checks, WHPX).
  - A listener session on 2 GiB saved a 24.7 MB executable image on the data disk.
  - Alone on a disk, it booted on 2 GiB: heap moved by -683,134,976 (conses) and -687,828,992
    (vectors) bytes, code by -442,368.
  - It booted on 1.5 GiB: -800,575,488 and -905,932,800 bytes, code by -9,879,552. In neither boot
    was there an initrd, and the saved variable was back.
  - The 1.5 GiB system ran all 21 corpora with EVAL, 1,454 forms read from the data disk, and every
    printed result equals SBCL's. SBCL's side is computed in a fresh SBCL.
  - Its first runs found an interpreter bug, now fixed: a block left from a MACROLET's quoted
    template (`pprint-logical-block` with `pprint-exit-if-list-exhausted` inside LOOP) was never
    established. Two forms in `clc-tests/eval.lisp` check it; CLC-QEMU `corpora` 22.
  - The test also needed two harness fixes. Serial output is bytes, so the host decodes it as UTF-8.
    Host results evaluated in the test process duplicated the CORPORA test's definitions, so they
    come from a fresh SBCL.
  - The full suite with `--selfhost` passed: CONSTANTS 152, GC-SIM 28, GC-GEN-SIM 192, SYSRAW 47,
    DISK 127, CLC 265, CLC-QEMU 34 + 211 + 165 + 192 + 143, and CLC-SELFHOST `disk-fixed-point` 2,
    `genesis-disk-fixed-point` 3, `runtime-build-fixed-point` 49.
- Executable images (D100, 2026-12-13; M8). `save-lisp-and-die :executable t` writes the kernel's PE
  file with the image as a `.djcore` section; a listener kernel stages it from itself
  (`pe-core-routine`), and image-only disks hold only `BOOTX64.EFI`. Passed under WHPX:
  - CLC-QEMU `image-disk-on-target` (24 checks, three boots). `save-image-disk` writes the disk, whose
    only file is `BOOTX64.EFI`; the host's `executable-image` of its kernel and image gives the same
    bytes. Booted alone, it prints `the image is a section of this kernel's own file`, with no warm
    bundle, hand-over or initrd. That boot saves an executable over its own `BOOTX64.EFI`: the same
    kernel again, now with the boot's new variable, which the third boot answers.
  - `genesis-disk-image` (37): the host's single-file disk from the image on the data disk.
  - CLC `assembler-matches-lap-for-the-kernel`.
  - The full suite with `--selfhost`: CONSTANTS 152, GC-SIM 28, GC-GEN-SIM 192, SYSRAW 47, DISK 127,
    CLC 265, CLC-QEMU 34 + 196 + 176 + 179 + 142, and CLC-SELFHOST `disk-fixed-point` 2,
    `genesis-disk-fixed-point` 3 and `runtime-build-fixed-point` 49, all passing.
- Image-only disks written by the target (D99 part 2, 2026-12-13; M8). `format-boot-disk` and
  `save-image-disk` (fat.lisp). CLC-QEMU `image-disk-on-target` (15 checks, WHPX): a listener
  session on a fresh listener disk defines a variable and a function, then runs `save-image-disk` on
  a blank 128 MiB virtio-blk disk with stale bytes where the FATs go. The host finds:
  - the disk still 128 MiB, and `gpt-valid?` (MBR, both headers, entry CRCs);
  - the listener disk's kernel as `EFI/BOOT/BOOTX64.EFI`, read by disk-image.lisp's reader, and as
    the last frame of `djos.core`.
  Booted alone, that disk stages the image without a warm bundle and boots it (`image of`, no
  `initrd of`). The definitions answer, the compiler works and `(quit)` ends the listener.
  CLC-SELFHOST `runtime-build-fixed-point` passed after the change to fat.lisp.
- Image-only disks (D99, 2026-12-13; M8). `build-image-disk!` writes a disk holding only the
  kernel a version 3 image carries and the image; `make-image-disk.lisp` makes one from the data
  disk's `\djos.core`. CLC-QEMU `genesis-disk-image` (35 checks, 9 new, WHPX): after the save
  under the handed-over kernel, the host reads `djos.core` off the data disk, finds disk A's kernel
  as its last frame, and boots an image-only disk with no data disk. There is no
  `warm bundle staged`, hand-over or `initrd of`. `image of` appears, the session's definitions are
  back, the compiler works and `(quit)` ends the listener. The script's VHDX path ran against the
  repository's data disk, which holds no image, and stopped with its message.
- The runtime from the boot volume (D98 part 3, 2026-12-13): M6's exit. A listener disk's initrd
  holds genesis's modules through `fat`, then `/boot/zz-volume.fasl` and the listener unit; the later
  modules, the stage-0 compiler, its source and (Quicklisp disk) ASDF, UIOP and the client are files
  on the ESP. Booted on QEMU's default attachment (q35 AHCI port 0), the runtime mounts the ESP
  read-only at `/boot-volume/` and loads `/boot-volume/boot/lfs.fasl` through
  `/boot-volume/warm/compiler.fasl`. Passed under WHPX: `genesis-disk-listener` (41, checking those
  lines), `genesis-disk-image` 26, `quicklisp-genesis-disk` 10 (ASDF from FAT32, quickload over the
  network), `genesis-disk-console` 9, `interactive-shell` 7, `image-save-and-boot` 34, `ahci-volume`
  16, `virtio-blk` 14, `virtio-blk-intx` 14, `lfs-volume` 21. A first try failed in the boot: the
  range read returns an `(unsigned-byte 8)` array, whose octet vector (`%octet-data`) is what
  `%octets-to-memory` takes. Not run: the Hyper-V scripts (elevated), where the boot volume is a
  StorVSC disk.
- AHCI (D98 part 2, 2026-12-12; M6). `clc-runtime/ahci.lisp`: q35's ICH9 AHCI controller (0:31.2) is reset
  and put in AHCI mode, and every ATA disk on its ports becomes a `block-device` (one command
  slot, LBA48 READ/WRITE DMA EXT, FLUSH CACHE EXT, completions by MSI through the new
  `pci-msi-enable`). CLC-QEMU `ahci-volume` (16 checks, WHPX), a 64 MiB data disk on `ide.1`:
  - two AHCI disks found, the ESP QEMU boots from on port 0 and the data disk on port 1 (QEMU
    HARDDISK, 131072 sectors, MSI vector);
  - one sector and 300 sectors (three requests) of the host's pattern read; 300 sectors written,
    flushed and read back; a read past the end refused; completions counted on the MSI vector;
  - `mount-disks` mounts DJOS-DATA at `/data/`, reads the host's `hello.txt` and writes
    `from-ahci.txt`; the host finds the file, the written sectors, and the pattern around them.

  It passed on its first run. Since the boot disk is now a block device in every QEMU boot,
  `virtio-blk`, `nvme-volume` and `lfs-volume` count one more device; with that they pass, as do
  `fat32-volume` (26), `image-save-and-boot` (34), `genesis-disk-listener` (38),
  `genesis-disk-image` (26) and the host suite CLC (265). The ATAPI CD-ROM q35 adds to listener
  boots (port 2, signature EB140101) is ignored. A listener session on the genesis disk mounts
  its own ESP from AHCI port 0 at `/djos/` and lists `/djos/EFI/BOOT/BOOTX64.EFI`.
- Level-triggered lines (D98 part 1, 2026-12-12). The kernel's raw handler masks a vector's I/O
  APIC pin when the vector has a level route (the high half of its event counter), under the new
  `:io-apic-lock`; `route-gsi :trigger :level` records the route, `level-unmask` unmasks it, and
  `pci-intx-vector` routes a PCI function's INTx through its Interrupt Line and the MADT's ISA
  overrides. Measured on q35 under OVMF: virtio-blk's line is IRQ 11 and AHCI's 10, both overridden
  to level, active high. virtio-blk falls back to INTx without MSI-X. New CLC-QEMU
  `virtio-blk-intx` (14 checks, `vectors=0`): reads, writes and flushes complete on the INTx vector,
  no unexpected interrupt. Also passed: `virtio-blk` 14, `kernel-probes` 12, `threads-smp` 14,
  `acpi-madt` 9, `nvme-volume` 11, `genesis-disk-listener` 38, `genesis-disk-console` 9, CLC 265,
  CONSTANTS 152, DISK 127.
- The runlight's idle state is a dim λ on grey (D83, 2026-12-11). The blank dark grey pill could
  not be seen on Hyper-V. CLC-QEMU `graphics-bochs` (25 checks) passes under WHPX and finds the dim
  λ (or S) in the screendump. A Hyper-V thumbnail of the genesis listener shows the dim λ at
  1024x768.
- Keyboard layouts (D84, 2026-12-11).
  - OS `keymap-lisp-dvorak` (32 checks) passes on the host.
  - CLC-QEMU `genesis-disk-listener` (38) passes under WHPX: switched to `:lisp-dvorak`, the PS/2
    keys `-pg;k Zh.soav -} 1 2==` (QWERTY names) type `(list :dvorak (+ 1 2))`, which answers
    `(:DVORAK 3)`.
  - Full run with `--selfhost` under WHPX: every suite passed except one check of `graphics-bochs`.
    Its screendump caught the runlight in an interrupt's S, not idle. The check now accepts any
    state's background at the pill's corner, and the test passes (24).
- The runlight's λ (D83, 2026-12-11): Lisp's state shows a lower case lambda, not U.
  CLC-QEMU `graphics-bochs` (24 checks) passes under WHPX and reads the λ's bitmap back from the
  framebuffer.
- The runlight (D83, 2026-12-11).
  - CLC-QEMU `graphics-bochs` (23 checks) passes under WHPX. The pill over the Bochs framebuffer
    shows U (#001800/#20C20E), then I inside `call-with-runlight` (#201000/#FFB000). Consing
    raises the G count, sleeping the idle count, and time the S count. The screendump shows the
    blank idle pill.
  - `genesis-disk-listener` (36): a console kernel's light is on from boot, with idle and S paints
    counted.
  - Full run with `--selfhost` under WHPX: every suite passes. CLC 251 (CLC's assembler still
    matches LAP on the kernel), CLC-QEMU 34 + 224 + 213, KERNEL 102 + 122 + 129, OS-QEMU 157
    (its screen reading is undisturbed by the pill), CLC-SELFHOST 2 + 3 + 46.
- Graphics (D82, 2026-12-11).
  - CLC-QEMU `graphics-bochs` (20 checks) passes under WHPX. It finds the Bochs VGA (BGRX), changes
    the mode to 640x480 through DISPI, finds every framebuffer pixel equal to the canvas after a
    flush, and finds a one-pixel draw flushes a one-pixel rectangle. It also checks the terminal's
    scroll and the background flusher. QEMU screendumps show 640x480, the red rectangle, the blue
    pixel and the text, read back with the font.
  - `genesis-disk-listener` (35) reads the GOP mode a console kernel recorded: 1280x800 BGRX.
  - Full run with `--selfhost` under WHPX: every suite passes. CLC 251, CLC-QEMU 34 + 223 + 210,
    KERNEL 102 + 122 + 129, OS-QEMU 157, CLC-SELFHOST 2 + 3 + 46.
- Security descriptors and capabilities (D80, 2026-12-11).
  - CLC host tests `security-sids-and-binary-form` (15), `security-access-check` (22),
    `security-access-check-model` (20,000 random cases against a set-based model and every ACE
    order; an allow-first mutant fails it) and `security-capabilities` (22) pass;
    CLC-QEMU `security-on-target` (4) passes under WHPX.
  - Full run with `--selfhost` under WHPX: every suite passes. CLC 251, CLC-QEMU 34 + 211 + 190,
    KERNEL 102 + 122 + 129, OS-QEMU 157, CLC-SELFHOST 2 + 3 + 44. A first run failed
    `runtime-build-fixed-point` on `/boot/security.fasl`: the final IMPORT was under `#+djos`, which
    the host, reading with its own features, dropped.
- Driver failures contained (D79, 2026-12-11).
  - CLC-QEMU `driver-failures` (`-smp 2`, 10 checks) passes under WHPX: a #GP and a #PF in
    threads end those threads only, a dead owner's mutex is taken over, and a port's crashed I/O
    thread fails its request in order and is replaced; no panic.
  - Full run with `--selfhost` under WHPX, with D78: every suite passes. CLC 189, CLC-QEMU
    34 + 207 + 190, KERNEL 102 + 122 + 129, OS-QEMU 157, CLC-SELFHOST 2 + 3 + 43.
- I/O completion ports (D78, 2026-12-11).
  - CLC-QEMU `completion-ports` (`-smp 4`, 12 checks) passes under WHPX: FIFO packets, timeouts,
    the LIFO wake, a concurrency ceiling of 2 over six workers, a dead worker's slot freed,
    `issue-io` (pending at once, then success, error and a continuation, in order), and 2,000
    packets against 1 ms timeouts, each received once.
- Memory-mapped files (D72, 2026-12-10).
  - CLC-QEMU `mapped-files` (19 checks) passes under WHPX: read-only, private and shared mappings,
    write-back only when changed, two threads, growth past the end, creation, errors, and
    `with-mapped-file` on an error.
  - CLC-QEMU `ntfs-volume` (24) maps a file on NTFS and writes it back longer; CLC-WINDOWS
    `ntfs-windows-accepts-target-writes` (473): `chkdsk` accepts it.
- NTFS writing (D71, 2026-12-10).
  - Host tests pass: CLC `ntfs-writes-volume` (15 checks), `ntfs-refuses-changes` (12). CLC-QEMU
    `ntfs-volume` (23) passes under WHPX: the target writes through CL's file functions.
  - CLC-WINDOWS, elevated: `ntfs-windows-accepts-host-writes` (514 checks) and
    `ntfs-windows-accepts-target-writes` (473). `chkdsk` finds no problems, and Windows reads every
    file (MD5) as DJOS wrote it.
  - chkdsk caught three faults on the way:
    - attributes unsorted by name (an unnamed `$DATA` after the named stream `extra`);
    - Win32 names without DOS names ("index entry ... is incorrect"; now POSIX names);
    - index keys that still said compressed ("minor file name errors").
  - A fourth showed only in Windows' read-only mount, which failed: DJOS had emptied the
    `$LogFile`, which Windows must rebuild first. The log is now left clean as it was.
  - Bisected by one-change images: each mounted; the failure was chkdsk dismounting the volume
    before the script listed it. The script now lists first.
- NTFS, read-only (2026-12-10, D69). Every check passed.
  - **The test volume.** `tools/make-ntfs-fixture.ps1` had Windows make a 32 MiB NTFS 3.1 volume
    with 4 KiB clusters. Its `fragmented.bin` ended up in 308 runs, with an attribute list.
  - **Host.** CLC `ntfs-reads-windows-volume` (31 checks) reads the volume as Windows wrote it. The
    LZNT1 file matches the bytes text + noise + text, with the noise checked against `noise.bin`,
    which is stored plainly. `ntfs-detects-damage` (3 checks): a torn MFT record and a missing boot
    sector are errors.
  - **Target.** CLC-QEMU `ntfs-volume` (16 checks): `mount-disks` mounts the GPT partition
    read-only at `/ntfsdata/`, and CL's file functions read it, including the 6 MB fragmented file.
    Writing and deleting are `file-error`s.
  - **First target run.** It ran out of heap: reading a file took two cluster-rounded copies and a
    whole-run device read. Reads now go straight into the result, at most 256 clusters a device
    read.
  - **Full run.** The full run with `--selfhost` passed. `runtime-build-fixed-point` covers the two
    new warm modules.

- The hand-over under Hyper-V, and a GPADL fix (2026-12-09, D68). `test-hyperv-network.ps1`, now 29
  checks. Its new part 4 boots a listener disk whose kernel differs with the Quicklisp session's
  image (44.3 MB) on the data disk. Hyper-V's firmware loads the image's kernel from memory
  (`LoadImage` with a memory source), and that kernel boots the image: alexandria is there and
  `network-start` works. The listener prompted 5-6 s after the VM started, as for a direct image
  boot.
  - **First run: 23 of 29.** Part 1's `network-start` failed (`the receive buffer's GPADL was
    refused`) and kept failing in that boot, while parts 2-4 passed. `hv-gpadl` ignored the status
    of its 19 posts, and `hv-post` retried full message buffers back to back.
  - **After the fix (D68, "Also"): 29 of 29**, with the full suite running on the same host.

- An image on the StorVSC disk boots under Hyper-V (2026-12-09, D67). `test-hyperv-network.ps1`,
  now 23 checks, all passed. After `(ql:quickload "alexandria")` the Quicklisp session saves
  `/data/djos.core` (44.1 MB) on the StorVSC data disk. The next boot of the same disks: Hyper-V's
  firmware reads the image from the data disk's FAT32 volume, genesis boots it instead of the
  initrd, `alexandria:flatten` works without loading anything, and `network-start` opens a fresh
  NetVSC channel. The listener prompted 6 s after the VM started, against 4 s for the initrd boot:
  the firmware's read of 44 MB costs what skipping the modules saves, and the gain is the loaded
  libraries.

- NetVSC, the Hyper-V network adapter (2026-12-09, D66). `test-hyperv-network.ps1`, Windows 11 host,
  Default Switch: 17 of 17 checks.
  - **The listener disk.** `network-start` finds the adapter: NVSP #x60000, the VM's MAC, a DHCP
    address (172.21.x.x/20). Then `resolve-host` and an HTTP request over `open-tcp-stream`. A
    588,228-byte download takes 2.2 s; the session's 429 frames in and 440 out go through the
    receive buffer and the 16 send slots.
  - **The Quicklisp disk** with a StorVSC data disk: `network-start`, `(ql:use-volume "/data/")`
    (installs the dist), then `(ql:quickload "alexandria")` in 43.9 s, alexandria's
    `flatten`, and `(quit)` unmounting `/data/`.
  - **Debugging** with `-Trace`. Under NVSP 6.1 the host consumed RNDIS INITIALIZE (outbound
    read = write) and answered nothing. #x30002, #x40000, #x60000 and 2 work.
  - **CLC-QEMU** `virtio-net-ping`, `udp-dhcp-dns` and `tcp-connections` pass with the generalised NIC.

- LFS keeps its directory tree; dates without reading files (2026-12-09, D62). CLC-QEMU
  `quicklisp-volume`, WHPX, D61 → D62:
  - alexandria's first `quickload` (fetch, compile, load): 43.5 → 24.0 s;
  - offline from the volume: 10.0 → 2.0 s;
  - a second `quickload` in the same session: 20 s (D59) → 0.6 s;
  - the test's wall time: 92 → 58 s.

  The host's LFS tests, crash replay included, pass with the kept tree, as do `lfs-volume`,
  `fat32-volume` (FAT's `:date`), `nvme-volume` and `genesis-disk-listener`.

  Full run, `--accel whpx --selfhost`, 34 min 0 s: 1,399 of 1,400 checks.
  - CLC-SELFHOST's `runtime-fixed-point` covers the changed modules: `pathnames`, `system`, `fat`,
    `lfs` and `lfs-mount` compile on the target to the host's bytes.
  - KERNEL `local-functions` failed: its capture ended in `DJOS: compiled code returne`.
  - The cause was a race in the test harness. `boot-and-capture` killed QEMU as soon as the serial
    output held `:expect`, and the default `"DJOS: compiled"` is the start of the line whose end the
    test reads. `capture-over-tcp` and `cold-boot-and-capture` had the same race.
  - All three now read on to the end of the matched line; the file path waits at most 2 s more.
  - Afterwards: `local-functions` passed 5 times out of 5 (about 8 s each). `exception-panics`
    (2.6 s), `heap-exhaustion-is-reported`, `repl` (TCP), `cold-bundle-links-and-loads` and
    `warm-bundle-fasloads-over-serial` pass at their usual times.
  - The D61 run's OS-QEMU failure (`disk read error on vda` in `repl-loads-library-fasl`) did not
    recur here (157 of 157); it remains unexplained.

- LFS (2026-12-09, D55; M6). The core, `clc-runtime/lfs.lisp`, is portable and
  runs on the host too. CLC tests on the host:
  - `lfs-round-trip`: directories, empty, small, multi-extent and non-ASCII
    files, replace, rename, delete; the reopened volume has the same tree.
  - `lfs-space-is-reused`: 100 replacing writes on a 64-block volume; a file
    too large is refused and changes nothing.
  - `lfs-detects-damage`: a bad file extent is an error on read, a bad
    directory mounts read-only, no superblock does not open.
  - `lfs-crash-consistency`: six kinds of change, every prefix of each
    change's writes and the last write torn. Every crash point opens
    writable, verifies, and holds the old tree or the new one.

  CLC-QEMU `lfs-volume` (21 checks, WHPX): `mount-disks` mounts a host-made
  LFS volume on a whole virtio-blk disk. Through CL's file functions the
  target reads and `load`s files, makes directories, writes, replaces,
  renames and deletes. `lfs-check` verifies the volume, and `format-lfs`
  makes a second disk a volume, which the target mounts and writes. The host
  reopens both images and finds the target's tree, every CRC holding.

  The first QEMU run failed: `mount` found no volume on the freshly formatted
  disk. Formatting writes commit 1 to slot 1 and leaves slot 0 zero, so
  recognition now looks at both slots. The first host run caught a local
  function named `directory`, which SBCL's package lock refuses and CLC had
  allowed.

- The Hyper-V keyboard by interrupt (2026-12-09, D54; M6). `test-hyperv-genesis.ps1` passes 18 of 18:
  - a line typed through Msvm_Keyboard raises the console vector's count, and
    `*keyboard-routed*` is `:VMBUS`.

  The first run failed with a count of 0. A debug VM then showed SINT2 on vector 49 and the
  ring unmasked, but only one interrupt per boot: the SIEFP event flag was never cleared, and
  the host interrupts only when it sets a clear flag. After the fix, two typed lines counted 2,
  then 4. `genesis-disk-listener` (QEMU, PS/2) passes unchanged.
- StorVSC in the CLC runtime under Hyper-V (2026-12-09, D53; M6). `test-hyperv-genesis.ps1`
  (elevated, its own VM DJOS-GENESIS-TEST) passes 17 of 17:
  - a genesis disk running `*hyperv-check-script*` finds three SCSI LUNs: the boot disk, the
    1 GiB data disk and a 32 MiB scratch disk;
  - 300 sectors written across requests, SYNCHRONIZE CACHE, then read back on the scratch disk;
  - `mount-disks` mounts the ESP at `/djos/` and DJOS-DATA at `/data/`;
  - DJOS reads the file Windows wrote first and writes its own;
  - Windows finds the volume clean, reads DJOS's file, and `chkdsk` finds no problems.
  - the listener disk with the data disk: the VMBus keyboard connects (now through the shared
    `vmbus-start`), the listener mounts `/data/`, `(+ 40 2)` typed through Msvm_Keyboard gives 42,
    and `(quit)` unmounts it.

  It passed on its first run. In QEMU the module is inert (no Hyper-V): virtio-blk, `nvme-volume`
  and `genesis-disk-listener` pass unchanged.
- NVMe (2026-12-09, D52; M6). CLC-QEMU `nvme-volume` (11 checks, WHPX), on QEMU's `nvme` device over a
  64 MiB data disk image:
  - one namespace of 131072 sectors, read through the I/O queue (the protective MBR);
  - 300 sectors written and flushed (split into 64 KiB requests with PRP lists), then read back;
  - completions counted on the MSI-X vector;
  - `mount-disks` mounts DJOS-DATA at `/data/`, reads the host's `hello.txt` and writes
    `from-nvme.txt`, which the host's reader finds in the image.

  It passed on its first run. virtio-blk, `fat32-volume` and the listener pass through the new
  `request-fn` dispatch.
- PS/2 keyboard interrupts (2026-12-09, D51; M6). `genesis-disk-listener`:
  - `listener-session` now types a line on QEMU's PS/2 keyboard (`sendkey` on a monitor socket);
  - the console vector's counter rises, so IRQ 1, routed through the MADT, wakes the reader;
  - `*keyboard-routed*` is T, and the line evaluates.

  CLC-QEMU passes 179/179 under WHPX. The full run's one KERNEL failure, `shared-mutable-captures`,
  was output cut off after "returned"; it passes alone.
- The MADT (2026-12-09, D51; M6). CLC-QEMU `acpi-madt` (9 checks, WHPX, `-smp 2`):
  - the kernel finds the RSDP in OVMF's configuration table;
  - the runtime walks the XSDT (FACP and APIC present, checksums valid);
  - the MADT gives the local APIC at #xFEE00000 with the PC-AT flag;
  - both CPUs come out enabled and online;
  - the I/O APIC is at #xFEC00000 with GSI base 0 and 24 pins;
  - the ISA override puts IRQ 0 on GSI 2, and the LINT1 NMI is recorded;
  - COM1's IRQ 4 is routed through it.

  The first run stopped at genesis with "the initrd fails its CRC-32": the new boot-info line
  overwrote RAX, which still held the bundle's address. `genesis-disk-listener` still sees COM1
  interrupting, now routed from the MADT.
- The data disk in the genesis listener (2026-12-09, D50; M6). CLC-QEMU `genesis-disk-listener`
  (22 checks, WHPX) now attaches a 64 MiB data disk made by data-disk.lisp. The listener mounts it
  at `/data/` and reads the host's file. A source written there is compiled to `/data/sq.fasl`,
  fasloaded and called. At `(quit)` the listener unmounts the volume, and the host then finds both
  files with its own reader, with the volume clean.
- FAT32 volumes in the CLC runtime (2026-12-09, D50; M6). CLC-QEMU `fat32-volume` (26 checks,
  WHPX). The host writes a 64 MiB GPT disk with disk-image.lisp: an 8.3 file, a long-named file,
  a 100,000-byte file and a source file in a subdirectory. On the target, `(mount 0)` mounts it at
  `/djos/`, and through CL's own functions the target:
  - lists files with `directory`, flat and `**`;
  - reads text and binary files, and `load`s the source file;
  - makes nested directories with `ensure-directories-exist`;
  - writes text, binary (70,000 bytes) and superseded files, under long names and single-case
    8.3 names;
  - renames into a subdirectory, deletes, and probes files and directories;
  - signals FILE-ERROR for a missing file;
  - unmounts.

  The host's own FAT reader then finds every change. The GPT is still valid, both FATs are equal
  and the volume is marked clean. OVMF had written NvVars on the volume at boot, and the target
  lists it. disk-image.lisp's reader now matches short names without regard to case, so it
  finds names the target stored with case bits, as Windows stores them.
- Block devices in the CLC runtime (2026-12-09, D49; M6). CLC-QEMU `virtio-blk` (12 checks, WHPX):
  on a 2 MiB raw disk file attached as `virtio-blk-pci,disable-legacy=on`, the target finds the
  device (4096 sectors, MSI-X vector), reads one sector and 300 sectors across 64 KiB request
  boundaries, writes 200 sectors, flushes, reads them back, rejects a read past the end, and
  its requests complete by interrupt; the host then finds the 200 sectors in the file and the
  neighbouring sectors unchanged.
- Interrupt-driven drivers, first part (2026-12-09, D47; M6). The kernel blocks a thread on a
  word in static or DMA memory until the word changes or a deadline in ticks passes
  (`GENERIC-WAIT-WORD`, state BLOCKED, wait fields at +#xC8-#xD8), and wakes it lazily when a
  CPU picks a thread. Device vectors 49-239 are handed out (`GENERIC-ALLOCATE-VECTOR`). The raw
  handler of vectors 48-239 counts the interrupt at interrupt state + 1024 + 8 × vector, then
  sends the EOI if the vector is in service. virtio-net's receive queue interrupts by MSI-X, and
  `net-wait` blocks between frames. COM1 is routed through the I/O APIC, and the console reader
  blocks between bytes. `sleep` blocks. CLC-QEMU passes: `blocking-waits` (6),
  `virtio-net-ping` (10, now with vector 49 and its interrupt count), `udp-dhcp-dns`,
  `tcp-connections`, `quicklisp-http-fetch`, `genesis-disk-listener` (13, with
  `(:CONSOLE-INTERRUPTS T)`), `timer-interrupts`, `threads` and `threads-smp`.
- The Hyper-V synthetic keyboard works (2026-12-08, DRIVERS.md 7a). `vmbus.lisp` opens the keyboard's VMBus offer (`F912AD6D-2B17-48EA-BD65-F927A61C7684`), negotiates synth-kbd protocol 1.0 and publishes the inbound ring in new console fields `:vkbd-ring`/`:vkbd-mask`. The console kernel's `:input-wait` polls it in `:vkbd-poll` after COM1 and PS/2. Keystrokes go through `:scancode-char`, the set-1 decoder split out of `:ps2-poll`; Unicode key-down events (text the host types) give their character directly. In a generation 2 VM (1 GiB, no data disk), `Msvm_Keyboard.TypeText` and `TypeKey` typed `(+ 1 2)`, a string with spaces and quotes, Backspace and `quit` at the REPL. `TypeScancodes` typed Shift, the keypad Enter (E0 1C) and right Ctrl+U (E0 1D). The boot prints `DJOS: VMBus keyboard ready`. OS-QEMU test `os-vmbus-keyboard-ring` feeds a fabricated ring whose packets wrap around its end, including a skipped completion packet; it reads `Hi!` and consumes every packet. `test-hyperv.ps1` gains two keyboard checks (not yet run: it needs an elevated shell). KERNEL, OS and OS-QEMU pass.
- QEMU runs on the Windows Hypervisor Platform by default on Windows
  (2026-12-07). Every host-side QEMU launch takes its accelerator from
  `djos-kernel:*qemu-accelerator*`: `:whpx` on Windows, `:tcg` elsewhere,
  `DJOS_QEMU_ACCEL` or `run-tests.lisp --accel NAME` to override.
  `run-qemu.ps1 -Accel` and `run-qemu.sh` (`DJOS_QEMU_ACCEL`) do the same.
  - Under WHPX, KERNEL (331 checks, 554 s), OS-QEMU (153, 94 s) and CLC-QEMU
    (36, 77 s against about 25 minutes under TCG) all pass.
- The cold image boots in Hyper-V (2026-12-07). `djos-os:build-cold-disk!` (run by `build.lisp`) packages it as `build/cold/djos-cold.{img,vhdx}` with `\warm.bundle` beside the kernel. `disk-image.lisp` now writes a name that is not upper-case 8.3 as a VFAT long name with a `BASE~N.EXT` alias (the helpers moved there from `data-disk.lisp`), and its reader finds files by either name. OVMF opens `\warm.bundle` from the real disk (KERNEL test `cold-disk-boots-cold-then-warm`). `.\run-hyperv.ps1 -Cold` in a generation 2 VM (1 GiB) printed the cold load, `cold load finished`, the warm actions, `warm code returned 45` and `compiled code returned 30`, and the script then turned the VM off. With a data disk it also mounted it over VMBus/StorVSC and loaded `lib.fasl` from it. The OS test `disk-image-long-names` replaces the old checks that rejected such names.
- Warm load from the ESP (2026-12-07, D41, COLD.md 6.8). The UEFI stage stages `\warm.bundle` and writes the boot information block. The cold member `cold-fasload` links the warm FASL member (header, `.ltext`, `.ldata`, `.linit`; REL32 and ADDR64) and runs its actions in source order. The output of `warm-fasload-from-esp` shows `warm init`, `*WARM-BASE*` = 40, `(square 7)` = 49 called through an ADDR64 address, and `warm code returned 45` through the function DEFINE-FUNCTION bound. The boot switches to the warm load only once the cold load has finished: `cold-start` runs `cold-main`, prints `cold load finished`, then calls `cold-fasload`. The test asserts that order. The cold entry returns 30.
  - Negative tests: no file on the ESP gives `no warm bundle`; a flipped byte gives `bundle member CRC mismatch`; an ADDR64 against a missing name gives `unresolved symbol MISSING-FUNCTION`; opcode `#x55` gives `unsupported .linit opcode 85`.
  - `boot-info-and-resolve-name` checks the block, the soft-miss lookup and `entry-closure` signatures, `&optional` included.
  - Host test `fasl-writer-member-layout`.
  - Full run: CONSTANTS, GC-SIM, GC-GEN-SIM, SYSRAW, COMPILER, OS, KERNEL (324 checks), OS-QEMU and CLC-QEMU all pass, including the serial warm tests on `:warm-transport :serial`.
- Images (2026-12-03, SAVE-RESTORE.md 8, D37): `(disk-save path)` writes the whole heap to the data volume as an LFB1 bundle (header frame with magic `DJOSIMG1`, generation 3's cons and vector halves after a full collection, and the frames of members linked at run time); `(disk-restore path)` checks it against the running kernel and cold set (boot member count at static base + 2040, each boot member's text address, size and CRC), shares or relinks the run-time members, copies the heap into generation 3's free space with pointers, closure entries and string literals relocated, takes static root slots 0-4 (the packages) from the image and keeps slots 5-15 (guard, storage). New primitives: `image-snapshot`, `string-address`, raw `image-install`, `crc32`, `member-table` (exports `GENERIC-IMAGE-SNAPSHOT`, `GENERIC-IMAGE-INSTALL`, `GENERIC-CRC32`, `GENERIC-MEMBER-TABLE`); `load-fasl` refuses an image and checks CRCs with the kernel's CRC. Tests: `crc32-and-string-address`, `image-snapshot-and-install` (KERNEL), `repl-saves-and-restores-image` (OS-QEMU: save, change, restore in the same session with shared library members, then reboot and restore with the library relinked). Full run: CONSTANTS 132, GC-SIM 28, GC-GEN-SIM 192, SYSRAW 47, COMPILER 17, OS 93, KERNEL 290, OS-QEMU 153 checks, no failures.
- Library FASLs (2026-12-03, COLD.md 6.7): `lib/*.lisp` (32 list, integer and string functions) is compiled by `djos-cold:build-library` into one LFB1 bundle whose generated last member `LIBRARY-EXPORTS` returns `(name . function)` pairs; `build.lisp` writes `build/lib.fasl` and new data disks hold `lib.fasl` (the host disk writer gained VFAT long names with `BASE~N.EXT` aliases). `fasl-loader.lisp` is cold member 4 and part of the OS program: `(load-fasl path)` checks frames and CRCs, links through the new raw primitive `load-bundle` (export `GENERIC-LOAD-BUNDLE`; code placed in the DMA pool, not the boot heap), calls the entry through the new form `entry-closure` and binds the functions in COMMON-LISP-USER. Kernel loader failures entered this way restore R15 and unwind to the guard instead of halting. Tests: `cold-image-loads-library-fasl`, `cold-image-survives-bad-library-fasl` (CRC mismatch, unresolved symbol), `repl-loads-library-fasl`, `data-disk-long-names`; the full run (CONSTANTS through OS-QEMU) passes.
- Data disk, step 3 (2026-12-02): VMBus and StorVSC (`vmbus.lisp`) run on Hyper-V (Windows 11, generation 2): hypercall page, SynIC polled through SIMP slot 2, `INITIATE_CONTACT` (version 5.3 accepted), offers, a GPADL of 34 pages, an open channel with 64 KiB rings, the vstor handshake (protocol `#x0602`) and SCSI INQUIRY, READ CAPACITY (16), READ/WRITE (16) and SYNCHRONIZE CACHE as GPA-direct and in-band packets. Both SCSI disks appear (`sda` the OS disk, `sdb` the data disk) and the data volume mounts through its GPT. One correction to the design: an offer's `connection_id` is at offset 192, not 190 (DATA-DISK.md 16.3); with the wrong value the SCSI channel never answered. Confirmed by hand and then by `test-hyperv.ps1`: files written on Windows load and read in DJOS (UTF-8 with BOM and CRLF), files and a 2 MiB file written by DJOS read on Windows with local times, `chkdsk` finds no problems, a VM turned off without `quit` mounts read-only next time and Windows sees the volume dirty, and `(reboot)` reconnects VMBus. `run-hyperv.ps1` gained `-DataDisk`, `-NoDataDisk`, `-MountData`, `-DismountData` and `-ResetDataDisk` (asks first); the data disk is attached in place at SCSI location 1 and dismounted from Windows before the VM starts.
- Data disk, step 2 (2026-12-02): read-write FAT32 and the file commands (`storage.lisp`: `dir`, `read-file`, `write-file`, `load`, `delete-file`, `make-directory`, `delete-directory`, `rename-file`, `mount`, `unmount`), with long names, `~N` short names, NTRes case bits, directory growth, the write ordering and dirty flags of DATA-DISK.md 6, UTF-8 text and UEFI `GetTime` timestamps. Tests (`data-disk-test.lisp`): a QEMU session of every command, read back on the host; a session killed after a write leaves the volume dirty and the next boot mounts it read-only; and suite `WINDOWS` (opt-in, `run-tests.lisp --windows`): Windows writes long, mixed-case and Latin-1 names, a BOM/CRLF file, nested directories, an empty and a 2 MiB file; DJOS reads them and writes its own; Windows reads those, and `chkdsk` reports no problems. Found and fixed on the way: lookup by short name compared the raw 11-character field; OVMF without a variable store wrote `NvVars` into the data volume (QEMU now gets a store beside the data disk); the serial console carries CR LF, which the new tests expect. Deviations from the design (everything through the cache, vectors instead of structures, errors unwind to the prompt) are listed in DATA-DISK.md 16.1.
- Data disk, step 1 (2026-12-02): compiled-subset primitives for drivers (DATA-DISK.md 10.1: port I/O, physical memory, `map-mmio`, a 4 MiB DMA pool reserved at boot, CPUID, MSRs, hypercalls, `get-time`, string copies, `abort-to-guard`), tested by the kernel test `driver-primitives`; the block layer with a 256-block write-back cache and GPT parsing; polled virtio-blk; `(disks)`; the data-disk writer (`data-disk.lisp`: sparse 1 MiB blocks, so the 1 GiB disk is written as a VHDX of a few MiB without a 1 GiB vector; `make-data-disk.lisp`); `-DataDisk`/`-NoDataDisk` in `run-qemu.ps1` and `run-qemu.sh`. Test: 10 000 random writes of 1-8 sectors through virtio-blk, each read back in the guest, then the whole disk file compared on the host with a replay of the writes. A guard resumed after a trap restores the stack but not argument registers (noted in DATA-DISK.md 10.1).
- Hyper-V run (2026-12-02, Windows 11, generation 2 VM, 1 GiB, Secure Boot off): `run-hyperv.ps1` boots `build/djos.vhdx` to the REPL. A scripted serial session passed the checks of the QEMU serial test (`(help)`, a two-line `defun`, `(fact 20)`, `(car 5)` type error, `(room)`, stack overflow and recovery, `quit` turning the VM off); the framebuffer, captured through Hyper-V's thumbnail API, matches the serial output; `(reboot)` restarts the VM. One fix: Hyper-V's COM1 keeps only the first byte of a multi-byte pipe write, so the relay now writes input one byte at a time with a 2 ms pause (typed keys were always single bytes; piped and pasted lines lost all but their first character). Output still queued at power-off or reset is lost (the echo of `quit`, the "powering off" line). This supersedes "not yet run under Hyper-V itself" below.
- Hyper-V step: `vhdx.lisp` writes the OS disk as a dynamic VHDX ([MS-VHDX] 2.0: 1 MiB blocks, all-zero blocks left unallocated, empty log, CRC-32C headers and region tables, fixed GUIDs, so reproducible like the raw image); `build-os!` writes `build/djos.vhdx` beside `djos.img`. `run-hyperv.ps1` makes a generation 2 VM (Secure Boot off, 1 vCPU, static memory, no NIC, no checkpoints), boots a fresh copy of the VHDX and relays COM1 (`\\.\pipe\<name>-com1`) to the terminal; it relaunches itself elevated when Hyper-V refuses the user. A generation 2 VM has no i8042 (its keyboard is a VMBus device), so input there is the serial console; a VMBus keyboard driver would lift that (DRIVERS.md 8 territory). Two kernel changes for emulated and absent UARTs: COM1 also counts as present when its line status register is not #xFF (the scratch register is optional in emulations), and `:uart-putc` gives up waiting for an empty transmitter after 100000 status reads instead of spinning forever. Tests: CRC-32C check values; VHDX round trip and checksum rejection (suite OS); `qemu-img` reading the built VHDX back as the raw disk and a QEMU boot of the VHDX on `q35,i8042=off` (suite OS-QEMU). The relay was tested in pwsh 7 and Windows PowerShell 5.1 against QEMU's named-pipe serial port. Not yet run under Hyper-V itself (no Hyper-V rights where it was built).
- Exception step (OS.md 4.6): the GDT gains a TSS (selector `#x18`, loaded with `ltr`) whose IST 1 is a 16 KiB boot-heap stack; vectors 8 (double fault) and 14 (page fault) switch to it. Without it a fault caused by the stack itself cannot push its frame and the CPU triple-faults, which on hardware is a silent reboot (seen under QEMU with `(deep 10000000)` in the REPL). A page fault inside the stack guard of a console kernel (console block `:guard`) prints `DJOS: stack overflow` and leaves through `:trap-recover`, so the REPL continues; any other page fault still panics. Caveat: an overflow inside the collector (which runs on the Lisp stack) would resume with the heap half-collected; the collector is iterative and needs little stack, so this needs a nearly full stack exactly at a collection. Tested in suite OS-QEMU (overflow, then a 2000-deep call succeeds).
- Bootable OS step: `os.lisp` (system `djos-os`) builds the first image meant to be booted rather than tested: the console kernel running `*os-program*`, a session written in the compiled subset (banner; a REPL whose forms may span lines until their parentheses balance, with the guard-based trap recovery of the library REPL; `help`, `room`, `gc`, `clear`, `reboot`, `shutdown` bound in COMMON-LISP-USER; `quit` powers off). `disk-image.lisp` writes it as a 64 MiB GPT disk with one FAT32 EFI System Partition holding `\EFI\BOOT\BOOTX64.EFI` (the removable-media path firmware boots without configuration) and `STARTUP.NSH`, without external tools and reproducibly (fixed GUIDs, serial and timestamps). `build.lisp` writes `build/djos.img` and `build/esp/`; `run-qemu.ps1`/`run-qemu.sh` boot it. Tests (suite OS, host): the image read back through the on-disk structures only (GPT CRCs, FAT chains), FAT32 cluster-count rule, rejected names, keymap and font tables, build products. Suite OS-QEMU boots the raw image (not a `fat:` directory): a serial session (multi-line defun, trap recovery, backspace, `quit` ending QEMU), keys typed through the QEMU monitor into the i8042 with the answer read off a screendump by matching the font's glyphs, and `(reboot)`. Not verified on real hardware.
- Console step (DRIVERS.md 4-7, HAL.md 9; `kernel-program :console`): `:serial-putc` becomes `:console-putc`, fanning out to COM1 (only if the scratch-register probe finds a 16550; bare LF gets CR) and a GOP framebuffer text grid (32-bit RGBX/BGRX modes; 8x16 font `font.lisp`, rasterized from DejaVu Sans Mono by `tools/mkfont.py`; inverse-video cursor; CR LF BS TAB, FF clears). A shadow copy of the cells in the boot heap makes a scroll redraw only the cells that change and never read video memory. Input polls the UART and the i8042 (scan-code set 1 as translated by the controller, US keymap with Shift, Caps Lock, Ctrl; E0 keypad Enter/right Ctrl; mouse bytes dropped). `:read-char` becomes a cooked line discipline in the console block (static base + 4096): echo, backspace/delete, Ctrl-U, CR/LF/CRLF line ends, terminal escape sequences dropped. Non-console kernels are unchanged (raw serial `:read-char`), so the kernel suite's byte-exact serial transcripts still hold; a console kernel cannot take a warm bundle (raw bytes) and refuses `:warm`. Departures from DRIVERS.md: polled rather than interrupt-driven, no input event ring, scan-code set 1 with translation left on, no ANSI escapes on output.
- Boot step for real machines (BOOT.md 2-3, 7.3): ExitBootServices is retried with a fresh memory map (the key goes stale when firmware changes the map; QEMU never needed it). The boot heap is the largest conventional region *below 4 GiB* (only its part below 4 GiB counts), since with more RAM the largest region of all is usually above 4 GiB, where the old page tables did not reach it. The arena's region must also contain static space (static space was assumed, never checked), and the arena is clamped to 4 GiB. Page tables come from a general identity mapper (`:map-range`, 2 MiB pages, tables allocated on demand): 0-4 GiB, the image's and the stack's neighbourhoods, the UEFI runtime-services regions of the memory map and the framebuffer (which can lie above 4 GiB); the physmap alias is unchanged. A console kernel calls Lisp on an 8 MiB boot-heap stack above an unmapped 2 MiB guard (`:unmap-2m`), not on the firmware's stack, so a runaway recursion faults instead of corrupting the boot heap.
- Power step (HAL.md 10): `(reset-system kind)` (export `GENERIC-RESET-SYSTEM`, compiled like `gc`) calls UEFI `ResetSystem` (0 cold reboot, 2 shutdown) through the identity mapping, with the runtime-services pointer saved in the console block before ExitBootServices; fallbacks are the i8042 reset pulse and the QEMU ACPI PM1a_CNT ports (q35 `#x604`, i440FX `#xB004`). Verified under OVMF: shutdown and reboot both end QEMU (`-no-reboot`).
- **Cold bundle build and linking.** `cold.lisp` (`djos-cold:build-cold-image`) reads the cold/warm sources into a `COMMON-LISP`-only package, compiles each file to a COFF member (`compiler.lisp` `*external-functions*` makes calls to earlier members direct calls through undefined COFF symbols), frames the members as an `LFB1` bundle (CRC-32 per member) and embeds it in the kernel. The loader's `:load-bundle` loads members in order, resolving undefined symbols against a member table (`:resolve-member`; an unresolved name prints `unresolved symbol NAME` and halts). With `:warm` the cold image prints `waiting for warm bundle`, receives a length-prefixed bundle on COM1, links it against the cold members and prints `warm code returned N`. Tests `cold-bundle-links-and-loads` (30), `warm-bundle-fasloads-over-serial` (45), `cold-bundle-rejects-corruption`, `warm-bundle-with-unresolved-symbol`.
- **Storage and `directory` in the cold set.** The storage stack (block layer, virtio-blk, VMBus/StorVSC, FAT32; 178 definitions, about 300 KB as a member) is cold member 2, between `lists.lisp` and `main.lisp`, built from the same DEFUN lists as the OS session: `cold.lisp` accepts a source `(:program name system function)` and `*cold-sources*` names `DJOS-OS:COLD-STORAGE-PROGRAM`, which is `storage-program` without `storage-install-commands` (it needs the session's `os-command`). Because `djos-os` depends on `djos-kernel`, the cold build loads `djos-os` when its package is missing; `djos-kernel/test` now depends on it. `(directory pattern)` (DATA-DISK.md 7) returns root-based path strings until pathnames exist, matches `*` and `?` in any component case-insensitively, and is also a REPL command. `cold-main` mounts the data volume, prints `(directory "*")` under its own guard and unmounts, and still returns 30. Goes beyond COLD.md 7.1's "minimal cold set" deliberately: the cold image now has a disk without a warm load. Rejected: a copy of the storage code under `cold/` (two sources to keep in step); moving `storage.lisp` into `djos-kernel` (larger reorganization). Tests `cold-image-lists-the-data-volume`, `directory-wildcards`.
- **Pathnames in the cold set.** `pathnames.lisp` (`*pathname-program*`) implements the CL pathname functions (DATA-DISK.md 7.1) in the compiled subset; it is cold member 2 (`(:program "pathnames" ...)`), before storage, and part of `*os-program*` before the storage stack. A pathname is an instance of eight slots whose slot 0 is the fixnum 112, not a symbol: the printer (`#P"..."`) and the prelude's `equal` (namestrings compared) recognize it without the package system, and it cannot be mistaken for a package (a string there) or a structure (a symbol). Slot 7 holds the namestring, made once since pathnames are never changed. Host, device and version are always NIL (one volume; logical pathnames later). `directory` now returns truenames, as DATA-DISK.md 7 foresaw, and `probe-file`/`truename` were added; every file command accepts a pathname (`path-text`). `wild?`, `wild-match?` and `upcase-code` moved from storage to pathnames. Two compiler limits shaped it: no `&key` and at most six parameters, so the compiled `make-pathname` takes three keyword pairs and the REPL installs an interpreted `&rest` `make-pathname` over `make-pathname-from-list`; and calls across bundle members did not pad `&optional` arguments (`source-definitions` also counted the `&optional` marker as a parameter), now fixed with `*external-minimums*` (compiler) and `source-minimums` (cold.lisp), which `build-bundle` carries into the warm bundle too. The reader's `#P` calls `parse-namestring` as a global function in units that do not define it. Tests `pathname-functions` (36 checks), `directory-wildcards` (20), the cold tests' `merge-pathnames` and `probe-file` lines.
