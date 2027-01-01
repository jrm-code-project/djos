# Boots DJOS in QEMU with UEFI firmware (OVMF): the listener disk (build\genesis\djos-genesis.img).
# Genesis links CLC's runtime and compiler from the disk's initrd, then the listener reads, compiles
# and runs Common Lisp (COLD.md 6.9, DECISIONS.md D43, D97).
#
#   .\run-qemu.ps1              build the disks if missing, then boot the listener disk in a window
#   .\run-qemu.ps1 -Build       rebuild first
#   .\run-qemu.ps1 -Headless    no window: the console is the serial port in this terminal
#   .\run-qemu.ps1 -FastBoot    start the boot disk's kernel without UEFI firmware, by QEMU's qboot and
#                               build\genesis\djos-loader.elf: the prompt is there more than a second sooner.
#                               A checkpoint restores fastest when it was saved with the same choice (D239)
#   .\run-qemu.ps1 -Quicklisp   accepted, a no-op: the listener disk has ASDF, UIOP and the Quicklisp
#                               client loaded before the listener starts:
#                               (ql:use-volume "/data/"), then
#                               (ql:quickload "alexandria") (DECISIONS.md D59, D61)
#   .\run-qemu.ps1 -NoDataDisk  without the data disk
#   .\run-qemu.ps1 -ReadOnlyMemory  attach the memory disk (data\djos-memory.vhdx or -MemoryDisk PATH, when
#                               it exists; make-memory-disk.lisp writes it) so that DJOS cannot write to
#                               it; the chatbot can then search its memory, but add nothing (D229)
#   .\run-qemu.ps1 -ModelDisk PATH  the model disk, a GGUF file as a disk (default data\djos-model.vhdx, when it exists;
#                               make-model-disk.lisp writes it).  DJOS cannot write to it; the model on it becomes
#                               djos-system:*active-model* (D241)
#   .\run-qemu.ps1 -NoModelDisk  without it
#   .\run-qemu.ps1 -LinuxDisk .\data\djos-linux.vhdx  attach OpenSSL alongside /data/
#   .\run-qemu.ps1 -ConfigDirectory PATH  the host directory whose files DJOS sees, read-only, at /config/ (the
#                               default is %LOCALAPPDATA%\config, if it exists; '' for none).  They are copied
#                               at each start, so DJOS sees a later change on the host only after the next one
#   .\run-qemu.ps1 -StoreDisk E:\djos-store.vhdx  attach an existing single-level store (the default is
#                               djos-store.vhdx beside this script, else this one, else none)
#   .\run-qemu.ps1 -Cpus 8      give the machine 8 CPUs (default and minimum 6)
#                               (DECISIONS.md D45)
#   .\run-qemu.ps1 -Accel tcg   run on QEMU's emulator instead of the Windows Hypervisor Platform
#                               (the default is $env:DJOS_QEMU_ACCEL, else whpx)
#   .\run-qemu.ps1 -Image       boot build\image\djos-image.img, the image-only disk (M8): one file, the
#                               kernel with the image inside; make-image-disk.lisp writes it (when missing, or
#                               with -Build) from the djos.core that (save-lisp-and-die
#                               "/data/djos.core") left on the data disk
#   .\run-qemu.ps1 -HttpPort 8080   forward the host's 127.0.0.1:8080 to the guest's port 80: after
#                               (http-serve), browse http://localhost:8080/ (D102)
#   .\run-qemu.ps1 -SerialPort 4555   put COM1 on the host's 127.0.0.1:4555 (TCP) instead of this
#                               terminal, for scripts: QEMU's stdio on Windows drops each carriage return
#                               it reads from a pipe, and any input the guest is not ready to take
#   .\run-qemu.ps1 -Facecam     give DJOS this PC's Elgato Facecam MK.2 over USB/IP (share-usb.ps1, usbipd-win;
#                               D211) until (quit).  (camera-snapshot) takes a picture; without this option it
#                               borrows the camera for just that long, if it is shared (D212)
#   .\run-qemu.ps1 -CaptureCard   the same for this PC's Elgato 4K X capture card (D213); Windows' programs
#                               (PotPlayer, OBS) must have let go of it
#   -LendUsb VVVV:PPPP,...      share these USB devices without attaching them, so that DJOS can borrow them;
#                               one that is missing is only a warning (go-qemu.ps1: the camera and the card)
#   -Genesis                    still accepted: the listener disk is the default (D97)
#
# The window shows the framebuffer console and takes the keyboard (PS/2); the serial console is
# this terminal in either case, and the listener reads both.  A virtio-net NIC on QEMU's user
# network is attached, for (network-start) and (ping "10.0.2.2") (D44).  (quit) ends the listener,
# which unmounts /data/ and powers off QEMU.  (reboot) resets it, which ends
# QEMU (-no-reboot).
#
# The data disk (DATA-DISK.md), data\djos-data.vhdx unless -DataDisk names another, is created when
# missing and attached as a virtio-blk device; the listener mounts its FAT32 volume at /data/
# (DECISIONS.md D50).  It is the same disk run-hyperv.ps1 attaches and Windows mounts
# (run-hyperv.ps1 -MountData), so QEMU refuses to start while Windows has it mounted.
param(
    [switch]$Build,
    [switch]$Headless,
    [switch]$FastBoot,
    [switch]$Genesis,
    [switch]$Quicklisp,
    [switch]$Image,
    [string]$DataDisk = (Join-Path $PSScriptRoot 'data\djos-data.vhdx'),
    [switch]$NoDataDisk,
    [string]$MemoryDisk = (Join-Path $PSScriptRoot 'data\djos-memory.vhdx'),
    [switch]$ReadOnlyMemory,
    [string]$ModelDisk = (Join-Path $PSScriptRoot 'data\djos-model.vhdx'),
    [switch]$NoModelDisk,
    # the store beside this script (a release has one), else E:\djos-store.vhdx, else none
    [string]$StoreDisk = ((Join-Path $PSScriptRoot 'djos-store.vhdx'), 'E:\djos-store.vhdx' |
        Where-Object { Test-Path -LiteralPath $_ } | Select-Object -First 1),
    [int]$MemoryMB = 16384,
    [int]$Cpus = 6,
    [int]$HttpPort = 0,
    [ValidateRange(0, 65535)][int]$SerialPort = 0,
    [string]$Qemu = 'C:\Program Files\qemu\qemu-system-x86_64.exe',
    [string]$Firmware = 'C:\Program Files\qemu\share\edk2-x86_64-code.fd',
    [string]$FirmwareVars,
    [string]$Accel = $(if ($env:DJOS_QEMU_ACCEL) { $env:DJOS_QEMU_ACCEL } else { 'whpx' }),
    [string]$LinuxDisk,
    [string]$ConfigDirectory = (Join-Path $env:LOCALAPPDATA 'config'),
    [switch]$Facecam,
    [switch]$CaptureCard,
    [string[]]$LendUsb = @(),
    [string]$Name
)
$ErrorActionPreference = 'Stop'
$LendUsb = @($LendUsb -split ',' | Where-Object { $_ })   # pwsh -File passes a list as one string
$Cpus = [Math]::Max(6, $Cpus)
$disk = Join-Path $PSScriptRoot $(if ($Image) { 'build\image\djos-image.img' } else { 'build\genesis\djos-genesis.img' })

$loader = Join-Path $PSScriptRoot 'build\genesis\djos-loader.elf'
if ($FastBoot -and ($Image -or $FirmwareVars)) { throw '-FastBoot goes with neither -Image nor -FirmwareVars' }

if ($Image) {
    if ($Build -or -not (Test-Path $disk)) {
        # the image comes from the data disk, so it must not be in use
        sbcl --dynamic-space-size 8192 --noinform --non-interactive --load (Join-Path $PSScriptRoot 'make-image-disk.lisp')
        if ($LASTEXITCODE -ne 0) { throw "building the image disk failed ($LASTEXITCODE)" }
    }
} elseif ($Build -or -not (Test-Path $disk) -or ($FastBoot -and -not (Test-Path $loader))) {
    sbcl --dynamic-space-size 8192 --noinform --non-interactive --load (Join-Path $PSScriptRoot 'build.lisp')
    if ($LASTEXITCODE -ne 0) { throw "build failed ($LASTEXITCODE)" }
}
foreach ($file in @($Qemu; if (-not $FastBoot) { $Firmware })) {
    if (-not (Test-Path $file)) { throw "not found: $file (pass -Qemu / -Firmware)" }
}

$arguments = @(
    # without a window nobody types on a PS/2 keyboard, which the firmware takes 0.2 s to start
    '-machine', "q35,sata=off$(if ($Headless) { ',i8042=off' })", '-m', "$MemoryMB", '-smp', "$Cpus", '-no-reboot', '-rtc', 'base=localtime',
    # The first virtio disk, before the data disk: the firmware keeps its variables in a file NvVars on the first volume it
    # finds.  With a flash chip for them (-FirmwareVars), or a SATA controller to look through, it takes longer (D238).
    # It writes that file some twenty times: cache=unsafe leaves out the host's flushes, for a disk that can be built again
    '-drive', "file=$disk,format=raw,if=none,id=boot,cache=unsafe",
    '-device', "virtio-blk-pci,drive=boot,disable-legacy=on$(if (-not $FastBoot) { ',bootindex=0' })",
    '-accel', $Accel, '-cpu', 'max'     # the PC's own features (AVX, D226), not QEMU's plain default CPU
)
# QEMU has qboot.rom among its own files, and gives -kernel the boot index 0
$arguments += if ($FastBoot) { @('-bios', 'qboot.rom', '-kernel', $loader) }
              else { @('-drive', "if=pflash,format=raw,readonly=on,file=$Firmware") }
# QEMU does not wait for a client: what COM1 prints before one connects is lost to it
$console = if ($SerialPort -gt 0) { "socket,id=console,host=127.0.0.1,port=$SerialPort,server=on,wait=off,nodelay=on" }
           else { 'stdio,id=console,signal=off' }
$arguments += @('-chardev', $console, '-serial', 'chardev:console')
if ($SerialPort -gt 0) { Write-Host "COM1 is on 127.0.0.1:$SerialPort (TCP)" }
if ($Name) { $arguments += @('-name', $Name) }
function Assert-Detached([string]$Path) {
    # One owner at a time (DATA-DISK.md 3.1): never while Windows has the disk mounted
    if ((Get-Command Get-VHD -ErrorAction SilentlyContinue) -and $Path -like '*.vhdx') {
        $attached = $false
        try { $attached = (Get-VHD -Path $Path).Attached } catch { }
        if ($attached) { throw "$Path is mounted on Windows or attached to a VM; dismount it first (Dismount-VHD; for the data disk .\run-hyperv.ps1 -DismountData)" }
    }
}
if (-not $NoDataDisk) {
    $DataDisk = $ExecutionContext.SessionState.Path.GetUnresolvedProviderPathFromPSPath($DataDisk)
    if (-not (Test-Path $DataDisk)) {
        $lispPath = $DataDisk -replace '\\', '/'
        sbcl --dynamic-space-size 8192 --noinform --non-interactive --eval "(defparameter cl-user::*data-disk* `"$lispPath`")" `
             --load (Join-Path $PSScriptRoot 'make-data-disk.lisp')
        if ($LASTEXITCODE -ne 0) { throw "creating the data disk failed ($LASTEXITCODE)" }
    }
    Assert-Detached $DataDisk
    if ($FirmwareVars) {
        $vars = [IO.Path]::ChangeExtension($DataDisk, $null).TrimEnd('.') + '-ovmf-vars.fd'
        if (-not (Test-Path $vars)) { Copy-Item $FirmwareVars $vars }
        $arguments += @('-drive', "if=pflash,format=raw,file=$vars")
    }
    $format = if ($DataDisk -like '*.vhdx') { 'vhdx' } else { 'raw' }
    $arguments += @(
        '-drive', "file=$DataDisk,format=$format,if=none,id=data",
        '-device', 'virtio-blk-pci,drive=data,disable-legacy=on'
    )
}
$useMemory = -not $NoDataDisk -and (Test-Path -LiteralPath $MemoryDisk)
if ($useMemory) {
    $MemoryDisk = (Get-Item -LiteralPath $MemoryDisk).FullName
    Assert-Detached $MemoryDisk
    $access = if ($ReadOnlyMemory) { ',readonly=on' }
    $arguments += @('-drive', "file=$($MemoryDisk.Replace(',', ',,')),format=vhdx,if=none,id=memory$access",
                    '-device', 'virtio-blk-pci,drive=memory,disable-legacy=on')
} elseif ($PSBoundParameters.ContainsKey('MemoryDisk') -and -not $NoDataDisk) { throw "not found: $MemoryDisk" }
if ($LinuxDisk) {
    $LinuxDisk = (Get-Item -LiteralPath $LinuxDisk).FullName
    $arguments += @('-drive', "file=$($LinuxDisk.Replace(',', ',,')),format=vhdx,if=none,id=linux,readonly=on",
                    '-device', 'virtio-blk-pci,drive=linux,disable-legacy=on')
}
# after a closed window or a crash a volume is dirty, and DJOS would mount the data disk read-only (D197)
$repair = Join-Path $PSScriptRoot 'repair-data-disk.ps1'
if (Test-Path $repair) { & $repair -Disk @($disk; if (-not $NoDataDisk) { $DataDisk }; if ($useMemory) { $MemoryDisk }; if ($LinuxDisk) { $LinuxDisk }) }
if ($StoreDisk) {
    $StoreDisk = (Get-Item -LiteralPath $StoreDisk).FullName
    $arguments += @('-drive', "file=$($StoreDisk.Replace(',', ',,')),format=vhdx,if=none,id=store",
                    '-device', 'virtio-blk-pci,drive=store,disable-legacy=on')
} else { Write-Warning 'No store disk: (checkpoint!) has nowhere to save to.' }
# a virtio-net NIC on QEMU's user network, for (network-start) and (ping "10.0.2.2") (D44);
# without its boot ROM, which the firmware would only load
$netdev = if ($HttpPort -gt 0) { "user,id=net0,hostfwd=tcp:127.0.0.1:$HttpPort-:80" } else { 'user,id=net0' }
$arguments += @('-netdev', $netdev, '-device', 'virtio-net-pci,netdev=net0,disable-legacy=on,romfile=')
if (-not $NoModelDisk -and (Test-Path -LiteralPath $ModelDisk)) {
    $ModelDisk = (Get-Item -LiteralPath $ModelDisk).FullName
    Assert-Detached $ModelDisk
    $arguments += @('-drive', "file=$($ModelDisk.Replace(',', ',,')),format=vhdx,if=none,id=model,readonly=on",
                    '-device', 'virtio-blk-pci,drive=model,disable-legacy=on')
} elseif ($PSBoundParameters.ContainsKey('ModelDisk') -and -not $NoModelDisk) { throw "not found: $ModelDisk" }
# the listener attaches the devices this setting names, from the host (10.0.2.2) (D211, D213)
$usb = @(if ($Facecam) { '0fd9:0094' }; if ($CaptureCard) { '0fd9:009b' })
if ($usb) {
    $shared = @($usb | ForEach-Object { & (Join-Path $PSScriptRoot 'share-usb.ps1') -HardwareId $_ })
    $arguments += @('-fw_cfg', "name=opt/djos/usb,string=$shared")
}
foreach ($id in $LendUsb) {
    try { $null = & (Join-Path $PSScriptRoot 'share-usb.ps1') -HardwareId $id }
    catch { Write-Warning "Not for DJOS: $($_.Exception.Message)" }
}
# QEMU's own disk of a host directory (vvfat) has no FAT32 that DJOS can read, so /config/ is a disk image made for this
# boot.  It may hold API keys: it is in the user's own temporary directory, and only while QEMU runs.
$configImage = $null
$configScript = Join-Path $PSScriptRoot 'make-config-disk.lisp'    # a release has none, nor SBCL
if ($ConfigDirectory -and ($PSBoundParameters.ContainsKey('ConfigDirectory') -or
                           ((Test-Path -LiteralPath $ConfigDirectory) -and (Test-Path -LiteralPath $configScript)))) {
    $ConfigDirectory = (Get-Item -LiteralPath $ConfigDirectory).FullName
    # what a closed terminal left behind; the number is the process that made it
    Get-ChildItem ([IO.Path]::GetTempPath()) -Filter 'djos-config-*.img' |
        Where-Object { -not (Get-Process -Id ($_.BaseName -replace '\D') -ErrorAction Ignore) } |
        Remove-Item -ErrorAction SilentlyContinue
    $configImage = Join-Path ([IO.Path]::GetTempPath()) "djos-config-$PID.img"
}
if ($Headless) { $arguments += @('-display', 'none') }
# COM1 can carry ANSI escape sequences, the debugger's colors (D216).  QEMU does not ask the console to interpret them, and
# PowerShell turns that off for each program it starts, so it is turned on once QEMU runs.
if ($IsWindows -and $SerialPort -eq 0 -and -not [Console]::IsOutputRedirected) {
    if (-not ('Djos.Console' -as [type])) {
        Add-Type -Namespace Djos -Name Console -MemberDefinition @'
[DllImport("kernel32.dll")] static extern System.IntPtr GetStdHandle(int n);
[DllImport("kernel32.dll")] static extern bool GetConsoleMode(System.IntPtr handle, out uint mode);
[DllImport("kernel32.dll")] static extern bool SetConsoleMode(System.IntPtr handle, uint mode);
public static void InterpretEscapesSoon() {
    var thread = new System.Threading.Thread(() => {
        System.Threading.Thread.Sleep(1000);
        uint mode;
        var output = GetStdHandle(-11);
        if (GetConsoleMode(output, out mode)) SetConsoleMode(output, mode | 4);   // ENABLE_VIRTUAL_TERMINAL_PROCESSING
    });
    thread.IsBackground = true;
    thread.Start();
}
'@
    }
    [Djos.Console]::InterpretEscapesSoon()
}
try {
    if ($configImage) {
        # without the user's init file, which can load anything
        sbcl --noinform --no-userinit --non-interactive --load $configScript --end-toplevel-options $ConfigDirectory $configImage
        if ($LASTEXITCODE -ne 0) { throw "making the disk for /config/ failed ($LASTEXITCODE)" }
        # the last device, so that the others keep their PCI addresses
        $arguments += @('-drive', "file=$($configImage.Replace(',', ',,')),format=raw,if=none,id=config,readonly=on",
                        '-device', 'virtio-blk-pci,drive=config,disable-legacy=on')
    }
    & $Qemu @arguments
}
finally {
    if ($configImage) { Remove-Item -LiteralPath $configImage -ErrorAction SilentlyContinue }
    $usb + $LendUsb | Select-Object -Unique | ForEach-Object { & (Join-Path $PSScriptRoot 'share-usb.ps1') -HardwareId $_ -Done }
}
