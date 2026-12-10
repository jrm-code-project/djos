# Boots the DJOS disk image in QEMU with UEFI firmware (OVMF).
#
#   .\run-qemu.ps1              build build\djos.img if missing, then boot it in a window
#   .\run-qemu.ps1 -Build       rebuild first
#   .\run-qemu.ps1 -Headless    no window: the console is the serial port in this terminal
#   .\run-qemu.ps1 -NoDataDisk  without the data disk
#   .\run-qemu.ps1 -Genesis     boot build\genesis\djos-genesis.img: genesis loads CLC's runtime and
#                               compiler from the initrd, then the listener reads COM1 (this terminal);
#                               a virtio-net NIC on QEMU's user network is attached, and the data disk,
#                               which the listener mounts at /data/ (DECISIONS.md D50)
#   .\run-qemu.ps1 -Genesis -Quicklisp   boot build\genesis\djos-genesis-quicklisp.img instead: the
#                               same, with ASDF, UIOP and the Quicklisp client loaded before the
#                               listener starts: (network-start), (ql:use-volume "/data/"), then
#                               (ql:quickload "alexandria") (DECISIONS.md D59, D61)
#   .\run-qemu.ps1 -Cpus 4      give the machine 4 CPUs (default 1): CLC's threads run on all of them
#                               (DECISIONS.md D45); the OS session uses only the first
#   .\run-qemu.ps1 -Accel tcg   run on QEMU's emulator instead of the Windows Hypervisor Platform
#                               (the default is $env:DJOS_QEMU_ACCEL, else whpx)
#
# The window shows the framebuffer console and takes the keyboard (PS/2); the serial console is
# mirrored on this terminal in either case.  quit or (shutdown) powers the machine off and ends QEMU.
#
# The data disk (DATA-DISK.md), data\djos-data.vhdx unless -DataDisk names another, is created when
# missing and attached as a virtio-blk device; DJOS mounts its FAT32 volume at boot.  It is the same
# disk run-hyperv.ps1 attaches and Windows mounts (run-hyperv.ps1 -MountData), so QEMU refuses to
# start while Windows has it mounted.
param(
    [switch]$Build,
    [switch]$Headless,
    [switch]$Genesis,
    [switch]$Quicklisp,
    [string]$DataDisk = (Join-Path $PSScriptRoot 'data\djos-data.vhdx'),
    [switch]$NoDataDisk,
    [int]$MemoryMB = 1024,
    [int]$Cpus = 1,
    [string]$Qemu = 'C:\Program Files\qemu\qemu-system-x86_64.exe',
    [string]$Firmware = 'C:\Program Files\qemu\share\edk2-x86_64-code.fd',
    [string]$FirmwareVars = 'C:\Program Files\qemu\share\edk2-i386-vars.fd',
    [string]$Accel = $(if ($env:DJOS_QEMU_ACCEL) { $env:DJOS_QEMU_ACCEL } else { 'whpx' })
)
$ErrorActionPreference = 'Stop'
$image = Join-Path $PSScriptRoot 'build\djos.img'
if ($Genesis) {
    # the genesis disk (COLD.md 6.9): CLC's runtime and compiler from the initrd, the listener on
    # COM1 (this terminal); no framebuffer console.  The listener mounts the data disk at /data/
    $image = Join-Path $PSScriptRoot $(if ($Quicklisp) { 'build\genesis\djos-genesis-quicklisp.img' } else { 'build\genesis\djos-genesis.img' })
    $Headless = $true
    if (-not $PSBoundParameters.ContainsKey('MemoryMB')) { $MemoryMB = 2048 }
}

if ($Build -or -not (Test-Path $image)) {
    sbcl --noinform --non-interactive --load (Join-Path $PSScriptRoot 'build.lisp')
    if ($LASTEXITCODE -ne 0) { throw "build failed ($LASTEXITCODE)" }
}
foreach ($file in @($Qemu, $Firmware)) {
    if (-not (Test-Path $file)) { throw "not found: $file (pass -Qemu / -Firmware)" }
}

$arguments = @(
    '-machine', 'q35', '-m', "$MemoryMB", '-smp', "$Cpus", '-no-reboot', '-rtc', 'base=localtime',
    '-drive', "if=pflash,format=raw,readonly=on,file=$Firmware",
    '-drive', "file=$image,format=raw",
    '-serial', 'stdio',
    '-accel', $Accel
)
if (-not $NoDataDisk) {
    $DataDisk = [IO.Path]::GetFullPath($DataDisk)
    if (-not (Test-Path $DataDisk)) {
        $lispPath = $DataDisk -replace '\\', '/'
        sbcl --noinform --non-interactive --eval "(defparameter cl-user::*data-disk* `"$lispPath`")" `
             --load (Join-Path $PSScriptRoot 'make-data-disk.lisp')
        if ($LASTEXITCODE -ne 0) { throw "creating the data disk failed ($LASTEXITCODE)" }
    }
    # One owner at a time (DATA-DISK.md 3.1): never while Windows has the disk mounted
    if ((Get-Command Get-VHD -ErrorAction SilentlyContinue) -and $DataDisk -like '*.vhdx') {
        $attached = $false
        try { $attached = (Get-VHD -Path $DataDisk).Attached } catch { }
        if ($attached) { throw "$DataDisk is mounted on Windows or attached to a VM; run .\run-hyperv.ps1 -DismountData first" }
    }
    # Without a variable store OVMF would keep its variables in a file NvVars on the data volume
    $vars = [IO.Path]::ChangeExtension($DataDisk, $null).TrimEnd('.') + '-ovmf-vars.fd'
    if (-not (Test-Path $vars)) { Copy-Item $FirmwareVars $vars }
    $format = if ($DataDisk -like '*.vhdx') { 'vhdx' } else { 'raw' }
    $arguments += @(
        '-drive', "if=pflash,format=raw,file=$vars",
        '-drive', "file=$DataDisk,format=$format,if=none,id=data",
        '-device', 'virtio-blk-pci,drive=data,disable-legacy=on'
    )
}
if ($Genesis) {
    # a virtio-net NIC on QEMU's user network, for (network-start) and (ping "10.0.2.2") (D44)
    $arguments += @('-netdev', 'user,id=net0', '-device', 'virtio-net-pci,netdev=net0,disable-legacy=on')
}
if ($Headless) { $arguments += @('-display', 'none') }
& $Qemu @arguments
