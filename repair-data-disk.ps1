# Runs chkdsk on each disk that has a FAT32 volume marked dirty: DJOS did not unmount it (a closed QEMU
# window, a VM turned off, a crash).  DJOS mounts such a data volume read-only, and then keeps every FASL
# it compiles in memory: each boot compiles the init file's systems again (DECISIONS.md D197).
#
#   .\repair-data-disk.ps1 [[-Disk] .\data\djos-data.vhdx, ...]
#
# run-qemu.ps1 and run-hyperv.ps1 call it with every disk they are about to attach that can have such a
# volume: the boot disk, the data disk, the memory disk and the Linux disk (the single-level store has no file system).
# A clean volume is only read.  A disk is a .vhdx or a raw image with a GPT.  Windows cannot mount a raw
# image, so chkdsk runs on a copy of it in the VHD format, which replaces it only when it is clean.
# Needs an elevated PowerShell and the Hyper-V module (for a raw image only if it is dirty); without them,
# or if a disk is in use or its repair fails, it warns and goes on: DJOS still boots, with /data/
# read-only if that volume is dirty.
param([Alias('DataDisk')][string[]]$Disk = (Join-Path $PSScriptRoot 'data\djos-data.vhdx'))
$ErrorActionPreference = 'Stop'

function Test-Dirty([string]$Path) {
    # whether a FAT32 partition of PATH, a raw image or \\.\PhysicalDriveN, has one of the two marks that
    # clc-runtime/fat.lisp reads: bit 0 of the boot sector's byte 0x41, or bit 27 of FAT entry 1, which is
    # clear on a dirty volume (DATA-DISK.md 6.6)
    $stream = [IO.FileStream]::new($Path, 'Open', 'Read', 'ReadWrite', 4096)
    $sector = {
        param([long]$number)
        $block = [byte[]]::new(4096)                    # a physical drive is read in whole, aligned sectors
        $null = $stream.Seek(4096 * [Math]::Floor($number / 8), 'Begin')
        $null = $stream.Read($block, 0, 4096)
        , [byte[]]$block[(512 * ($number % 8))..(512 * ($number % 8) + 511)]
    }
    try {
        $header = & $sector 1
        if ([Text.Encoding]::ASCII.GetString($header, 0, 8) -ne 'EFI PART') { return $false }
        $entries = [BitConverter]::ToInt64($header, 72)
        $size = [BitConverter]::ToInt32($header, 84)
        for ($i = 0; $i -lt [BitConverter]::ToInt32($header, 80); $i++) {
            if ($i * $size % 512 -eq 0) { $table = & $sector ($entries + $i * $size / 512) }
            $start = [BitConverter]::ToInt64($table, $i * $size % 512 + 32)
            if ($start -eq 0) { continue }
            $boot = & $sector $start
            if ([Text.Encoding]::ASCII.GetString($boot, 82, 5) -ne 'FAT32') { continue }
            $fat = & $sector ($start + [BitConverter]::ToUInt16($boot, 14))
            if (($boot[0x41] -band 1) -or -not ([BitConverter]::ToUInt32($fat, 4) -band 0x08000000)) { return $true }
        }
        return $false
    } finally { $stream.Dispose() }
}

function Dismount-Quietly([string]$Path) {
    if ((Get-VHD -Path $Path).Attached) { Dismount-VHD -Path $Path }
}

function Repair-VirtualDisk([string]$Path) {
    # chkdsk on every FAT32 volume of the virtual disk PATH; an error if one is still dirty afterwards
    Write-Host "$($Path -replace '\.chkdsk\.vhd$') was not unmounted cleanly: running chkdsk on it."
    try {
        $number = (Mount-VHD -Path $Path -NoDriveLetter -Passthru).DiskNumber
        for ($try = 0; $try -lt 25; $try++) {           # Windows finds the volumes a moment after the disk
            $volumes = @(Get-Partition -DiskNumber $number | Get-Volume -ErrorAction SilentlyContinue |
                         Where-Object { $_.FileSystemType -eq 'FAT32' })
            if ($volumes) { break }
            Start-Sleep -Milliseconds 200
        }
        if (-not $volumes) { throw 'Windows finds no FAT32 volume on it' }
        foreach ($volume in $volumes) {
            # Y: keep lost cluster chains as files (FOUND.000) rather than drop them
            'Y' | chkdsk $volume.Path.TrimEnd('\') /f /x | Where-Object { $_ -match '\S' -and $_ -notmatch 'percent' } | Out-Host
            $code = $LASTEXITCODE
            $volume | Write-VolumeCache
        }
        if (Test-Dirty "\\.\PhysicalDrive$number") { throw "chkdsk ($code) left the volume dirty" }
    } finally { Dismount-Quietly $Path }
}

function Get-VhdFooter([long]$Size) {
    # the 512 bytes that make a raw image of SIZE bytes a fixed VHD; its numbers are big-endian
    $footer = [byte[]]::new(512)
    $put = {
        param([int]$offset, [int]$count, [uint64]$value)
        for ($i = 0; $i -lt $count; $i++) { $footer[$offset + $count - 1 - $i] = [byte](($value -shr (8 * $i)) -band 255) }
    }
    [Text.Encoding]::ASCII.GetBytes('conectix').CopyTo($footer, 0)
    & $put 8 4 2                                        # features: only the bit that is always set
    & $put 12 4 0x10000                                 # version 1.0
    & $put 16 8 ([uint64]::MaxValue)                    # no dynamic header
    [Text.Encoding]::ASCII.GetBytes('Wi2k').CopyTo($footer, 36)
    & $put 40 8 $Size
    & $put 48 8 $Size
    & $put 56 2 ([Math]::Min(65535, [Math]::Floor($Size / (512 * 16 * 63))))    # cylinders, heads, sectors
    & $put 58 1 16
    & $put 59 1 63
    & $put 60 4 2                                       # a fixed disk
    [guid]::NewGuid().ToByteArray().CopyTo($footer, 68)
    & $put 64 4 ([uint32]::MaxValue - ($footer | Measure-Object -Sum).Sum)
    , $footer
}

function Repair-RawImage([string]$Path) {
    $copy = "$Path.chkdsk.vhd"
    try {
        # opened for nobody else: an image that a running QEMU has mounted is dirty too, and must be left alone
        try { $from = [IO.FileStream]::new($Path, 'Open', 'Read', 'None') } catch { throw 'it is dirty, but another program is using it' }
        try {
            $size = $from.Length
            $to = [IO.FileStream]::new($copy, 'Create', 'Write', 'None')
            try { $from.CopyTo($to); $to.Write((Get-VhdFooter $size), 0, 512) } finally { $to.Dispose() }
        } finally { $from.Dispose() }
        Repair-VirtualDisk $copy
        $to = [IO.FileStream]::new($copy, 'Open', 'Write', 'None')
        try { $to.SetLength($size) } finally { $to.Dispose() }
        Move-Item -LiteralPath $copy -Destination $Path -Force
    } finally { if (Test-Path -LiteralPath $copy) { Remove-Item -LiteralPath $copy } }
}

$canMount = (Get-Command Mount-VHD -ErrorAction SilentlyContinue) -and
    ([Security.Principal.WindowsPrincipal][Security.Principal.WindowsIdentity]::GetCurrent()).IsInRole(
        [Security.Principal.WindowsBuiltInRole]::Administrator)
$needs = 'this needs an elevated PowerShell and Hyper-V'
foreach ($path in $Disk) {
    try {
        $path = (Get-Item -LiteralPath $path).FullName
        $virtual = $path -like '*.vhdx' -or $path -like '*.vhd'
        if ($virtual) {
            if (-not $canMount) { throw $needs }
            if ((Get-VHD -Path $path).Attached) { throw 'it is mounted on Windows or attached to a VM' }
            $dirty = $true
            try {
                $dirty = Test-Dirty "\\.\PhysicalDrive$((Mount-VHD -Path $path -ReadOnly -NoDriveLetter -Passthru).DiskNumber)"
            } catch {
                Write-Verbose "read-only check: $_"     # e.g. a VHDX log to replay, which takes a writable mount
            } finally { Dismount-Quietly $path }
        } else { $dirty = Test-Dirty $path }
        if (-not $dirty) { continue }
        if (-not $canMount) { throw "it is dirty, and $needs" }
        if ($virtual) { Repair-VirtualDisk $path } else { Repair-RawImage $path }
    } catch {
        Write-Warning "No chkdsk on ${path}: $("$_".TrimEnd('.')).  If its volume is dirty, DJOS may mount it read-only."
    }
}
