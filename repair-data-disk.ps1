# Runs chkdsk on the data disk's FAT32 volume when DJOS did not unmount it (a closed QEMU window, a VM
# turned off, a crash).  DJOS mounts such a volume read-only, and then keeps every FASL it compiles in
# memory: each boot compiles the init file's systems again (DECISIONS.md D197).
#
#   .\repair-data-disk.ps1 [-DataDisk .\data\djos-data.vhdx]
#
# run-qemu.ps1 and run-hyperv.ps1 call it before they attach the disk.  A clean volume is only read.
# Needs an elevated PowerShell and the Hyper-V module; without them, or if the repair fails, it warns
# and returns: DJOS still boots, with /data/ read-only if the volume is dirty.
param([string]$DataDisk = (Join-Path $PSScriptRoot 'data\djos-data.vhdx'))
$ErrorActionPreference = 'Stop'

function Test-Dirty([int]$DiskNumber) {
    # the two marks clc-runtime/fat.lisp reads: bit 0 of the boot sector's byte 0x41, and FAT entry 1's
    # bit 27, which is clear on a dirty volume (DATA-DISK.md 6.6)
    $partition = Get-Partition -DiskNumber $DiskNumber | Where-Object { $_.Type -eq 'Basic' } | Select-Object -First 1
    if (-not $partition) { throw 'no basic-data partition' }
    $stream = [IO.FileStream]::new("\\.\PhysicalDrive$DiskNumber", 'Open', 'Read', 'ReadWrite', 4096)
    try {
        $sector = [byte[]]::new(4096)
        $null = $stream.Seek($partition.Offset, 'Begin')
        $null = $stream.Read($sector, 0, 4096)
        if ([Text.Encoding]::ASCII.GetString($sector, 82, 5) -ne 'FAT32') { return $false }
        if ($sector[0x41] -band 1) { return $true }
        $fat = $partition.Offset + 512 * [BitConverter]::ToUInt16($sector, 14)
        $null = $stream.Seek($fat - $fat % 4096, 'Begin')
        $null = $stream.Read($sector, 0, 4096)
        return -not ([BitConverter]::ToUInt32($sector, $fat % 4096 + 4) -band 0x08000000)
    } finally { $stream.Dispose() }
}

$admin = ([Security.Principal.WindowsPrincipal][Security.Principal.WindowsIdentity]::GetCurrent()).IsInRole(
    [Security.Principal.WindowsBuiltInRole]::Administrator)
if (-not $admin -or -not (Get-Command Mount-VHD -ErrorAction SilentlyContinue)) {
    Write-Warning 'The data disk was not checked for an unclean shutdown: that needs an elevated PowerShell and Hyper-V.'
    return
}
$DataDisk = (Get-Item -LiteralPath $DataDisk).FullName
if ($DataDisk -notlike '*.vhdx') { return }
if ((Get-VHD -Path $DataDisk).Attached) { throw "$DataDisk is mounted on Windows or attached to a VM" }

try {
    $dirty = $true
    try {
        $dirty = Test-Dirty (Mount-VHD -Path $DataDisk -ReadOnly -NoDriveLetter -Passthru | Get-Disk).Number
    } catch {
        Write-Verbose "read-only check: $_"       # e.g. a VHDX log to replay, which takes a writable mount
    } finally {
        if ((Get-VHD -Path $DataDisk).Attached) { Dismount-VHD -Path $DataDisk }
    }
    if (-not $dirty) { return }

    Write-Host "$DataDisk was not unmounted cleanly: running chkdsk on it."
    $number = (Mount-VHD -Path $DataDisk -Passthru | Get-Disk).Number
    $partition = Get-Partition -DiskNumber $number | Where-Object { $_.Type -eq 'Basic' } | Select-Object -First 1
    if (-not $partition.DriveLetter -or $partition.DriveLetter -eq [char]0) {
        $partition | Add-PartitionAccessPath -AssignDriveLetter
        $partition = Get-Partition -DiskNumber $number -PartitionNumber $partition.PartitionNumber
    }
    # Y: keep lost cluster chains as files (FOUND.000) rather than drop them
    'Y' | chkdsk "$($partition.DriveLetter):" /f /x | Where-Object { $_ -match '\S' -and $_ -notmatch 'percent' } | Out-Host
    $code = $LASTEXITCODE
    Write-VolumeCache -DriveLetter $partition.DriveLetter
    if (Test-Dirty $number) { throw "chkdsk ($code) left the volume dirty" }
} catch {
    Write-Warning "The data disk was not repaired: $_.  DJOS will mount it read-only if it is dirty."
} finally {
    if ((Get-VHD -Path $DataDisk).Attached) { Dismount-VHD -Path $DataDisk }
}
