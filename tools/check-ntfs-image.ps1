# Has Windows check an NTFS volume DJOS changed (DECISIONS.md D71): the raw disk image given (a GPT
# disk, as tools/make-ntfs-fixture.ps1 makes and clc-ntfs.lisp writes back) becomes a fixed VHD,
# mounted read-only; the files Windows sees are listed with their MD5 hashes, then chkdsk checks the
# volume without fixing anything.  Elevated, with the Hyper-V PowerShell module.  Prints, in
# UTF-8, "CHKDSK-EXIT n" (0: no problems) and one "FILE <md5> <length> <path>" line per file; exits
# with chkdsk's code.
param([Parameter(Mandatory)][string]$Image)
$ErrorActionPreference = 'Stop'
[Console]::OutputEncoding = [Text.UTF8Encoding]::new($false)
$bytes = [IO.File]::ReadAllBytes((Resolve-Path $Image))
$vhd = Join-Path $env:TEMP "djos-ntfs-check-$PID.vhd"
if (Test-Path $vhd) { Remove-Item $vhd }
New-VHD -Path $vhd -Fixed -SizeBytes $bytes.Length | Out-Null
# a fixed VHD is the raw disk followed by a 512-byte footer: the image goes over the disk part
$s = [IO.File]::OpenWrite($vhd); $s.Write($bytes, 0, $bytes.Length); $s.Close()
$code = 3
try {
  $disk = Mount-VHD -Path $vhd -ReadOnly -Passthru | Get-Disk
  $p = Get-Partition -DiskNumber $disk.Number | Where-Object { $_.Type -eq 'Basic' } | Select-Object -First 1
  $dir = Join-Path $env:TEMP "djos-ntfs-check-$PID"
  New-Item -ItemType Directory $dir | Out-Null
  Add-PartitionAccessPath -DiskNumber $disk.Number -PartitionNumber $p.PartitionNumber -AccessPath "$dir\"
  try {
    # the files first: chkdsk dismounts the volume
    $md5 = [Security.Cryptography.MD5]::Create()
    Get-ChildItem -LiteralPath "$dir\" -Recurse -Force -File |
      Where-Object { $_.FullName -notmatch 'System Volume Information' } |
      ForEach-Object {
        # .NET's MD5: Windows PowerShell started with PowerShell 7's module path finds no Get-FileHash
        $h = [BitConverter]::ToString($md5.ComputeHash([IO.File]::ReadAllBytes($_.FullName))).Replace('-', '')
        "FILE $h $($_.Length) $($_.FullName.Substring($dir.Length + 1).Replace('\', '/'))"
      }
    chkdsk $dir | ForEach-Object { "CHKDSK $_" }
    $code = $LASTEXITCODE
    "CHKDSK-EXIT $code"
  } finally {
    Remove-PartitionAccessPath -DiskNumber $disk.Number -PartitionNumber $p.PartitionNumber -AccessPath "$dir\"
    Remove-Item $dir
  }
} finally {
  Dismount-VHD -Path $vhd
  Remove-Item $vhd
}
exit $code
