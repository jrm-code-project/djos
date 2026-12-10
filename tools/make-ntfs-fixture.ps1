# Makes the NTFS test volume (DECISIONS.md D69) with Windows itself: a 32 MiB GPT disk, one NTFS
# partition labelled "ntfsdata" (4 KiB clusters, 8.3 names on), filled with what the reader must
# handle: resident and non-resident files, a directory large enough for index allocation records,
# a file fragmented into a run per cluster (its runlist overflows into an attribute list), an LZNT1-
# compressed file, a sparse file, an alternate data stream and Unicode names.  Elevated, with the
# Hyper-V PowerShell module.  Writes the raw disk to the path given (default build/ntfs-fixture.img);
# clc-ntfs.lisp's PACK-NTFS-FIXTURE packs it into clc-tests/ntfs-fixture.bin.
param([string]$Out = "$PSScriptRoot\..\build\ntfs-fixture.img")
$ErrorActionPreference = 'Stop'
$vhd = Join-Path $env:TEMP "djos-ntfs-fixture-$PID.vhd"
if (Test-Path $vhd) { Remove-Item $vhd }
New-VHD -Path $vhd -Fixed -SizeBytes 32MB | Out-Null
$disk = Mount-VHD -Path $vhd -Passthru | Get-Disk
try {
  Initialize-Disk -Number $disk.Number -PartitionStyle GPT
  $p = New-Partition -DiskNumber $disk.Number -UseMaximumSize -AssignDriveLetter
  Format-Volume -Partition $p -FileSystem NTFS -AllocationUnitSize 4096 -NewFileSystemLabel ntfsdata -Confirm:$false | Out-Null
  $L = "$($p.DriveLetter):"
  fsutil 8dot3name set $L 0 | Out-Null
  $enc = [Text.UTF8Encoding]::new($false)
  function Block([int]$k) {           # a 4 KiB block that names itself, then zeros
    $b = [byte[]]::new(4096); $t = $enc.GetBytes(("block {0:D5}`n" -f $k)); [Array]::Copy($t, $b, $t.Length); $b
  }
  [IO.File]::WriteAllText("$L\readme.txt", "hello from Windows`nsecond line`n", $enc)
  New-Item -ItemType Directory "$L\src\Deeper Still" | Out-Null
  [IO.File]::WriteAllText("$L\src\hello.lisp", "(defun ntfs-hello () (list :hello 69))", $enc)
  [IO.File]::WriteAllText("$L\src\Deeper Still\Long File Name.text", "deep", $enc)
  [IO.File]::WriteAllText("$L\$([char]0xDC)n$([char]0xEF)code $([char]0x3BB).txt", "unicode", $enc)
  [IO.File]::WriteAllBytes("$L\empty.dat", [byte[]]::new(0))
  # compressed.txt: LZNT1 (compression units of 16 clusters), with an incompressible stretch
  $sb = [Text.StringBuilder]::new()
  for ($i = 0; $i -lt 6000; $i++) { [void]$sb.Append(("line {0} of the compressed file`n" -f $i)) }
  $rng = [Random]::new(69); $noise = [byte[]]::new(70000); $rng.NextBytes($noise)
  $text = $enc.GetBytes($sb.ToString())
  New-Item -ItemType Directory "$L\packed" | Out-Null
  compact /c /q "$L\packed" | Out-Null
  $cf = [IO.File]::Create("$L\packed\compressed.txt"); $cf.Write($text, 0, $text.Length); $cf.Write($noise, 0, $noise.Length); $cf.Write($text, 0, $text.Length); $cf.Close()
  [IO.File]::WriteAllBytes("$L\noise.bin", $noise)
  # sparse.bin: 1 MiB, data only in its first and last 4 KiB
  $s = [IO.File]::Create("$L\sparse.bin"); $s.Close()
  fsutil sparse setflag "$L\sparse.bin" | Out-Null
  $s = [IO.File]::OpenWrite("$L\sparse.bin"); $s.SetLength(1MB)
  $b = Block 1; $s.Write($b, 0, 4096); $s.Seek(1MB - 4096, 'Begin') | Out-Null; $b = Block 255; $s.Write($b, 0, 4096); $s.Close()
  fsutil sparse setrange "$L\sparse.bin" 4096 1040384 | Out-Null
  Set-Content -Path "$L\readme.txt" -Stream extra -Value "an alternate data stream"
  (Get-Item "$L\readme.txt").LastWriteTimeUtc = [DateTime]::new(2026, 12, 10, 12, 0, 0, [DateTimeKind]::Utc)
  # many/: 400 one-cluster files, enough for an index of several INDX records
  New-Item -ItemType Directory "$L\many" | Out-Null
  for ($i = 0; $i -lt 400; $i++) { [IO.File]::WriteAllBytes(("$L\many\file{0:D4}.bin" -f $i), (Block $i)) }
  # fragmented.bin grows a cluster at a time in turn with another file, deleted afterwards: Windows
  # gives each a few clusters at a time, so it ends in hundreds of runs, more than one record holds
  $f = [IO.File]::Create("$L\fragmented.bin"); $g = [IO.File]::Create("$L\other.tmp"); $zero = [byte[]]::new(4096)
  for ($k = 0; $k -lt 1500; $k++) { $b = Block $k; $f.Write($b, 0, 4096); $f.Flush($true); $g.Write($zero, 0, 4096); $g.Flush($true) }
  $f.Close(); $g.Close(); Remove-Item "$L\other.tmp"
  "fragmented.bin: $((fsutil file queryextents "$L\fragmented.bin" | Measure-Object -Line).Lines) extents"
  'fixture written'
} finally { Dismount-VHD -Path $vhd }
# a fixed VHD is the raw disk followed by a 512-byte footer
Move-Item -Force $vhd $Out
$s = [IO.File]::OpenWrite((Resolve-Path $Out)); $s.SetLength($s.Length - 512); $s.Close()
"wrote $Out"
