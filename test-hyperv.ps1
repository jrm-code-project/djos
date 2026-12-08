# Tests the data disk under Hyper-V (DATA-DISK.md 12.4): VMBus, StorVSC and FAT32 in a generation 2
# VM, and the round trip through Windows; also the synthetic VMBus keyboard (DRIVERS.md 7a), typed on
# through Msvm_Keyboard.  Opt-in: it needs an elevated PowerShell with the Hyper-V
# module.  It uses its own VM (DJOS-TEST) and a temporary data disk, and removes both at the end.
#
#   .\test-hyperv.ps1           test build\djos.vhdx (built if missing)
#   .\test-hyperv.ps1 -Build    rebuild first
#
# Exit code 0 when every check passes.
param([switch]$Build, [string]$Name = 'DJOS-TEST')
$ErrorActionPreference = 'Stop'
$run = Join-Path $PSScriptRoot 'run-hyperv.ps1'
$work = Join-Path ([IO.Path]::GetTempPath()) "djos-hyperv-$([guid]::NewGuid().ToString('N').Substring(0, 8))"
$data = Join-Path $work 'data.vhdx'
$latin1 = [Text.Encoding]::GetEncoding(28591)
$script:failures = 0
$script:checks = 0

function Check([bool]$ok, [string]$what, [string]$detail = '') {
    $script:checks++
    if ($ok) { Write-Host "  ok    $what" -ForegroundColor Green }
    else { $script:failures++; Write-Host "  FAIL  $what" -ForegroundColor Red; if ($detail) { Write-Host $detail } }
}

# A serial session over the VM's COM1 pipe.  Input goes one byte at a time (Hyper-V's COM1 keeps
# only the first byte of a multi-byte pipe write); a reset of the VM closes the pipe.
function Open-Console {
    $s = @{ Pipe = [IO.Pipes.NamedPipeClientStream]::new('.', "$Name-com1", [IO.Pipes.PipeDirection]::InOut,
                                                        [IO.Pipes.PipeOptions]::Asynchronous)
            Buffer = [byte[]]::new(4096); Text = [Text.StringBuilder]::new() }
    $s.Pipe.Connect(60000)
    $s.Read = $s.Pipe.ReadAsync($s.Buffer, 0, 4096)
    $s
}
function Read-Until($s, [string]$expect, [int]$start, [int]$seconds = 120) {
    $end = [DateTime]::Now.AddSeconds($seconds)
    while ([DateTime]::Now -lt $end) {
        $found = $s.Text.ToString().IndexOf($expect, $start)
        if ($found -ge 0) { return $found + $expect.Length }
        if ($s.Read.IsCompleted) {
            $n = try { $s.Read.GetAwaiter().GetResult() } catch { 0 }
            if ($n -le 0) { return -1 }
            [void]$s.Text.Append($latin1.GetString($s.Buffer, 0, $n))
            $s.Read = $s.Pipe.ReadAsync($s.Buffer, 0, 4096)
        } else { Start-Sleep -Milliseconds 5 }
    }
    -1
}
function Send-Line($s, [string]$line) {
    foreach ($b in $latin1.GetBytes($line + "`r")) { $s.Pipe.Write([byte[]]@($b), 0, 1); $s.Pipe.Flush(); Start-Sleep -Milliseconds 2 }
}
function Exchange($s, [string]$line, [int]$seconds = 120) {
    $start = $s.Text.Length
    Send-Line $s $line
    $end = Read-Until $s 'DJOS> ' $start $seconds
    if ($end -lt 0) { return $s.Text.ToString().Substring($start) }
    $s.Text.ToString().Substring($start, $end - $start)
}
function Start-Session {
    & $run -Name $Name -NoWindow -NoConsole -DataDisk $data | Out-Host
    $s = Open-Console
    $null = Read-Until $s 'DJOS> ' 0 180
    $s
}
function Wait-Off([int]$seconds = 60) {
    $end = [DateTime]::Now.AddSeconds($seconds)
    while ((Get-VM $Name).State -ne 'Off' -and [DateTime]::Now -lt $end) { Start-Sleep -Milliseconds 500 }
    (Get-VM $Name).State -eq 'Off'
}
function Use-Volume([scriptblock]$body) {
    $disk = Mount-VHD -Path $data -Passthru | Get-Disk
    try {
        Start-Sleep -Seconds 2
        $p = $disk | Get-Partition | Where-Object { $_.Type -eq 'Basic' }
        if (-not $p.DriveLetter) { $p | Add-PartitionAccessPath -AssignDriveLetter; $p = $disk | Get-Partition | Where-Object { $_.Type -eq 'Basic' } }
        & $body "$($p.DriveLetter):"
    } finally { Dismount-VHD -Path $data }
}

if ($Build -or -not (Test-Path (Join-Path $PSScriptRoot 'build\djos.vhdx'))) {
    sbcl --noinform --non-interactive --load (Join-Path $PSScriptRoot 'build.lisp')
    if ($LASTEXITCODE -ne 0) { throw "build failed ($LASTEXITCODE)" }
}
New-Item -ItemType Directory $work | Out-Null
try {
    $lispPath = $data -replace '\\', '/'
    sbcl --noinform --non-interactive --eval "(defparameter cl-user::*data-disk* `"$lispPath`")" `
         --load (Join-Path $PSScriptRoot 'make-data-disk.lisp') | Out-Null

    Write-Host 'Windows writes files'
    Use-Volume {
        param($L)
        New-Item -ItemType Directory "$L\Source Files" | Out-Null
        [IO.File]::WriteAllText("$L\Source Files\cube.lisp", '(defun cube (x) (* x (* x x)))')
        [IO.File]::WriteAllText("$L\From Windows.txt", "Line one`r`nZ$([char]0xFC)rich`r`n", [Text.UTF8Encoding]::new($true))
    }

    Write-Host 'DJOS under Hyper-V'
    $s = Start-Session
    $boot = $s.Text.ToString()
    Check ($boot -match 'DJOS: VMBus 5\.\d, \d+ offers') 'VMBus connects' $boot
    Check ($boot.Contains('data volume sdb1 (DJOSDATA) mounted read-write')) 'the data volume mounts read-write' $boot
    $r = Exchange $s '(disks)'; Check ($r -match 'sdb  1024 MiB  Hyper-V SCSI, LUN 1') 'the data disk is LUN 1' $r
    # the synthetic VMBus keyboard (DRIVERS.md 7a): text (Unicode events) and raw scan codes
    Check ($boot.Contains('DJOS: VMBus keyboard ready')) 'the VMBus keyboard connects' $boot
    $vm = Get-CimInstance -Namespace root\virtualization\v2 -ClassName Msvm_ComputerSystem -Filter "ElementName='$Name'"
    $keyboard = Get-CimAssociatedInstance -InputObject $vm -ResultClassName Msvm_Keyboard
    $start = $s.Text.Length
    $null = Invoke-CimMethod -InputObject $keyboard -MethodName TypeText -Arguments @{ asciiText = '(+ 40 2)' }
    $null = Invoke-CimMethod -InputObject $keyboard -MethodName TypeKey -Arguments @{ keyCode = 13 }
    $end = Read-Until $s 'DJOS> ' $start 60
    $r = $s.Text.ToString().Substring($start)
    Check ($end -ge 0 -and $r -match "`r`n42`r`n") 'text typed on the VMBus keyboard' $r
    # Shift+9 ( Shift+= + space 1 space 2 Shift+0 ) and the keypad Enter (E0 1C)
    $start = $s.Text.Length
    $codes = [byte[]](0x2A,0x0A,0x8A,0xAA, 0x2A,0x0D,0x8D,0xAA, 0x39,0xB9, 0x02,0x82, 0x39,0xB9, 0x03,0x83, 0x2A,0x0B,0x8B,0xAA, 0xE0,0x1C,0xE0,0x9C)
    $null = Invoke-CimMethod -InputObject $keyboard -MethodName TypeScancodes -Arguments @{ scanCodes = $codes }
    $end = Read-Until $s 'DJOS> ' $start 60
    $r = $s.Text.ToString().Substring($start)
    Check ($end -ge 0 -and $r -match "\(\+ 1 2\)`r`n3`r`n") 'scan codes typed on the VMBus keyboard' $r
    $r = Exchange $s '(load "source files/cube.lisp")'; Check ($r -match "`r`nT`r`n") 'load a file Windows wrote' $r
    $r = Exchange $s '(cube 3)'; Check ($r -match "`r`n27`r`n") 'its function runs' $r
    $r = Exchange $s '(read-file "from windows.txt")'
    Check ($r.Contains("`"Line one`r`nZ$([char]0xFC)rich`r`n`"")) 'UTF-8 with a BOM and CRLF reads as Latin-1 text' $r
    $r = Exchange $s '(make-directory "From DJOS")'; Check ($r -match "`r`nT`r`n") 'make a directory' $r
    $r = Exchange $s '(write-file "From DJOS/result.txt" "Written by DJOS")'; Check ($r -match "`r`n15`r`n") 'write a file' $r
    $null = Exchange $s '(setq big "0123456789abcdef")'
    $null = Exchange $s '(dotimes (i 17) (setq big (string-append big big)))'
    $r = Exchange $s '(write-file "big.bin" (string-append big "end"))'; Check ($r -match "`r`n2097155`r`n") 'write 2 MiB' $r
    $r = Exchange $s '(string-length (read-file "big.bin"))'; Check ($r -match "`r`n2097155`r`n") 'read it back' $r
    $start = $s.Text.Length
    Send-Line $s 'quit'
    $null = Read-Until $s 'powering off' $start 60
    Check ($s.Text.ToString().Substring($start).Contains('data volume unmounted')) 'quit unmounts' $s.Text.ToString().Substring($start)
    $s.Pipe.Dispose()
    Check (Wait-Off) 'quit turns the VM off'

    Write-Host 'Windows reads them'
    Use-Volume {
        param($L)
        Check (((fsutil dirty query $L) -join ' ') -match 'NOT Dirty') 'the volume is clean'
        Check ([IO.File]::ReadAllText("$L\From DJOS\result.txt") -eq 'Written by DJOS') 'Windows reads the file DJOS wrote'
        Check ((Get-Item "$L\big.bin").Length -eq 2097155) 'and the 2 MiB file'
        $age = ([DateTime]::Now - (Get-Item "$L\From DJOS\result.txt").LastWriteTime).TotalMinutes
        Check ($age -ge -2 -and $age -lt 30) "its time is local time ($([int]$age) minutes old)"
        $c = chkdsk $L 2>&1 | Out-String
        Check ($c -match 'found no problems') 'chkdsk finds no problems' $c
    }

    Write-Host 'A VM turned off without quit, and a reboot'
    $s = Start-Session
    $r = Exchange $s '(write-file "unclean.txt" "x")'; Check ($r -match "`r`n1`r`n") 'write before turning off' $r
    $s.Pipe.Dispose()
    Stop-VM -Name $Name -TurnOff -Force
    $s = Start-Session
    $boot = $s.Text.ToString()
    Check ($boot.Contains('mounted read-only: it was not unmounted cleanly')) 'the next boot mounts read-only' $boot
    $r = Exchange $s '(read-file "unclean.txt")'; Check ($r.Contains('"x"')) 'the flushed write is there' $r
    $null = Exchange $s '(setq marker 7)'
    Send-Line $s '(reboot)'
    $s.Pipe.Dispose()
    Start-Sleep -Seconds 3
    $s = Open-Console
    $null = Read-Until $s 'DJOS> ' 0 180
    # the boot log has usually gone by before the pipe is open again: ask for the disks instead,
    # which StorVSC finds only through a new VMBus connection
    $r = Exchange $s 'marker'; Check ($r -match 'undefined') 'the machine really restarted' $r
    $r = Exchange $s '(disks)'; Check ($r -match 'sdb  1024 MiB  Hyper-V SCSI') 'VMBus and StorVSC connect again after (reboot)' $r
    $s.Pipe.Dispose()
    Stop-VM -Name $Name -TurnOff -Force
    Use-Volume {
        param($L)
        Check (((fsutil dirty query $L) -join ' ') -match 'is Dirty') 'Windows sees the volume dirty'
        $c = chkdsk $L /f 2>&1 | Out-String
        Check ($c -match 'found no problems') 'chkdsk /f finds nothing to fix' $c
    }
} finally {
    if (Get-VM -Name $Name -ErrorAction SilentlyContinue) { & $run -Name $Name -Remove | Out-Null }
    if ((Test-Path $data) -and (Get-VHD -Path $data).Attached) { Dismount-VHD -Path $data }
    Remove-Item -LiteralPath $work -Recurse -Force -ErrorAction SilentlyContinue
}
Write-Host "$($script:checks - $script:failures) of $($script:checks) checks passed"
exit ([int]($script:failures -gt 0))
