# Tests the CLC runtime's StorVSC driver under Hyper-V (DECISIONS.md D53): a genesis disk whose
# script (DJOS-CLC-TEST::*HYPERV-CHECK-SCRIPT*) lists the block devices, writes, flushes and reads a
# 32 MiB scratch disk, mounts the data volume at /data/, reads a file Windows wrote and writes one;
# Windows then reads that file and chkdsk checks the volume.  Opt-in: it needs an elevated PowerShell
# with the Hyper-V module.  It uses its own VM (DJOS-GENESIS-TEST) and temporary disks, and removes
# them at the end.
#
#   .\test-hyperv-genesis.ps1
#
# Exit code 0 when every check passes.
param([string]$Name = 'DJOS-GENESIS-TEST', [int]$TimeoutSeconds = 900)
$ErrorActionPreference = 'Stop'
$work = Join-Path ([IO.Path]::GetTempPath()) "djos-hvgen-$([guid]::NewGuid().ToString('N').Substring(0, 8))"
$boot = Join-Path $work 'djos-hyperv-check.vhdx'
$listenerDisk = Join-Path $work 'djos-listener.vhdx'
$data = Join-Path $work 'data.vhdx'
$scratch = Join-Path $work 'scratch.vhdx'
$latin1 = [Text.Encoding]::GetEncoding(28591)
$script:failures = 0
$script:checks = 0

function Check([bool]$ok, [string]$what, [string]$detail = '') {
    $script:checks++
    if ($ok) { Write-Host "  ok    $what" -ForegroundColor Green }
    else { $script:failures++; Write-Host "  FAIL  $what" -ForegroundColor Red; if ($detail) { Write-Host $detail } }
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

New-Item -ItemType Directory $work | Out-Null
try {
    Write-Host 'Building the check disk and the data disk'
    $lispWork = ($work -replace '\\', '/') + '/'
    sbcl --dynamic-space-size 4096 --noinform --non-interactive `
         --eval '(load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))' `
         --eval '(dolist (d (list #p"D:/repositories/lap/" #p"D:/repositories/djos/")) (pushnew d asdf:*central-registry* :test (function equal)))' `
         --eval '(ql:quickload "djos-clc/test" :silent t)' `
         --eval "(djos-clc-test::build-hyperv-check-disk! `"$lispWork`")" `
         --eval "(djos-clc-test::build-genesis-disk! `"$lispWork`" :name `"djos-listener`")" | Out-Null
    if ($LASTEXITCODE -ne 0 -or -not (Test-Path $boot) -or -not (Test-Path $listenerDisk)) { throw "building the disks failed ($LASTEXITCODE)" }
    sbcl --noinform --non-interactive --eval "(defparameter cl-user::*data-disk* `"$($data -replace '\\', '/')`")" `
         --load (Join-Path $PSScriptRoot 'make-data-disk.lisp') | Out-Null
    New-VHD -Path $scratch -SizeBytes 32MB -Dynamic | Out-Null

    Write-Host 'Windows writes a file'
    Use-Volume { param($L) [IO.File]::WriteAllText("$L\from-windows.txt", "written by Windows`r`n") }

    Write-Host 'DJOS under Hyper-V'
    if (Get-VM -Name $Name -ErrorAction SilentlyContinue) { Stop-VM -Name $Name -TurnOff -Force -ErrorAction SilentlyContinue; Remove-VM -Name $Name -Force }
    $null = New-VM -Name $Name -Generation 2 -MemoryStartupBytes 2048MB -NoVHD
    Get-VMNetworkAdapter -VMName $Name | Remove-VMNetworkAdapter
    Set-VM -Name $Name -ProcessorCount 1 -StaticMemory -AutomaticCheckpointsEnabled $false -CheckpointType Disabled -AutomaticStopAction TurnOff
    Set-VMComPort -VMName $Name -Number 1 -Path "\\.\pipe\$Name-com1"
    $drive = Add-VMHardDiskDrive -VMName $Name -Path $boot -ControllerType SCSI -ControllerNumber 0 -ControllerLocation 0 -Passthru
    Add-VMHardDiskDrive -VMName $Name -Path $data -ControllerType SCSI -ControllerNumber 0 -ControllerLocation 1
    Add-VMHardDiskDrive -VMName $Name -Path $scratch -ControllerType SCSI -ControllerNumber 0 -ControllerLocation 2
    Set-VMFirmware -VMName $Name -EnableSecureBoot Off -FirstBootDevice $drive
    Start-VM -Name $Name

    $pipe = [IO.Pipes.NamedPipeClientStream]::new('.', "$Name-com1", [IO.Pipes.PipeDirection]::InOut, [IO.Pipes.PipeOptions]::Asynchronous)
    $pipe.Connect(60000)
    $buffer = [byte[]]::new(4096)
    $text = [Text.StringBuilder]::new()
    $read = $pipe.ReadAsync($buffer, 0, 4096)
    $end = [DateTime]::Now.AddSeconds($TimeoutSeconds)
    $finish = 'compiled code returned -?\d+|PANIC|genesis: (?!initrd of)[^\n]*\n|CLC error|CHECK DONE|CHECK ERROR'
    while ([DateTime]::Now -lt $end -and $text.ToString() -notmatch $finish) {
        if ($read.IsCompleted) {
            $n = try { $read.GetAwaiter().GetResult() } catch { 0 }
            if ($n -le 0) { break }
            $chunk = $latin1.GetString($buffer, 0, $n)
            [void]$text.Append($chunk)
            foreach ($line in ($chunk -split "`n")) { if ($line -match 'DJOS: block|CHECK ') { Write-Host "    | $($line.TrimEnd())" -ForegroundColor DarkGray } }
            $read = $pipe.ReadAsync($buffer, 0, 4096)
        } else { Start-Sleep -Milliseconds 20 }
    }
    Start-Sleep -Seconds 2
    $pipe.Dispose()
    Stop-VM -Name $Name -TurnOff -Force
    $out = $text.ToString()
    $tail = if ($out.Length -gt 3000) { $out.Substring($out.Length - 3000) } else { $out }

    Check ($out -match 'CHECK DEVICES 3') 'StorVSC finds three disks' $tail
    Check ($out -match 'DJOS: block: Hyper-V SCSI \d+, LUN 2, 65536 sectors') 'the scratch disk is LUN 2' $tail
    Check ($out -match 'CHECK WROTE 300') 'raw writes across requests' $tail
    Check ($out -match 'CHECK FLUSH T') 'SYNCHRONIZE CACHE' $tail
    Check ($out -match 'CHECK READ-BACK OK') 'raw reads' $tail
    Check ($out -match 'CHECK MOUNTED \(.*/data/') 'the data volume mounts at /data/' $tail
    Check ($out -match 'CHECK FROM-WINDOWS "written by Windows') 'DJOS reads the file Windows wrote' $tail
    Check ($out -match 'CHECK READ-FILE "written over StorVSC"') 'DJOS writes a file and reads it back' $tail
    Check ($out -match 'CHECK DONE') 'the script ends' $tail

    Write-Host 'Windows reads the volume'
    Use-Volume {
        param($L)
        Check (((fsutil dirty query $L) -join ' ') -match 'NOT Dirty') 'the volume is clean'
        $f = "$L\from-storvsc.txt"
        Check ((Test-Path $f) -and ([IO.File]::ReadAllText($f) -eq "written over StorVSC`n")) 'Windows reads the file DJOS wrote'
        $c = chkdsk $L 2>&1 | Out-String
        Check ($c -match 'found no problems') 'chkdsk finds no problems' $c
    }

    Write-Host 'The listener under Hyper-V: synthetic keyboard, mouse and /data/'
    Remove-VM -Name $Name -Force
    $null = New-VM -Name $Name -Generation 2 -MemoryStartupBytes 2048MB -NoVHD
    Get-VMNetworkAdapter -VMName $Name | Remove-VMNetworkAdapter
    Set-VM -Name $Name -ProcessorCount 1 -StaticMemory -AutomaticCheckpointsEnabled $false -CheckpointType Disabled -AutomaticStopAction TurnOff
    Set-VMComPort -VMName $Name -Number 1 -Path "\\.\pipe\$Name-com1"
    $drive = Add-VMHardDiskDrive -VMName $Name -Path $listenerDisk -ControllerType SCSI -ControllerNumber 0 -ControllerLocation 0 -Passthru
    Add-VMHardDiskDrive -VMName $Name -Path $data -ControllerType SCSI -ControllerNumber 0 -ControllerLocation 1
    Set-VMFirmware -VMName $Name -EnableSecureBoot Off -FirstBootDevice $drive
    Start-VM -Name $Name
    $pipe = [IO.Pipes.NamedPipeClientStream]::new('.', "$Name-com1", [IO.Pipes.PipeDirection]::InOut, [IO.Pipes.PipeOptions]::Asynchronous)
    $pipe.Connect(60000)
    $text = [Text.StringBuilder]::new()
    $read = $pipe.ReadAsync($buffer, 0, 4096)
    function Read-Until([string]$expect, [int]$start, [int]$seconds) {
        $end = [DateTime]::Now.AddSeconds($seconds)
        while ([DateTime]::Now -lt $end) {
            $found = $text.ToString().IndexOf($expect, $start)
            if ($found -ge 0) { return $found + $expect.Length }
            if ($script:read.IsCompleted) {
                $n = try { $script:read.GetAwaiter().GetResult() } catch { 0 }
                if ($n -le 0) { return -1 }
                [void]$text.Append($latin1.GetString($buffer, 0, $n))
                $script:read = $pipe.ReadAsync($buffer, 0, 4096)
            } else { Start-Sleep -Milliseconds 10 }
        }
        -1
    }
    $script:read = $read
    $prompt = Read-Until "CL-USER> " 0 $TimeoutSeconds
    $boot2 = $text.ToString()
    Check ($prompt -ge 0) 'the listener prompts' $(if ($boot2.Length -gt 3000) { $boot2.Substring($boot2.Length - 3000) } else { $boot2 })
    Check ($boot2.Contains('DJOS: VMBus keyboard ready')) 'the VMBus keyboard connects' $boot2
    Check ($boot2 -match 'DJOS: mounted .*/data/') 'the listener mounts /data/' $boot2
    if ($prompt -ge 0) {
        $vmc = Get-CimInstance -Namespace root\virtualization\v2 -ClassName Msvm_ComputerSystem -Filter "ElementName='$Name'"
        $keyboard = Get-CimAssociatedInstance -InputObject $vmc -ResultClassName Msvm_Keyboard
        $null = Invoke-CimMethod -InputObject $keyboard -MethodName TypeText -Arguments @{ asciiText = '(+ 40 2)' }
        $null = Invoke-CimMethod -InputObject $keyboard -MethodName TypeKey -Arguments @{ keyCode = 13 }
        $e = Read-Until "CL-USER> " $prompt 60
        $r = $text.ToString().Substring($prompt)
        Check ($e -ge 0 -and $r -match "42") 'text typed on the VMBus keyboard evaluates' $r
        # the keyboard interrupts on the console's vector (SINT2, D54): its counter rises while a line
        # is typed on it, with nothing arriving on COM1
        # each character once the last one's echo has come, as test-hyperv-network.ps1's Send-Line types
        function Send-Com([string]$line) {
            foreach ($c in $line.ToCharArray()) {
                $at = $text.Length
                for ($i = 0; $i -lt 5; $i++) {
                    $pipe.Write($latin1.GetBytes([string]$c), 0, 1); $pipe.Flush()
                    if ((Read-Until ([string]$c) $at 1) -ge 0) { break }
                }
            }
            $pipe.Write([byte[]]@(13), 0, 1); $pipe.Flush()
        }
        $start = $text.Length
        Send-Com '(defun kc () (djos-system::interrupt-count djos-system::*console-vector*))'
        $p1 = Read-Until "CL-USER> " $start 60
        if ($p1 -lt 0) { throw "No prompt: $($text.ToString().Substring($start))" }
        Send-Com '(defparameter *c0* (kc))'
        $p2 = Read-Until "CL-USER> " $p1 60
        if ($p2 -lt 0) { throw "No prompt: $($text.ToString().Substring($p1))" }
        $null = Invoke-CimMethod -InputObject $keyboard -MethodName TypeText -Arguments @{ asciiText = '(list (- (kc) *c0*) djos-system::*keyboard-routed*)' }
        $null = Invoke-CimMethod -InputObject $keyboard -MethodName TypeKey -Arguments @{ keyCode = 13 }
        $p3 = Read-Until "CL-USER> " $p2 60
        $r = $text.ToString().Substring([Math]::Max(0, $p2))
        Check ($p3 -ge 0 -and $r -match '\(([1-9][0-9]*) :VMBUS\)') 'the VMBus keyboard interrupts on the console vector' $r
        function Listener-Result([string]$form) {
            $from = $text.Length
            Send-Com $form
            if ((Read-Until "CL-USER> " $from 10) -lt 0) { throw "No prompt: $($text.ToString().Substring($from))" }
            $text.ToString().Substring($from) -replace "`e\[[0-9;]*m"   # without the listener's colors (D224)
        }
        $mouse = Get-CimAssociatedInstance -InputObject $vmc -ResultClassName Msvm_SyntheticMouse
        $r = Listener-Result '(and (mouse-start :width 1024 :height 768) (not (null djos-system::*vmouse-channel*)))'
        Check ($r -match '(?m)^T\r?$') 'the synthetic mouse negotiates SynthHID' $r
        if ($r -match '(?m)^T\r?$') {
            $null = Listener-Result '(defvar *events* nil)'
            $null = Listener-Result '(progn (add-mouse-hook (lambda (x y b) (push (list x y b) *events*))) t)'
            $null = Invoke-CimMethod -InputObject $mouse -MethodName SetAbsolutePosition -Arguments @{ HorizontalPosition = 256; VerticalPosition = 384 }
            $null = Invoke-CimMethod -InputObject $mouse -MethodName ClickButton -Arguments @{ ButtonIndex = [uint32]1 }
            $null = Invoke-CimMethod -InputObject $mouse -MethodName ClickButton -Arguments @{ ButtonIndex = [uint32]2 }
            $r = Listener-Result '(reverse *events*)'
            Check ($r -match '\(256 384 1\) \(256 384 0\) \(256 384 2\) \(256 384 0\)') 'absolute mouse position and left/right clicks reach hooks' $r
            $r = Listener-Result '(and (mouse-stop) (null (mouse-position)))'
            Check ($r -match '(?m)^T\r?$') 'the mouse stops' $r
            $null = Invoke-CimMethod -InputObject $mouse -MethodName ClickButton -Arguments @{ ButtonIndex = [uint32]1 }
            $null = Listener-Result '(mouse-start :width 512 :height 384)'
            $null = Invoke-CimMethod -InputObject $mouse -MethodName SetAbsolutePosition -Arguments @{ HorizontalPosition = 512; VerticalPosition = 192 }
            $r = Listener-Result '(multiple-value-list (mouse-position))'
            Check ($r -match '\(256 96 0 1\)') 'restart scales to new bounds without replaying clicks' $r
        }
        $start = $text.Length
        Send-Com '(quit)'
        $null = Read-Until 'compiled code returned' $start 60
        Check ($text.ToString().Substring($start) -match 'unmounted /data/') '(quit) unmounts /data/' $text.ToString().Substring($start)
    }
    $pipe.Dispose()
    Stop-VM -Name $Name -TurnOff -Force
} finally {
    if (Get-VM -Name $Name -ErrorAction SilentlyContinue) { Stop-VM -Name $Name -TurnOff -Force -ErrorAction SilentlyContinue; Remove-VM -Name $Name -Force }
    foreach ($v in @($data, $scratch)) { if ((Test-Path $v) -and (Get-VHD -Path $v).Attached) { Dismount-VHD -Path $v } }
    Remove-Item -LiteralPath $work -Recurse -Force -ErrorAction SilentlyContinue
}
Write-Host "$($script:checks - $script:failures) of $($script:checks) checks passed"
exit ([int]($script:failures -gt 0))
