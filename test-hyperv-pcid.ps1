# Runs D90's PCID path where the CPU offers PCID: a Hyper-V generation 2 VM with four processors
# (QEMU offers no guest PCID under WHPX or TCG).  The disk (DJOS-CLC-TEST::*HYPERV-PCID-SCRIPT*)
# reports CPUID's PCID bit and CR4.PCIDE, times system calls, runs busybox sh's script of CLC-QEMU
# shell-scripts six times (fork, copy-on-write, execve: more address spaces than a CPU's 8 PCID
# slots), then has four threads start processes at once, and compares the frame pool before and
# after.  On a CPU whose PCID Hyper-V hides, the PCID line is a skip and the rest still runs: processes on
# four CPUs, and the boot heap layout (D118).  Opt-in: it needs an elevated PowerShell with the Hyper-V module.  It uses its own VM
# (DJOS-PCID-TEST) and a temporary disk, and removes them at the end.
#
#   .\test-hyperv-pcid.ps1 [-Processors 4] [-Compatible]
#
# -Compatible turns on the VM's processor compatibility mode: no AVX, and no 1 GiB pages, so that the firmware's
# page tables fill 1 GiB from 68 MiB on, where DJOS's static space and arena go (D243).  The VM then has 8 GiB, as the
# heap below 4 GiB is too small for this disk.
#
# Exit code 0 when every check passes.
param([string]$Name = 'DJOS-PCID-TEST', [int]$Processors = 4, [int]$TimeoutSeconds = 900, [switch]$Compatible)
$ErrorActionPreference = 'Stop'
$work = Join-Path ([IO.Path]::GetTempPath()) "djos-hvpcid-$([guid]::NewGuid().ToString('N').Substring(0, 8))"
$boot = Join-Path $work 'djos-hyperv-pcid.vhdx'
$latin1 = [Text.Encoding]::GetEncoding(28591)
$script:failures = 0
$script:checks = 0

function Check([bool]$ok, [string]$what, [string]$detail = '') {
    $script:checks++
    if ($ok) { Write-Host "  ok    $what" -ForegroundColor Green }
    else { $script:failures++; Write-Host "  FAIL  $what" -ForegroundColor Red; if ($detail) { Write-Host $detail } }
}

New-Item -ItemType Directory $work | Out-Null
try {
    Write-Host 'Building the PCID disk'
    $lispWork = ($work -replace '\\', '/') + '/'
    sbcl --dynamic-space-size 4096 --noinform --non-interactive `
         --eval '(load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))' `
         --eval '(dolist (d (list #p"D:/repositories/lap/" #p"D:/repositories/djos/")) (pushnew d asdf:*central-registry* :test (function equal)))' `
         --eval '(ql:quickload "djos-clc/test" :silent t)' `
         --eval "(djos-clc-test::build-hyperv-pcid-disk! `"$lispWork`")" | Out-Null
    if ($LASTEXITCODE -ne 0 -or -not (Test-Path $boot)) { throw "building the disk failed ($LASTEXITCODE)" }

    Write-Host "DJOS under Hyper-V, $Processors processors$(if ($Compatible) { ', compatibility mode' })"
    if (Get-VM -Name $Name -ErrorAction SilentlyContinue) { Stop-VM -Name $Name -TurnOff -Force -ErrorAction SilentlyContinue; Remove-VM -Name $Name -Force }
    $null = New-VM -Name $Name -Generation 2 -MemoryStartupBytes $(if ($Compatible) { 8192MB } else { 2048MB }) -NoVHD
    Get-VMNetworkAdapter -VMName $Name | Remove-VMNetworkAdapter
    Set-VM -Name $Name -ProcessorCount $Processors -StaticMemory -AutomaticCheckpointsEnabled $false -CheckpointType Disabled -AutomaticStopAction TurnOff
    if ($Compatible) { Set-VMProcessor -VMName $Name -CompatibilityForMigrationEnabled $true }
    Set-VMComPort -VMName $Name -Number 1 -Path "\\.\pipe\$Name-com1"
    $drive = Add-VMHardDiskDrive -VMName $Name -Path $boot -ControllerType SCSI -ControllerNumber 0 -ControllerLocation 0 -Passthru
    Set-VMFirmware -VMName $Name -EnableSecureBoot Off -FirstBootDevice $drive
    Start-VM -Name $Name

    $pipe = [IO.Pipes.NamedPipeClientStream]::new('.', "$Name-com1", [IO.Pipes.PipeDirection]::InOut, [IO.Pipes.PipeOptions]::Asynchronous)
    $pipe.Connect(60000)
    $buffer = [byte[]]::new(4096)
    $text = [Text.StringBuilder]::new()
    $read = $pipe.ReadAsync($buffer, 0, 4096)
    $end = [DateTime]::Now.AddSeconds($TimeoutSeconds)
    $finish = 'compiled code returned -?\d+|PANIC|genesis: (?!initrd of)[^\n]*\n|Unhandled |CLC error|CHECK DONE|CHECK ERROR|halted'
    while ([DateTime]::Now -lt $end -and $text.ToString() -notmatch $finish) {
        if ($read.IsCompleted) {
            $n = try { $read.GetAwaiter().GetResult() } catch { 0 }
            if ($n -le 0) { break }
            $chunk = $latin1.GetString($buffer, 0, $n)
            [void]$text.Append($chunk)
            foreach ($line in ($chunk -split "`n")) { if ($line -match 'CHECK |CYCLES') { Write-Host "    | $($line.TrimEnd())" -ForegroundColor DarkGray } }
            $read = $pipe.ReadAsync($buffer, 0, 4096)
        } else { Start-Sleep -Milliseconds 20 }
    }
    Start-Sleep -Seconds 2
    $pipe.Dispose()
    Stop-VM -Name $Name -TurnOff -Force
    $out = $text.ToString() -replace "`r", ''
    $tail = if ($out.Length -gt 3000) { $out.Substring($out.Length - 3000) } else { $out }

    # D90's path runs only where Hyper-V passes PCID through; on this repository's AMD host it does not
    # (WSL 2's guest sees invpcid but no pcid), so a CPU without it is reported, not failed
    if ($out -match 'CHECK PCID NIL NIL') { Write-Host '  skip  CPUID offers no PCID on this host: the PCID path did not run' -ForegroundColor Yellow }
    else { Check ($out -match 'CHECK PCID T T') 'CPUID offers PCID and CR4.PCIDE is on' $tail }
    Check ($out -match "CHECK CPUS $Processors") "$Processors CPUs online" $tail
    Check ($out -match 'CHECK COST-STATUS 0') 'the system-call cost program' $tail
    if ($out -match 'CALL-CYCLES (\d+)') { Write-Host "    getpid round trip: $($Matches[1]) cycles" }
    if ($out -match 'ROUND-CYCLES (\d+)') { Write-Host "    getpid and 128 page writes: $($Matches[1]) cycles" }
    foreach ($k in 0..5) { Check ($out -match "CHECK SCRIPT $k OK") "busybox sh runs the script, time $($k + 1)" $tail }
    Check ($out -match 'CHECK PARALLEL \(T T T T\)') 'four threads start processes at once' $tail
    Check ($out -match 'CHECK FRAMES (\d+) (\d+)' -and $Matches[1] -eq $Matches[2]) 'the frame pool is back where it was' $tail
    if ($out -match 'CHECK SHOOTDOWNS (\d+) (\d+)' -and [int64]$Matches[1] -gt 0) {
        Write-Host "    $($Matches[1]) TLB shootdowns, $([int64]$Matches[2] / [int64]$Matches[1]) cycles each"
    }
    Check ($out -match 'CHECK DONE') 'the script ends' $tail
} finally {
    if (Get-VM -Name $Name -ErrorAction SilentlyContinue) { Stop-VM -Name $Name -TurnOff -Force -ErrorAction SilentlyContinue; Remove-VM -Name $Name -Force }
    Remove-Item -LiteralPath $work -Recurse -Force -ErrorAction SilentlyContinue
}
Write-Host "$($script:checks - $script:failures) of $($script:checks) checks passed"
exit ([int]($script:failures -gt 0))
