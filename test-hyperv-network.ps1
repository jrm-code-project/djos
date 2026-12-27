# Tests the CLC runtime's NetVSC driver under Hyper-V (DECISIONS.md D66), in a VM with a network
# adapter on a virtual switch (the Default Switch: NAT, DHCP and DNS).  Needs the internet.
#
# 1. The genesis listener starts NetVSC and DHCP. Typed at the listener over COM1:
#    RESOLVE-HOST, an HTTP request over a TCP stream, and a download of about 600 KB, which goes
#    through the receive buffer many times over.
# 2. The Quicklisp disk with a fresh data disk (StorVSC, mounted at /data/): NETWORK-START,
#    (ql:use-volume "/data/"), which installs Quicklisp's dist there, (ql:quickload "alexandria"),
#    then a call into it; then the session saves itself, (save-lisp-and-die "/data/djos.core") (D67).
# 3. The same disks again: the firmware stages \djos.core from the data disk and genesis boots the
#    image: alexandria is there without loading anything, and NETWORK-START works again.
# 4. A listener disk whose kernel differs, with the same data disk: it starts the kernel the image
#    carries, which boots the image (D68).
#    -NoQuicklisp skips parts 2, 3 and 4.
#
# Opt-in: an elevated PowerShell with the Hyper-V module.  It uses its own VM (DJOS-NETWORK-TEST) and
# temporary disks, and removes them at the end.
#
#   .\test-hyperv-network.ps1 [-Switch NAME] [-NoQuicklisp] [-Trace N]
#
# Exit code 0 when every check passes.
param([string]$Name = 'DJOS-NETWORK-TEST', [string]$Switch = 'Default Switch', [int]$TimeoutSeconds = 600,
      [switch]$NoQuicklisp,
      [int]$Trace = 0,   # -Trace N: the driver describes the first N packets it receives
      [string[]]$Before = @())   # lines typed (and their output shown) before the checks, for debugging
$ErrorActionPreference = 'Stop'
$work = Join-Path ([IO.Path]::GetTempPath()) "djos-hvnet-$([guid]::NewGuid().ToString('N').Substring(0, 8))"
$listenerDisk = Join-Path $work 'djos-listener.vhdx'
$quicklispDisk = Join-Path $work 'djos-quicklisp.vhdx'
$otherDisk = Join-Path $work 'djos-other.vhdx'   # a listener disk whose kernel differs (D68)
$data = Join-Path $work 'data.vhdx'
$latin1 = [Text.Encoding]::GetEncoding(28591)
$script:failures = 0
$script:checks = 0

function Check([bool]$ok, [string]$what, [string]$detail = '') {
    $script:checks++
    if ($ok) { Write-Host "  ok    $what" -ForegroundColor Green }
    else { $script:failures++; Write-Host "  FAIL  $what" -ForegroundColor Red; if ($detail) { Write-Host $detail } }
}
function Tail([string]$s) { if ($s.Length -gt 3000) { $s.Substring($s.Length - 3000) } else { $s } }

# a VM booting BOOT, with the network adapter and the disks in EXTRA; its COM1 connected
function Start-Session([string]$boot, [string[]]$extra = @()) {
    if (Get-VM -Name $Name -ErrorAction SilentlyContinue) { Stop-VM -Name $Name -TurnOff -Force -ErrorAction SilentlyContinue; Remove-VM -Name $Name -Force }
    $null = New-VM -Name $Name -Generation 2 -MemoryStartupBytes 2048MB -NoVHD -SwitchName $Switch
    Set-VM -Name $Name -ProcessorCount 1 -StaticMemory -AutomaticCheckpointsEnabled $false -CheckpointType Disabled -AutomaticStopAction TurnOff
    Set-VMComPort -VMName $Name -Number 1 -Path "\\.\pipe\$Name-com1"
    $drive = Add-VMHardDiskDrive -VMName $Name -Path $boot -ControllerType SCSI -ControllerNumber 0 -ControllerLocation 0 -Passthru
    $location = 1
    foreach ($d in $extra) { Add-VMHardDiskDrive -VMName $Name -Path $d -ControllerType SCSI -ControllerNumber 0 -ControllerLocation $location; $location++ }
    Set-VMFirmware -VMName $Name -EnableSecureBoot Off -FirstBootDevice $drive
    Start-VM -Name $Name
    $script:started = [DateTime]::Now
    $script:pipe = [IO.Pipes.NamedPipeClientStream]::new('.', "$Name-com1", [IO.Pipes.PipeDirection]::InOut, [IO.Pipes.PipeOptions]::Asynchronous)
    $script:pipe.Connect(60000)
    $script:buffer = [byte[]]::new(4096)
    $script:text = [Text.StringBuilder]::new()
    $script:read = $script:pipe.ReadAsync($script:buffer, 0, 4096)
}
function Stop-Session {
    $script:pipe.Dispose()
    Stop-VM -Name $Name -TurnOff -Force
}
function Read-Until([string]$expect, [int]$start, [int]$seconds) {
    $end = [DateTime]::Now.AddSeconds($seconds)
    while ([DateTime]::Now -lt $end) {
        $found = $script:text.ToString().IndexOf($expect, $start)
        if ($found -ge 0) { return $found + $expect.Length }
        if ($script:read.IsCompleted) {
            $n = try { $script:read.GetAwaiter().GetResult() } catch { 0 }
            if ($n -le 0) { return -1 }
            $chunk = $latin1.GetString($script:buffer, 0, $n)
            [void]$script:text.Append($chunk)
            foreach ($line in ($chunk -split "`n")) { if ($line -match 'DJOS: network|NET |^To load|Install|Fetching') { Write-Host "    | $($line.TrimEnd())" -ForegroundColor DarkGray } }
            $script:read = $script:pipe.ReadAsync($script:buffer, 0, 4096)
        } else { Start-Sleep -Milliseconds 10 }
    }
    -1
}
# types LINE, each character once the last one's echo has come, since COM1 loses one that the guest was not
# ready for; one that is not echoed is typed again (run-hyperv.ps1's Connect-SerialConsole does the same)
function Send-Line([string]$line) {
    foreach ($c in $line.ToCharArray()) {
        $at = $script:text.Length
        for ($i = 0; $i -lt 5; $i++) {
            $script:pipe.Write($latin1.GetBytes([string]$c), 0, 1); $script:pipe.Flush()
            if ((Read-Until ([string]$c) $at 1) -ge 0) { break }
        }
    }
    $script:pipe.Write([byte[]]@(13), 0, 1); $script:pipe.Flush()
}
# types LINE and waits for the next prompt: the text from LINE's echo to that prompt without the listener's
# colors (D224), or $null
function Eval([string]$line, [int]$seconds = 120) {
    $start = $script:text.Length
    Send-Line $line
    $end = Read-Until "CL-USER> " $start $seconds
    if ($end -lt 0) { $null } else { $script:text.ToString().Substring($start, $end - $start) -replace "`e\[[0-9;]*m" }
}
function Quit-Listener {
    $start = $script:text.Length
    Send-Line '(quit)'
    $null = Read-Until 'compiled code returned' $start 60
    Check ($script:text.ToString().Substring($start) -match 'listener done') '(quit) ends the listener' $script:text.ToString().Substring($start)
}

New-Item -ItemType Directory $work | Out-Null
try {
    Write-Host "Building the listener disk$(if (-not $NoQuicklisp) { ', the Quicklisp disk and a data disk' })"
    $lispWork = ($work -replace '\\', '/') + '/'
    $builds = @('--eval', "(djos-clc-test::build-genesis-disk! `"$lispWork`" :name `"djos-listener`")")
    if (-not $NoQuicklisp) {
        $builds += @('--eval', "(djos-clc-test::build-genesis-disk! `"$lispWork`" :name `"djos-quicklisp`" :quicklisp t)",
                     '--eval', "(djos-clc-test::build-genesis-disk! `"$lispWork`" :name `"djos-other`" :kernel-options (list :stack-bytes (* 12 1024 1024)))")
    }
    sbcl --dynamic-space-size 4096 --noinform --non-interactive `
         --eval '(load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))' `
         --eval '(dolist (d (list #p"D:/repositories/lap/" #p"D:/repositories/djos/")) (pushnew d asdf:*central-registry* :test (function equal)))' `
         --eval '(ql:quickload "djos-clc/test" :silent t)' @builds | Out-Null
    if ($LASTEXITCODE -ne 0 -or -not (Test-Path $listenerDisk) -or (-not $NoQuicklisp -and -not ((Test-Path $quicklispDisk) -and (Test-Path $otherDisk)))) {
        throw "building the disks failed ($LASTEXITCODE)"
    }

    Write-Host "1. The listener disk, network adapter on '$Switch'"
    Start-Session $listenerDisk
    $prompt = Read-Until "CL-USER> " 0 $TimeoutSeconds
    Check ($prompt -ge 0) 'the listener prompts' (Tail $script:text.ToString())
    if ($prompt -ge 0) {
        if ($Trace -gt 0) { $null = Eval "(setq djos-system::*netvsc-trace* $Trace)" }
        foreach ($line in $Before) { Write-Host (Eval $line 300) }
        $r = $script:text.ToString().Substring(0, $prompt)
        if ($Trace -gt 0) { Write-Host $r }
        $mac = ((Get-VMNetworkAdapter -VMName $Name).MacAddress -replace '(..)(?!$)', '$1:').ToLower()
        Check ($r -match 'DJOS: network: Hyper-V NetVSC') 'NETWORK-START finds the NetVSC adapter' $r
        Check ($r -match "MAC $mac") "its MAC address is the VM's ($mac)" $r
        Check ($r -match 'DJOS: network: address \d+\.\d+\.\d+\.\d+ \(DHCP\)') 'DHCP gives an address' $r
        $r = Eval '(format t "~&NET DNS ~A~%" (ip-address-string (resolve-host "beta.quicklisp.org")))'
        Check ($r -match 'NET DNS \d+\.\d+\.\d+\.\d+') 'RESOLVE-HOST resolves beta.quicklisp.org' $r
        $null = Eval '(defun get-bytes (path) (let ((s (open-tcp-stream "beta.quicklisp.org" 80)) (b (make-array 65536 :element-type (quote (unsigned-byte 8)))) (crlf (coerce (list #\Return #\Newline) (quote string))) (total 0) (head nil)) (write-sequence (map (quote (vector (unsigned-byte 8))) (function char-code) (format nil "GET ~A HTTP/1.0~AHost: beta.quicklisp.org~A~A" path crlf crlf crlf)) s) (finish-output s) (loop for n = (read-sequence b s) do (unless head (setq head (map (quote string) (function code-char) (subseq b 0 (min n 12))))) (incf total n) while (= n (length b))) (close s) (list head total (map (quote string) (function code-char) (subseq b 0 (min total (length b)))))))'
        # the dist file names the current release index: http://beta.quicklisp.org/dist/quicklisp/DATE/releases.txt
        $r = Eval '(let* ((r (get-bytes "/dist/quicklisp.txt")) (text (third r)) (k (search "release-index-url: http://beta.quicklisp.org" text))) (defparameter *releases* (and k (subseq text (+ k 44) (position #\Newline text :start k)))) (format t "~&NET SMALL ~S ~S~%" (list (first r) (second r)) *releases*))'
        Check ($r -match 'NET SMALL \("HTTP/1.\d 200" (\d+)\) "/dist/') 'an HTTP request over a TCP stream' $r
        $r = Eval '(let ((t0 (get-internal-real-time)) (r (get-bytes *releases*))) (format t "~&NET LARGE ~S ~D ms~%" (list (first r) (second r)) (- (get-internal-real-time) t0)))' 300
        Check ($r -match 'NET LARGE \("HTTP/1.\d 200" (\d+)\)' -and [int]$Matches[1] -gt 500000) 'a download of over 500 KB' $r
        $r = Eval '(format t "~&NET FRAMES ~S~%" (list (djos-system::network-interface/frames-in djos-system::*interface*) (djos-system::network-interface/frames-out djos-system::*interface*)))'
        Quit-Listener
    }
    Stop-Session

    if (-not $NoQuicklisp) {
        Write-Host '2. The Quicklisp disk with a data disk: quickload over NetVSC onto StorVSC'
        sbcl --noinform --non-interactive --eval "(defparameter cl-user::*data-disk* `"$($data -replace '\\', '/')`")" `
             --load (Join-Path $PSScriptRoot 'make-data-disk.lisp') | Out-Null
        Start-Session $quicklispDisk @($data)
        $prompt = Read-Until "CL-USER> " 0 $TimeoutSeconds
        $boot = $script:text.ToString()
        Check ($prompt -ge 0) 'the Quicklisp listener prompts' (Tail $boot)
        Write-Host "    first prompt $([int]([DateTime]::Now - $script:started).TotalSeconds) s after the VM started (the initrd)"
        Check ($boot -match 'fasloaded /boot-volume/boot/ql-\d+-ql-djos.fasl') 'genesis loaded the Quicklisp client' (Tail $boot)
        Check ($boot -match 'DJOS: mounted .*/data/') 'the data disk is mounted at /data/' (Tail $boot)
        if ($prompt -ge 0) {
            Check ($boot -match 'DJOS: network: address \d+\.\d+\.\d+\.\d+ \(DHCP\)') 'NETWORK-START' $boot
            $r = Eval '(ql:use-volume "/data/")' 300
            Check ($r -match '(?m)^#P"/data/quicklisp/"') '(ql:use-volume "/data/") puts Quicklisp''s home on the data disk' $r
            $r = Eval '(let ((t0 (get-internal-real-time))) (prog1 (ql:quickload "alexandria") (format t "~&NET QUICKLOAD ~D ms~%" (- (get-internal-real-time) t0))))' 900
            Check ($r -match '\("alexandria"\)') '(ql:quickload "alexandria")' (Tail $r)
            $r = Eval "(alexandria:flatten '((1 (2)) 3))"
            Check ($r -match '\(1 2 3\)') 'alexandria works' $r
            # the session saves itself on the data disk (D67) ...
            $start = $script:text.Length
            Send-Line '(save-lisp-and-die "/data/djos.core")'
            $saved = Read-Until 'DJOS: saved image' $start 900
            if ($saved -ge 0) { $null = Read-Until 'bytes' $saved 60 }
            $r = $script:text.ToString().Substring($start)
            Check ($r -match 'DJOS: saved image /data/djos.core, (\d+) bytes') '(save-lisp-and-die "/data/djos.core")' (Tail $r)
            if ($r -match 'saved image /data/djos.core, (\d+) bytes') { Write-Host "    image of $($Matches[1]) bytes" }
        }
        Stop-Session

        Write-Host '3. The next boot of the same disks starts from the image'
        Start-Session $quicklispDisk @($data)
        $prompt = Read-Until "CL-USER> " 0 $TimeoutSeconds
        $boot = $script:text.ToString()
        Check ($prompt -ge 0) 'the listener prompts' (Tail $boot)
        Write-Host "    first prompt $([int]([DateTime]::Now - $script:started).TotalSeconds) s after the VM started (the image)"
        Check ($boot -match 'DJOS: image staged, \d+ bytes') "Hyper-V's firmware reads \djos.core from the data disk" (Tail $boot)
        Check ($boot -match 'DJOS: genesis: image of \d+ bytes, \d+ units' -and $boot -notmatch 'genesis: initrd of') 'genesis boots the image, not the initrd' (Tail $boot)
        if ($prompt -ge 0) {
            $r = Eval "(alexandria:flatten '((1 (2)) 3))"
            Check ($r -match '\(1 2 3\)') 'alexandria is there without loading anything' $r
            Check ($boot -match 'DJOS: network: address \d+\.\d+\.\d+\.\d+ \(DHCP\)') 'NETWORK-START again, on a fresh channel' $boot
            Quit-Listener
            Check ($script:text.ToString() -match 'unmounted /data/') '(quit) unmounts /data/' (Tail $script:text.ToString())
        }
        Stop-Session

        Write-Host '4. Another listener disk, another kernel: it starts the image''s own kernel (D68)'
        Start-Session $otherDisk @($data)
        $prompt = Read-Until "CL-USER> " 0 $TimeoutSeconds
        $boot = $script:text.ToString()
        Check ($prompt -ge 0) 'the listener prompts' (Tail $boot)
        Write-Host "    first prompt $([int]([DateTime]::Now - $script:started).TotalSeconds) s after the VM started (handed over)"
        Check ($boot -match "DJOS: starting the image's own kernel") "the disk's kernel starts the image's kernel from memory" (Tail $boot)
        Check ($boot -match 'DJOS: genesis: image of \d+ bytes, \d+ units' -and $boot -notmatch 'genesis: initrd of') 'that kernel boots the image' (Tail $boot)
        if ($prompt -ge 0) {
            $r = Eval "(alexandria:flatten '((1 (2)) 3))"
            Check ($r -match '\(1 2 3\)') 'alexandria is there' $r
            Check ($boot -match 'DJOS: network: address \d+\.\d+\.\d+\.\d+ \(DHCP\)') 'NETWORK-START under the handed-over kernel' $boot
            Quit-Listener
        }
        Stop-Session
    }
} finally {
    if (Get-VM -Name $Name -ErrorAction SilentlyContinue) { Stop-VM -Name $Name -TurnOff -Force -ErrorAction SilentlyContinue; Remove-VM -Name $Name -Force }
    if ((Test-Path $data) -and (Get-VHD -Path $data).Attached) { Dismount-VHD -Path $data }
    Remove-Item -LiteralPath $work -Recurse -Force -ErrorAction SilentlyContinue
}
Write-Host "$($script:checks - $script:failures) of $($script:checks) checks passed"
exit ([int]($script:failures -gt 0))
