# Boots DJOS in a Hyper-V generation 2 VM: the listener disk (build\genesis\djos-genesis.vhdx).
# Genesis links CLC's runtime and compiler from the disk's initrd, then the listener reads, compiles
# and runs Common Lisp (COLD.md 6.9, DECISIONS.md D43, D97).
#
#   .\run-hyperv.ps1              build the disks if missing, create or refresh the VM, start it and
#                                 attach this terminal to its serial console; (quit) ends the listener
#                                 and the VM is turned off
#   .\run-hyperv.ps1 -Window      also open the VM window (vmconnect): screen, keyboard and mouse
#   .\run-hyperv.ps1 -Build       rebuild first
#   .\run-hyperv.ps1 -StoreDisk E:\djos-store.vhdx  attach an existing single-level store (the default is
#                                 djos-store.vhdx beside this script, else this one, else none)
#   .\run-hyperv.ps1 -LinuxDisk .\data\djos-linux.vhdx  attach Linux libraries alongside /data/
#   .\run-hyperv.ps1 -ConfigDirectory PATH  the host directory whose files DJOS sees, read-only, at /config/
#                                 (the default is %LOCALAPPDATA%\config, if it exists; '' for none).  They
#                                 are copied at each start, so DJOS sees a later change on the host only
#                                 after the next one
#   .\run-hyperv.ps1 -Suspend     save the running VM, including CPU, RAM and virtual devices
#   .\run-hyperv.ps1 -Resume      continue a saved VM without replacing or reattaching any disks
#   .\run-hyperv.ps1 -Quicklisp   accepted, a no-op: the listener disk has ASDF, UIOP and the
#                                 Quicklisp client loaded; with -Network, networking starts before the
#                                 prompt
#   -Network [-Switch NAME]       give the VM a network adapter on a virtual switch (the Default Switch:
#                                 NAT, DHCP and DNS), which the listener's (network-start) drives
#                                 through NetVSC (DECISIONS.md D66)
#   .\run-hyperv.ps1 -Facecam     give DJOS this PC's Elgato Facecam MK.2 over USB/IP (share-usb.ps1,
#                                 usbipd-win; D211), with -Network: this terminal types (usbip-attach ...)
#                                 at the first prompt, and Windows has the camera back when the VM is
#                                 turned off.  (camera-snapshot) takes a picture; without this option,
#                                 with -Network, it borrows the camera for just that long, if it is
#                                 shared (D212)
#   .\run-hyperv.ps1 -CaptureCard  the same for this PC's Elgato 4K X capture card (D213); Windows'
#                                 programs (PotPlayer, OBS) must have let go of it
#   -LendUsb VVVV:PPPP,...        share these USB devices without attaching them, so that DJOS can borrow
#                                 them, with -Network; one that is missing is only a warning
#                                 (go-hyperv.ps1: the camera and the card)
#   .\run-hyperv.ps1 -SelfHost    boot the self-host disk instead: no input; the target compiles the
#                                 compiler twice and compares the results, then the VM is turned off
#   -Genesis                      still accepted: the listener disk is the default (D97)
#   .\run-hyperv.ps1 -Attach      only attach this terminal to the running VM's serial console
#   .\run-hyperv.ps1 -Remove      turn the VM off and delete it and its disk (not the data disk)
#   .\run-hyperv.ps1 -MountData   mount the data disk on Windows and print its drive letter
#   .\run-hyperv.ps1 -DismountData  dismount it again (starting the VM also does this)
#   .\run-hyperv.ps1 -ResetDataDisk replace the data disk with an empty one (asks first)
#
# The data disk (DATA-DISK.md), data\djos-data.vhdx unless -DataDisk names another, holds a FAT32
# volume that the listener mounts at /data/ (StorVSC, D53) and Windows mounts with -MountData: edit files on Windows, run
# DJOS, read its results on Windows.  It is created when missing and attached in place as the VM's
# second disk, never copied: it is your data.  One owner at a time: the VM and Windows never have
# it at once.  -NoDataDisk starts the VM without it.
# The memory disk (D229), data\djos-memory.vhdx unless -MemoryDisk names another, is attached with it when it
# exists, and mounted at /memory/; make-memory-disk.lisp writes it.
# The model disk (D241), data\djos-model.vhdx unless -ModelDisk names another, is attached when it exists: a GGUF file as a
# disk, which make-model-disk.lisp writes.  The model on it becomes djos-system:*active-model*; replace the disk between two
# boots and the next one has the new model.  Hyper-V has no read-only disks, so the VM gets a differencing disk over it
# (build\hyperv\<Name>-model.vhdx, made anew at each start), and the model disk itself is never written.  -NoModelDisk
# starts the VM without it.
#
# Type into this terminal or into the VM window.  The terminal is COM1, which Hyper-V connects to the
# named pipe \\.\pipe\<Name>-com1.  The VM window (-Window) shows the framebuffer console and takes
# the keyboard: a generation 2 VM has no PS/2 keyboard, so the listener opens its synthetic VMBus
# keyboard instead (DRIVERS.md 7a; the window's Clipboard > Type clipboard text works too).  Ctrl+]
# detaches the terminal.  When the boot ends ((quit), a saved image, or an error that stops it) the
# script turns the VM off.
#
# Hyper-V needs administrator rights or membership in the Hyper-V Administrators group.  Without
# them the script builds as you and then relaunches itself elevated (one UAC prompt).  To avoid the
# prompt, once, from an elevated PowerShell, then sign out and in:
#   Add-LocalGroupMember -SID S-1-5-32-578 -Member $env:USERNAME
#
# The VM: generation 2, Secure Boot off (DJOS is unsigned), 1 processor, static memory, no network
# adapter unless -Network, no checkpoints; its disk is a fresh copy of the disk it boots in
# build\hyperv\ on every start.
param(
    [string]$Name = 'DJOS',
    [int]$MemoryMB = 16384,
    [switch]$Build,
    [switch]$Genesis,
    [switch]$SelfHost,
    [switch]$Quicklisp,
    [switch]$Network,
    [string]$Switch = 'Default Switch',
    [switch]$Attach,
    [switch]$Suspend,
    [switch]$Resume,
    [switch]$Remove,
    [switch]$Window,
    [switch]$NoWindow,      # the default now; still accepted
    [switch]$NoConsole,
    [string]$DataDisk = (Join-Path $PSScriptRoot 'data\djos-data.vhdx'),
    [switch]$NoDataDisk,
    [string]$MemoryDisk = (Join-Path $PSScriptRoot 'data\djos-memory.vhdx'),
    [string]$ModelDisk = (Join-Path $PSScriptRoot 'data\djos-model.vhdx'),
    [switch]$NoModelDisk,
    # the store beside this script (a release has one), else E:\djos-store.vhdx, else none
    [string]$StoreDisk = ((Join-Path $PSScriptRoot 'djos-store.vhdx'), 'E:\djos-store.vhdx' |
        Where-Object { Test-Path -LiteralPath $_ } | Select-Object -First 1),
    [switch]$MountData,
    [switch]$DismountData,
    [switch]$ResetDataDisk,
    [string]$LinuxDisk,
    [string]$ConfigDirectory = (Join-Path $env:LOCALAPPDATA 'config'),
    [string]$ConfigImage,   # for the elevated relaunch: the disk made for /config/ before it, or none
    [switch]$Facecam,
    [switch]$CaptureCard,
    [string[]]$LendUsb = @()
)
$ErrorActionPreference = 'Stop'
$LendUsb = @($LendUsb -split ',' | Where-Object { $_ })   # pwsh -File passes a list as one string
# the listener on COM1 with the data disk (StorVSC, D53; mounted at /data/), or with -SelfHost the
# fixed-point script and no data disk; 8 GiB, or 12 GiB for -SelfHost: the heap is 3/4 of the RAM above
# 4 GiB (D143), which with 8 GiB is too little to compile the compiler (10 GiB passes)
$image = Join-Path $PSScriptRoot $(if ($SelfHost) { 'build\genesis\djos-genesis-selfhost.vhdx' }
                                   else { 'build\genesis\djos-genesis.vhdx' })
if ($SelfHost) { $NoDataDisk = $true }
if ($SelfHost -and -not $PSBoundParameters.ContainsKey('MemoryMB')) { $MemoryMB = 12288 }
$usb = @(if ($Facecam) { '0fd9:0094' }; if ($CaptureCard) { '0fd9:009b' })   # the USB devices to attach
if ($usb) {
    if ($SelfHost) { throw '-SelfHost takes no input, so it cannot be combined with -Facecam or -CaptureCard' }
    $Network = $true
}
$vmDirectory = Join-Path $PSScriptRoot 'build\hyperv'
$disk = Join-Path $vmDirectory "$Name.vhdx"
$pipeName = "$Name-com1"
$DataDisk = $ExecutionContext.SessionState.Path.GetUnresolvedProviderPathFromPSPath($DataDisk)
$useData = -not ($NoDataDisk -or $Remove -or $Attach)
$MemoryDisk = $ExecutionContext.SessionState.Path.GetUnresolvedProviderPathFromPSPath($MemoryDisk)
$useMemory = $useData -and (Test-Path -LiteralPath $MemoryDisk)
if ($useData -and -not $useMemory -and $PSBoundParameters.ContainsKey('MemoryDisk')) { throw "not found: $MemoryDisk" }
$dataOnly = $MountData -or $DismountData -or $ResetDataDisk
$savedState = $Suspend -or $Resume
$ModelDisk = $ExecutionContext.SessionState.Path.GetUnresolvedProviderPathFromPSPath($ModelDisk)
$modelOverlay = Join-Path $vmDirectory "$Name-model.vhdx"
$useModel = -not ($NoModelDisk -or $SelfHost -or $Attach -or $Remove -or $dataOnly -or $savedState)
if ($useModel -and -not (Test-Path -LiteralPath $ModelDisk)) {
    if ($PSBoundParameters.ContainsKey('ModelDisk')) { throw "not found: $ModelDisk" }
    $useModel = $false
}
if ($savedState) {
    $allowed = if ($Suspend) { 'Name','Suspend' } else { 'Name','Resume','Window','NoWindow','NoConsole' }
    foreach ($key in $PSBoundParameters.Keys) {
        if ($key -notin $allowed) { throw "Saved-state operations cannot be combined with -$key" }
    }
    $useData = $useMemory = $false
}

function Remove-ConfigDisk([string]$Except) {
    # Takes the disks made for /config/ from the VM, which must be off, and deletes them: they may hold API keys.  A
    # start that failed may have left one that no VM has.
    $pattern = "^djos-config-$([regex]::Escape($Name))-\d+\.vhdx$"
    $drives = @(Get-VMHardDiskDrive -VMName $Name -ErrorAction SilentlyContinue |
        Where-Object { $_.Path -and (Split-Path -Leaf $_.Path) -match $pattern })
    $drives | Remove-VMHardDiskDrive
    $left = Get-ChildItem ([IO.Path]::GetTempPath()) -Filter 'djos-config-*.vhdx' | Where-Object { $_.Name -match $pattern }
    @($drives.Path) + @($left.FullName) | Where-Object { $_ -and $_ -ne $Except } | Select-Object -Unique |
        Remove-Item -ErrorAction SilentlyContinue
}

function Wait-VMSettled {
    # The VM's state once it is off or running: its COM1 closes a little before it is off
    for ($i = 0; $i -lt 50 -and (Get-VM -Name $Name).State -notin 'Off', 'Running'; $i++) { Start-Sleep -Milliseconds 200 }
    (Get-VM -Name $Name).State
}

function New-DataDisk {
    $lispPath = $DataDisk -replace '\\', '/'
    sbcl --noinform --non-interactive --eval "(defparameter cl-user::*data-disk* `"$lispPath`")" `
         --load (Join-Path $PSScriptRoot 'make-data-disk.lisp')
    if ($LASTEXITCODE -ne 0) { throw "creating the data disk failed ($LASTEXITCODE)" }
}

function Get-DataVolume {
    # the drive letter of the mounted data disk's basic-data partition, assigning one if needed
    $vhd = Get-VHD -Path $DataDisk
    $partition = Get-Partition -DiskNumber $vhd.DiskNumber | Where-Object { $_.Type -eq 'Basic' } | Select-Object -First 1
    if (-not $partition) { throw "$DataDisk has no basic-data partition" }
    if (-not $partition.DriveLetter) {
        $partition | Add-PartitionAccessPath -AssignDriveLetter
        $partition = Get-Partition -DiskNumber $vhd.DiskNumber -PartitionNumber $partition.PartitionNumber
    }
    "$($partition.DriveLetter):"
}

function Dismount-DataDisk([switch]$Quiet) {
    # Windows flushes the volume when it dismounts it
    if ((Test-Path $DataDisk) -and (Get-VHD -Path $DataDisk).Attached) {
        Dismount-VHD -Path $DataDisk
        if (-not $Quiet) { Write-Host "Dismounted the data disk $DataDisk from Windows." }
        return $true
    }
    return $false
}

function Connect-SerialConsole([string]$PipeName, [int]$TimeoutSeconds = 30, [string]$EndPattern = '',
                               [Diagnostics.Stopwatch]$BootTimer, [string]$FirstLine = '') {
    # Relays this console to the VM's COM1 pipe until the VM goes away or Ctrl+] is pressed.  With
    # redirected input (scripts, tests), each input line is sent followed by CR once the output ends
    # in a prompt ("PACKAGE> "), since the firmware reads and drops what arrives while it boots; the relay
    # then ends when the pipe does.  With EndPattern, a regex, the relay also ends once the output
    # has matched it and then stayed quiet for a second; it returns $true then, $false otherwise.
    # FirstLine, if any, is typed at the first prompt, before any other input.
    $pipe = [System.IO.Pipes.NamedPipeClientStream]::new('.', $PipeName,
        [System.IO.Pipes.PipeDirection]::InOut, [System.IO.Pipes.PipeOptions]::Asynchronous)
    try { $pipe.Connect($TimeoutSeconds * 1000) }
    catch { throw "could not connect to \\.\pipe\$PipeName (is the VM running?): $($_.Exception.Message)" }
    $redirected = [Console]::IsInputRedirected
    if (-not $redirected) {
        Write-Host "Serial console of $Name attached; Ctrl+] detaches. Press Enter for a prompt." -ForegroundColor DarkGray
    }
    $buffer = [byte[]]::new(4096)
    $read = $pipe.ReadAsync($buffer, 0, $buffer.Length)
    $tail = ''
    $log = ''                       # the recent output, matched against EndPattern
    $ended = $null                  # the time of the last output once EndPattern has matched
    $treatControlC = if ($redirected) { $false } else { [Console]::TreatControlCAsInput }
    if (-not $redirected) { [Console]::TreatControlCAsInput = $true }
    # One byte per write, paced: Hyper-V's COM1 keeps only the first byte of a multi-byte pipe write
    # (the rest is lost), so a whole line sent at once arrives as its first character.
    $send = {
        param([byte[]]$bytes)
        foreach ($byte in $bytes) {
            $pipe.Write([byte[]]@($byte), 0, 1)
            $pipe.Flush()
            if ($bytes.Length -gt 1) { Start-Sleep -Milliseconds 10 }
        }
    }
    # A byte is also lost if the guest has not read the last one yet, which 10 ms do not ensure on a busy
    # PC.  So the characters of a line are typed one by one, each once the last one's echo has come, and one
    # that is not echoed within a second is typed again.  A guest that does not echo a line's first
    # character echoes none: then the others are only paced.  The return at the end is not echoed either: the
    # listener runs a form when its last parenthesis is typed (and reads nothing more until it has run it,
    # so a line should hold one form).
    $typing = [System.Collections.Generic.Queue[byte]]::new()
    $typed = $null                  # the character whose echo is awaited
    $echo = ''                      # the output since it was typed
    $echoes = $null                 # whether this line is echoed, $null until that is known
    $sent = [Diagnostics.Stopwatch]::StartNew()
    $type = { param([byte[]]$bytes) foreach ($byte in $bytes) { $typing.Enqueue($byte) } }
    try {
        while ($true) {
            $busy = $false
            if ($read.IsCompleted) {
                $busy = $true
                $count = try { $read.GetAwaiter().GetResult() } catch { 0 }
                if ($count -le 0) { break }
                # form feed (the OS's clear) becomes the terminal's clear-screen sequence
                $text = [System.Text.Encoding]::GetEncoding(28591).GetString($buffer, 0, $count)
                $tail = ($tail + $text)
                $echo += $text
                if ($tail.Length -gt 16) { $tail = $tail.Substring($tail.Length - 16) }
                $read = $pipe.ReadAsync($buffer, 0, $buffer.Length)
                if ($EndPattern) {
                    $log = $log + $text
                    if ($log.Length -gt 4096) { $log = $log.Substring($log.Length - 4096) }
                    if ($ended -or $log -match $EndPattern) { $ended = [DateTime]::Now }
                    if ($BootTimer) {
                        if ($log -match 'DJOS: checkpoint restored\r?\n') {
                            $BootTimer.Stop()
                            $after = $log.LastIndexOf($Matches[0]) + $Matches[0].Length
                            $message = "Boot to checkpoint restore: {0:F3} s`r`n" -f $BootTimer.Elapsed.TotalSeconds
                            $text = $text.Insert($text.Length - ($log.Length - $after), $message)
                            $BootTimer = $null
                        } elseif ($log.Contains('DJOS listener:')) {
                            $BootTimer = $null
                        } elseif ($tail.EndsWith("`n* ") -and $log.Contains('DJOS: image started') -and $log.Contains('DJOS: SLS:')) {
                            # Older checkpoints contain their own runtime with no restore marker.
                            $BootTimer.Stop()
                            $message = "Boot to restored REPL: {0:F3} s`r`n" -f $BootTimer.Elapsed.TotalSeconds
                            if ($text.Length -ge 2) { $text = $text.Insert($text.Length - 2, $message) }
                            else { $text = "`r`n$message* " }
                            $BootTimer = $null
                        }
                    }
                }
                # form feed (the OS's clear) becomes the terminal's clear-screen sequence
                [Console]::Out.Write(($text -replace "`f", "$([char]27)[2J$([char]27)[H"))
            }
            if ($ended -and ([DateTime]::Now - $ended).TotalSeconds -ge 1) { return $true }
            if ($null -ne $typed) {
                if ($echo.Contains([char]$typed)) { $typed = $null; $echoes = $true }
                elseif ($echoes -eq $false) { $typed = $null }
                elseif ($sent.ElapsedMilliseconds -ge 1000) {
                    if ($echoes) { & $send $typed; $sent.Restart() } else { $echoes = $false }
                }
            } elseif ($typing.Count) {
                if ($sent.ElapsedMilliseconds -ge 10) {
                    $typed = $typing.Dequeue()
                    & $send $typed
                    $sent.Restart()
                    if ($typed -eq 13) { $typed = $null } else { $echo = $tail = '' }
                }
            } elseif ($FirstLine -and $tail -match '(?:^|\n)\S+> $') {
                $tail = ''
                $echoes = $null
                Start-Sleep -Milliseconds 300
                & $type ([System.Text.Encoding]::ASCII.GetBytes($FirstLine + "`r"))
                $FirstLine = ''
            } elseif ($redirected) {
                # Also accept the old prompt from saved images; a boot message's "[DJOS-HAL] " is none.
                if (-not $FirstLine -and (($tail.EndsWith('] ') -and -not $tail.EndsWith('-HAL] ')) -or $tail.EndsWith("`n* ") -or
                                          $tail -match '(?:^|\n)\S+> $')) {
                    $tail = ''
                    $echoes = $null
                    $text = [Console]::In.ReadLine()
                    if ($null -ne $text) {
                        # The prompt can reach COM1 before the guest starts polling input.
                        Start-Sleep -Milliseconds 300
                        & $type ([System.Text.Encoding]::GetEncoding(28591).GetBytes($text + "`r"))
                    }
                }
            } elseif ([Console]::KeyAvailable) {
                $busy = $true
                $key = [Console]::ReadKey($true)
                $code = [int]$key.KeyChar
                if ($code -eq 0x1D) { Write-Host "`nDetached; the VM is still running (-Attach to return)." -ForegroundColor DarkGray; break }
                $bytes = switch ($key.Key) {
                    'Enter'      { 13 }
                    'Backspace'  { 8 }
                    'UpArrow'    { 27,91,65 }
                    'DownArrow'  { 27,91,66 }
                    'RightArrow' { 27,91,67 }
                    'LeftArrow'  { 27,91,68 }
                    'Home'       { 27,91,72 }
                    'End'        { 27,91,70 }
                    'Delete'     { 27,91,51,126 }
                    default      { if ($code -gt 0 -and $code -lt 256) { $code } }
                }
                if ($null -ne $bytes) { & $send ([byte[]]$bytes) }
            }
            if (-not $busy) { Start-Sleep -Milliseconds 10 }
        }
    } finally {
        if (-not $redirected) { [Console]::TreatControlCAsInput = $treatControlC }
        $pipe.Dispose()
    }
    return $false
}

function Connect-Listener([Diagnostics.Stopwatch]$BootTimer, [string]$FirstLine = '') {
    if ($Window -and -not $NoWindow) { Start-Process vmconnect.exe -ArgumentList 'localhost', $Name }
    if (-not $NoConsole) {
        # Wait for a complete genesis line: COM1 can split a progress message right after the prefix.
        $end = 'compiled code returned -?\d+\r?\n|PANIC|DJOS: genesis: (?!initrd of|image of|heap moved by|not booting)[^\r\n]+\r?\n|saved image .*\r?\n|CLC error|UEFI call failed|arena exhausted|no conventional memory region'
        if (Connect-SerialConsole $pipeName -EndPattern $end -BootTimer $BootTimer -FirstLine $FirstLine) {
            Stop-VM -Name $Name -TurnOff -Force
            Write-Host "The boot has finished; VM $Name turned off." -ForegroundColor DarkGray
        }
    }
}

if ($Attach) {
    $null = Connect-SerialConsole $pipeName
    return
}

# Build as the invoking user (SBCL and Quicklisp are theirs), before any elevation.
if (-not $savedState -and -not $Remove -and -not $dataOnly -and ($Build -or -not (Test-Path $image))) {
    sbcl --noinform --non-interactive --load (Join-Path $PSScriptRoot 'build.lisp')
    if ($LASTEXITCODE -ne 0) { throw "build failed ($LASTEXITCODE)" }
}
if (($useData -or $MountData) -and -not $ResetDataDisk -and -not (Test-Path $DataDisk)) { New-DataDisk }
# The disk for /config/ is made anew for each start, in the user's own temporary directory: it may hold API keys.  It is
# deleted when this script sees the VM off, else by the VM's next start or -Remove.
$configScript = Join-Path $PSScriptRoot 'make-config-disk.lisp'    # a release has none, nor SBCL
if ($ConfigImage) {
    if ($ConfigImage -eq 'none') { $ConfigImage = '' }
} elseif ($ConfigDirectory -and -not ($savedState -or $Remove -or $dataOnly -or $SelfHost) -and
          ($PSBoundParameters.ContainsKey('ConfigDirectory') -or
           ((Test-Path -LiteralPath $ConfigDirectory) -and (Test-Path -LiteralPath $configScript)))) {
    $ConfigDirectory = (Get-Item -LiteralPath $ConfigDirectory).FullName
    # a new name each time: the VM may still be running with the last one
    $ConfigImage = Join-Path ([IO.Path]::GetTempPath()) "djos-config-$Name-$(Get-Random).vhdx"
    # without the user's init file, which can load anything
    sbcl --noinform --no-userinit --non-interactive --load $configScript --end-toplevel-options $ConfigDirectory $ConfigImage
    if ($LASTEXITCODE -ne 0) { throw "making the disk for /config/ failed ($LASTEXITCODE)" }
}

if (-not (Get-Command Get-VM -ErrorAction SilentlyContinue)) {
    throw 'The Hyper-V PowerShell module is missing: enable Hyper-V (Hyper-V Management Tools) in Windows Features.'
}
try { $null = Get-VM -ErrorAction Stop }
catch {
    $principal = [Security.Principal.WindowsPrincipal][Security.Principal.WindowsIdentity]::GetCurrent()
    if ($principal.IsInRole([Security.Principal.WindowsBuiltInRole]::Administrator)) { throw }
    Write-Host 'Hyper-V needs administrator rights here; relaunching elevated.' -ForegroundColor Yellow
    $arguments = @('-NoProfile', '-NoExit', '-ExecutionPolicy', 'Bypass', '-File', $PSCommandPath)
    foreach ($entry in $PSBoundParameters.GetEnumerator()) {
        if ($entry.Key -in 'Build', 'ConfigDirectory') { continue }     # already built
        if ($entry.Value -is [System.Management.Automation.SwitchParameter]) {
            if ($entry.Value.IsPresent) { $arguments += "-$($entry.Key)" }
        } else { $arguments += @("-$($entry.Key)", "$($entry.Value)") }
    }
    if (-not ($savedState -or $Remove -or $dataOnly)) {
        $arguments += @('-ConfigImage', $(if ($ConfigImage) { "`"$ConfigImage`"" } else { 'none' }))
    }
    Start-Process -FilePath (Get-Process -Id $PID).Path -Verb RunAs -ArgumentList $arguments
    return
}

$vm = Get-VM -Name $Name -ErrorAction SilentlyContinue
if ($savedState) {
    if (-not $vm -or @($vm).Count -ne 1 -or $vm.Name -ne $Name -or
        -not (Get-VMHardDiskDrive -VM $vm | Where-Object { $_.Path -eq $disk })) {
        throw "No DJOS launcher VM named $Name with boot disk $disk"
    }
    if ($Suspend) {
        if ($vm.State -ne 'Running') { throw "VM $Name is not running" }
        Save-VM -VM $vm
        Write-Host "Saved VM $Name. Keep all its disks unchanged until -Resume."
        return
    }
    if ($vm.State -ne 'Saved') { throw "VM $Name has no saved state" }
    Start-VM -VM $vm
    Write-Host "Resumed VM $Name."
    Connect-Listener
    if ((Wait-VMSettled) -eq 'Off') { Remove-ConfigDisk }
    return
}
if ($vm -and $vm.State -eq 'Saved' -and -not $Remove) {
    throw "VM $Name has saved state. Use -Resume, or -Remove to discard it."
}

# The data disk on Windows (DATA-DISK.md 3)
$vmUsesData = $vm -and $vm.State -ne 'Off' -and
    (Get-VMHardDiskDrive -VMName $Name | Where-Object { $_.Path -eq $DataDisk })
if ($MountData) {
    if ($vmUsesData) { throw "VM $Name is running with the data disk: quit DJOS first" }
    if (-not (Get-VHD -Path $DataDisk).Attached) { Mount-VHD -Path $DataDisk; Start-Sleep -Seconds 1 }
    Write-Host "Data disk mounted at $(Get-DataVolume)  (-DismountData, or starting the VM, dismounts it)"
    return
}
if ($DismountData) {
    if (-not (Dismount-DataDisk)) { Write-Host 'The data disk is not mounted on Windows.' }
    return
}
if ($ResetDataDisk) {
    if ($vmUsesData) { throw "VM $Name is running with the data disk: quit DJOS first" }
    if (Test-Path $DataDisk) {
        if ([Console]::IsInputRedirected) { throw '-ResetDataDisk asks for confirmation; run it interactively' }
        $answer = Read-Host "Replace $DataDisk with an empty disk? Every file on it is lost. Type RESET to confirm"
        if ($answer -cne 'RESET') { Write-Host 'Left as it is.'; return }
        $null = Dismount-DataDisk -Quiet
        if ($vm) { Get-VMHardDiskDrive -VMName $Name | Where-Object { $_.Path -eq $DataDisk } | Remove-VMHardDiskDrive }
        Remove-Item -LiteralPath $DataDisk
    }
    New-DataDisk
    return
}

if ($vm -and $vm.State -ne 'Off') { Stop-VM -Name $Name -TurnOff -Force }

if ($Remove) {
    Remove-ConfigDisk
    if ($vm) { Remove-VM -Name $Name -Force }
    Remove-Item $disk, $modelOverlay -ErrorAction SilentlyContinue
    Write-Host "Removed VM $Name."
    return
}

# A fresh copy of the image each time: Hyper-V writes to the disk it boots (VHDX headers, at least),
# and the build output stays as built.  Detaching and attaching again re-grants the VM access to it.
Remove-ConfigDisk -Except $ConfigImage
if ($vm) { Get-VMHardDiskDrive -VMName $Name | Remove-VMHardDiskDrive }
New-Item -ItemType Directory -Force $vmDirectory | Out-Null
# the data disk is attached in place, never copied (DATA-DISK.md 3.2), and never while Windows has it mounted
if ($useData) { $null = Dismount-DataDisk }
if ($useMemory -and (Get-VHD -Path $MemoryDisk).Attached) {
    Dismount-VHD -Path $MemoryDisk
    Write-Host "Dismounted the memory disk $MemoryDisk from Windows."
}
# after a VM turned off without (quit) a volume is dirty, and DJOS would mount the data disk read-only (D197)
$repair = Join-Path $PSScriptRoot 'repair-data-disk.ps1'
if (Test-Path $repair) { & $repair -Disk @($image; if ($useData) { $DataDisk }; if ($useMemory) { $MemoryDisk }; if ($LinuxDisk) { $LinuxDisk }) }
Copy-Item $image $disk -Force

if (-not $vm) {
    $vm = New-VM -Name $Name -Generation 2 -MemoryStartupBytes ($MemoryMB * 1MB) -NoVHD
    Set-VM -Name $Name -AutomaticCheckpointsEnabled $false -CheckpointType Disabled
}
# a network adapter only with -Network (NetVSC, D66); the disk boots first, so there is no PXE delay
Get-VMNetworkAdapter -VMName $Name | Remove-VMNetworkAdapter
if ($Network) { Add-VMNetworkAdapter -VMName $Name -SwitchName $Switch }
# DJOS uses one processor and fixed physical addresses (static space at 240 MiB): static memory
Set-VM -Name $Name -ProcessorCount 4 -StaticMemory -MemoryStartupBytes ($MemoryMB * 1MB) -AutomaticStopAction TurnOff
Set-VMComPort -VMName $Name -Number 1 -Path "\\.\pipe\$pipeName"
$drive = Add-VMHardDiskDrive -VMName $Name -Path $disk -ControllerType SCSI -ControllerNumber 0 -ControllerLocation 0 -Passthru
Set-VMFirmware -VMName $Name -EnableSecureBoot Off -FirstBootDevice $drive
if ($useData) {
    $dataLocation = if ($StoreDisk) { 2 } else { 1 }
    Add-VMHardDiskDrive -VMName $Name -Path $DataDisk -ControllerType SCSI -ControllerNumber 0 -ControllerLocation $dataLocation
}
if ($useMemory) {
    Add-VMHardDiskDrive -VMName $Name -Path $MemoryDisk -ControllerType SCSI -ControllerNumber 0 -ControllerLocation 4
}

if ($StoreDisk) {
    $store = Get-VHD -Path $StoreDisk
    if ($store.Attached) { throw "$StoreDisk is already in use" }
    Add-VMHardDiskDrive -VMName $Name -Path $store.Path -ControllerType SCSI -ControllerNumber 0 -ControllerLocation 1
} else { Write-Warning 'No store disk: (checkpoint!) has nowhere to save to.' }
if ($LinuxDisk) {
    $linux = Get-VHD -Path $LinuxDisk
    if ($linux.Attached) { throw "$LinuxDisk is already in use" }
    Add-VMHardDiskDrive -VMName $Name -Path $linux.Path -ControllerType SCSI -ControllerNumber 0 -ControllerLocation 3
}
if (Test-Path -LiteralPath $modelOverlay) { Remove-Item -LiteralPath $modelOverlay }     # of the disk as it was at the last start
if ($useModel) {
    if ((Get-VHD -Path $ModelDisk).Attached) { throw "$ModelDisk is already in use" }
    $null = New-VHD -Path $modelOverlay -ParentPath $ModelDisk -Differencing
    Add-VMHardDiskDrive -VMName $Name -Path $modelOverlay -ControllerType SCSI -ControllerNumber 0 -ControllerLocation 6
}
if ($ConfigImage) {
    Add-VMHardDiskDrive -VMName $Name -Path $ConfigImage -ControllerType SCSI -ControllerNumber 0 -ControllerLocation 5
}
$attachUsb = ''
if ($usb) {
    # the VM reaches this PC at the switch's address; Hyper-V has no setting to tell the guest of the devices (D211)
    $adapter = "vEthernet ($Switch)"
    $address = (Get-NetIPAddress -InterfaceAlias $adapter -AddressFamily IPv4 -ErrorAction SilentlyContinue | Select-Object -First 1).IPAddress
    if (-not $address) { throw "Windows has no address on the switch '$Switch', so the VM could not reach its USB devices" }
    $shared = $usb | ForEach-Object { & (Join-Path $PSScriptRoot 'share-usb.ps1') -HardwareId $_ -Adapter $adapter }
    $attachUsb = "(usbip-attach-all `"$shared`" :host `"$address`")"
}
foreach ($id in $LendUsb) {
    try { $null = & (Join-Path $PSScriptRoot 'share-usb.ps1') -HardwareId $id -Adapter "vEthernet ($Switch)" }
    catch { Write-Warning "Not for DJOS: $($_.Exception.Message)" }
}
$bootTimer = [Diagnostics.Stopwatch]::StartNew()
Start-VM -Name $Name
Write-Host "Started VM $Name ($MemoryMB MiB) from $disk$(if ($useData) { ", data disk $DataDisk" })$(if ($useMemory) { ", memory disk $MemoryDisk" })$(if ($useModel) { ", model disk $ModelDisk" })$(if ($Network) { ", network adapter on '$Switch'" })"
if ($usb -and $NoConsole) { Write-Host "For the USB devices, type at the listener: $attachUsb" }
Connect-Listener -BootTimer $bootTimer -FirstLine $attachUsb
if ($ConfigImage -or $usb -or $LendUsb) {
    if ((Wait-VMSettled) -eq 'Off') {
        Remove-ConfigDisk
        # a VM that is turned off does not hang up, so usbipd would keep its devices for it
        $usb | ForEach-Object { & (Join-Path $PSScriptRoot 'share-usb.ps1') -HardwareId $_ -Release }
        $LendUsb | Where-Object { $_ -notin $usb } | ForEach-Object { & (Join-Path $PSScriptRoot 'share-usb.ps1') -HardwareId $_ -Done }
    }
}
