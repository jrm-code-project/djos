# Boots DJOS in a Hyper-V generation 2 VM.
#
#   .\run-hyperv.ps1              build build\djos.vhdx if missing, create or refresh the VM, start it
#                                 and attach this terminal to its serial console
#   .\run-hyperv.ps1 -Window      also open the VM window (vmconnect): the screen and the keyboard
#   .\run-hyperv.ps1 -Build       rebuild first
#   .\run-hyperv.ps1 -Cold        boot the cold image instead (build\cold\djos-cold.vhdx): the cold load,
#                                 then the warm load of \warm.bundle; the VM is turned off at the end
#   .\run-hyperv.ps1 -Genesis     boot the genesis disk (build\genesis\djos-genesis.vhdx): CLC's runtime
#                                 and compiler from the disk's initrd, then the listener (this terminal
#                                 or the VM window: it opens the synthetic keyboard too);
#                                 (quit) ends it and the VM is turned off
#   .\run-hyperv.ps1 -Genesis -Quicklisp -Network   boot the Quicklisp disk instead
#                                 (djos-genesis-quicklisp.vhdx): the listener with ASDF and Quicklisp
#                                 loaded; with -Network, (network-start) then (ql:quickload ...)
#   -Network [-Switch NAME]       give the VM a network adapter on a virtual switch (the Default Switch:
#                                 NAT, DHCP and DNS), which the genesis listener's (network-start)
#                                 drives through NetVSC (DECISIONS.md D66); the OS session ignores it
#   .\run-hyperv.ps1 -Genesis -SelfHost   boot the self-host disk instead: no input; the target compiles
#                                 the compiler twice and compares the results, then the VM is turned off
#   .\run-hyperv.ps1 -Attach      only attach this terminal to the running VM's serial console
#   .\run-hyperv.ps1 -Remove      turn the VM off and delete it and its disk (not the data disk)
#   .\run-hyperv.ps1 -MountData   mount the data disk on Windows and print its drive letter
#   .\run-hyperv.ps1 -DismountData  dismount it again (starting the VM also does this)
#   .\run-hyperv.ps1 -ResetDataDisk replace the data disk with an empty one (asks first)
#
# The data disk (DATA-DISK.md), data\djos-data.vhdx unless -DataDisk names another, holds a FAT32
# volume that DJOS mounts at boot and Windows mounts with -MountData: edit files on Windows, run
# DJOS, read its results on Windows.  It is created when missing and attached in place as the VM's
# second disk, never copied: it is your data.  One owner at a time: the VM and Windows never have
# it at once.  -NoDataDisk starts the VM without it.
#
# Type into this terminal or into the VM window.  The terminal is COM1, which Hyper-V connects to the
# named pipe \\.\pipe\<Name>-com1.  The VM window (-Window) shows the framebuffer console and takes
# the keyboard: a generation 2 VM has no PS/2 keyboard, so DJOS drives its synthetic VMBus keyboard
# instead (DRIVERS.md 7a; the window's Clipboard > Type clipboard text works too).  Ctrl+] detaches
# the terminal; quit or (shutdown) powers the VM off and ends the session.
#
# Hyper-V needs administrator rights or membership in the Hyper-V Administrators group.  Without
# them the script builds as you and then relaunches itself elevated (one UAC prompt).  To avoid the
# prompt, once, from an elevated PowerShell, then sign out and in:
#   Add-LocalGroupMember -SID S-1-5-32-578 -Member $env:USERNAME
#
# -Cold boots the cold image (COLD.md; DJOS-OS:BUILD-COLD-DISK!, which build.lisp runs): a kernel
# without a console whose cold members are linked at boot.  Once they have run, COLD-FASLOAD loads
# \warm.bundle, which the UEFI stage read from the boot disk, and runs its top-level forms.  Its
# output goes to COM1, so it shows in this terminal (the VM window stays blank).  It takes no input:
# when the boot ends ("compiled code returned N", or an error that halts it) the script turns the VM
# off.  The data disk is attached as usual; the cold image lists it and loads lib.fasl if present.
#
# The VM: generation 2, Secure Boot off (DJOS is unsigned), 1 processor, static memory, no network
# adapter unless -Network, no checkpoints; its disk is a fresh copy of build\djos.vhdx (with -Cold,
# build\cold\djos-cold.vhdx) in build\hyperv\ on every start.
param(
    [string]$Name = 'DJOS',
    [int]$MemoryMB = 1024,
    [switch]$Build,
    [switch]$Cold,
    [switch]$Genesis,
    [switch]$SelfHost,
    [switch]$Quicklisp,
    [switch]$Network,
    [string]$Switch = 'Default Switch',
    [switch]$Attach,
    [switch]$Remove,
    [switch]$Window,
    [switch]$NoWindow,      # the default now; still accepted (test-hyperv.ps1 passes it)
    [switch]$NoConsole,
    [string]$DataDisk = (Join-Path $PSScriptRoot 'data\djos-data.vhdx'),
    [switch]$NoDataDisk,
    [switch]$MountData,
    [switch]$DismountData,
    [switch]$ResetDataDisk
)
$ErrorActionPreference = 'Stop'
$image = Join-Path $PSScriptRoot $(if ($Cold) { 'build\cold\djos-cold.vhdx' } else { 'build\djos.vhdx' })
if ($Genesis) {
    # the genesis disk (COLD.md 6.9): CLC's runtime and compiler from the initrd on the disk, then the
    # listener on COM1 with the data disk (StorVSC, D53; mounted at /data/), or with -SelfHost the
    # fixed-point script and no data disk; 2 GiB, or 2.5 GiB for -SelfHost (writing its disk holds the
    # compiled kernel, the initrd and the 64 MiB image at once)
    $image = Join-Path $PSScriptRoot $(if ($SelfHost) { 'build\genesis\djos-genesis-selfhost.vhdx' }
                                       elseif ($Quicklisp) { 'build\genesis\djos-genesis-quicklisp.vhdx' }
                                       else { 'build\genesis\djos-genesis.vhdx' })
    if ($SelfHost) { $NoDataDisk = $true }
    if (-not $PSBoundParameters.ContainsKey('MemoryMB')) { $MemoryMB = $(if ($SelfHost) { 2560 } else { 2048 }) }
}
$vmDirectory = Join-Path $PSScriptRoot 'build\hyperv'
$disk = Join-Path $vmDirectory "$Name.vhdx"
$pipeName = "$Name-com1"
$DataDisk = [IO.Path]::GetFullPath($DataDisk)
$useData = -not ($NoDataDisk -or $Remove -or $Attach)
$dataOnly = $MountData -or $DismountData -or $ResetDataDisk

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

function Connect-SerialConsole([string]$PipeName, [int]$TimeoutSeconds = 30, [string]$EndPattern = '') {
    # Relays this console to the VM's COM1 pipe until the VM goes away or Ctrl+] is pressed.  With
    # redirected input (scripts, tests), each input line is sent followed by CR once the output ends
    # in a prompt ("> "), since the firmware reads and drops what arrives while it boots; the relay
    # then ends when the pipe does.  With EndPattern, a regex, the relay also ends once the output
    # has matched it and then stayed quiet for a second; it returns $true then, $false otherwise.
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
            if ($bytes.Length -gt 1) { Start-Sleep -Milliseconds 2 }
        }
    }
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
                if ($tail.Length -gt 16) { $tail = $tail.Substring($tail.Length - 16) }
                # form feed (the OS's clear) becomes the terminal's clear-screen sequence
                [Console]::Out.Write(($text -replace "`f", "$([char]27)[2J$([char]27)[H"))
                $read = $pipe.ReadAsync($buffer, 0, $buffer.Length)
                if ($EndPattern) {
                    $log = $log + $text
                    if ($log.Length -gt 4096) { $log = $log.Substring($log.Length - 4096) }
                    if ($ended -or $log -match $EndPattern) { $ended = [DateTime]::Now }
                }
            }
            if ($ended -and ([DateTime]::Now - $ended).TotalSeconds -ge 1) { return $true }
            if ($redirected) {
                # the OS session prompts "> ", the genesis listener "* " at the start of a line
                if ($tail.EndsWith('> ') -or $tail.EndsWith("`n* ")) {
                    $tail = ''
                    $text = [Console]::In.ReadLine()
                    if ($null -ne $text) { & $send ([System.Text.Encoding]::GetEncoding(28591).GetBytes($text + "`r")) }
                }
            } elseif ([Console]::KeyAvailable) {
                $busy = $true
                $key = [Console]::ReadKey($true)
                $code = [int]$key.KeyChar
                if ($code -eq 0x1D) { Write-Host "`nDetached; the VM is still running (-Attach to return)." -ForegroundColor DarkGray; break }
                switch ($key.Key) {
                    'Enter' { $code = 13 }
                    'Backspace' { $code = 8 }
                }
                if ($code -gt 0 -and $code -lt 256) { & $send ([byte[]]@($code)) }
            }
            if (-not $busy) { Start-Sleep -Milliseconds 10 }
        }
    } finally {
        if (-not $redirected) { [Console]::TreatControlCAsInput = $treatControlC }
        $pipe.Dispose()
    }
    return $false
}

if ($Attach) {
    $null = Connect-SerialConsole $pipeName
    return
}

# Build as the invoking user (SBCL and Quicklisp are theirs), before any elevation.
if (-not $Remove -and -not $dataOnly -and ($Build -or -not (Test-Path $image))) {
    sbcl --noinform --non-interactive --load (Join-Path $PSScriptRoot 'build.lisp')
    if ($LASTEXITCODE -ne 0) { throw "build failed ($LASTEXITCODE)" }
}
if (($useData -or $MountData) -and -not $ResetDataDisk -and -not (Test-Path $DataDisk)) { New-DataDisk }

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
        if ($entry.Key -eq 'Build') { continue }            # already built
        if ($entry.Value -is [System.Management.Automation.SwitchParameter]) {
            if ($entry.Value.IsPresent) { $arguments += "-$($entry.Key)" }
        } else { $arguments += @("-$($entry.Key)", "$($entry.Value)") }
    }
    Start-Process -FilePath (Get-Process -Id $PID).Path -Verb RunAs -ArgumentList $arguments
    return
}

$vm = Get-VM -Name $Name -ErrorAction SilentlyContinue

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
    if ($vm) { Remove-VM -Name $Name -Force }
    Remove-Item $disk -ErrorAction SilentlyContinue
    Write-Host "Removed VM $Name."
    return
}

# A fresh copy of the image each time: Hyper-V writes to the disk it boots (VHDX headers, at least),
# and the build output stays as built.  Detaching and attaching again re-grants the VM access to it.
if ($vm) { Get-VMHardDiskDrive -VMName $Name | Remove-VMHardDiskDrive }
New-Item -ItemType Directory -Force $vmDirectory | Out-Null
Copy-Item $image $disk -Force

if (-not $vm) {
    $vm = New-VM -Name $Name -Generation 2 -MemoryStartupBytes ($MemoryMB * 1MB) -NoVHD
    Set-VM -Name $Name -AutomaticCheckpointsEnabled $false -CheckpointType Disabled
}
# a network adapter only with -Network (NetVSC, D66); the disk boots first, so there is no PXE delay
Get-VMNetworkAdapter -VMName $Name | Remove-VMNetworkAdapter
if ($Network) { Add-VMNetworkAdapter -VMName $Name -SwitchName $Switch }
# DJOS uses one processor and fixed physical addresses (static space at 240 MiB): static memory
Set-VM -Name $Name -ProcessorCount 1 -StaticMemory -MemoryStartupBytes ($MemoryMB * 1MB) -AutomaticStopAction TurnOff
Set-VMComPort -VMName $Name -Number 1 -Path "\\.\pipe\$pipeName"
$drive = Add-VMHardDiskDrive -VMName $Name -Path $disk -ControllerType SCSI -ControllerNumber 0 -ControllerLocation 0 -Passthru
Set-VMFirmware -VMName $Name -EnableSecureBoot Off -FirstBootDevice $drive
if ($useData) {
    # in place, never copied (DATA-DISK.md 3.2), and never while Windows has it mounted
    $null = Dismount-DataDisk
    Add-VMHardDiskDrive -VMName $Name -Path $DataDisk -ControllerType SCSI -ControllerNumber 0 -ControllerLocation 1
}

Start-VM -Name $Name
Write-Host "Started VM $Name ($MemoryMB MiB) from $disk$(if ($useData) { ", data disk $DataDisk" })$(if ($Network) { ", network adapter on '$Switch'" })"
if ($Window -and -not $NoWindow) { Start-Process vmconnect.exe -ArgumentList 'localhost', $Name }
if (-not $NoConsole) {
    if ($Cold -or $Genesis) {
        # the cold kernel halts once the entry has returned (kernel.lisp), or on an error
        $end = 'compiled code returned -?\d+\r?\n|PANIC|cold-fasload: |genesis: (?!initrd of|image of|not booting)|saved image .*\r?\n|CLC error|UEFI call failed|arena exhausted|no conventional memory region'
        if (Connect-SerialConsole $pipeName -EndPattern $end) {
            Stop-VM -Name $Name -TurnOff -Force
            Write-Host "The boot has finished; VM $Name turned off." -ForegroundColor DarkGray
        }
    } else {
        $null = Connect-SerialConsole $pipeName
    }
}
