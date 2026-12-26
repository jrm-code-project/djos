# Shares one of this PC's USB devices with DJOS over USB/IP (DECISIONS.md D211).  run-qemu.ps1 and
# run-hyperv.ps1 call it for -Facecam and -CaptureCard; it is also of use alone, with (usbip-attach) in the listener.
#
#   .\share-usb.ps1                    share the Elgato Facecam MK.2 (0fd9:0094)
#   .\share-usb.ps1 -HardwareId V:P    share another device, by vendor and product (usbipd list): 0fd9:009b is
#                                      the Elgato 4K X capture card
#   .\share-usb.ps1 -Adapter NAME      also let virtual machines behind Windows' network adapter NAME
#                                      reach it, "vEthernet (Default Switch)" for Hyper-V's default
#   .\share-usb.ps1 -Release           take the device back from the machine that has it
#   .\share-usb.ps1 -Done              DJOS has finished with the device (it has let go of it already)
#
# A device that Windows is using cannot be handed over.  For the capture card that includes "Listen to this
# device", with which Windows plays the card's sound: sharing a device switches it off, and -Release or -Done
# switches it on again if it was this script that had switched it off (build\listen-VVVV-PPPP.txt remembers
# that).  Programs that show the card's picture (PotPlayer, OBS) you have to close yourself.
#
# It needs usbipd-win (winget install dorssel.usbipd-win).  Sharing a device lasts over restarts, and
# Windows' programs go on using it until DJOS attaches it; `usbipd unbind --hardware-id V:P` ends it.
# Sharing needs administrator rights: one UAC prompt, the first time.
#
# usbipd-win's installer opens its port (TCP 3240) to every machine on the local network, whichever
# network that is.  With -Adapter this narrows the firewall rule to that adapter (and others it names
# already), which is all a virtual machine needs.  QEMU needs no rule: its guest comes from 127.0.0.1.
#
# Prints the device's vendor and product, for the launchers.
param(
    [ValidatePattern('^[0-9A-Fa-f]{4}:[0-9A-Fa-f]{4}$')][string]$HardwareId = '0fd9:0094',
    [string]$Adapter,
    [switch]$Release,
    [switch]$Done
)
$ErrorActionPreference = 'Stop'
$usbipd = Join-Path $env:ProgramFiles 'usbipd-win\usbipd.exe'
if (-not (Test-Path $usbipd)) { throw 'usbipd-win is not installed: winget install dorssel.usbipd-win' }

function Get-SharedDevice {
    # the device as usbipd sees it, or nothing when it is not plugged in
    $id = 'VID_{0}&PID_{1}\\' -f $HardwareId.Split(':')
    (& $usbipd state | ConvertFrom-Json).Devices | Where-Object { $_.BusId -and $_.InstanceId -match $id } | Select-Object -First 1
}

# "Listen to this device" is a property of an audio input: Windows' audio service then records from it all the
# time.  The registry has it and the USB device an input belongs to; only the audio service's own interface
# (the one the Sound control panel uses) makes it take notice of a change.
$listenNote = Join-Path $PSScriptRoot "build\listen-$($HardwareId.Replace(':', '-').ToLower()).txt"
$listenKey = '{24dbb0fc-9311-4b3d-9cf0-18ff155639d4},1'

function Get-AudioInput {
    # the device's audio inputs that are there now: their ids, and whether Windows listens to them
    $id = 'VID_{0}&PID_{1}&' -f $HardwareId.Split(':')
    Get-ChildItem 'HKLM:\SOFTWARE\Microsoft\Windows\CurrentVersion\MMDevices\Audio\Capture' -ErrorAction SilentlyContinue | ForEach-Object {
        $values = Get-ItemProperty -LiteralPath "$($_.PSPath)\Properties" -ErrorAction SilentlyContinue
        if ($_.GetValue('DeviceState') -eq 1 -and $values.'{b3f8fa53-0004-438e-9003-51a46e139bfc},2' -match $id) {
            $listen = $values.$listenKey
            [pscustomobject]@{ Id = "{0.0.1.00000000}.$($_.PSChildName)"; Listening = [bool]($listen.Count -ge 10 -and $listen[8]) }
        }
    }
}

function Set-Listening([string]$Id, [bool]$On) {
    if (-not ('DjosAudioInput' -as [type])) {
        Add-Type -TypeDefinition @'
using System; using System.Runtime.InteropServices;
public static class DjosAudioInput {
    [StructLayout(LayoutKind.Sequential)] struct Key { public Guid Format; public int Id; }
    [StructLayout(LayoutKind.Explicit, Size = 24)] struct Value { [FieldOffset(0)] public ushort Type; [FieldOffset(8)] public short Bool; }
    [ComImport, Guid("870af99c-171d-4f9e-af0d-e63df40c2bc9")] class PolicyConfig { }
    [Guid("f8679f50-850a-41cf-9c72-430f290290c8"), InterfaceType(ComInterfaceType.InterfaceIsIUnknown)]
    interface IPolicyConfig {
        void GetMixFormat(); void GetDeviceFormat(); void ResetDeviceFormat(); void SetDeviceFormat();
        void GetProcessingPeriod(); void SetProcessingPeriod(); void GetShareMode(); void SetShareMode(); void GetPropertyValue();
        [PreserveSig] int SetPropertyValue([MarshalAs(UnmanagedType.LPWStr)] string id, [MarshalAs(UnmanagedType.Bool)] bool effects, ref Key key, ref Value value);
    }
    public static void Listen(string id, bool on) {
        var key = new Key { Format = new Guid("24dbb0fc-9311-4b3d-9cf0-18ff155639d4"), Id = 1 };
        var value = new Value { Type = 11, Bool = (short)(on ? -1 : 0) };   // VT_BOOL
        Marshal.ThrowExceptionForHR(((IPolicyConfig)new PolicyConfig()).SetPropertyValue(id, false, ref key, ref value));
    }
}
'@
    }
    [DjosAudioInput]::Listen($Id, $On)
}

function Restore-Listening {
    # Windows needs a moment to find the device again after it was handed back
    if (-not (Test-Path -LiteralPath $listenNote)) { return }
    $ids = @(Get-Content -LiteralPath $listenNote)
    for ($i = 0; $i -lt 40 -and -not ($found = @(Get-AudioInput | Where-Object Id -in $ids)); $i++) { Start-Sleep -Milliseconds 250 }
    if (-not $found) {
        Write-Warning "Windows does not have $HardwareId back yet, so `"Listen to this device`" is still off for it: run .\share-usb.ps1 -HardwareId $HardwareId -Done later"
        return
    }
    $found | ForEach-Object { Set-Listening $_.Id $true }
    Remove-Item -LiteralPath $listenNote
    Write-Host "Windows listens to $HardwareId again" -ForegroundColor DarkGray
}

$device = Get-SharedDevice
if ($Release -or $Done) {
    if ($Release -and $device.ClientIPAddress) { & $usbipd detach --hardware-id $HardwareId }
    Restore-Listening
    return
}
if (-not $device) { throw "The USB device $HardwareId is not plugged in" }
if ($device.ClientIPAddress) {
    throw "$($device.Description) is attached to $($device.ClientIPAddress): quit DJOS there, or run .\share-usb.ps1 -HardwareId $HardwareId -Release"
}
$rule = Get-NetFirewallRule -DisplayName usbipd -ErrorAction SilentlyContinue | Select-Object -First 1
$adapters = @(if ($rule) { ($rule | Get-NetFirewallInterfaceFilter).InterfaceAlias })
$steps = @()
if (-not $device.PersistedGuid) { $steps += "& '$usbipd' bind --hardware-id $HardwareId" }
if ($Adapter) {
    if (-not $rule -or "$($rule.Enabled)" -ne 'True') { throw 'The firewall rule "usbipd" is missing or off: a virtual machine cannot reach usbipd' }
    if ($adapters -notcontains $Adapter) {
        # the rule holds an adapter's ID, which Windows may change at a restart: those that are gone are dropped
        $keep = @($adapters | Where-Object { $_ -and $_ -ne 'Any' -and (Get-NetAdapter -Name $_ -IncludeHidden -ErrorAction SilentlyContinue) })
        $names = (@($keep) + $Adapter | ForEach-Object { "'$($_ -replace "'", "''")'" }) -join ','
        $steps += "Set-NetFirewallRule -Name '$($rule.Name)' -InterfaceAlias $names"
    }
} elseif ("$($rule.Enabled)" -eq 'True' -and $adapters -contains 'Any') {
    Write-Warning ('usbipd''s firewall rule lets every machine on your network attach the devices you share. ' +
                   'QEMU does not need it; to close it: Disable-NetFirewallRule -DisplayName usbipd')
}
if ($steps) {
    $command = "`$ErrorActionPreference = 'Stop'; " + (($steps | ForEach-Object { "$_; if (-not `$?) { exit 1 }" }) -join '; ')
    $start = @{ FilePath = 'powershell.exe'; Wait = $true; PassThru = $true; WindowStyle = 'Hidden'
                ArgumentList = '-NoProfile', '-EncodedCommand', [Convert]::ToBase64String([Text.Encoding]::Unicode.GetBytes($command)) }
    $user = [Security.Principal.WindowsPrincipal][Security.Principal.WindowsIdentity]::GetCurrent()
    if (-not $user.IsInRole([Security.Principal.WindowsBuiltInRole]::Administrator)) {
        Write-Host "Sharing $($device.Description) needs administrator rights." -ForegroundColor Yellow
        $start.Verb = 'RunAs'
    }
    $exit = (Start-Process @start).ExitCode
    if ($exit -ne 0 -or -not (Get-SharedDevice).PersistedGuid) { throw "Sharing $HardwareId failed ($exit)" }
}
$listening = @(Get-AudioInput | Where-Object Listening)
if ($listening) {
    # noted first: what is switched off can then be switched on again, whatever happens in between
    $null = New-Item -ItemType Directory -Force (Split-Path $listenNote)
    $listening.Id | Set-Content -LiteralPath $listenNote
    $listening | ForEach-Object { Set-Listening $_.Id $false }
    Write-Host "Windows' `"Listen to this device`" is off for $($device.Description) while DJOS may use it" -ForegroundColor DarkGray
}
$HardwareId
