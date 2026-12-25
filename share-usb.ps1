# Shares one of this PC's USB devices with DJOS over USB/IP (DECISIONS.md D211).  run-qemu.ps1 and
# run-hyperv.ps1 call it for -Facecam; it is also of use alone, with (usbip-attach) in the listener.
#
#   .\share-usb.ps1                    share the Elgato Facecam MK.2 (0fd9:0094)
#   .\share-usb.ps1 -HardwareId V:P    share another device, by vendor and product (usbipd list)
#   .\share-usb.ps1 -Adapter NAME      also let virtual machines behind Windows' network adapter NAME
#                                      reach it, "vEthernet (Default Switch)" for Hyper-V's default
#   .\share-usb.ps1 -Release           take the device back from the machine that has it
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
    [switch]$Release
)
$ErrorActionPreference = 'Stop'
$usbipd = Join-Path $env:ProgramFiles 'usbipd-win\usbipd.exe'
if (-not (Test-Path $usbipd)) { throw 'usbipd-win is not installed: winget install dorssel.usbipd-win' }

function Get-SharedDevice {
    # the device as usbipd sees it, or nothing when it is not plugged in
    $id = 'VID_{0}&PID_{1}\\' -f $HardwareId.Split(':')
    (& $usbipd state | ConvertFrom-Json).Devices | Where-Object { $_.BusId -and $_.InstanceId -match $id } | Select-Object -First 1
}

$device = Get-SharedDevice
if ($Release) {
    if ($device.ClientIPAddress) { & $usbipd detach --hardware-id $HardwareId }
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
$HardwareId
