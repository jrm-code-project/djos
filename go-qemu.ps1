# QEMU's graphical console and virtio network are enabled by default.
# -SerialPort N puts COM1 on 127.0.0.1:N (TCP) instead of this terminal, for scripts.
param([ValidateRange(0, 65535)][int]$SerialPort = 0)
$ErrorActionPreference = 'Stop'
$options = @{
    Name      = 'DJOS'
    MemoryMB  = 20480
    DataDisk  = Join-Path $PSScriptRoot 'data\djos-data.vhdx'
    LinuxDisk = Join-Path $PSScriptRoot 'data\djos-linux.vhdx'
    StoreDisk = 'E:\djos-store.vhdx'
    SerialPort = $SerialPort
}

foreach ($path in $options.LinuxDisk, $options.StoreDisk) {
    if (-not (Test-Path -LiteralPath $path -PathType Leaf)) { throw "Missing disk: $path" }
}
if ((Test-Path -LiteralPath $options.DataDisk) -and (Get-Item -LiteralPath $options.DataDisk).IsReadOnly) {
    throw "The data disk must be writable: $($options.DataDisk)"
}

# share the camera, so that (camera-snapshot) and the chatbot's bossPeek can borrow it (DECISIONS.md D212)
try { $null = & (Join-Path $PSScriptRoot 'share-usb.ps1') }
catch { Write-Warning "No camera for DJOS: $($_.Exception.Message)" }
& (Join-Path $PSScriptRoot 'run-qemu.ps1') @options
