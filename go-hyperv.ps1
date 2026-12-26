# Start the DJOS listener with the persistent data, Linux and store disks.
$ErrorActionPreference = 'Stop'
$options = @{
    Name      = 'DJOS'
    MemoryMB  = 8192
    Network   = $true
    Window    = $true
    DataDisk  = Join-Path $PSScriptRoot 'data\djos-data.vhdx'
    LinuxDisk = Join-Path $PSScriptRoot 'data\djos-linux.vhdx'
    StoreDisk = 'E:\djos-store.vhdx'
}

foreach ($path in $options.LinuxDisk, $options.StoreDisk) {
    if (-not (Test-Path -LiteralPath $path -PathType Leaf)) { throw "Missing disk: $path" }
}
if ((Test-Path -LiteralPath $options.DataDisk) -and (Get-Item -LiteralPath $options.DataDisk).IsReadOnly) {
    throw "The data disk must be writable: $($options.DataDisk)"
}

# share the camera, so that (camera-snapshot) and the chatbot's bossPeek can borrow it (DECISIONS.md D212)
try { $null = & (Join-Path $PSScriptRoot 'share-usb.ps1') -Adapter 'vEthernet (Default Switch)' }
catch { Write-Warning "No camera for DJOS: $($_.Exception.Message)" }
& (Join-Path $PSScriptRoot 'run-hyperv.ps1') @options
