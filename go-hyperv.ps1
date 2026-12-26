# Start the DJOS listener with the persistent data, Linux and store disks.
$ErrorActionPreference = 'Stop'
$options = @{
    Name      = 'DJOS'
    MemoryMB  = 20480
    Network   = $true
    Window    = $true
    DataDisk  = Join-Path $PSScriptRoot 'data\djos-data.vhdx'
    LinuxDisk = Join-Path $PSScriptRoot 'data\djos-linux.vhdx'
    StoreDisk = 'E:\djos-store.vhdx'
    # the camera and the capture card, for (camera-snapshot) and the chatbot's bossPeek and narcPeek (D212, D213)
    LendUsb   = '0fd9:0094', '0fd9:009b'
}

foreach ($path in $options.LinuxDisk, $options.StoreDisk) {
    if (-not (Test-Path -LiteralPath $path -PathType Leaf)) { throw "Missing disk: $path" }
}
if ((Test-Path -LiteralPath $options.DataDisk) -and (Get-Item -LiteralPath $options.DataDisk).IsReadOnly) {
    throw "The data disk must be writable: $($options.DataDisk)"
}

& (Join-Path $PSScriptRoot 'run-hyperv.ps1') @options
