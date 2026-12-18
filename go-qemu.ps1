# QEMU's graphical console and virtio network are enabled by default.
$ErrorActionPreference = 'Stop'
$options = @{
    Name      = 'DJOS'
    MemoryMB  = 16384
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

& (Join-Path $PSScriptRoot 'run-qemu.ps1') @options
