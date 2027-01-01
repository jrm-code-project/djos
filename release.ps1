# Builds release\djos-VERSION.zip: the files of a release in the layout the launchers expect, unpacked in staging\djos-VERSION.
# Nothing is published.  Needs SBCL, QEMU's qemu-io, and an elevated PowerShell with Hyper-V (New-VHD).
#
#   .\release.ps1 -Version v0.3-rc1            refuses to replace an existing zip without -Force
#   .\release.ps1 -Version v0.3 -Keyboard lisp-dvorak
[CmdletBinding()]
param(
    [Parameter(Mandatory)][ValidatePattern('^v\d+\.\d+(\.\d+)?(-rc\d+)?$')][string]$Version,
    [ValidateSet('qwerty', 'lisp-dvorak')][string]$Keyboard = 'qwerty',
    [switch]$Force
)
$ErrorActionPreference = 'Stop'
$root = $PSScriptRoot
$bundle = Join-Path $root "staging\djos-$Version"
$zip = Join-Path $root "release\djos-$Version.zip"
if ((Test-Path $zip) -and -not $Force) { throw "$zip exists; pass -Force to replace it" }

function New-EmptyDataDisk([string]$Path) {
    $lispPath = $Path -replace '\\', '/'
    sbcl --dynamic-space-size 4096 --noinform --non-interactive --eval "(defparameter cl-user::*data-disk* `"$lispPath`")" --load "$root\make-data-disk.lisp"
    if ($LASTEXITCODE -ne 0) { throw "creating the data disk failed ($LASTEXITCODE)" }
}

function Assert-EmptyDataDisk([string]$Zip) {
    # the data disk in ZIP must be, byte for byte, an empty one made now, and the only one: never somebody's own.
    # A ZIP that fails is deleted, so that it cannot be published by mistake.
    $folder = Join-Path ([IO.Path]::GetTempPath()) "djos-release-$([guid]::NewGuid().ToString('N'))"
    New-Item -ItemType Directory $folder | Out-Null
    $good = $false
    try {
        New-EmptyDataDisk "$folder\empty.vhdx"
        $archive = [IO.Compression.ZipFile]::OpenRead($Zip)
        try {
            $disks = @($archive.Entries | Where-Object { $_.Name -like '*data*.vhdx' -or $_.Name -like '*data*.img' })
            if ($disks.Count -ne 1) { throw "expected one data disk in $Zip, found $($disks.Count): $($disks.FullName -join ', ')" }
            [IO.Compression.ZipFileExtensions]::ExtractToFile($disks[0], "$folder\bundled.vhdx")
        } finally { $archive.Dispose() }
        if ((Get-FileHash "$folder\bundled.vhdx").Hash -ne (Get-FileHash "$folder\empty.vhdx").Hash) {
            throw "$($disks[0].FullName) in $Zip is not an empty data disk"
        }
        $good = $true
    } finally {
        Remove-Item -LiteralPath $folder -Recurse -Force
        if (-not $good) { Remove-Item -LiteralPath $Zip -Force }
    }
    Write-Host 'The data disk in the zip is empty.'
}

$changes = git -C $root status --porcelain --untracked-files=no
if ($changes) { Write-Warning "Built from uncommitted changes:`n$($changes -join "`n")" }

if (Test-Path $bundle) { Remove-Item $bundle -Recurse -Force }
foreach ($folder in "$bundle\build\genesis", "$bundle\data", "$bundle\fonts", "$root\release") {
    New-Item -ItemType Directory -Force $folder | Out-Null
}

Write-Host "Boot disks ($Keyboard keyboard)..."
$oldKeyboard = $env:DJOS_KEYBOARD
try {
    $env:DJOS_KEYBOARD = $Keyboard
    sbcl --dynamic-space-size 4096 --non-interactive --load "$root\build.lisp" --end-toplevel-options --release
    if ($LASTEXITCODE -ne 0) { throw "building the boot disks failed ($LASTEXITCODE)" }
} finally { $env:DJOS_KEYBOARD = $oldKeyboard }
foreach ($type in 'img', 'vhdx') { Copy-Item "$root\build\release\djos-boot.$type" "$bundle\build\genesis\djos-genesis.$type" }
Copy-Item "$root\build\release\djos-loader.elf" "$bundle\build\genesis"

Write-Host 'Empty data disk (1 GiB, FAT32)...'
New-EmptyDataDisk "$bundle\data\djos-data.vhdx"

Write-Host 'Initialized store (64 GiB, dynamic)...'
sbcl --script "$root\tools\format-sls.lisp" "$bundle\djos-store.vhdx" 65536 dynamic
if ($LASTEXITCODE -ne 0) { throw "creating the store failed ($LASTEXITCODE)" }

foreach ($file in 'run-qemu.ps1', 'run-qemu.sh', 'run-hyperv.ps1', 'repair-data-disk.ps1', 'share-usb.ps1',
                  'LICENSE', 'THIRD-PARTY-NOTICES.txt', 'fonts\OFL.txt', 'fonts\README.md') {
    Copy-Item "$root\$file" "$bundle\$file"
}
(Get-Content "$root\staging\README-TEMPLATE.md" -Raw).Replace('{{VERSION}}', $Version).Replace('{{KEYBOARD}}', $Keyboard) |
    Set-Content "$bundle\README.md" -NoNewline

$private = Get-ChildItem $bundle -Recurse -File -Include *.ps1, *.sh, *.md, *.txt | Select-String -SimpleMatch $root, $env:USERPROFILE
if ($private) { throw "Paths of this PC in the bundle:`n$($private -join "`n")" }

Compress-Archive -Path "$bundle\*" -DestinationPath $zip -CompressionLevel Optimal -Force
Assert-EmptyDataDisk $zip
Write-Host ("{0}: {1:N1} MB from {2}" -f $zip, ((Get-Item $zip).Length / 1MB), (git -C $root describe --always --dirty --tags))
Write-Host "SHA-256: $((Get-FileHash $zip -Algorithm SHA256).Hash.ToLower())"
