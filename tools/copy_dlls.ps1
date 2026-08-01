# Copy required runtime DLLs to the build output directory
# Run from project root after `dune build`

param(
    [string]$BuildDir = "_build\default\main"
)

$ErrorActionPreference = "Stop"

$MingwBin = "C:\Users\$env:USERNAME\AppData\Local\opam\.cygwin\root\usr\x86_64-w64-mingw32\sys-root\mingw\bin"

$Dlls = @(
    "libsqlite3-0.dll",
    "SDL2.dll",
    "SDL2_image.dll",
    "SDL2_ttf.dll"
)

if (-not (Test-Path $MingwBin)) {
    Write-Error "MinGW bin directory not found: $MingwBin"
    exit 1
}

if (-not (Test-Path $BuildDir)) {
    Write-Error "Build directory not found: $BuildDir. Run 'dune build' first."
    exit 1
}

foreach ($dll in $Dlls) {
    $src = Join-Path $MingwBin $dll
    $dst = Join-Path $BuildDir $dll
    if (Test-Path $src) {
        Copy-Item $src $dst -Force
        Write-Host "  OK  $dll"
    } else {
        Write-Warning "  MISS  $src"
    }
}

Write-Host ""
Write-Host "Done. DLLs copied to $BuildDir"
