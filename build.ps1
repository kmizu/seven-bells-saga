$ErrorActionPreference = 'Stop'
Push-Location $PSScriptRoot
try {
    $env:LANG = 'C.UTF-8'
    chcp 65001 | Out-Null
    stack exec -- windres cbits/ashbell.rc -O coff -o cbits/ashbell_res.o
    if ($LASTEXITCODE -ne 0) { throw 'windres icon compilation failed.' }
    stack test --copy-bins --local-bin-path dist
    if ($LASTEXITCODE -ne 0) { throw 'Stack build or test failed.' }
    $assetDir = Join-Path $PSScriptRoot 'dist/assets'
    New-Item -ItemType Directory -Force $assetDir | Out-Null
    Copy-Item -Path 'assets/*' -Destination $assetDir -Force
    Copy-Item -LiteralPath 'README.md' -Destination 'dist/README.md' -Force
    Compress-Archive -Path 'dist/ashbell.exe','dist/assets','dist/README.md' -DestinationPath 'Ashbell-Windows-x64.zip' -Force
} finally {
    Pop-Location
}
