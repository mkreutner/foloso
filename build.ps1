# Compile le projet avec un gfortran portable, sans toucher au PATH de la machine.
#   .\build.ps1                          -> utilise D:\Tools\mingw64\bin
#   .\build.ps1 -Bin C:\autre\mingw\bin  -> utilise un autre dossier
param([string] $Bin = "D:\Tools\mingw64\bin")

$ErrorActionPreference = "Stop"
$gfortran = Join-Path $Bin "gfortran.exe"
if (-not (Test-Path $gfortran)) { throw "gfortran.exe introuvable dans $Bin" }

# Le PATH n'est complete que pour cette execution du script.
$env:Path = "$Bin;$env:Path"

$here = Split-Path -Parent $MyInvocation.MyCommand.Path
Push-Location $here
try {
    New-Item -ItemType Directory -Force build | Out-Null
    # L'ordre compte : un module se compile avant ceux qui l'utilisent.
    $sources = "src\kinds.f90", "src\const.f90", "src\site.f90", "src\hall.f90", "src\heap.f90", "src\astar.f90", "src\json.f90", "src\config.f90", "src\stock.f90", "src\planner.f90", "src\main.f90"
    # -static : pont.exe n'a besoin d'aucune DLL de mingw pour tourner.
    & $gfortran -O2 -Wall -std=f2018 -static -J build -o pont.exe $sources
    if ($LASTEXITCODE -ne 0) { throw "La compilation a echoue." }
    Write-Host "Compile : pont.exe. Lancer la page avec : node server.js"
}
finally {
    Pop-Location
}
