@echo off
setlocal
set "MSBUILD=C:\Program Files (x86)\Microsoft Visual Studio\2022\BuildTools\MSBuild\Current\Bin\MSBuild.exe"
if not exist "%MSBUILD%" set "MSBUILD=C:\Program Files\Microsoft Visual Studio\2022\BuildTools\MSBuild\Current\Bin\MSBuild.exe"
if not exist "%MSBUILD%" (
    echo [ERRO] MSBuild nao encontrado. Instale o Visual Studio 2022 Build Tools.
    exit /b 1
)

set "SLNDIR=%~dp0MinecraftEarthTiles_TileSelector"
echo [1/3] Compilando MinecraftEarthTiles_Core (Release)...
"%MSBUILD%" "%SLNDIR%\MinecraftEarthTiles_Core\MinecraftEarthTiles_Core.vbproj" /t:Build /p:Configuration=Release /v:minimal || exit /b 1

echo [2/3] Compilando MinecraftEarthTiles_CLI (Release)...
"%MSBUILD%" "%SLNDIR%\MinecraftEarthTiles_CLI\MinecraftEarthTiles_CLI.vbproj" /t:Build /p:Configuration=Release /v:minimal || exit /b 1

echo [3/3] Compilando MinecraftEarthTiles_GUI (Release)...
"%MSBUILD%" "%SLNDIR%\MinecraftEarthTiles_GUI\MinecraftEarthTiles_GUI.vbproj" /t:Build /p:Configuration=Release /v:minimal || exit /b 1

echo.
echo [OK] Build Release concluido!
echo Saida: "%SLNDIR%\MinecraftEarthTiles_GUI\bin\Release\"
