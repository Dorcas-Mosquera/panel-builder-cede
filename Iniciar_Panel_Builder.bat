@echo off
chcp 65001 >nul
title Panel Builder
cd /d "%~dp0"

rem Busca la version mas reciente de R instalada (para todos los usuarios o solo el actual)
set "RSCRIPT="
for /f "delims=" %%d in ('dir /b /ad /o-n "%ProgramFiles%\R\R-*" 2^>nul') do (
  if not defined RSCRIPT if exist "%ProgramFiles%\R\%%d\bin\Rscript.exe" set "RSCRIPT=%ProgramFiles%\R\%%d\bin\Rscript.exe"
)
for /f "delims=" %%d in ('dir /b /ad /o-n "%LOCALAPPDATA%\Programs\R\R-*" 2^>nul') do (
  if not defined RSCRIPT if exist "%LOCALAPPDATA%\Programs\R\%%d\bin\Rscript.exe" set "RSCRIPT=%LOCALAPPDATA%\Programs\R\%%d\bin\Rscript.exe"
)

if not defined RSCRIPT (
  echo No se encontro R instalado en este computador.
  echo Instala R desde https://cran.r-project.org/bin/windows/base/ y vuelve a abrir este archivo.
  pause
  exit /b 1
)

echo Iniciando Panel Builder...
echo La aplicacion se abrira en tu navegador. NO cierres esta ventana mientras la uses.
"%RSCRIPT%" iniciar_app.R
pause
