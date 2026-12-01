@echo off
setlocal

set "TARGET=cob68lint.exe"
set "INSTALL_DIR=C:\bin"
set "COBC_FLAGS=-x -std=mvs-strict -O2 -I."
set "SRCS=cob68lint.cbl ikfdiag.cbl ikfph1.cbl ikfph2.cbl ikfph3.cbl ikfph4.cbl ikfph5.cbl"

echo Compiling %TARGET% using GnuCOBOL (-std=mvs-strict)...
cobc %COBC_FLAGS% -o "%TARGET%" %SRCS%

if errorlevel 1 (
    echo.
    echo [ERROR] Compilation failed with exit code %ERRORLEVEL%.
    echo [ERROR] Aborting installation into %INSTALL_DIR%.
    exit /b %ERRORLEVEL%
)

if not exist "%TARGET%" (
    echo [ERROR] %TARGET% was not produced. Aborting installation.
    exit /b 1
)

if not exist "%INSTALL_DIR%" (
    echo Creating %INSTALL_DIR%...
    mkdir "%INSTALL_DIR%"
    if errorlevel 1 (
        echo [ERROR] Failed to create %INSTALL_DIR%.
        exit /b 1
    )
)

echo Installing %TARGET% to %INSTALL_DIR%...
copy /Y "%TARGET%" "%INSTALL_DIR%\%TARGET%" >nul
if errorlevel 1 (
    echo [ERROR] Failed to copy %TARGET% to %INSTALL_DIR%.
    exit /b 1
)

echo [OK] %TARGET% successfully compiled and installed to %INSTALL_DIR%\%TARGET%.
endlocal
exit /b 0
