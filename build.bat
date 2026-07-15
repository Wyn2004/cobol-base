@echo off
REM Build script for the COBOL Class CRUD COM/DLL bridge on Windows
REM Requires GnuCOBOL (cobc.exe) in PATH.

setlocal
set COB_COPY_DIR=%~dp0COPYBOOKS

echo === Compiling CLASS-CRUD-MANAGER ===
cobc -c -Wall CLASS-CRUD-MANAGER.CBL
if errorlevel 1 goto :err

echo === Compiling CLASS-TO-JSON ===
cobc -c -Wall CLASS-TO-JSON.CBL
if errorlevel 1 goto :err

echo === Building ClassCrud.dll ===
cobc -m -o ClassCrud.dll CLASS-COM-SERVER.CBL CLASS-CRUD-MANAGER.o CLASS-TO-JSON.o
if errorlevel 1 goto :err

echo === Build complete ===
goto :eof

:err
echo BUILD FAILED
exit /b 1
