@echo off
cd /d "%~dp0Gram"
if exist GUI.exe (
    start "" GUI.exe
) else (
    start "" Grammar.exe
)
