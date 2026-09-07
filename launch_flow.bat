@echo off
cd /d "%~dp0"
start "LODES map server" powershell -NoProfile -ExecutionPolicy Bypass -File "%~dp0serve.ps1"
timeout /t 1 /nobreak >nul
start "" http://localhost:8731/flow_map.html
