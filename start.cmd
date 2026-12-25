@echo off
setlocal
cd /d "%~dp0"
if not exist ".venv\Scripts\python.exe" (
  python -m venv .venv || goto fail
)
set "PY=.venv\Scripts\python.exe"
"%PY%" -c "import fastapi, uvicorn, pydantic; assert pydantic.VERSION.startswith('2.')" 2>nul
if errorlevel 1 (
  "%PY%" -m pip install -r code\D_app\requirements.txt || goto fail
)
set "OPEN_BROWSER=1"
"%PY%" code\D_app\server.py
if not errorlevel 1 exit /b 0
:fail
echo Startup failed. See docs/D_setup.md
pause
exit /b 1
