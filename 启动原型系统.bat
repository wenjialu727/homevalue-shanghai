@echo off
chcp 65001 >nul
echo Starting Shanghai Resale Housing Decision Support System ...
cd /d "%~dp0"
Rscript -e "shiny::runApp('app', launch.browser = TRUE)"
pause
