@echo off

if defined EMACS (
   set emacs=%EMACS%
)
if not defined EMACS (
   set emacs=emacs
)

"%emacs%" --batch --no-site-file -l "%~dp0keg.el" -- %*
