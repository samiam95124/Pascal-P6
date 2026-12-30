@echo off
rem
rem Set path to P5 binaries
rem
rem Source this file to add to your path.
rem You can put this into your startup shell or environment to skip the
rem need to set this each time.
rem
set PATH=%CD%\bin;%PATH%
set PASCALP6=%CD%
rem
rem Make takes a space in a path as the end of a file name, so a project
rem directory with a space in its path (as under a user name with one) is
rem given to the makefile in its short (8.3) form, which has none. The path
rem set above can keep the space.
rem
if not "%CD%"=="%CD: =%" for %%I in ("%CD%") do set PASCALP6=%%~sI
rem
rem The makefile hands its commands to the shell, which takes a backslash as
rem an escape and drops it, so the path is given with forward slashes, which
rem both the shell and the Windows tools accept.
rem
set PASCALP6=%PASCALP6:\=/%
if not "%PASCALP6%"=="%PASCALP6: =%" echo *** The project path has a space and no short form: make will fail
