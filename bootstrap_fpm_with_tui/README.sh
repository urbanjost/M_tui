#!/bin/bash
# 2026-12-13
# This is a self-contained copy of fpm(1) here for the purpose of being used for demonstration of the 
# automatic TUI interface building of the M_tui module and will be removed. 
(
exec 2>&1
gfortran -g -fbacktrace -fcheck=all -ffpe-trap=invalid,zero,overflow term_raw.c fpm+.F90 -o fpm+
)|tee $0.log
echo "That's all, Folks!"
exit
