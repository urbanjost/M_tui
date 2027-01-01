#!/bin/bash
# 2026-12-13
# This is a self-contained copy of fpm(1) here for the purpose of being used for demonstration of the 
# automatic TUI interface building of the M_tui module and will be removed. 
################################################################################
(
exec 2>&1
gfortran -g -fbacktrace -frecursive -fcheck=all -ffpe-trap=invalid,zero,overflow term_raw.c fpm_tui.F90 -o fpm
)|tee $0.log
################################################################################
echo "That's all, Folks!"
exit
################################################################################
#    *Recompile |fpm_tui.F90| with |-frecursive| (or |-std=f2018|):*
#    In Fortran 2018, all procedures are recursive by default unless
#    marked |non_recursive|, whereas |gfortran|'s default |-std=gnu|
#    disables implicit recursion unless |-frecursive| is passed.
################################################################################
