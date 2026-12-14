## fpm in TUI mode

As a demonstration of M_tui there is a version of `fpm`
currently in the repository that should be relatively
easy to build for most.

It is there on a temporary basis but provides a good
sample of M_tui usage. The help text was not modified
but in practice would typically have ".help" directives
added so that the display of help text in the TUI would
be contextualized. That is, it could be made so when you
enter an argument field the help for that argument appears.
```bash
git clone https://github.com/urbanjost/M_tui
cd M_tui/bootstrap_fpm_with_tui
gfortran -g -fbacktrace -fcheck=all -ffpe-trap=invalid,zero,overflow term_raw.c fpm_tui.F90 -o fpm
./fpm build -?
```
