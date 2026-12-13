# M_tui

![tui snapshot](docs/images/250px-Tui_adult_and_young.jpg)

Automatically generate a TUI (Terminal User Interface) based on a command
line defined using the CLI parser M_CLI2 by calling the TUI builder module
M_boxes.

By adding as few as three lines to a program using M_CLI2 you can add a
TUI interface to a command-line tool. If you take advantage of state and
option specifications you can imbed in the help text you can make the
help text context-sensitive and apply specific attributes to your input
files including supressing them from the TUI, making them "secret" so only
asterisks appear as you enter data, ...

## Features

* **Full UTF-8 Support**: Internal `ISO_10646` (`kind=4`) representation
with standard-conforming `utf8_to_ucs4` and `ucs4_to_utf8` converters—no
compiler-specific charset flags required.

* **Viewport & Input Scrolling**: Automatic focus-following viewport
panning (`PageUp`/`PageDown`/wheel) for forms larger than the terminal,
plus horizontal panning (`◂`/`▸`) in input boxes and word-aligned
wrapping in text boxes and logs.

* **Flicker-Free Diff Rendering & ANSI Capture**: Cell-by-cell terminal
updates plus `screen%dump_ansi("<FILE>.ansi")` for SVG/HTML conversion
(`ansi2html`).

* **Mouse & Resize Support**: SGR extended mouse clicks/scroll wheel
(`\e[?1006h`) and `SIGWINCH` / Windows console resize handling.

* **Switching to Plain Terminal Mode**: A button allows you to
temporarily exit the TUI mode, enter Plain Terminal Mode and then
return to the TUI with input fields restored to their state before
entering Plain Terminal mode.

## Quick Start with `fpm`

Add `M_tui` to your `fpm.toml`:

```toml
[dependencies]
M_boxes = { git = "https://github.com/urbanjost/M_boxes" }
```

### Example

```fortran
program demo_tui
   use M_CLI2, only : set_args, set_menu, iget, rget, sget, lget
   use M_tui,  only : cli2_tui_menu
   implicit none

   ! help text with embellishments provided by embeeded ".help" directives:
   character(len=80), parameter :: help_text(*) = [ &
      '.help infile order=1 description="Input mesh deck"                      ', &
      'Path to the input mesh file to read before starting the solver.         ', &
      '                                                                        ', &
      '.help iter order=2 description="Max solver iterations"                  ', &
      'Maximum number of iterations before stopping.                           ', &
      '                                                                        ', &
      '.help scheme order=3 choices="Upwind,Central,QUICK" description="Scheme"', &
      'Spatial discretization scheme for convective fluxes.                    ', &
      '                                                                        ', &
      '.help token order=4 secret=T description="Cluster API token"            ', &
      'Authentication token for remote job submission (masked in TUI).         ', &
      '                                                                        ', &
      '.help verbose order=5 description="Enable verbose logging"              ', &
      'Print per-iteration residuals to stdout.                                '  &
   ]

   ! activate automatic TUI genertion
   call set_menu(cli2_tui_menu)

   ! define command prototype as usual with M_CLI2
   call set_args('--infile "airfoil.msh" --iter 500 --scheme "Upwind" --token "s3cr3t"', &
                 help_text=help_text)

   ! show the results
   print *, 'Infile :', trim(sget('infile'))
   print *, 'Iter   :', iget('iter')
   print *, 'Scheme :', trim(sget('scheme'))
   print *, 'Verbose:', lget('verbose')
end program demo_tui
```

## Running Examples and Tests

```bash
fpm run --example '*'
```
### Acknowledgments
   o John S. Urban
   o *Google Gemini* — Assistance with debugging, and particularly with updating
     the OOP structure and template pattern rendering as adopted from M_fixedform.
---
