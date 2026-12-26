# M_TUI2

![tui snapshot](docs/images/250px-Tui_adult_and_young.jpg)
#### From Buller, W. L. "A History of the Birds of New Zealand. 2nd ed. (London, 1888)"

A drop-in interactive Terminal User Interface (TUI) panel generator
for [`M_CLI2`](https://github.com/urbanjost.com/M_CLI2).

The `M_TUI2(3)` module automatically generates a TUI (Terminal User
Interface) based on a command line defined using the CLI parser `M_CLI2`
by calling the TUI builder module [`M_boxes`](https://github.com/urbanjost/M_boxes), the CLI (Command Line Interface) argument parser M_CLI2(3) and at least
one of the styles available (M_tui.f90, M_tui_boxed.f90, ...).

By changing any program using `M_CLI2` to use `M_TUI2`, users can pass `-?` or
`--post` on the command line to inspect, edit, and launch commands from
a full-screen, keyboard- and mouse-driven terminal panel — including
subcommand programs like the Fortran Package Manager (`fpm`).

If you take advantage of state and option specifications which can be
imbedded in the help text you can make the help text context-sensitive
and apply specific attributes to your input files including supressing
them from the TUI, making them "secret" so only asterisks appear as you
enter data, ...

Identifying the argument's type beyond the built-in ability to discern
boolean from string from numeric value (for example by marking it as a
date or time value) allows the TUI interface to provide appropriate widget
panels to assist in inputting values, allows the panel to automatically
go forward to the associated help text, and provides for validating
menus and providing a predefined set of allowed values. The directives
will not display in the help text when in command line mode.

![demo_tui screenshot](docs/images/demo_tui.png)

## Features

* **Drop-in `M_CLI2` integration**: Register `cli2_tui_menu` via `call
  set_menu(cli2_tui_menu)` before calling `set_args(...)`. No changes to
  existing `iget`, `rget`, `sget`, `lget`, or `unnamed` calls are required.

* **Automatic widget mapping**: Maps `M_CLI2` prototypes to checkboxes
  (`L`), dropdown selectors (`choices="..."`), masked password fields
  (`secret=T`), read-only fields (`readonly=T`), text/numeric inputs,
  and a positional `unnamed` field.

* **Specialized modal pickers (`[ Pad ]` / `Ctrl+K`)**: Opens a scientific
  calculator for scalar numbers, an interactive file/directory browser
  (`type="file"` / `type="dir"`), a calendar/clock picker (`type="date"` /
  `type="datetime"`), or a full on-screen virtual keyboard.

* **Optional `.help` metadata directives**: Enrich your existing
  `help_text` array with namelist-style `.help` directives (`label`,
  `description`, `choices`, `type`, `order`, `secret`, `readonly`, `hide`).
  `.help` lines are automatically hidden from standard `--help` output.

* **Live command preview**: Displays the active program/subcommand and
  composed command line on Row 1 as values change.

* **Smart Help & 80-column action bar**: Automatically displays your
  manual below the form when parameters fit on screen (or collapses it
  when parameters overflow), with a `[ Help ]` toggle and a `[ More ]`
  bar for `[ Color ]`, `[ Shell ]`, and `[ Capture ]`.

* **Terminal-theme friendly**: Supports live color/monochrome toggling
  (`[ Color ]` or `Ctrl+L`) and honors the `NO_COLOR` and `M_BOXES_MONO`
  environment variables.

## Quick Start

Add `M_tui` to your `fpm.toml`:

```toml
[dependencies]
M_tui  = { git = "https://github.com/urbanjost/M_tui" }
```

-->
In your program, change "M_CLI2" to "M_TUI2" ..
```fortran
program my_app

   ! A complete program for defining your command line options and 
   ! their default values, cracking the command line at run-time 
   ! and accessing the resulting values as the requested types with
   ! the option to input the values using a TUI(Terminal User Interface).

   use M_TUI2, only : set_args, sget, iget, lget
   implicit none

   call set_args('--name "world" --count 3 --upper F')

   print *, trim(sget('name')), iget('count'), lget('upper')
end program my_app
```
Then when you run your program add the "-?" option to invoke screen mode,
otherwise usage is the same as when using `M_CLI2(3)`.

For all but such simple cases the help text should also be provided 
using the embedded directives described below as the main purpose of a
TUI is to provide for the discoverability of arguments and 
descriptions of arguments and their usage.

Remember when using fpm that options for the invoked program come after
"--" (and options before "--" are applied to fpm(1) itself) .
```bash
fpm run -- -?
```
You can provide your own program to handle the argument table instead of
using the TUI interfaces provided. You could use the hook into `M_CLI2(3)`
to validate arguments or call a GUI or initialize a log entry. In that
case you would leave your M_CLI2(3) USE statement as-is and provide a
procedure to pass to `set_menu(3)`.

In your program, register `cli2_tui_menu` before `set_args()`:

```fortran
program my_app
   use M_CLI2, only : set_args, set_menu, sget, iget, lget
   use M_tui,  only : cli2_tui_menu
   implicit none

   call set_menu(cli2_tui_menu)
   call set_args('--name "world" --count 3 --upper F')

   print *, trim(sget('name')), iget('count'), lget('upper')
end program my_app
```

## EXAMPLES

Try the included examples and shell helper:

```bash
fpm run --example demo_tui -- -?
fpm run --example demo_subcommands -- build -?
fpm run -- getargs --demo
```

## `.help` Directives

Lines in your `M_CLI2` `help_text(:)` array that begin with `.help`
customize how arguments appear in the TUI while remaining hidden from
display when a conventional --help parameter is used:

```fortran
help_text = [character(len=80) :: &
   '.help arg="mode" label="Execution Mode" order=10 &', &
   '  choices="fast,balanced,accurate" &', &
   '  description="Solver precision and speed trade-off"', &
   '   --mode MODE    Selects fast, balanced, or accurate.' &
]
```

| Key | Type | Description |
| :--- | :--- | :--- |
| `arg` | `character` | `M_CLI2` keyword name (or `"unnamed"` for positional arguments). |
| `label` | `character` | Human-friendly widget title shown in the form. |
| `description` | `character` | One-line hint shown in the status bar when the field is focused. |
| `choices` | `character` | Comma-separated list of values to render a dropdown selector. |
| `type` | `character` | Modal picker hint for `[ Pad ]`: `"file"`, `"dir"`, `"date"`, or `"datetime"`. |
| `order` | `integer` | Sort weight controlling top-to-bottom display order (default `1000+i`, `unnamed` is `9999`). |
| `secret` | `logical` | Mask input characters with `*` (`secret=T`). |
| `readonly` | `logical` | Display value as non-editable (`readonly=T`). |
| `hide` | `logical` | Omit the parameter from the TUI form (`hide=T`). |

## Controls & Environment Variables

### Navigation & Actions
* **`Tab` / `Shift-Tab`**: Cycle forward/backward across parameters, Help pane, and visible action buttons.
* **`Up` / `Down` Arrows**: Move between parameters or scroll options/help text inside dropdowns and the Help pane.
* **`PgUp` / `PgDn` / `Home` / `End` / Mouse Wheel**: Scroll the parameter list or Help manual (`g`/`G`/`b`/`f`/`j`/`k` also work in the Help pane).
* **`Shift+Left` / `Shift+Right`**: Pan the top command preview horizontally when long.
* **`Enter` / `Space`**: Toggle checkboxes, open/select dropdown items, or activate buttons.
* **`[ Pad ]` / `Ctrl+K`**: Open the specialized modal picker for the focused input field.
* **`[ Run ]`**: Apply edited values and continue running the program.
* **`[ Stop ]` / `Esc` / `Ctrl+Q`**: Abort the program without running.
* **`[ Help ]` / `[ Prev ]` / `[ Next ]`**: Toggle or page through the Help manual.
* **`[ More ]` -> `[ Color ]` / `Ctrl+L`**: Toggle between color and monochrome (`NO_COLOR`) rendering.
* **`[ More ]` -> `[ Shell ]`**: Run an interactive shell command or subshell and return to the TUI.
* **`[ More ]` -> `[ Capture ]` / `Ctrl+S`**: Save a numbered ANSI screenshot (`tui_capture_001.ansi`).

### Environment Variables

+ **`NO_COLOR`** or **`M_BOXES_MONO`**: When set (non-empty), starts
the TUI in monochrome mode using bold and inverse attributes only.

Cycle between color and monochrome live inside the TUI by using *Ctrl+L*

Setting `CLI_TUI_STYLE=boxed` switches between the default compact shaded
layout and the rounded-card layout without recompiling. CLI_TUI_STYLE may
be {split,boxed,line} at startup.

Other pre-defined styles may be added in the future.

Cycle between *split* and *boxed* live inside the TUI by using *Ctrl+T*.

### Acknowledgments
  + John S. Urban
  + *Google Gemini*
---
