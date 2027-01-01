# M_TUI2

![tui snapshot](docs/images/250px-Tui_adult_and_young.jpg)
#### From Buller, W. L. "A History of the Birds of New Zealand. 2nd ed. (London, 1888)"

A drop-in interactive Terminal User Interface (TUI) panel generator
for [`M_CLI2`](https://github.com).

`M_TUI2(3)` automatically generates an interactive terminal interface from
any command line defined with `M_CLI2(3)`, using [`M_boxes`](https://github.com)
for zero-dependency UTF-8 rendering and offering switchable layout styles
(`M_tui` split-pane and `M_tui_boxed` stacked cards, plus `M_CLI2`'s built-in
line mode).

By changing `use M_CLI2` to `use M_TUI2` in any Fortran program -—or by
invoking `getargs(1)` from a shell script—users can pass `-?` or `--post`
on the command line to inspect, edit, and run commands from a full-screen,
keyboard- and mouse-driven terminal panel, including multi-subcommand tools
like `fpm`.

![demo_tui screenshot](docs/images/demo_tui.png)

## Features

* **One-Line `M_CLI2` Drop-In**: Replace `use M_CLI2` with `use M_TUI2`.
  No changes to existing `set_args`, `get_args`, `iget`, `rget`, `sget`,
  `lget`, or `unnamed` calls are required.

* **Automatic Widget Mapping**: Maps `M_CLI2` prototypes to checkboxes
  (`L`), dropdown selectors (`choices="..."`), masked password fields
  (`secret=T`), read-only fields (`readonly=T`), text/numeric inputs,
  and a positional `unnamed` field.

* **Specialized Modal Pickers (`[ Pad ]` / `Ctrl+K`)**: Opens a scientific
  calculator for scalar numbers, an interactive file/directory browser
  (`type="file"` / `type="dir"`) with prefix and wildcard filtering, a
  calendar/clock picker (`type="date"` / `type="datetime"`), or a full
  on-screen virtual keyboard.

* **Unified `vi(1)` / `less(1)` / `more(1)` Navigation & `/` Search**:
  Both the left `Arguments` menu and the `Help` manual pane support
  standard pager scrolling (`j`/`k`/`e`/`y`, `Ctrl+E`/`Ctrl+Y`/`Ctrl+D`/`Ctrl+U`/`Ctrl+F`/`Ctrl+B`,
  `g`/`G`) and case-insensitive `/` / `?` incremental search (`n`/`N`).

* **Optional `.help` Metadata Directives**: Enrich your `help_text(:)`
  array with namelist-style `.help` directives (`label`, `description`,
  `choices`, `type`, `order`, `secret`, `readonly`, `hide`). `.help`
  lines are automatically stripped from standard `--help` output.

* **Live Command Preview**: Displays the active program/subcommand and
  composed command line on Row 1 as values change.

* **Multiple Live Styles (`Ctrl+T`)**: Switch between `split` (left
  argument index + right form) and `boxed` (stacked cards) on the fly,
  or start in `line` mode via `CLI_TUI_STYLE=line`.

## Quick Start (Fortran)

Add `M_tui` to your `fpm.toml`:

```toml
[dependencies]
M_tui = { git = "https://github.com" }
```

In your program, use `M_TUI2` instead of `M_CLI2`:

```fortran
program my_app
   use M_TUI2, only : set_args, sget, iget, lget
   implicit none

   call set_args('--name "world" --count 3 --upper F')

   print *, trim(sget('name')), iget('count'), lget('upper')
end program my_app
```

Run normally on the command line, or append `-?` / `--post` to open the
interactive TUI:

```bash
fpm run -- -?
```

### Custom `set_menu` Hooks
If you want to supply your own TUI/GUI front-end, log invocations, or
enforce custom validation rules before execution, keep `use M_CLI2` and
register your own callback via `set_menu(my_handler)` before `set_args(...)`.

## Quick Start (Bash + `getargs` + `bashc`)

`getargs(1)` brings the exact same `M_CLI2` + `M_TUI2` interface to shell
scripts, and `bashc(1)` generates matching bash tab-completion from the
same specification:

```bash
#!/bin/bash
SPEC=\$(cat <<'EOF'
-l F --title:t "Monthly Report" --mode:m "balanced" --infile:i "*.csv" --date "2026-12-28"
.help
NAME
   report.sh - Generate a formatted summary report
.help arg="l"      label="Verbose Output"  description="Print detailed progress"
.help arg="title"  label="Report Title"    description="Banner header text"
.help arg="mode"   label="Solver Mode"     choices="fast,balanced,accurate"
.help arg="infile" label="Input CSV File"  type="file"
.help arg="date"   label="Run Date"        type="date"
EOF
)

# Optional: generate bash completion on demand
if [[ "\$1" == "--generate-completion" ]]; then
   printf '%s\n' "\(SPEC" \vert{} bashc --name "\)(basename "\$0")"
   exit 0
fi

_opts=\$(printf '%s\n' "\(SPEC" \vert{} getargs "\)@")
_rc=\$?
if (( _rc != 0 )); then
   [[ -n "\(_opts" ]] && printf '\%s\n' "\)_opts"
   exit \$(( _rc == 2 ? 0 : _rc ))
fi
eval "\$_opts"
unset _opts _rc

echo "title=\$title mode=mode infile=infile date=date verbose=l"
```

Run `./report.sh -?` to edit parameters interactively, or generate tab
completion with `./report.sh --generate-completion > ~/.local/share/bash-completion/completions/report.sh`.

## `.help` Directives

Lines in `help_text(:)` starting with `.help` configure TUI widgets
and `bashc(1)` completions while remaining hidden from `--help` output:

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

### Navigation & Pager Actions
* **`Tab` / `Shift+Tab`**: Cycle focus across the `Arguments` list, active input widgets, `Help` pane, and action buttons.
* **`Up` / `Down` / `j` / `k` / `e` / `y` / `Ctrl+E` / `Ctrl+Y`**: Move selection in `Arguments` or scroll 1 line in `Help`.
* **`PgUp` / `PgDn` / `b` / `f` / `Ctrl+B` / `Ctrl+F`**: Scroll 1 page up/down in `Arguments` or `Help`.
* **`d` / `u` / `Ctrl+D` / `Ctrl+U`**: Scroll half-page down/up in `Arguments` or `Help`.
* **`g` / `Home`, `G` / `End`**: Jump to top/first or bottom/last item.
* **`/` or `?`**: Incremental forward or backward search (`n` = next match, `N` = previous match, `Esc` = cancel).
* **`Enter` / `Right` Arrow**: Jump from `Arguments` into the selected field's input widget (or toggle checkboxes/dropdowns).
* **`Left` Arrow**: Return from a non-text widget back to the `Arguments` list.
* **`Shift+Left` / `Shift+Right`**: Pan the Row 1 command preview horizontally.
* **`[ Pad ]` / `Ctrl+K`**: Open the specialized modal picker (`M_numpad`, `M_filepicker`, `M_datepicker`, or `M_keyboard`).
* **`[ Run ]`**: Apply edited values and continue running the program.
* **`[ Stop ]` / `Esc` / `Ctrl+Q`**: Abort the program without running.
* **`[ Help ]` / `[ Prev ]` / `[ Next ]`**: Toggle or page through the Help manual.
* **`[ More ]` -> `[ Color ]` / `Ctrl+L`**: Toggle between color and monochrome (`NO_COLOR`) rendering.
* **`[ More ]` -> `[ Shell ]`**: Run an interactive shell command or subshell and return to the TUI.
* **`[ More ]` -> `[ Capture ]` / `Ctrl+S`**: Save a numbered ANSI screenshot (`tui_capture_001.ansi`).
* **`[ More ]` -> `[ Style ]` / `Ctrl+T`**: Toggle live between `split` and `boxed` TUI layouts.
* **`[ More ]` -> `[ Theme ]`**: Cycle live through the built-in color themes (`dark` -> `mc` -> `light` -> `terminal`).

### Environment Variables
* **`CLI_TUI_STYLE`**: Startup interface style: `split` (default), `boxed`, or `line`.
* **`NO_COLOR`** or **`M_BOXES_MONO`**: When set (non-empty), starts in monochrome mode using bold and inverse attributes only.
* **`M_BOXES_THEME`**: Select a built-in color theme (`dark`, `mc`, `light`, or `terminal`) or supply custom 256-color namelist overrides (e.g., `M_BOXES_THEME='canvas_bg=234 panel_bg=236 focus_fg=220'`).
The keywords available are:
**name, canvas_bg, panel_bg, bar_bg, bar_fg, text_fg, value_fg, focus_fg, ok_fg, warn_fg**.

## Examples

```bash
fpm run --example demo_tui -- -?
fpm run --example demo_subcommands -- build -?
fpm run -- getargs --demo
```
## Fully utilizing the CLI/TUI ecosystem

M_tui has two dependencies: M_boxes and M_CLI2. Cloning all three and
installing the commands available in each lets you utilize the full
potential of the combined packages.

The example script *`full_stack_demo.sh`* is a complete, runnable showcase
script illustrating this you can run once you install M_CLI2, M_boxes,
and M_tui.

```bash
# install bashc(1) for generating bash auto-completion files
git clone https://github.com/urbanjost/M_CLI2
cd M_CLI2;fpm install

# install the TUI panel commands for use in shell scripts
git clone https://github.com/urbanjost/M_boxes
cd M_CLI2;fpm install

# install getargs(1)
git clone https://github.com/urbanjost/M_tui
cd M_CLI2;fpm install
```

It demonstrates the unique strength of the combined ecosystem: *a single
command specification* drives CLI parsing, `--help`, a full-screen
TUI form (`getargs`), automatic Bash tab-completion (`bashc`), and
interactive shell widgets (`tui_choose`, `tui_confirm`, `tui_log`) —-
with zero external dependencies.

This shows every TUI building block in context: Users can immediately
see how `getargs` handles structured parameters while `tui_choose`,
tui_confirm`, and `tui_log` handle dynamic runtime lists, multi- line
confirmation gates, and searchable output reports.

### Acknowledgments
* John S. Urban
* *Google Gemini*
