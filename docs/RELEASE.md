Announcing M_tui: An Interactive Terminal UI for M_CLI2

**M_tui** is now available on GitHub:[https://github.com/urbanjost/M_tui](https://github.com/urbanjost/M_tui)

If you already use [M_CLI2](https://www.google.com/urbanjost/M_CLI2)
to parse command-line arguments in your Fortran programs, adding __two
lines__ to your program gives your users an interactive, keyboard and
mouse-driven Terminal User Interface (TUI) whenever they pass **-?**
or **--post** on the command line.

### Why M_tui?

Complex CLI tools (like **fpm**, build scripts, or scientific simulation
drivers) often accumulate dozens of flags, subcommands, and choices.

Remembering exact flag names or quoting rules shouldn't require
constantly re-reading **--help** output. 

With **M_tui**, users can pass **-?** to inspect options, read contextual
help, toggle checkboxes, pick from dropdown lists, enter positional
arguments, watch the composed command line update live at the top of the
screen, and launch the program with a "[ Run ]" button. 

### Minimal Integration (2 Lines)

No changes are needed to your existing **iget**, **rget**, **sget**,
**lget**, or **unnamed** calls: 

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
In just that small program the command line options and default values were
specified, a TUI interface was defined, and the resulting option selections
were converted to intrinsic types and printed.

Remember if running the demo programs that in **fpm** command line options
passed to the program are superceded by "--" at the end of the **fpm** options.
Running an example as follows with **-?** in fpm opens the TUI: 
```bash
fpm run --example '*' -- -?

### Optional `.help` Metadata Directives

You can optionally enrich your existing **M_CLI2** __help_text__ array
with ".help" namelist directives (**label**, **description**, **choices**,
**order**, **secret**, **readonly**, **hide**) to customize how fields
render in the TUI -- while keeping standard **--help** output clean:

```fortran
help_text = [character(len=80) :: &
   '.help arg="mode" label="Execution Mode" order=10 &   ', &
   '  choices="fast,balanced,accurate" &                 ', &
   '  description="Solver precision and speed trade-off" ', &
   '   --mode MODE    Selects fast, balanced, or accurate'  &
]
```

### Key Features & Controls

  * *Full Keyboard & Mouse Support*: 
     + Navigate with **Tab** / **Shift-Tab**, **Up** / **Down** arrows,
     + **PgUp** / **PgDn**, or the mouse wheel;i
     + click widgets and buttons directly.
  * *Subcommand Aware*: 
     + Works seamlessly with **M_CLI2**'s 
       **get_subcommand()** (tested against **fpm**'s **build**, **run**, **test**,
       **new**, and other subcommands).
  * *Terminal-Theme Friendly*: 
     + Toggle between color and monochrome 
       (button **[ More ]** -> **[ Color ]** or **Ctrl+L**), 
       or set **NO_COLOR=1** / **M_BOXES_MONO=1**.

  * *Built-In Utilities*: 
     + Toggle or page through the command manual ** Help**
     + drop into a subshell (button **[More]** -> **[Shell]**)
     + save ANSI screen captures (button **[More]** -> **[Capture]** or **Ctrl+S**). 

### Try the Demos
```bash
    git clone https://github.com/urbanjost/M_tui
    cd M_tui
    fpm run --example demo_tui -- -?
    fpm run --example demo_subcommands -- build -?
```

### Looking for Feedback on Ergonomics & Layout

Because **M_CLI2** separates the `set_menu(proc)` interface cleanly from
the TUI implementation, it is easy to evolve the layout—or even offer
separate style modules—based on real-world usage. I would especially
welcome feedback on: 

 1. *Density vs. Clarity*: Do you prefer the current boxed widget
    layout, or would a compact single-line-per-argument style be better
    for tools with many flags? 

 2. *Inline Descriptions*: Should one-line descriptions be toggleable
    on/off per field, or does the active description bar below the form
    work well? 

 3. *Color & Contrast*: How does the default palette look on your
    terminal background (light, dark, or custom themes), and is the 
    **[ Color ]** / **NO_COLOR** monochrome mode sufficient? 

 4. *Navigation & Ergonomics*: Did keybindings (**Tab**, **Up**/**Down**, **
    Enter**/**Space**, **Esc**) and mouse interactions behave intuitively on
    your OS and terminal emulator (Linux, macOS, Windows Terminal,
    Cygwin/MSYS2)? 

Thanks in advance for trying it out and sharing any impressions or
rough edges!

### PS:

For the few of us that might remember when Fortran was King -- Yes, this
is reminiscent of CDC NOS CCL/TDU interfaces as (poorly?) remembered
and contextualized for todays' GNU/Linux environment!
