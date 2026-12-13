## NAME
**cli2_tui_menu**(3m_tui) - [M_tui] interactive TUI menu callback for `M_CLI2`

## SYNOPSIS
```fortran
subroutine cli2_tui_menu(spec)
   use M_CLI2, only : cli_spec_t
   type(cli_spec_t), intent(inout) :: spec
end subroutine cli2_tui_menu
```

## DESCRIPTION
**cli2_tui_menu**(3m_tui) implements the `M_CLI2` `menu_interface`
  contract (`type(cli_spec_t)`). When registered via `call
  set_menu(cli2_tui_menu)` prior to `set_args(3m_cli2)`, invoking the
  program with `-?` or `--post` opens an interactive full-screen terminal
  interface built with `M_boxes`.


### `cli_spec_t` & `cli_arg_t` Contract (`M_CLI2`)
    `M_CLI2` packs user-visible options (excluding built-in `--help`,
    `--version`, `--usage`, and `--post`) into `type(cli_spec_t)`:

* `spec%cmd`: Invoked command basename (plus active subcommand verb if
  `get_subcommand()` was called).

* `spec%args(:)`: Array of `type(cli_arg_t)` containing `name`, `short`,
  `val`, `kind` (`'L'`, `'I'`, `'R'`, `'D'`, `'S'`), and `is_array`.

* `spec%unnamed(:)`: Positional command-line arguments. When `spec%cmd`
   includes a subcommand verb matching `spec%unnamed(1)`, `cli2_tui_menu`
   edits `spec%unnamed(2:)` and automatically preserves the verb in
   `spec%unnamed(1)` upon exit.

* `spec%help(:)`: Help text array passed to `set_args()`. Lines beginning
   with `.help` are parsed as Fortran namelist metadata (`&help_nml ... /`)
   and omitted from standard `--help` output.

## SEE ALSO

**set_args**(3m_cli2), **set_menu**(3m_cli2), **get_subcommand**(3m_cli2),
**M_boxes**(3m_boxes)
