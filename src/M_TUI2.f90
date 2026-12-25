module M_TUI2
   use M_CLI2, only : set_args_cli2=>set_args, set_mode, set_menu
   use M_CLI2, only : unnamed, args, remaining
   use M_CLI2, only : get_subcommand, get_args, get_args_fixed_size, get_args_fixed_length
   use M_CLI2, only : specified
   use M_CLI2, only : print_dictionary
   use M_CLI2, only : dget, iget, lget, rget, sget, cget
   use M_CLI2, only : dgets, igets, lgets, rgets, sgets, cgets
   use M_tui,  only : cli2_tui_menu
   implicit none

   interface set_args
      module procedure :: set_args_tui
   end interface set_args

contains
   !> Drop-in replacement for M_CLI2 with interactive TUI (-? / --post).
   !> Set CLI_TUI_STYLE=line for plain line-mode prompt, or default compact TUI.
   subroutine set_args_tui(prototype,help_text,version_text,cmd,prefix,ierr,errmsg)
      character(len=*),intent(in)                       :: prototype
      character(len=*),intent(in),optional              :: help_text(:)
      character(len=*),intent(in),optional              :: version_text(:)
      character(len=*),intent(in),optional              :: cmd
      character(len=*),intent(in),optional              :: prefix
      integer,intent(out),optional                      :: ierr
      character(len=:),intent(out),allocatable,optional :: errmsg
      character(len=32)                                 :: style
      integer                                           :: ios

      call get_environment_variable('CLI_TUI_STYLE', style, status=ios)
      if (ios == 0 .and. (trim(adjustl(style)) == 'line' .or. trim(adjustl(style)) == 'LINE')) then
         ! Keep M_CLI2's built-in line-mode placeholder menu
      else
         call set_menu(cli2_tui_menu)
      end if
      call set_args_cli2(prototype,help_text,version_text,cmd,prefix,ierr,errmsg)
   end subroutine set_args_tui

end module M_TUI2
