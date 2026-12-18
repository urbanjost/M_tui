module M_TUI2
   use M_CLI2, only : set_args_cli2=>set_args, set_mode, set_menu
   use M_CLI2, only : unnamed, args, remaining
   use M_CLI2, only : get_subcommand, get_args, get_args_fixed_size, get_args_fixed_length
   use M_CLI2, only : specified
   use M_CLI2, only : print_dictionary
   use M_CLI2, only : dget, iget, lget, rget, sget, cget
   use M_CLI2, only : dgets, igets, lgets, rgets, sgets, cgets
   use M_tui,  only : cli2_tui_menu
   interface set_args
      module procedure :: set_args_tui
   end interface set_args

contains
   !> make it so using M_TUI2 is a drop-in replacement for using M_CLI2 except you get the TUI interface
   subroutine set_args_tui(prototype,help_text,version_text,cmd,prefix,ierr,errmsg)
   character(len=*),intent(in)                       :: prototype
   character(len=*),intent(in),optional              :: help_text(:)
   character(len=*),intent(in),optional              :: version_text(:)
   character(len=*),intent(in),optional              :: cmd
   character(len=*),intent(in),optional              :: prefix
   integer,intent(out),optional                      :: ierr
   character(len=:),intent(out),allocatable,optional :: errmsg

   ! Register the M_tui menu handler before calling set_args()
   call set_menu(cli2_tui_menu)
   call set_args_cli2(prototype,help_text,version_text,cmd,prefix,ierr,errmsg)

end subroutine set_args_tui

end module M_TUI2
