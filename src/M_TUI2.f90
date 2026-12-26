module M_TUI2
   use M_CLI2,      only : set_args_cli2=>set_args, set_mode, set_menu, cli_spec_t
   use M_CLI2,      only : unnamed, args, remaining
   use M_CLI2,      only : get_subcommand, get_args, get_args_fixed_size, get_args_fixed_length
   use M_CLI2,      only : specified
   use M_CLI2,      only : print_dictionary
   use M_CLI2,      only : dget, iget, lget, rget, sget, cget
   use M_CLI2,      only : dgets, igets, lgets, rgets, sgets, cgets
   use M_CLI2,      only : CLI_RESPONSE_FILE, CLI_AUTO_RESPONSE_FILE, CLI_AUTO_QUIET
   use M_tui,       only : cli2_tui_menu, switch_style_requested
   use M_tui_boxed, only : cli2_tui_boxed_menu
   implicit none

   integer, save, private :: current_style = 1 ! 1 = split (M_tui), 2 = boxed (M_tui_boxed)

   interface set_args
      module procedure :: set_args_tui
   end interface set_args

contains

   subroutine set_args_tui(prototype,help_text,version_text,cmd,prefix,ierr,errmsg)
      character(len=*),intent(in)                       :: prototype
      character(len=*),intent(in),optional              :: help_text(:)
      character(len=*),intent(in),optional              :: version_text(:)
      character(len=*),intent(in),optional              :: cmd
      character(len=*),intent(in),optional              :: prefix
      integer,intent(out),optional                      :: ierr
      character(len=:),intent(out),allocatable,optional :: errmsg
      character(len=:),allocatable                      :: style

      style=get_env('CLI_TUI_STYLE')
      select case (trim(adjustl(style)))
       case ('line', 'LINE')
         ! Keep M_CLI2's built-in line-mode menu
       case ('boxed', 'BOXED')
         current_style = 2
         call set_menu(cli2_style_dispatcher)
       case default
         current_style = 1
         call set_menu(cli2_style_dispatcher)
      end select
      call set_args_cli2(prototype,help_text,version_text,cmd,prefix,ierr,errmsg)
   end subroutine set_args_tui

   subroutine cli2_style_dispatcher(spec)
      type(cli_spec_t), intent(inout) :: spec
      do
         switch_style_requested = .false.
         if (current_style == 2) then
            call cli2_tui_boxed_menu(spec)
         else
            call cli2_tui_menu(spec)
         end if
         if (.not. switch_style_requested) exit
         current_style = merge(1, 2, current_style == 2)
      end do
   end subroutine cli2_style_dispatcher

   function get_env(NAME,DEFAULT) result(VALUE)
      character(len=*),intent(in)          :: NAME
      character(len=*),intent(in),optional :: DEFAULT
      character(len=:),allocatable         :: VALUE
      integer                              :: howbig
      integer                              :: stat
      integer                              :: length
      ! get length required to hold value
      length=0
      if(NAME /= '')then
         call get_environment_variable(NAME, length=howbig,status=stat,trim_name=.true.)
         select case (stat)
          case (1)
            !x!print *, NAME, " is not defined in the environment. Strange..."
            VALUE=''
          case (2)
            !x!print *, "This processor doesn't support environment variables. Boooh!"
            VALUE=''
          case default
            ! make string to hold value of sufficient size
            if(allocated(value))deallocate(value)
            allocate(character(len=max(howbig,1)) :: VALUE)
            ! get value
            call get_environment_variable(NAME,VALUE,status=stat,trim_name=.true.)
            if(stat /= 0)VALUE=''
         end select
      else
         VALUE=''
      endif
      if(VALUE == ''.and.present(DEFAULT))VALUE=DEFAULT
   end function get_env

end module M_TUI2
