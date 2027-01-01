!> If used in a pipe or with a heredoc perform command line parsing and
!  generate corresponding TUI
!
!  If used with stdin optionally provide demo (--demo) or command help
!  text (--help)
!
program getargs
   use, intrinsic :: iso_fortran_env, only : stdin => input_unit, stdout => output_unit, stderr => error_unit
   use M_TUI2, only : set_args, set_menu, lget, sget, unnamed     ! use M_TUI2 set_args for the real prototype
   use M_tui,  only : cli2_tui_export_shell, stdin_is_tty
   implicit none

   character(len=:), allocatable :: command_prototype
   character(len=:), allocatable :: help_text(:)
   character(len=32)             :: env_fmt
   character(len=:), allocatable :: out_fmt
   integer                       :: i
   integer                       :: ier
!===============================================================================
   call get_environment_variable('GETARGS_FORMAT', env_fmt)
   out_fmt = trim(adjustl(env_fmt))
   if (len(out_fmt) == 0) out_fmt = 'bash'
!===============================================================================
   ! If stdin is an interactive terminal (no heredoc or pipe) check for --help, --demo, --raw, ...
   if (stdin_is_tty() /= 0) then
      call set_getargs_own_help(help_text)
      call set_args('--demo F --raw F --format:f "bash" ', help_text)
      if (len_trim(sget('format')) > 0) out_fmt = trim(adjustl(sget('format')))
      call load_demo_spec(command_prototype, help_text)
      if(lget('raw'))then
         call set_args(command_prototype, help_text=help_text, cmd='--help --verbose')
         stop 2
      elseif(lget('demo'))then
         call set_args(command_prototype, help_text=help_text, cmd='-?')
         call cli2_tui_export_shell(command_prototype, help_text, unit_num=stdout, format=out_fmt)
         stop 2
      endif
   end if
!===============================================================================
   !call set_menu(cli2_null_menu)
!===============================================================================
! run based on user definition of a command supplemented by optional help
   ier = getline(command_prototype, lun=stdin)
   if (ier /= 0 .or. len_trim(command_prototype) == 0) then
      write(stderr,'(a)')'<ERROR>*getargs* error reading command prototype'
      stop 2
   end if

   call read_help_lines(stdin, help_text)

   call set_args(command_prototype, help_text=help_text)

   call cli2_tui_export_shell(command_prototype, help_text, unit_num=stdout, format=out_fmt)
!===============================================================================

contains

   !> null procedure to make -? into a temporary noop
   subroutine cli2_null_menu(spec)
      use M_CLI2, only : cli_spec_t
      type(cli_spec_t), intent(inout) :: spec
   end subroutine cli2_null_menu

   function remaining_cli_args(start_idx) result(cmd_str)
      integer, intent(in)           :: start_idx
      character(len=:), allocatable :: cmd_str
      character(len=1024)           :: tok
      integer                       :: i, n
      cmd_str = ''
      n = command_argument_count()
      do i = start_idx, n
         call get_command_argument(i, tok)
         if (len(cmd_str) > 0) cmd_str = cmd_str // ' '
         if (index(trim(tok), ' ') > 0) then
            cmd_str = cmd_str // '"' // trim(tok) // '"'
         else
            cmd_str = cmd_str // trim(tok)
         end if
      end do
   end function remaining_cli_args

   subroutine load_demo_spec(proto, htxt)
      character(len=:), allocatable, intent(out) :: proto
      character(len=:), allocatable, intent(out) :: htxt(:)

      proto = &
         ' --verbose:v F '                     // &
         ' --count:n 10 '                      // &
         ' --coords:p 1.5,2.5,3.5 '            // &
         ' --mode:m "balanced" '               // &
         ' --title:t "Analysis Run" '          // &
         ' --token " " '                       // &
         ' --build_tag "v1.0-release" '        // &
         ' --infile:i "*.f90" '                // &
         ' --outdir:o "." '                    // &
         ' --start_date "2026-12-16" '         // &
         ' --timestamp "2026-12-16T12:00:00" ' // &
         ' --internal 0'

      htxt = [character(len=96) :: &
         !12345678901234567890123456789012345678901234567890123456789012345678901234567890
         'NAME                                                                            ', &
         '   getargs --demo - Interactive widget showcase for every supported type        ', &
         '                                                                                ', &
         'DESCRIPTION                                                                     ', &
         '   Select any field and click [ Pad ] (or press Ctrl+K) to launch its           ', &
         '   specialized modal picker (Calculator, File/Dir Browser, Calendar,            ', &
         '   or Keyboard).                                                                ', &
         '                                                                                ', &
         '.help arg="verbose"   label="Verbose Logging (Boolean)" order=10 &              ', &
         '  description="Toggle T/F with Space, Enter, or mouse click"                    ', &
         '   -v, --verbose       Enable verbose diagnostic output.                        ', &
         '                                                                                ', &
         '.help arg="count"     label="Sample Count (Scalar Number)" order=20 &           ', &
         '  description="Press [ Pad ] to open the scientific calculator"                 ', &
         '   -n, --count N       Number of samples to process (default: 10).              ', &
         '                                                                                ', &
         '.help arg="coords"    label="3D Coordinates (Numeric Array)" order=30 &         ', &
         '  description="Comma-separated numbers; [ Pad ] opens keyboard editor"          ', &
         '   -p, --coords X,Y,Z  Spatial coordinates (default: 1.5,2.5,3.5).              ', &
         '                                                                                ', &
         '.help arg="mode"      label="Solver Mode (Dropdown Choices)" order=40 &         ', &
         '  choices="fast,balanced,accurate" &                                            ', &
         '  description="Press Enter/Space or click to open dropdown list"                ', &
         '   -m, --mode MODE     Selects fast, balanced, or accurate.                     ', &
         '                                                                                ', &
         '.help arg="title"     label="Report Title (String)" order=50 &                  ', &
         '  description="Double-quoted string; [ Pad ] opens full virtual keyboard"       ', &
         '   -t, --title STR     Banner title for the output report.                      ', &
         '                                                                                ', &
         '.help arg="infile"    label="Input File (type=file)" type="file" order=60 &     ', &
         '  description="Press [ Pad ] to launch interactive file browser"                ', &
         '   -i, --infile FILE   Input source file path.                                  ', &
         '                                                                                ', &
         '.help arg="outdir"    label="Output Directory (type=dir)" type="dir" order=70 & ', &
         '  description="Press [ Pad ] to launch directory-only browser"                  ', &
         '   -o, --outdir DIR    Destination output directory.                            ', &
         '                                                                                ', &
         '.help arg="start_date" label="Start Date (type=date)" type="date" order=80 &    ', &
         '  description="Press [ Pad ] to open YYYY-MM-DD calendar picker"                ', &
         '   --start_date DATE   Start date in ISO YYYY-MM-DD format.                     ', &
         '                                                                                ', &
         '.help arg="timestamp" label="Timestamp (type=datetime)" type="datetime" &       ', &
         '  order=90 &                                                                    ', &
         '  description="Press [ Pad ] to open YYYY-MM-DDTHH:MM:SS date-time picker"      ', &
         '   --timestamp TS      Timestamp in ISO YYYY-MM-DDTHH:MM:SS format.             ', &
         '                                                                                ', &
         '.help arg="token"     label="API Secret (secret=T)" secret=T order=100 &        ', &
         '  description="Masked input field; excluded from top command preview"           ', &
         '   --token SECRET      Optional authentication token.                           ', &
         '                                                                                ', &
         '.help arg="build_tag" label="Build Tag (readonly=T)" readonly=T order=110 &     ', &
         '  description="Locked informational field (cannot be edited)"                   ', &
         '   --build_tag TAG     Read-only build identifier.                              ', &
         '                                                                                ', &
         '.help arg="internal"  hide=T                                                    ', &
         '                                                                                ', &
         '.help arg="unnamed"   label="Extra Files (unnamed)" type="file" order=120 &     ', &
         '  description="Positional arguments collected into bash unnamed=(...) array"    ', &
         '   FILES...            Optional positional file arguments.                      ', &
         '                                                                                ', &
         '']
   end subroutine load_demo_spec

   subroutine set_getargs_own_help(help_text)
      character(len=:),intent(out),allocatable :: help_text(:)
      character(len=80), parameter             :: doc(*) = [character(len=80) :: &
         !12345678901234567890123456789012345678901234567890123456789012345678901234567890
         'NAME                                                                            ', &
         '   getargs(1) - [M_tui]Command-line parser and interactive TUI for shell scripts', &
         '                                                                                ', &
         'SYNOPSIS                                                                        ', &
         '   _opts=$(getargs "$@" <<\EOF                                                  ', &
         '   PROTOTYPE_LINE                                                               ', &
         '   [.help DIRECTIVES AND HELP TEXT...]                                          ', &
         '   EOF                                                                          ', &
         '   )                                                                            ', &
         '                                                                                ', &
         '  or                                                                            ', &
         '                                                                                ', &
         '   # Interactive demo of all widget types                                       ', &
         '   getargs [--demo[--raw] --format FORMAT]                                      ', &
         '                                                                                ', &
         'DESCRIPTION                                                                     ', &
         '   getargs(1) reads a command prototype on line 1 of stdin and optional         ', &
         '   help text / .help metadata directives on subsequent lines, parses "$@",      ', &
         '   opens a terminal UI on /dev/tty if -? or --post is passed, and emits         ', &
         '   injection-safe bash "declare" statements to stdout.                          ', &
         '                                                                                ', &
         'PROTOTYPE LINE RULES (LINE 1 OF STDIN)                                          ', &
         '   Every option must have a default value defining its type:                    ', &
         '   * Boolean:   -l F   or  --verbose:v F        (unquoted T or F)               ', &
         '   * Numeric:   -n 10  or  --tol:t 1.0e-6       (integer or real)               ', &
         '   * Array:     -p 10,20,30  or  --ids []       (comma-separated or [])         ', &
         '   * String:    --title:t "default"  or  -s " " (double-quoted; min 1 char)     ', &
         '                                                                                ', &
         'DOT-HELP (.help) NAMELIST ATTRIBUTES                                            ', &
         '   Lines starting with ".help" configure TUI widgets and are stripped from      ', &
         '   --help output unless accompanied by --verbose. Syntax:                       ', &
         '                                                                                ', &
         '        ․help [arg=]"NAME" key=val ...                                          ', &
         '                                                                                ', &
         '   * label="Text"        Box title shown in the TUI                             ', &
         '   * description="Text"  Status-bar hint shown when field is focused            ', &
         '   * choices="a,b,c"     Renders a dropdown selector instead of text box        ', &
         '   * type="KIND"         Configures [ Pad ] (Ctrl+K) modal picker:              ', &
         '                           "file"     -> File browser with glob filter          ', &
         '                           "dir"      -> Directory browser                      ', &
         '                           "date"     -> Calendar picker (YYYY-MM-DD)           ', &
         '                           "datetime" -> Calendar + clock picker                ', &
         '   * order=N             Display sort order (default: prototype order)          ', &
         '   * secret=T            Masks input with "*" and hides from command bar        ', &
         '   * readonly=T          Displays locked field (non-editable)                   ', &
         '   * hide=T              Omits internal option from TUI and shell export        ', &
         '   * arg="unnamed"       Customizes positional arguments (unnamed array)        ', &
         '                                                                                ', &
         '   If type="file"|"dir" any non-blank initial value in the prototype will be    ', &
         '   treated as a prefix or a simple globbing pattern (using "*" to represent any ', &
         '   string and "?" to represent any character). So "*.?90" would mean any file   ', &
         '   having a three-character suffix ending in "90", for example.                 ', &
         '                                                                                ', &
         'BUILTIN OPTIONS (AUTOMATICALLY AVAILABLE TO CALLERS)                            ', &
         '   -?, --post      Open interactive TUI form on /dev/tty                        ', &
         '   -h, --help      Display help text (exit status 2)                            ', &
         '   -v, --version   Display version info (exit status 2)                         ', &
         '   -u, --usage     Display parsed option table (exit status 2)                  ', &
         '                                                                                ', &
         'BASH USAGE TEMPLATE                                                             ', &
         '   #!/bin/bash                                                                  ', &
         '   _opts=$(getargs "$@" <<\EOF                                                  ', &
         '   -l F --title:t "My Report" -p 10,20,30 --infile:i "*.txt" --date "2026-12-16"', &
         '   ․help                                                                        ', &
         '   NAME                                                                         ', &
         '      myscript - Example script using getargs                                   ', &
         '   ․help arg="l"      label="Enable Feature" description="Toggle feature on/off"', &
         '   ․help arg="title"  label="Report Title"   description="Header text"          ', &
         '   ․help arg="p"      label="Coordinates"    description="X,Y,Z point"          ', &
         '   ․help arg="infile" label="Input File" type="file"                            ', &
         '   ․help arg="date" label="Run Date" type="date"                                ', &
         ' EOF                                                                            ', &
         ' )                                                                              ', &
         ' _rc=$?                                                                         ', &
         ' if (( _rc != 0 )); then                                                        ', &
         ' [[ -n "$_opts" ]] && printf ''%s\n'' "$_opts"                                  ', &
         ' exit $(( _rc == 2 ? 0 : _rc ))                                                 ', &
         ' fi                                                                             ', &
         ' eval "$_opts"                                                                  ', &
         ' unset _opts _rc                                                                ', &
         '                                                                                ', &
         ' echo "l=$l title=$title p=(${p[*]}) infile=$infile date=$date"                 ', &
         ' echo "positional=(${unnamed[*]})"                                              ', &
         'PYTHON USAGE TEMPLATE                                                           ', &
         '                                                                                ', &
         'ENVIRONMENT VARIABLES                                                           ', &
         '                                                                                ', &
         '                                                                                ', &
         '                                                                                ', &
         'ADDITIONAL INFORMATION                                                          ', &
         '                                                                                ', &
         ' getargs(1) is normally run without options reading from a "here" document.     ', &
         ' These following special options provide usage information and an extensive     ', &
         ' input file sample that demonstrates nearly all getargs(1) features:            ', &
         '                                                                                ', &
         '     getargs --help  # displays usage information for the getargs(1) command    ', &
         '     getargs --demo  # runs a demonstration input file                          ', &
         '     getargs --demo --raw  # shows you the input used by --demo                 ', &
         '     getargs --demo --format json # runs a demonstration outputting JSON        ', &
         '                                                                                ', &
         '                                                                                ', &
         '']
      help_text=doc
   end subroutine set_getargs_own_help

   subroutine read_help_lines(lun, lines)
      integer, intent(in)                        :: lun
      character(len=:), allocatable, intent(out) :: lines(:)
      character(len=:), allocatable              :: line, tmp(:)
      integer                                    :: n, cap, max_w, ios
      cap = 32
      n = 0
      max_w = 1
      allocate(character(len=max_w) :: lines(cap))
      do
         ios = getline(line, lun=lun)
         if (ios /= 0 .and. len(line) == 0) exit
         n = n + 1
         if (len(line) > max_w .or. n > cap) then
            if (n > cap) cap = cap * 2
            max_w = max(max_w, len(line))
            allocate(character(len=max_w) :: tmp(cap))
            tmp(1:n-1) = lines(1:n-1)
            call move_alloc(tmp, lines)
         end if
         lines(n) = line
         if (ios /= 0) exit
      end do
      if (n == 0) then
         deallocate(lines)
         allocate(character(len=0) :: lines(0))
      else
         lines = lines(1:n)
      end if
   end subroutine read_help_lines

   function getline(line, lun, iostat) result(ier)
      character(len=:), allocatable, intent(out) :: line
      integer, intent(in), optional              :: lun
      integer, intent(out), optional             :: iostat
      integer                                    :: ier, iostat_local, isize, lun_local
      character(len=4096)                        :: message
      integer, parameter                         :: buflen = 1024
      character(len=:), allocatable              :: line_local
      character(len=buflen)                      :: buffer
      line_local = ''
      ier = 0
      iostat_local = huge(0)
      lun_local = merge(lun, stdin, present(lun))
      do
         read(lun_local, pad='yes', iostat=iostat_local, fmt='(a)', advance='no', &
            size=isize, iomsg=message) buffer
         ier = iostat_local
         if (isize > 0) line_local = line_local // buffer(:isize)
         if (is_iostat_eor(iostat_local)) then
            ier = 0
            exit
         else if (is_iostat_end(iostat_local)) then
            if (len(line_local) > 0) ier = 0
            exit
         else if (iostat_local /= 0) then
            exit
         end if
      end do
      line = line_local
      if (present(iostat)) iostat = iostat_local
   end function getline

end program getargs
