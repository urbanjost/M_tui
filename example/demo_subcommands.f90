
!> A multi-subcommand example (|build|, |run|, |clean|) modeled directly after |fpm|'s |
!  get_subcommand()| + |set_args()| architecture, demonstrating how
!  |spec%cmd| (verb first on Row 1) and |unnamed(2:)| positional arguments work seamlessly with subcommands.

program demo_subcommands
   use, intrinsic :: iso_fortran_env, only : output_unit, error_unit
   use M_CLI2, only : set_args, set_menu, get_subcommand, &
      sget, lget, iget, unnamed, remaining
   use M_tui,  only : cli2_tui_menu
   implicit none

   character(len=:), allocatable :: verb
   character(len=80), allocatable :: help_build(:), help_run(:), help_clean(:)
   integer :: i

   help_build = [character(len=80) :: &
      'NAME', &
      '   demo_subcommands build - Compile project targets', &
      '', &
      'SYNOPSIS', &
      '   demo_subcommands build [--compiler NAME] [--profile PROF] [--tests] [TARGETS...]', &
      '', &
      '.help arg="compiler" label="Fortran Compiler" order=10 &', &
      '  choices="gfortran,ifx,flang,nvfortran" &', &
      '  description="Compiler executable used to build targets"', &
      '   --compiler NAME   Fortran compiler (default: gfortran)', &
      '', &
      '.help arg="profile"  label="Build Profile" order=20 &', &
      '  choices="debug,release" &', &
      '  description="Optimization and runtime-check preset"', &
      '   --profile PROF    Build profile: debug or release', &
      '', &
      '.help arg="jobs"     label="Parallel Jobs" order=30 &', &
      '  description="Number of concurrent compilation workers"', &
      '   --jobs N          Number of parallel jobs (default: 4)', &
      '', &
      '.help arg="tests"    label="Include Test Targets" order=40 &', &
      '  description="Also compile test executables in test/"', &
      '   --tests           Build all test targets', &
      '', &
      '.help arg="unnamed"  label="Target Names" order=50 &', &
      '  description="Optional specific targets to build"', &
      '   TARGETS...        Optional target names' &
      ]

   help_run = [character(len=80) :: &
      'NAME', &
      '   demo_subcommands run - Execute built applications', &
      '', &
      'SYNOPSIS', &
      '   demo_subcommands run [--profile PROF] [--example] [--all] [APPS...] [-- ARGS]', &
      '', &
      '.help arg="profile"  label="Build Profile" order=10 &', &
      '  choices="debug,release" &', &
      '  description="Profile to build and execute"', &
      '   --profile PROF    Build profile: debug or release', &
      '', &
      '.help arg="example"  label="Run Examples" order=20 &', &
      '  description="Run programs from example/ instead of app/"', &
      '   --example         Run example programs', &
      '', &
      '.help arg="all"      label="Run All Targets" order=30 &', &
      '  description="Execute every matching application or example"', &
      '   --all             Run all targets', &
      '', &
      '.help arg="unnamed"  label="Application Names" order=40 &', &
      '  description="Names of executables to run"', &
      '   APPS...           Executable target names' &
      ]

   help_clean = [character(len=80) :: &
      'NAME', &
      '   demo_subcommands clean - Remove build artifacts', &
      '', &
      'SYNOPSIS', &
      '   demo_subcommands clean [--all] [--skip]', &
      '', &
      '.help arg="all"      label="Clean Dependencies Too" order=10 &', &
      '  description="Delete build/ including cached dependencies"', &
      '   --all             Remove entire build directory', &
      '', &
      '.help arg="skip"     label="Skip Prompt (Keep Deps)" order=20 &', &
      '  description="Delete build artifacts without prompting"', &
      '   --skip            Delete build without prompting' &
      ]

   ! Register TUI menu handler before parsing subcommand and options
   call set_menu(cli2_tui_menu)
   verb = get_subcommand()

   select case (trim(verb))
    case ('build')
      call set_args('--compiler "gfortran" --profile "debug" --jobs 4 --tests F', help_build)
      write(output_unit, '(A, A)')  'Subcommand : ', trim(verb)
      write(output_unit, '(A, A)')  '  compiler : ', trim(sget('compiler'))
      write(output_unit, '(A, A)')  '  profile  : ', trim(sget('profile'))
      write(output_unit, '(A, I0)') '  jobs     : ', iget('jobs')
      write(output_unit, '(A, L1)') '  tests    : ', lget('tests')
      do i = 2, size(unnamed)
         write(output_unit, '(A, I0, A, A)') '  target(', i-1, '): ', trim(unnamed(i))
      end do

    case ('run')
      call set_args('--profile "debug" --example F --all F --', help_run)
      write(output_unit, '(A, A)')  'Subcommand : ', trim(verb)
      write(output_unit, '(A, A)')  '  profile  : ', trim(sget('profile'))
      write(output_unit, '(A, L1)') '  example  : ', lget('example')
      write(output_unit, '(A, L1)') '  all      : ', lget('all')
      do i = 2, size(unnamed)
         write(output_unit, '(A, I0, A, A)') '  app(', i-1, ')   : ', trim(unnamed(i))
      end do
      if (allocated(remaining)) then
         if (len_trim(remaining) > 0) then
            write(output_unit, '(A, A)') '  app args : ', trim(remaining)
         end if
      end if

    case ('clean')
      call set_args('--all F --skip F', help_clean)
      write(output_unit, '(A, A)')  'Subcommand : ', trim(verb)
      write(output_unit, '(A, L1)') '  all      : ', lget('all')
      write(output_unit, '(A, L1)') '  skip     : ', lget('skip')

    case default
      write(error_unit, '(A)') 'Usage: demo_subcommands <build|run|clean> [OPTIONS] [-?]'
      write(error_unit, '(A)') 'Try:   fpm run --example demo_subcommands -- build -?'
   end select

end program demo_subcommands
