!>  A single-command showcase demonstrating
!  all |.help| directives (|label|, |description|, |choices|, |order|,
!  |secret|, |readonly|, |hide|), |unnamed| positional files, and live
!  command composition.

program demo_tui
   use, intrinsic :: iso_fortran_env, only : output_unit
   use M_CLI2, only : set_args, set_menu, iget, rget, sget, lget, unnamed
   use M_tui,  only : cli2_tui_menu
   implicit none

   character(len=80), allocatable :: help_text(:), version_text(:)
   character(len=:),allocatable   :: tmp
   integer                        :: i

   help_text = [character(len=80) :: &
      'NAME'                                                                         , &
      '   demo_tui(1) - Interactive TUI demo for M_CLI2 + M_tui'                     , &
      ''                                                                             , &
      'SYNOPSIS'                                                                     , &
      '   demo_tui [OPTIONS] [FILES...] [--post | -?]'                               , &
      ''                                                                             , &
      'DESCRIPTION'                                                                  , &
      '   Pass -? or --post on the command line to open the interactive'             , &
      '   terminal interface. Use Tab/Shift-Tab or Up/Down arrows to move'           , &
      '   between fields, click [ Help ] to toggle this manual, or click'            , &
      '   [ More ] -> [ Color ] (or Ctrl+L) to toggle monochrome mode.'              , &
      ''                                                                             , &
      '.help arg="title"    label="Report Title" order=10 &'                         , &
      '  description="Banner text printed at the top of the report"'                 , &
      '   --title STR       Banner text printed at the top of the report.'           , &
      ''                                                                             , &
      '.help arg="mode"     label="Execution Mode" order=20 &'                       , &
      '  choices="fast,balanced,accurate" &'                                         , &
      '  description="Solver precision and speed trade-off"'                         , &
      '   --mode MODE       Selects fast, balanced, or accurate (default).'          , &
      ''                                                                             , &
      '.help arg="steps"    label="Iteration Steps" order=30 &'                      , &
      '  description="Maximum number of solver iterations (1..10000)"'               , &
      '   --steps N         Maximum number of solver iterations (default: 250).'     , &
      ''                                                                             , &
      '.help arg="tol"      label="Convergence Tolerance" order=40 &'                , &
      '  description="Residual stopping threshold"'                                  , &
      '   --tol VAL         Residual stopping threshold (default: 1.0e-6).'          , &
      ''                                                                             , &
      '.help arg="plot"     label="Enable Graphical Output" order=50 &'              , &
      '  description="Write summary plots after computation finishes"'               , &
      '   --plot            Enable graphical summary output.'                        , &
      ''                                                                             , &
      '.help arg="token"    label="API Token (Masked)" order=60 secret=T &'          , &
      '  description="Optional authentication secret (masked with *)"'               , &
      '   --token SECRET    Optional authentication secret.'                         , &
      ''                                                                             , &
      '.help arg="build_id" label="Build Profile (Read-Only)" order=70 readonly=T &' , &
      '  description="Compiled configuration tag (locked)"'                          , &
      '   --build_id TAG    Read-only build tag.'                                    , &
      ''                                                                             , &
      '.help arg="internal" hide=T'                                                  , &
      ''                                                                             , &
      '.help arg="unnamed"  label="Input Files" type="file" order=80 &'              , &
      '  description="Positional input file names (space-separated)"'                , &
      '   FILES...          Optional list of input files to process.'                ] 
      

   version_text = [character(len=80) :: &
      'Program:     demo_tui', &
      'Version:     1.0.0', &
      'Description: M_CLI2 + M_tui interactive form showcase' &
      ]

   ! Register the M_tui menu handler before calling set_args()
   call set_menu(cli2_tui_menu)

   call set_args( &
      '--title "Simulation Run" ' // &
      '--mode "balanced" ' // &
      '--steps 250 ' // &
      '--tol 1.0e-6 ' // &
      '--plot F ' // &
      '--token " " ' // &
      '--build_id "release-x86_64" ' // &
      '--internal 0', &
      help_text, version_text)

   write(output_unit, '(A)') '=== Parsed Command-Line Settings ==='
   write(output_unit, '(A, A)')    '  title    : ', trim(sget('title'))
   write(output_unit, '(A, A)')    '  mode     : ', trim(sget('mode'))
   write(output_unit, '(A, I0)')   '  steps    : ', iget('steps')
   write(output_unit, '(A, ES10.3)') '  tol      : ', rget('tol')
   write(output_unit, '(A, L1)')   '  plot     : ', lget('plot')
   write(output_unit, '(A, I0, A)')'  token    : <', len_trim(sget('token')), ' chars>'
   tmp=trim(sget('build_id'))
   write(output_unit, '(A, A)')    '  build_id : ', tmp
   write(output_unit, '(A, I0)')   '  unnamed  : ', size(unnamed)
   do i = 1, size(unnamed)
      write(output_unit, '(A, I0, A, A)') '    file(', i, '): ', trim(unnamed(i))
   end do

end program demo_tui
