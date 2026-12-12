program demo_tui
   use M_CLI2, only : set_args, set_menu, iget, rget, sget, lget
   use M_tui,  only : cli2_tui_menu
   implicit none

   character(len=80), parameter :: help_text(*) = [ &
      '.help infile order=1 description="Input mesh deck"                      ', &
      'Path to the input mesh file to read before starting the solver.         ', &
      '                                                                        ', &
      '.help iter order=2 description="Max solver iterations"                  ', &
      'Maximum number of iterations before stopping.                           ', &
      '                                                                        ', &
      '.help scheme order=3 choices="Upwind,Central,QUICK" description="Scheme"', &
      'Spatial discretization scheme for convective fluxes.                    ', &
      '                                                                        ', &
      '.help token order=4 secret=T description="Cluster API token"            ', &
      'Authentication token for remote job submission (masked in TUI).         ', &
      '                                                                        ', &
      '.help verbose order=5 description="Enable verbose logging"              ', &
      'Print per-iteration residuals to stdout.                                '  &
   ]

   call set_menu(cli2_tui_menu)
   call set_args('--infile "airfoil.msh" --iter 500 --scheme "Upwind" --token "s3cr3t"', &
                 help_text=help_text)

   print *, 'Infile :', trim(sget('infile'))
   print *, 'Iter   :', iget('iter')
   print *, 'Scheme :', trim(sget('scheme'))
   print *, 'Verbose:', lget('verbose')
end program demo_tui
