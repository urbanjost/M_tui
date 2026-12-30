    subroutine set_help()
   help_list_nodash=[character(len=80) :: &
   'USAGE: fpm [ SUBCOMMAND [SUBCOMMAND_OPTIONS] ]|[--list|--help|--version]', &
   '       where SUBCOMMAND is commonly new|build|run|test                  ', &
   '                                                                        ', &
   ' subcommand may be one of                                               ', &
   '                                                                        ', &
   '  build     Compile the package placing results in the "build" directory', &
   '  help      Display help                                                ', &
   '  list      Display this list of subcommand descriptions                ', &
   '  new       Create a new Fortran package directory with sample files    ', &
   '  run       Run the local package application programs                  ', &
   '  test      Run the test programs                                       ', &
   '  update    Update and manage project dependencies                      ', &
   '  install   Install project                                             ', &
   '  clean     Delete the build                                            ', &
   '  publish   Publish package to the registry                             ', &
   '                                                                        ', &
   ' Enter "fpm --list" for a brief list of subcommand options. Enter       ', &
   ' "fpm --help" or "fpm SUBCOMMAND --help" for detailed descriptions.     ', &
   ' ']
   help_list_dash = [character(len=80) :: &
   '                                                                                ', &
   ' build [--compiler COMPILER_NAME] [--profile PROF] [--features LIST] [--list]   ', &
   '       [--flag FFLAGS] [--tests] [--no-prune] [--dump [FILENAME]]               ', &
   '       [--config-file PATH]                                                     ', &
   ' help [NAME(s)]                                                                 ', &
   ' new NAME [[--lib|--src] [--app] [--test] [--example]]|                         ', &
   '          [--full|--bare][--backfill]                                           ', &
   ' update [NAME(s)] [--fetch-only] [--clean] [--verbose] [--dump [FILENAME]]      ', &
   ' list [--list]                                                                  ', &
   ' run  [[--target] NAME(s) [--example] [--profile PROF] [--features LIST] [--all]', &
   '      [--runner "CMD"] [--compiler COMPILER_NAME] [--list] [-- ARGS]            ', &
   '      [--config-file PATH] [--flag FFLAGS]                                      ', &
   ' test [[--target] NAME(s)] [--profile PROF] [--features LIST] [--flag FFLAGS]   ', &
   '      [--runner "CMD"] [--list] [--compiler COMPILER_NAME] [--config-file PATH] ', &
   '      [-- ARGS]                                                                 ', &
   ' install [--profile PROF] [--flag FFLAGS] [--no-rebuild] [--prefix PATH]        ', &
   '         [--config-file PATH] [--registry-cache] [options]                      ', &
   ' clean [--skip|--all] [--test] [--apps] [--examples] [--config-file PATH]       ', &
   '       [--registry-cache]                                                      ', &
   ' publish [--token TOKEN] [--show-package-version] [--show-upload-data]          ', &
   '         [--dry-run] [--verbose] [--config-file PATH]                           ', &
   ' ']
    help_usage=[character(len=80) :: &
    '' ]
    help_runner=[character(len=80) :: &
   'NAME                                                                            ', &
   '   --runner(1) - a shared option for specifying an application to launch        ', &
   '                 executables.                                                   ', &
   '                                                                                ', &
   'SYNOPSIS                                                                        ', &
   '   fpm run|test --runner CMD ... --runner-args ARGS -- SUFFIX_OPTIONS           ', &
   '                                                                                ', &
   'DESCRIPTION                                                                     ', &
   '   The --runner option allows specifying a program to launch                    ', &
   '   executables selected via the fpm(1) subcommands "run" and "test". This       ', &
   '   gives easy recourse to utilities such as debuggers and other tools           ', &
   '   that wrap other executables.                                                 ', &
   '                                                                                ', &
   '   These external commands are not part of fpm(1) itself as they vary           ', &
   '   from platform to platform or require independent installation.               ', &
   '                                                                                ', &
   'OPTION                                                                          ', &
   '.help arg="runner" label="RUNNER" &                                             ', &
   '                   description="command with which to launch programs"          ', &
   ' --runner ''CMD''  quoted command used to launch the fpm(1) executables.        ', &
   '               Available for both the "run" and "test" subcommands.             ', &
   '               If the keyword is specified without a value the default command  ', &
   '               is "echo".                                                       ', &
   '.help arg="runner-args" label="runner-args" &                                   ', &
   '       description="an alternative way to pass arguments to programs being run  ', &
   ' --runner-args "args"    an additional option to pass command-line arguments    ', &
   '               to the runner command, instead of to the fpm app.                ', &
   '.help arg="unknown" label="" &                                                  ', &
   '                   description="options to pass to programs          "          ', &
   ' -- SUFFIX_OPTIONS  additional options to suffix the command CMD and executable ', &
   '                    file names with. These options are passed as command-line   ', &
   '                    arguments to the app.                                       ', &
   'EXAMPLES                                                                        ', &
   '   Use cases for ''fpm run|test --runner "CMD"'' include employing              ', &
   '   the following common GNU/Linux and Unix commands:                            ', &
   '                                                                                ', &
   ' INTERROGATE                                                                    ', &
   '    + nm - list symbols from object files                                       ', &
   '    + size - list section sizes and total size.                                 ', &
   '    + ldd - print shared object dependencies                                    ', &
   '    + ls - list directory contents                                              ', &
   '    + stat - display file or file system status                                 ', &
   '    + file - determine file type                                                ', &
   ' PERFORMANCE AND DEBUGGING                                                      ', &
   '    + gdb - The GNU Debugger                                                    ', &
   '    + valgrind - a suite of tools for debugging and profiling                   ', &
   '    + time - time a simple command or give resource usage                       ', &
   '    + timeout - run a command with a time limit                                 ', &
   ' COPY                                                                           ', &
   '    + install - copy files and set attributes                                   ', &
   '    + tar - an archiving utility                                                ', &
   ' ALTER                                                                          ', &
   '    + rm - remove files or directories                                          ', &
   '    + chmod - change permissions of a file                                      ', &
   '    + strip - remove unnecessary information from strippable files              ', &
   '                                                                                ', &
   ' For example                                                                    ', &
   '                                                                                ', &
   '  fpm test --runner gdb                                                         ', &
   '  fpm run --runner "tar cvfz $HOME/bundle.tgz"                                  ', &
   '  fpm run --runner "mpiexec" --runner-args "-np 12"                             ', &
   '  fpm run --runner ldd                                                          ', &
   '  fpm run --runner strip                                                        ', &
   '  fpm run --runner ''cp -t /usr/local/bin''                                     ', &
   '                                                                                ', &
   '  # options after executable name can be specified after the -- option          ', &
   '  fpm --runner cp run -- /usr/local/bin/                                        ', &
   '  # generates commands of the form "cp $FILENAME /usr/local/bin/"               ', &
   '                                                                                ', &
   '  # bash(1) alias example:                                                      ', &
   '  alias fpm-install=\                                                           ', &
   '  "fpm run --profile release --runner ''install -vbp -m 0711 -t ~/.local/bin''" ', &
   '  fpm-install                                                           ', &
    '' ]
    help_fpm=[character(len=80) :: &
    'NAME                                                                   ', &
    '   fpm(1) - A Fortran package manager and build system                 ', &
    '                                                                       ', &
    'SYNOPSIS                                                               ', &
    '   fpm SUBCOMMAND [SUBCOMMAND_OPTIONS]                                 ', &
    '                                                                       ', &
    '   fpm --help|--version|--list                                         ', &
    '                                                                       ', &
    'DESCRIPTION                                                            ', &
    '   fpm(1) is a package manager that helps you create Fortran projects  ', &
    '   from source -- it automatically determines dependencies!            ', &
    '                                                                       ', &
    '   Most significantly fpm(1) lets you draw upon other fpm(1) packages  ', &
    '   in distributed git(1) repositories as if the packages were a basic  ', &
    '   part of your default programming environment, as well as letting    ', &
    '   you share your projects with others in a similar manner.            ', &
    '                                                                       ', &
    '   All output goes into the directory "build/" which can generally be  ', &
    '   removed and rebuilt if required. Note that if external packages are ', &
    '   being used you need network connectivity to rebuild from scratch.   ', &
    '                                                                       ', &
    'SUBCOMMANDS                                                            ', &
    '  Valid fpm(1) subcommands are:                                        ', &
    '                                                                       ', &
    '  + build    Compile the packages into the "build/" directory.         ', &
    '  + new      Create a new Fortran package directory with sample files. ', &
    '  + update   Update the project dependencies.                          ', &
    '  + run      Run the local package binaries. Defaults to all binaries  ', &
    '             for that release.                                         ', &
    '  + test     Run the tests.                                            ', &
    '  + help     Alternate to the --help switch for displaying help text.  ', &
    '  + list     Display brief descriptions of all subcommands.            ', &
    '  + install  Install project.                                          ', &
    '  + clean    Delete directories in the "build/" directory, except      ', &
    '             dependencies. Use --test/--apps/--examples for selective. ', &
    '  + publish  Publish package to the registry.                          ', &
    '                                                                       ', &
    '  Their syntax is                                                      ', &
    '                                                                                ', &
    '    build [--profile PROF] [--flag FFLAGS] [--list] [--compiler COMPILER_NAME]  ', &
    '          [--tests] [--no-prune] [--config-file PATH]                           ', &
    '          [--dump [FILENAME]]                                                   ', &
    '    new NAME [[--lib|--src] [--app] [--test] [--example]]|                      ', &
    '             [--full|--bare][--backfill]                                        ', &
    '    update [NAME(s)] [--fetch-only] [--clean] [--config-file PATH] [--dump [FILENAME]]', &
    '    run [[--target] NAME(s)] [--profile PROF] [--flag FFLAGS] [--list] [--all]  ', &
    '        [--example] [--runner "CMD"] [--compiler COMPILER_NAME]                 ', &
    '        [--no-prune] [-- ARGS] [--config-file PATH]                             ', &
    '    test [[--target] NAME(s)] [--profile PROF] [--flag FFLAGS] [--list]         ', &
    '         [--runner "CMD"] [--compiler COMPILER_NAME] [--no-prune] [-- ARGS]     ', &
    '         [--config-file PATH]                                                   ', &
    '    help [NAME(s)]                                                              ', &
    '    list [--list]                                                               ', &
    '    install [--profile PROF] [--flag FFLAGS] [--no-rebuild] [--prefix PATH]     ', &
    '            [options] [--config-file PATH] [--registry-cache]                    ', &
    '    clean [--skip|--all] [--test] [--apps] [--examples] [--config-file PATH]     ', &
    '          [--registry-cache]                                                    ', &
    '    publish [--token TOKEN] [--show-package-version] [--show-upload-data]       ', &
    '            [--dry-run] [--verbose] [--config-file PATH]                        ', &
    '                                                                                ', &
    'SUBCOMMAND OPTIONS                                                              ', &
    ' -C, --directory PATH', &
    '             Change working directory to PATH before running any command', &
    help_text_build_common, &
    help_text_compiler, &
    help_text_flag, &
    '  --list     List candidates instead of building or running them. On   ', &
    '             the fpm(1) command this shows a brief list of subcommands.', &
    '  --runner CMD  Provides a command to prefix program execution paths.  ', &
    '  -- ARGS    Arguments to pass to executables.                         ', &
    '  --skip     Delete directories in the build/ directory without        ', &
    '             prompting, but skip dependencies. Cannot be used together ', &
    '             with --all.                                               ', &
    '  --all      Delete directories in the build/ directory without        ', &
    '             prompting, including dependencies. Cannot be used together', &
    '             with --skip.                                              ', &
    '  --registry-cache  Delete registry cache.                             ', &
    '                                                                       ', &
    'VALID FOR ALL SUBCOMMANDS                                              ', &
    '  --help     Show help text and exit                                   ', &
    '  --verbose  Display additional information when available             ', &
    '  --version  Show version information and exit.                        ', &
    '                                                                       ', &
    '@file                                                                  ', &
    '   You may replace the default options for the fpm(1) command from a   ', &
    '   file if your first options begin with @file. Initial options will   ', &
    '   then be read from the "response file" "file.rsp" in the current     ', &
    '   directory.                                                          ', &
    '                                                                       ', &
    '   If "file" does not exist or cannot be read, then an error occurs and', &
    '   the program stops. Each line of the file is prefixed with "options" ', &
    '   and interpreted as a separate argument. The file itself may not     ', &
    '   contain @file arguments. That is, it is not processed recursively.  ', &
    '                                                                       ', &
    '   For more information on response files see                          ', &
    '                                                                       ', &
    '      https://urbanjost.github.io/M_CLI2/set_args.3m_cli2.html         ', &
    '                                                                       ', &
    '   The basic functionality described here will remain the same, but    ', &
    '   other features described at the above reference may change.         ', &
    '                                                                       ', &
    '   An example file:                                                    ', &
    '                                                                       ', &
    '     # my build options                                                ', &
    '     options build                                                     ', &
    '     options --compiler gfortran                                       ', &
    '     options --flag "-pg -static -pthread -Wunreachable-code -Wunused  ', &
    '      -Wuninitialized -g -O -fbacktrace -fdump-core -fno-underscoring  ', &
    '      -frecord-marker=4 -L/usr/X11R6/lib -L/usr/X11R6/lib64 -lX11"     ', &
    '                                                                       ', &
    '   Note --flag would have to be on one line as response files do not   ', &
    '   (currently) allow for continued lines or multiple specifications of ', &
    '   the same option.                                                    ', &
    '                                                                       ', &
    help_text_environment, &
    '                                                                       ', &
    'EXAMPLES                                                               ', &
    '   sample commands:                                                    ', &
    '                                                                       ', &
    '    fpm new mypackage --app --test                                     ', &
    '    fpm build                                                          ', &
    '    fpm test                                                           ', &
    '    fpm run                                                            ', &
    '    fpm run --example                                                  ', &
    '    fpm new --help                                                     ', &
    '    fpm run myprogram --profile release -- -x 10 -y 20 --title "my title"       ', &
    '    fpm install --prefix ~/.local                                               ', &
    '    fpm clean --all                                                             ', &
    '                                                                                ', &
    'SEE ALSO                                                                        ', &
    '                                                                                ', &
    ' + The fpm(1) home page is at https://github.com/fortran-lang/fpm               ', &
    ' + Registered fpm(1) packages are at https://fortran-lang.org/packages          ', &
    ' + The fpm(1) TOML file format is described at                                  ', &
    '   https://fpm.fortran-lang.org/spec/manifest.html                              ', &
    '']
    help_list=[character(len=80) :: &
    'NAME                                                                   ', &
    ' list(1) - list summary of fpm(1) subcommands                          ', &
    '                                                                       ', &
    'SYNOPSIS                                                               ', &
    ' fpm list                                                              ', &
    '                                                                       ', &
    ' fpm list --help|--version                                             ', &
    '                                                                       ', &
    'DESCRIPTION                                                            ', &
    ' Display a short description for each fpm(1) subcommand.               ', &
    '                                                                       ', &
    'OPTIONS                                                                ', &
    '.help arg="list"                                                       ', &
    ' --list     display a list of command options as well. This is the     ', &
    '            same output as generated by "fpm --list".                  ', &
    '                                                                       ', &
    'EXAMPLES                                                               ', &
    ' display a short list of fpm(1) subcommands                            ', &
    '                                                                       ', &
    '  fpm list                                                             ', &
    '  fpm --list                                                           ', &
    '' ]
    help_run=[character(len=80) :: &
    'NAME                                                                   ', &
    ' run(1) - the fpm(1) subcommand to run project applications            ', &
    '                                                                       ', &
    'SYNOPSIS                                                               ', &
    ' fpm run [[--target] NAME(s)] [--profile PROF] [--flag FFLAGS]', &
    '         [--compiler COMPILER_NAME] [--runner "CMD"] [--example]', &
    '         [--list] [--all] [--config-file PATH] [-- ARGS]', &
    '                                                                       ', &
    ' fpm run --help|--version                                              ', &
    '                                                                       ', &
    'DESCRIPTION                                                            ', &
    ' Run the applications in your fpm(1) package. By default applications  ', &
    ' in /app or specified as "executable" in your "fpm.toml" manifest are  ', &
    ' used. Alternatively demonstration programs in example/ or specified in', &
    ' the "example" section in "fpm.toml" can be executed. The applications ', &
    ' are automatically rebuilt before being run if they are out of date.   ', &
    '                                                                       ', &
    'OPTIONS                                                                ', &
    '.help arg="target"                                                       ', &
    ' --target NAME(s)  list of application names to execute. No name is    ', &
    '                   required if only one target exists. If no name is   ', &
    '                   supplied and more than one candidate exists or a    ', &
    '                   name has no match a list is produced and fpm(1)     ', &
    '                   exits.                                              ', &
    '                                                                       ', &
    '                   Basic "globbing" is supported where "?" represents  ', &
    '                   any single character and "*" represents any string. ', &
    '                   Note The glob string normally needs quoted to       ', &
    '                   the special characters from shell expansion.        ', &
    '.help arg="all"                                                        ', &
    ' --all  Run all examples or applications. An alias for --target ''*''. ', &
    '.help arg="example"                                                    ', &
    ' --example  Run example programs instead of applications.              ', &
    '.help arg="config-file" type="file"                                    ', &
    ' --config-file PATH  Custom location of the global config file.        ', &
    help_text_build_common, &
    help_text_compiler, &
    help_text_flag, &
    '.help arg="runner"                                                     ', &
    ' --runner CMD  A command to prefix the program execution paths with.   ', &
    '               see "fpm help runner" for further details.              ', &
    '.help arg="list"                                                       ', &
    ' --list     list basenames of candidates instead of running them. Note ', &
    '            out-of-date candidates will still be rebuilt before being  ', &
    '            listed.                                                    ', &
    '.help arg="unknown" label="ARGS" type="file"                           ', &
    ' -- ARGS    optional arguments to pass to the program(s). The same     ', &
    '            arguments are passed to all program names specified.       ', &
    '                                                                       ', &
    help_text_environment, &
    '                                                                       ', &
    'EXAMPLES                                                               ', &
    ' fpm(1) - run or display project applications:                         ', &
    '                                                                       ', &
    '  fpm run        # run a target when only one exists or list targets   ', &
    '  fpm run --list # list basename of all targets, running nothing.      ', &
    '  fpm run "demo*" --list # list target basenames starting with "demo*".', &
    '  fpm run "psi*" --runner # list target pathnames starting with "psi*".', &
    '  fpm run --all  # run all targets, no matter how many there are.      ', &
    '                                                                       ', &
    '  # run default program built or to be built with the compiler command ', &
    '  # "f90". If more than one app exists a list displays and target names', &
    '  # are required.                                                      ', &
    '  fpm run --compiler f90                                               ', &
    '                                                                       ', &
    '  # run example programs instead of the application programs.          ', &
    '  fpm run --example "*"                                                ', &
    '                                                                       ', &
    '  # run a specific program and pass arguments to the command           ', &
    '  fpm run myprog -- -x 10 -y 20 --title "my title line"                ', &
    '                                                                       ', &
    '  # run production version of two applications                         ', &
    '  fpm run --target prg1,prg2 --profile release                         ', &
    '                                                                       ', &
    '  # install executables in directory (assuming install(1) exists)      ', &
    '  fpm run --runner ''install -b -m 0711 -p -t /usr/local/bin''         ', &
    '' ]
    help_build=[character(len=80) :: &
    'NAME                                                                   ', &
    ' build(1) - the fpm(1) subcommand to build a project                   ', &
    '                                                                       ', &
    'SYNOPSIS                                                               ', &
    ' fpm build [--profile PROF] [--features LIST] [--flag FFLAGS]         ', &
    '           [--compiler COMPILER_NAME] [--build-dir DIR] [--list]        ', &
    '           [--tests] [--config-file PATH] [--dump [FILENAME]]           ', &
    '                                                                       ', &
    ' fpm build --help|--version                                            ', &
    '                                                                       ', &
    'DESCRIPTION                                                            ', &
    ' The "fpm build" command                                               ', &
    '    o Fetches any dependencies                                         ', &
    '    o Scans your sources                                               ', &
    '    o Builds them in the proper order                                  ', &
    '                                                                       ', &
    ' The Fortran source files are assumed by default to be in              ', &
    '    o src/     for modules and procedure source                        ', &
    '    o app/     main program(s) for applications                        ', &
    '    o test/    main program(s) and support files for project tests     ', &
    '    o example/ main program(s) for example programs                    ', &
    ' Changed or new files found are rebuilt. The results are placed in     ', &
    ' the build directory (default: build/).                               ', &
    '                                                                       ', &
    ' Non-default pathnames and remote dependencies are used if             ', &
    ' specified in the "fpm.toml" file.                                     ', &
    '                                                                       ', &
    'OPTIONS                                                                ', &
    help_text_build_common,&
    help_text_compiler, &
    help_text_flag, &
    '.help arg="list"                                                       ', &
    '               all dependencies are downloaded, and the build sequence ', &
    ' --list        list candidates instead of building or running them.    ', &
    '               all dependencies are downloaded, and the build sequence ', &
    '               is saved to `<build-dir>/compile_commands.json`.         ', &
    '.help arg="tests"                                                      ', &
    ' --tests       build all tests (otherwise only if needed)              ', &
    '.help arg="model"                                                      ', &
    ' --show-model  show the model and exit (do not build)                  ', &
    '.help arg="dump" type="file"                                           ', &
    ' --dump [FILENAME] save model representation to file. use JSON format  ', &
    '                   if file name is *.json; use TOML format otherwise   ', &
    '                   (default file name: model.toml)                     ', &
    '.help arg="help"                                                       ', &
    ' --help        print this help and exit                                ', &
    '.help arg="version"                                                       ', &
    ' --version     print program version information and exit              ', &
    '.help arg="config-file" type="file"                                    ', &
    ' --config-file PATH  custom location of the global config file         ', &
    '                                                                       ', &
    help_text_environment, &
    '                                                                       ', &
    'EXAMPLES                                                               ', &
    ' Sample commands:                                                      ', &
    '                                                                       ', &
    '  fpm build                   # build with debug options               ', &
    '  fpm build --profile release # build with high optimization           ', &
    '  fpm build --features mpi,openmp # build with specific features       ', &
    '  fpm build --profile development  # use feature profile from fpm.toml', &
    '  fpm build --build-dir /tmp/my_build # build to custom directory      ', &
    '' ]

    help_help=[character(len=80) :: &
    'NAME                                                                   ', &
    '   help(1) - the fpm(1) subcommand to display help                     ', &
    '                                                                       ', &
    'SYNOPSIS                                                               ', &
    '   fpm help [fpm] [new] [build] [run] [test] [help] [version] [manual] ', &
    '   [runner]                                                            ', &
    '                                                                       ', &
    'DESCRIPTION                                                            ', &
    '   The "fpm help" command is an alternative to the --help parameter    ', &
    '   on the fpm(1) command and its subcommands.                          ', &
    '                                                                       ', &
    'OPTIONS                                                                ', &
    '   NAME(s)    A list of topic names to display. All the subcommands    ', &
    '              have their own page (new, build, run, test, ...).        ', &
    '                                                                       ', &
    '              The special name "manual" displays all the fpm(1)        ', &
    '              built-in documentation.                                  ', &
    '                                                                       ', &
    '              The default is to display help for the fpm(1) command    ', &
    '              itself.                                                  ', &
    '                                                                       ', &
    'EXAMPLES                                                               ', &
    '   Sample usage:                                                       ', &
    '                                                                       ', &
    '     fpm help           # general fpm(1) command help                  ', &
    '     fpm help version   # show program version                         ', &
    '     fpm help new       # display help for "new" subcommand            ', &
    '     fpm help manual    # All fpm(1) built-in documentation            ', &
    '                                                                       ', &
    '' ]
    help_new=[character(len=80) ::                                             &
    'NAME                                                                   ', &
    ' new(1) - the fpm(1) subcommand to initialize a new project            ', &
    '                                                                       ', &
    'SYNOPSIS                                                               ', &
    ' fpm new NAME [[--lib|--src] [--app] [--test] [--example]]|            ', &
    '              [--full|--bare][--backfill]                              ', &
    ' fpm new --help|--version                                              ', &
    '                                                                       ', &
    'DESCRIPTION                                                            ', &
    ' "fpm new" creates and populates a new programming project directory.  ', &
    '                                                                       ', &
    ' It                                                                    ', &
    '   o creates a directory with the specified name                       ', &
    '   o runs the command "git init" in that directory                     ', &
    '   o populates the directory with the default project directories      ', &
    '   o adds sample Fortran source files                                  ', &
    '                                                                       ', &
    ' The default file structure (that will be automatically scanned) is    ', &
    '                                                                       ', &
    '     NAME/                                                             ', &
    '       fpm.toml                                                        ', &
    '       src/                                                            ', &
    '           NAME.f90                                                    ', &
    '       app/                                                            ', &
    '           main.f90                                                    ', &
    '       test/                                                           ', &
    '           check.f90                                                   ', &
    '       example/                                                        ', &
    '           demo.f90                                                    ', &
    '                                                                       ', &
    ' Using this file structure is highly encouraged, particularly for      ', &
    ' small packages primarily intended to be used as dependencies.         ', &
    '                                                                       ', &
    ' If you find this restrictive and need to customize the package        ', &
    ' structure you will find using the --full switch creates a             ', &
    ' heavily annotated manifest file with references to documentation      ', &
    ' to aid in constructing complex package structures.                    ', &
    '                                                                       ', &
    ' Remember to update the information in the sample "fpm.toml"           ', &
    ' file with your name and e-mail address.                               ', &
    '                                                                       ', &
    'OPTIONS                                                                ', &
    ' NAME   the name of the project directory to create. The name          ', &
    '        must be made of up to 63 ASCII letters, digits, underscores,   ', &
    '        or hyphens, and start with a letter.                           ', &
    '                                                                       ', &
    ' The default is to create the src/, app/, and test/ directories.       ', &
    ' If any of the following options are specified then only the           ', &
    ' selected subdirectories are generated:                                ', &
    '                                                                       ', &
    '.help arg="lib"                                                        ', &
    '.help arg="src"                                                        ', &
    ' --lib,--src  create directory src/ and a placeholder module           ', &
    '              named "NAME.f90" for use with subcommand "build".        ', &
    '.help arg="app"                                                        ', &
    ' --app        create directory app/ and a placeholder main             ', &
    '              program for use with subcommand "run".                   ', &
    '.help arg="test"                                                       ', &
    ' --test       create directory test/ and a placeholder program         ', &
    '              for use with the subcommand "test". Note that sans       ', &
    '              "--lib" it really does not have anything to test.        ', &
    '.help arg="example"                                                    ', &
    ' --example    create directory example/ and a placeholder program      ', &
    '              for use with the subcommand "run --example".             ', &
    '              It is only created by default if "--full is" specified.  ', &
    '                                                                       ', &
    ' So the default is equivalent to                                        ',&
    '                                                                       ', &
    '    fpm NAME --lib --app --test                                        ', &
    '                                                                       ', &
    '.help arg="backfill"                                                   ', &
    ' --backfill   By default the directory must not exist. If this         ', &
    '              option is present the directory may pre-exist and        ', &
    '              only subdirectories and files that do not                ', &
    '              already exist will be created. For example, if you       ', &
    '              previously entered "fpm new myname --lib" entering       ', &
    '              "fpm new myname -full --backfill" will create any missing', &
    '              app/, example/, and test/ directories and programs.      ', &
    '                                                                       ', &
    '.help arg="full"                                                       ', &
    ' --full       By default a minimal manifest file ("fpm.toml") is       ', &
    '              created that depends on auto-discovery. With this        ', &
    '              option a much more extensive manifest sample is written  ', &
    '              and the example/ directory is created and populated.     ', &
    '              It is designed to facilitate creating projects that      ', &
    '              depend extensively on non-default build options.         ', &
    '                                                                       ', &
    '.help arg="bare"                                                       ', &
    ' --bare       A minimal manifest file ("fpm.toml") is created and      ', &
    '              "README.md" file is created but no directories or        ', &
    '              sample Fortran are generated.                            ', &
    '                                                                       ', &
    '.help arg="help"                                                       ', &
    ' --help       print this help and exit                                 ', &
    '.help arg="version"                                                    ', &
    ' --version    print program version information and exit               ', &
    '                                                                       ', &
    'EXAMPLES                                                               ', &
    ' Sample use                                                            ', &
    '                                                                       ', &
    '   fpm new myproject  # create new project directory and seed it       ', &
    '   cd myproject       # Enter the new directory                        ', &
    '   # and run commands such as                                          ', &
    '   fpm build                                                           ', &
    '   fpm run            # run lone example application program           ', &
    '   fpm test           # run example test program(s)                    ', &
    '   fpm run --example  # run lone example program                       ', &
    '                                                                       ', &
    '   fpm new A --full # create example/ and an annotated fpm.toml as well', &
    '   fpm new A --bare # create no directories                            ', &
    '   create any missing files in current directory                       ', &
    '   fpm new --full --backfill                                           ', &
    '' ]
    help_test=[character(len=80) :: &
    'NAME                                                                   ', &
    ' test(1) - the fpm(1) subcommand to run project tests                  ', &
    '                                                                       ', &
    'SYNOPSIS                                                               ', &
    ' fpm test [[--target] NAME(s)] [--profile PROF] [--features LIST]     ', &
    '          [--flag FFLAGS] [--compiler COMPILER_NAME] [--runner "CMD"]   ', &
    '          [--list] [-- ARGS] [--config-file PATH]                      ', &
    '                                                                       ', &
    ' fpm test --help|--version                                             ', &
    '                                                                       ', &
    'DESCRIPTION                                                            ', &
    ' Run applications you have built to test your project.                 ', &
    '                                                                       ', &
    'OPTIONS                                                                ', &
    '.help arg="target"                                                     ', &
    ' --target NAME(s)  optional list of specific test names to execute.    ', &
    '                   The default is to run all the tests in test/        ', &
    '                   or the tests listed in the "fpm.toml" file.         ', &
    '                                                                       ', &
    '                   Basic "globbing" is supported where "?" represents  ', &
    '                   any single character and "*" represents any string. ', &
    '                   Note The glob string normally needs quoted to       ', &
    '                   protect the special characters from shell expansion.', &
    help_text_build_common,&
    help_text_compiler, &
    help_text_flag, &
    '.help arg="runner"                                                     ', &
    ' --runner CMD  A command to prefix the program execution paths with.   ', &
    '               see "fpm help runner" for further details.              ', &
    '.help arg="list"                                                       ', &
    ' --list     list candidate basenames instead of running them. Note they', &
    '            will still be built if not currently up to date.           ', &
    '.help arg="config-file" type="file"                                    ', &
    ' --config-file PATH  Custom location of the global config file.        ', &
    '.help arg="unknown" label="ARGS"                                       ', &
    ' -- ARGS    optional arguments to pass to the test program(s).         ', &
    '            The same arguments are passed to all test names            ', &
    '            specified.                                                 ', &
    '                                                                       ', &
    help_text_environment, &
    '                                                                       ', &
    'EXAMPLES                                                               ', &
    'run tests                                                              ', &
    '                                                                       ', &
    ' # run default tests in /test or as specified in "fpm.toml"            ', &
    ' fpm test                                                              ', &
    '                                                                       ', &
    ' # run using compiler command "f90"                                    ', &
    ' fpm test --compiler f90                                               ', &
    '                                                                       ', &
    ' # run a specific test and pass arguments to the command               ', &
    ' fpm test mytest -- -x 10 -y 20 --title "my title line"                ', &
    '                                                                       ', &
    ' fpm test tst1 tst2 --profile release   # run release version of tests   ', &
    ' fpm test --features debug,mpi       # run tests with specific features ', &
    '' ]
    help_update=[character(len=80) :: &
    'NAME', &
    ' update(1) - manage project dependencies', &
    '', &
    'SYNOPSIS', &
    ' fpm update [--fetch-only] [--clean] [--verbose] [--dump [FILENAME]] [NAME(s)]', &
    '            [--config-file PATH] ', &
    '', &
    'DESCRIPTION', &
    ' Manage and update project dependencies. If no dependency names are', &
    ' provided all the dependencies are updated automatically.', &
    '', &
    'OPTIONS', &
    ' --fetch-only        Only fetch dependencies, do not update existing projects', &
    ' --clean             Do not use previous dependency cache', &
    ' --config-file PATH  Custom location of the global config file', &
    ' --verbose           Show additional printout', &
    ' --dump [FILENAME]   Dump updated dependency tree to file. use JSON format  ', &
    '                     if file name is *.json; use TOML format otherwise      ', &
    '                     (default file name: fpm_dependencies.toml)             ', &
    '', &
    'SEE ALSO', &
    ' The fpm(1) home page at https://github.com/fortran-lang/fpm', &
    '' ]

    !1234567890123456789012345678901234567890 1234567890123456789012345678901234567890
    help_install=[character(len=80) :: &
    'NAME                                                                            ', &
    ' install(1) - install fpm projects                                              ', &
    '                                                                                ', &
    'SYNOPSIS                                                                        ', &
    ' fpm install [--profile PROF] [--flag FFLAGS] [--list] [--no-rebuild]           ', &
    '             [--prefix DIR] [--bindir DIR] [--libdir DIR] [--includedir DIR]    ', &
    '             [--verbose] [--config-file PATH]                                   ', &
    '                                                                                ', &
    'DESCRIPTION                                                                     ', &
    ' Subcommand to install fpm projects. Running install will export the            ', &
    ' current project to the selected prefix, this will by default install all       ', &
    ' executables (tests and examples are excluded) which are part of the projects.  ', &
    ' Libraries and module files are only installed for projects requiring the       ', &
    ' installation of those components in the package manifest.                      ', &
    '                                                                                ', &
    'OPTIONS                                                                         ', &
    ' --list            list all installable targets for this project,               ', &
    '                   but do not install any of them                               ', &
    help_text_build_common,&
    help_text_flag, &
    '.help arg="no-rebuild"                                                          ', &
    ' --no-rebuild        do not rebuild project before installation                 ', &
    '.help arg="test"                                                                ', &
    ' --test              also install test programs                                 ', &
    '.help arg="prefix" type="dir"                                                   ', &
    ' --prefix DIR        path to installation directory (requires write access),    ', &
    '                     the default prefix on Unix systems is $HOME/.local         ', &
    '                     and %APPDATA%\local on Windows                             ', &
    '.help arg="bindir" type="dir"                                                   ', &
    ' --bindir DIR        subdirectory to place executables in (default: bin)        ', &
    '.help arg="libdir" type="dir"                                                   ', &
    ' --libdir DIR        subdirectory to place libraries and archives in            ', &
    '                     (default: lib)                                             ', &
    '.help arg="includedir" type="dir"                                               ', &
    ' --includedir DIR    subdirectory to place headers and module files in          ', &
    '                     (default: include)                                         ', &
    '.help arg="testdir" type="dir"                                                  ', &
    ' --testdir DIR       subdirectory to place test programs in (default: test)     ', &
    '.help arg="config-file" type="file"                                             ', &
    ' --config-file PATH  custom location of the global config file                  ', &
    '.help arg="verbose"                                                             ', &
    ' --verbose           print more information                                     ', &
    '                                                                                ', &
    help_text_environment, &
    '                                                                                ', &
    'EXAMPLES                                                                        ', &
    ' 1. Install release version of project:                                         ', &
    '                                                                                ', &
    '    fpm install --profile release                                               ', &
    '                                                                                ', &
    ' 2. Install the project without rebuilding the executables:                     ', &
    '                                                                                ', &
    '    fpm install --no-rebuild                                                    ', &
    '                                                                                ', &
    ' 3. Install executables to a custom prefix into the exe directory:              ', &
    '                                                                                ', &
    '    fpm install --prefix $PWD --bindir exe                                      ', &
    ' 4. Install executables and test programs into the same "exe" directory:        ', &
    '                                                                                ', &
    '    fpm install --prefix $PWD --test --bindir exe --testdir exe                 ', &
    '' ]
    help_clean=[character(len=80) :: &
    'NAME                                                                            ', &
    ' clean(1) - delete the build                                                    ', &
    '                                                                                ', &
    'SYNOPSIS                                                                        ', &
    ' fpm clean [--skip|--all]                                                       ', &
    ' fpm clean [--test] [--apps] [--examples]                                       ', &
    '                                                                                ', &
    'DESCRIPTION                                                                     ', &
    ' Prompts the user to confirm deletion of the build. If affirmative,             ', &
    ' directories in the build/ directory are deleted, except dependencies.          ', &
    ' Use the --registry-cache option to delete the registry cache.                  ', &
    ' Use target-specific flags to delete only certain build artifacts.              ', &
    '                                                                                ', &
    'OPTIONS                                                                         ', &
    '.help arg="skip"                                                                ', &
    ' --skip              Delete the build without prompting but skip dependencies.  ', &
    '.help arg="all"                                                                 ', &
    ' --all               Delete the build without prompting including dependencies. ', &
    '.help arg="test"                                                                ', &
    ' --test              Delete only test executables.                              ', &
    '.help arg="apps"                                                                ', &
    ' --apps              Delete only application executables.                       ', &
    '.help arg="examples"                                                            ', &
    ' --examples          Delete only example executables.                           ', &
    '.help arg="config-file" type="file"                                             ', &
    ' --config-file PATH  Custom location of the global config file.                 ', &
    '.help arg="registry-cache"                                                      ', &
    ' --registry-cache    Delete registry cache.                                     ', &
    '' ]

    !1234567890123456789012345678901234567890 1234567890123456789012345678901234567890
    help_publish=[character(len=80) :: &
    'NAME                                                                             ', &
    ' publish(1) - publish package to the registry                                    ', &
    '                                                                                 ', &
    'SYNOPSIS                                                                         ', &
    ' fpm publish [--token TOKEN] [--show-package-version] [--show-upload-data]       ', &
    '             [--dry-run] [--verbose] [--config-file PATH]                        ', &
    '                                                                                 ', &
    ' fpm publish --help|--version                                                    ', &
    '                                                                                 ', &
    'DESCRIPTION                                                                      ', &
    ' Follow the steps to create a tarball and upload a package to the registry:      ', &
    '                                                                                 ', &
    '  1. Register on the website (https://registry-phi.vercel.app/).                 ', &
    '  2. Create a namespace. Uploaded packages must be assigned to a unique          ', &
    '     namespace to avoid conflicts among packages with similar names. A           ', &
    '     namespace can accommodate multiple packages.                                ', &
    '  3. Create a token for that namespace. A token is linked to your username       ', &
    '     and is used to authenticate you during the upload process. Do not share     ', &
    '     the token with others.                                                      ', &
    '  4. Run fpm publish --token TOKEN to upload the package to the registry.        ', &
    '     But be aware that the upload is permanent. An uploaded package cannot be    ', &
    '     deleted.                                                                    ', &
    '                                                                                 ', &
    ' See documentation for more information regarding package upload and usage:      ', &
    '                                                                                 ', &
    ' Package upload:                                                                 ', &
    ' https://fpm.fortran-lang.org/spec/publish.html                                  ', &
    '                                                                                 ', &
    ' Package usage:                                                                  ', &
    ' https://fpm.fortran-lang.org/spec/manifest.html#dependencies-from-a-registry    ', &
    '                                                                                 ', &
    'OPTIONS                                                                          ', &
    '.help arg="show-package-version"                                                 ', &
    ' --show-package-version   show package version without publishing                ', &
    '.help arg="show-upload-data"                                                     ', &
    ' --show-upload-data       show upload data without publishing                    ', &
    '.help arg="dry-run"                                                              ', &
    ' --dry-run                perform dry run without publishing                     ', &
    '.help arg="config-file" type="file"                                              ', &
    ' --config-file PATH       custom location of the global config file              ', &
    '.help arg="verbose"                                                              ', &
    ' --verbose                print more information                                 ', &
    '.help arg="help"                                                                 ', &
    ' --help                   print this help and exit                               ', &
    '.help arg="version"                                                              ', &
    ' --version                print program version information and exit             ', &
    '                                                                                 ', &
    'EXAMPLES                                                                         ', &
    '                                                                                 ', &
    ' fpm publish --show-package-version    # show package version without publishing ', &
    ' fpm publish --show-upload-data        # show upload data without publishing     ', &
    ' fpm publish --token TOKEN --dry-run   # perform dry run without publishing      ', &
    ' fpm publish --token TOKEN             # upload package to the registry          ', &
    '' ]
     end subroutine set_help
