!-----------------------------------------------------------------------
!> (Non-Interactive CI Unit Tests)
! To make internal helpers testable without requiring an interactive TTY
! in CI, expose |parse_help_and_metadata|, |sort_metadata_by_order|, |
! split_tokens|, |join_tokens|, |init_metadata|, |meta|, |clean_help|, and
! |base_cmd| cleanly (or via a |private| default with selective |public|
! exports in |M_tui.f90|): 
!------------------------------------------------------------------------
! Add to M_tui.f90 public list for unit testing:
! public :: cli2_tui_menu, init_metadata, parse_help_and_metadata, &
!           sort_metadata_by_order, split_tokens, join_tokens, &
!           meta, clean_help, base_cmd
!------------------------------------------------------------------------
program test_tui
   use, intrinsic :: iso_fortran_env, only : error_unit
   use M_CLI2, only : cli_spec_t, cli_arg_t
   use M_tui,  only : init_metadata, parse_help_and_metadata, &
                      sort_metadata_by_order, split_tokens, join_tokens, &
                      meta, clean_help, base_cmd
   implicit none

   call test_token_roundtrip()
   call test_subcommand_unnamed_handling()
   call test_help_directives_and_sorting()

   print '(A)', 'All M_tui unit tests passed.'

contains

   subroutine assert_true(cond, msg)
      logical, intent(in)          :: cond
      character(len=*), intent(in) :: msg
      if (.not. cond) then
         write(error_unit, '(A, A)') 'FAIL: ', msg
         error stop 1
      end if
   end subroutine assert_true

   subroutine test_token_roundtrip()
      character(len=:), allocatable :: tokens(:), joined

      call split_tokens('alpha "two words" beta', tokens)
      call assert_true(size(tokens) == 3, 'split_tokens should parse 3 tokens')
      call assert_true(trim(tokens(1)) == 'alpha', 'token 1 mismatch')
      call assert_true(trim(tokens(2)) == 'two words', 'quoted token 2 mismatch')
      call assert_true(trim(tokens(3)) == 'beta', 'token 3 mismatch')

      joined = join_tokens(tokens)
      call assert_true(joined == 'alpha "two words" beta', 'join_tokens round-trip mismatch')
   end subroutine test_token_roundtrip

   subroutine test_subcommand_unnamed_handling()
      type(cli_spec_t) :: spec

      spec%cmd = 'fpm build'
      allocate(spec%args(1))
      spec%args(1) = cli_arg_t(name='profile', short='', val='"debug"', kind='S', is_array=.false.)
      allocate(character(len=16) :: spec%unnamed(3))
      spec%unnamed(1) = 'build'
      spec%unnamed(2) = 'target_a'
      spec%unnamed(3) = 'target_b'

      base_cmd = spec%cmd
      call init_metadata(spec)

      call assert_true(size(meta) == 2, 'meta should include profile + unnamed')
      call assert_true(trim(meta(2)%arg) == 'unnamed', 'last slot should be unnamed')
      call assert_true(meta(2)%init_val == 'target_a target_b', &
                       'subcommand verb should be stripped from unnamed field ['//meta(2)%init_val//']')
   end subroutine test_subcommand_unnamed_handling

   subroutine test_help_directives_and_sorting()
      type(cli_spec_t) :: spec
      character(len=80) :: hlp(5)

      spec%cmd = 'demo'
      allocate(spec%args(2))
      spec%args(1) = cli_arg_t(name='beta',  short='', val='10',  kind='I', is_array=.false.)
      spec%args(2) = cli_arg_t(name='alpha', short='', val='F',   kind='L', is_array=.false.)
      allocate(character(len=0) :: spec%unnamed(0))

      hlp = [character(len=80) :: &
         'HEADER LINE', &
         '.help arg="alpha" label="Alpha Flag" order=5 description="First option"', &
         '   --alpha    Toggle alpha', &
         '.help arg="beta"  label="Beta Count" order=20 choices="10,20,30"', &
         '   --beta N   Select beta' &
      ]

      base_cmd = spec%cmd
      call init_metadata(spec)
      call parse_help_and_metadata(hlp)
      call sort_metadata_by_order()

      call assert_true(trim(meta(1)%arg) == 'alpha', 'alpha (order=5) should sort first')
      call assert_true(trim(meta(1)%label) == 'Alpha Flag', 'label override failed')
      call assert_true(trim(meta(1)%description) == 'First option', 'description override failed')
      call assert_true(trim(meta(2)%arg) == 'beta', 'beta (order=20) should sort second')
      call assert_true(trim(meta(2)%choices) == '10,20,30', 'choices override failed')
      call assert_true(size(clean_help) == 5, 'clean_help should preserve narrative + section headers')
   end subroutine test_help_directives_and_sorting

end program test_tui
