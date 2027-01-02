module M_tui
   use, intrinsic :: iso_fortran_env, only : output_unit, input_unit, real64
   use, intrinsic :: iso_c_binding, only : c_int
   use M_CLI2, only : cli_spec_t, sget, sgets, lget, unnamed
   use M_boxes
   use M_keyboard,   only : virtual_keyboard_input
   use M_numpad,     only : virtual_number_input
   use M_filepicker, only : virtual_file_input
   use M_datepicker, only : virtual_date_input
   implicit none
   private
   public :: stdin_is_tty, switch_style_requested
   public :: cli2_tui_menu, cli2_tui_write_shell, cli2_tui_export_shell
   public :: init_metadata, parse_help_and_metadata, &
      sort_metadata_by_order, split_tokens, join_tokens, &
      meta, clean_help, base_cmd

   integer, parameter :: TYPE_BOOL = 1, TYPE_STR = 2, TYPE_NUM = 3

   type :: arg_meta_t
      integer                       :: spec_idx    = 0
      character(len=64)             :: arg         = ''
      character(len=64)             :: short       = ''
      character(len=64)             :: label       = ''
      character(len=128)            :: description = ''
      character(len=256)            :: choices     = ''
      character(len=:), allocatable :: init_val
      character(len=16)             :: widget_hint = ''
      integer                       :: order       = 9999
      integer                       :: help_line   = 1
      logical                       :: hide        = .false.
      logical                       :: secret      = .false.
      logical                       :: readonly    = .false.
      logical                       :: is_array    = .false.
      integer                       :: ftype       = TYPE_NUM
   end type arg_meta_t

   ! Left-hand scrollable argument selector list
   type, extends(widget_t) :: arglist_t
      type(ucs4_item_t), allocatable           :: items(:)
      integer                                  :: selected        = 1
      integer                                  :: scroll_offset   = 0
      logical                                  :: dragging        = .false.
      logical                                  :: searching       = .false.
      logical                                  :: search_backward = .false.
      character(kind=ucs4, len=:), allocatable :: search_query
   contains
      procedure :: search_next  => al_search_next
      procedure :: handle_key   => al_handle_key
      procedure :: handle_mouse => al_handle_mouse
      procedure :: draw         => al_draw
   end type arglist_t

   type(screen_t), target, save          :: scr
   type(arg_meta_t), allocatable, save   :: meta(:)
   integer, allocatable, save            :: visible_meta_idx(:)
   character(len=256), allocatable, save :: clean_help(:)
   character(len=:), allocatable, save   :: base_cmd
   character(len=:), allocatable, save   :: saved_subcmd
   logical, save                         :: structured_help = .false.
   logical, save                         :: show_help       = .false.
   logical, save                         :: show_more_btns  = .false.
   logical, save                         :: abort_program   = .false.
   logical, save                         :: want_shell      = .false.
   logical, save                         :: want_alt_input  = .false.
   logical, save                         :: switch_style_requested = .false.
   integer, save                         :: form_scroll     = 0
   integer, save                         :: n_form_widgets  = 0
   integer, save                         :: last_input_idx  = 1
   integer, save                         :: last_form_bot   = 10
   integer, save                         :: last_vis_slots  = 1

contains


   subroutine al_handle_mouse(this, mev, handled)
      class(arglist_t), intent(inout) :: this
      type(mouse_event_t), intent(in) :: mev
      logical, intent(out)            :: handled
      integer                         :: vis_rows, max_scr, row_hit, idx, track_col, rel_r

      handled = .false.
      if (.not. allocated(this%items)) return
      vis_rows = max(1, this%height - 2)
      max_scr = max(0, size(this%items) - vis_rows)
      track_col = this%col + this%width - 2

      if (.not. mev%pressed) then
         if (this%dragging) then
            this%dragging = .false.
            handled = .true.
         end if
         return
      end if

      if (mev%button == 64) then
         this%scroll_offset = max(0, this%scroll_offset - 1)
         handled = .true.
      else if (mev%button == 65) then
         this%scroll_offset = min(max_scr, this%scroll_offset + 1)
         handled = .true.
      else if (max_scr > 0 .and. ((mev%button == 0 .and. mev%col == track_col) .or. &
         (mev%button == 32 .and. this%dragging))) then
         this%dragging = .true.
         rel_r = max(1, min(vis_rows, mev%row - this%row))
         if (vis_rows > 1) then
            this%scroll_offset = nint(real(rel_r - 1) / real(vis_rows - 1) * real(max_scr))
         else
            this%scroll_offset = 0
         end if
         this%scroll_offset = max(0, min(max_scr, this%scroll_offset))
         handled = .true.
      else if (mev%button == 0) then
         row_hit = mev%row - this%row
         if (row_hit >= 1 .and. row_hit <= vis_rows) then
            idx = this%scroll_offset + row_hit
            if (idx >= 1 .and. idx <= size(this%items)) then
               if (this%selected == idx) then
                  call select_argument_slot(idx, move_focus=.true.)
               else
                  this%selected = idx
                  call select_argument_slot(idx, move_focus=.false.)
               end if
               handled = .true.
            end if
         end if
      end if
   end subroutine al_handle_mouse


   subroutine al_draw(this, buf)
      class(arglist_t), intent(in)      :: this
      type(screen_buf_t), intent(inout) :: buf
      integer                           :: vis_rows, i, idx, total, max_c, thumb_r, fg
      logical                           :: is_sel, is_mod

      call this%draw_border(buf)
      vis_rows = this%height - 2
      if (vis_rows <= 0 .or. this%width <= 5) return
      if (.not. allocated(this%items)) return

      total = size(this%items)
      do i = 1, vis_rows
         idx = this%scroll_offset + i
         if (idx <= total) then
            is_sel = (idx == this%selected)
            is_mod = is_slot_modified(idx)
            if (is_sel) then
               fg = global_theme%focus_fg
            else if (is_mod) then
               fg = global_theme%ok_fg
            else
               fg = this%fg_color
            end if
            max_c = min(len(this%items(idx)%text), this%width - 5)
            call buf%put_string(this%row + i, this%col + 2, &
               repeat(ucs4_" ", this%width - 4), fg=fg, bg=this%bg_color, inverse=is_sel)
            if (is_sel) then
               call buf%put_char(this%row + i, this%col + 1, char(int(z'25B8'), ucs4), &
                  fg=global_theme%focus_fg, bg=this%bg_color, bold=.true., inverse=.true.)
            else if (is_mod) then
               call buf%put_char(this%row + i, this%col + 1, ucs4_"*", &
                  fg=global_theme%ok_fg, bg=this%bg_color, bold=.true.)
            end if
            call buf%put_string(this%row + i, this%col + 2, &
               this%items(idx)%text(1:max_c), &
               fg=fg, bg=this%bg_color, bold=(is_sel .or. is_mod), inverse=is_sel)
         end if
      end do

      if (total > vis_rows) then
         do i = 1, vis_rows
            call buf%put_char(this%row + i, this%col + this%width - 2, char(int(z'2502'), ucs4), &
               fg=this%fg_color, bg=this%bg_color)
         end do
         thumb_r = 1 + nint(real(this%scroll_offset) / real(total - vis_rows) * (vis_rows - 1))
         call buf%put_char(this%row + thumb_r, this%col + this%width - 2, char(int(z'2588'), ucs4), &
            fg=global_theme%focus_fg, bg=this%bg_color, bold=.true.)
      end if

      if (this%searching .and. this%width > 8) then
         block
            character(kind=ucs4, len=1)              :: pfx
            character(kind=ucs4, len=:), allocatable :: prompt_txt
            pfx = merge(ucs4_"?", ucs4_"/", this%search_backward)
            prompt_txt = ucs4_" " // pfx // this%search_query // ucs4_"_ "
            if (len(prompt_txt) > this%width - 4) prompt_txt = prompt_txt(1:this%width-4)
            call buf%put_string(this%row + this%height - 1, this%col + 2, prompt_txt, &
               fg=global_theme%focus_fg, bg=this%bg_color, bold=.true., inverse=.true.)
         end block
      end if

   end subroutine al_draw

   pure integer function index_nocase_ucs4(haystack, needle) result(pos)
      character(kind=ucs4, len=*), intent(in) :: haystack, needle
      integer                                 :: nh, nn, i, j, c1, c2
      logical                                 :: match
      pos = 0
      nh = len(haystack); nn = len(needle)
      if (nn == 0 .or. nn > nh) return
      do i = 1, nh - nn + 1
         match = .true.
         do j = 1, nn
            c1 = ichar(haystack(i+j-1:i+j-1))
            c2 = ichar(needle(j:j))
            if (c1 >= 65 .and. c1 <= 90) c1 = c1 + 32
            if (c2 >= 65 .and. c2 <= 90) c2 = c2 + 32
            if (c1 /= c2) then
               match = .false.; exit
            end if
         end do
         if (match) then
            pos = i; return
         end if
      end do
   end function index_nocase_ucs4

   subroutine al_search_next(this, reverse, inclusive)
      class(arglist_t), intent(inout) :: this
      logical, intent(in)             :: reverse, inclusive
      integer                         :: n, step, k, idx
      if (.not. allocated(this%items) .or. .not. allocated(this%search_query)) return
      if (len(this%search_query) == 0) return
      n = size(this%items)
      if (n == 0) return
      step = merge(-1, 1, reverse)
      do k = 0, n - 1
         if (k == 0 .and. .not. inclusive) cycle
         idx = mod(this%selected - 1 + k * step + n * n, n) + 1
         if (index_nocase_ucs4(this%items(idx)%text, this%search_query) > 0) then
            this%selected = idx
            call select_argument_slot(this%selected, move_focus=.false.)
            return
         end if
      end do
   end subroutine al_search_next

   ! --- Left Argument Menu Methods ---
   subroutine al_handle_key(this, key_code, handled)
      class(arglist_t), intent(inout) :: this
      integer, intent(in)             :: key_code
      logical, intent(out)            :: handled
      integer                         :: n, vis_rows, half_page, qlen, target_w

      handled = .false.
      if (.not. allocated(this%items)) return
      n = size(this%items)
      if (n == 0) return
      vis_rows  = max(1, this%height - 2)
      half_page = max(1, vis_rows / 2)

      ! --- Interactive / or ? Search Entry Mode ---
      if (this%searching) then
         handled = .true.
         if (.not. allocated(this%search_query)) this%search_query = ucs4_""
         qlen = len(this%search_query)
         if (key_code == KEY_ESC) then
            this%searching    = .false.
            this%search_query = ucs4_""
         else if (key_code == KEY_ENTER) then
            this%searching = .false.
            call this%search_next(reverse=this%search_backward, inclusive=.true.)
         else if (key_code == 127 .or. key_code == 8) then
            if (qlen > 0) then
               this%search_query = this%search_query(1:qlen-1)
               call this%search_next(reverse=this%search_backward, inclusive=.true.)
            else
               this%searching = .false.
            end if
         else if (key_code >= 32 .and. key_code /= 127) then
            this%search_query = this%search_query // char(key_code, kind=ucs4)
            call this%search_next(reverse=this%search_backward, inclusive=.true.)
         end if
         return
      end if

      select case (key_code)
       case (KEY_DOWN, ichar('j'), ichar('J'), ichar('e'), 5)        ! j, e, Ctrl+E
         this%selected = min(n, this%selected + 1)
         call select_argument_slot(this%selected, move_focus=.false.)
         handled = .true.
       case (KEY_UP, ichar('k'), ichar('K'), ichar('y'), 25)         ! k, y, Ctrl+Y
         this%selected = max(1, this%selected - 1)
         call select_argument_slot(this%selected, move_focus=.false.)
         handled = .true.
       case (KEY_PGDN, KEY_SPACE, ichar('f'), ichar('F'), 6)         ! f, Space, Ctrl+F
         this%selected = min(n, this%selected + vis_rows)
         call select_argument_slot(this%selected, move_focus=.false.)
         handled = .true.
       case (KEY_PGUP, ichar('b'), ichar('B'), 2)                    ! b, Ctrl+B
         this%selected = max(1, this%selected - vis_rows)
         call select_argument_slot(this%selected, move_focus=.false.)
         handled = .true.
       case (ichar('d'), ichar('D'), 4)                              ! d, Ctrl+D
         this%selected = min(n, this%selected + half_page)
         call select_argument_slot(this%selected, move_focus=.false.)
         handled = .true.
       case (ichar('u'), ichar('U'), 21)                             ! u, Ctrl+U
         this%selected = max(1, this%selected - half_page)
         call select_argument_slot(this%selected, move_focus=.false.)
         handled = .true.
       case (KEY_HOME, ichar('g'))                                   ! g, Home
         this%selected = 1
         call select_argument_slot(this%selected, move_focus=.false.)
         handled = .true.
       case (KEY_END, ichar('G'))                                    ! G, End
         this%selected = n
         call select_argument_slot(this%selected, move_focus=.false.)
         handled = .true.
       case (ichar('/'))
         this%searching       = .true.
         this%search_backward = .false.
         this%search_query    = ucs4_""
         handled = .true.
       case (ichar('?'))
         this%searching       = .true.
         this%search_backward = .true.
         this%search_query    = ucs4_""
         handled = .true.
       case (ichar('n'))
         call this%search_next(reverse=this%search_backward, inclusive=.false.)
         handled = .true.
       case (ichar('N'))
         call this%search_next(reverse=(.not. this%search_backward), inclusive=.false.)
         handled = .true.
       case (KEY_ENTER, KEY_RIGHT)
         target_w = this%selected
         if (target_w >= 1 .and. target_w <= n_form_widgets) then
            if (scr%widgets(target_w)%item%focusable) then
               call scr%set_focus(target_w)
            end if
         end if
         handled = .true.
      end select

      if (this%selected <= this%scroll_offset) then
         this%scroll_offset = max(0, this%selected - 1)
      else if (this%selected > this%scroll_offset + vis_rows) then
         this%scroll_offset = this%selected - vis_rows
      end if
   end subroutine al_handle_key

   logical function is_slot_modified(slot_idx) result(mod_flag)
      integer, intent(in)           :: slot_idx
      integer                       :: m
      character(len=:), allocatable :: cur_val
      mod_flag = .false.
      if (slot_idx < 1 .or. slot_idx > n_form_widgets) return
      m = visible_meta_idx(slot_idx)
      if (meta(m)%spec_idx == 0) then
         cur_val = trim(adjustl(scr%get_value('unnamed')))
      else if (len_trim(meta(m)%choices) > 0) then
         cur_val = trim(scr%get_selected_text(trim(meta(m)%arg)))
         if (meta(m)%ftype == TYPE_STR) cur_val = quote_cli_str(cur_val)
      else if (meta(m)%ftype == TYPE_BOOL) then
         cur_val = merge('T', 'F', scr%get_checked(trim(meta(m)%arg)))
      else if (meta(m)%ftype == TYPE_STR) then
         cur_val = scr%get_value(trim(meta(m)%arg))
         if (len_trim(cur_val) == 0) cur_val = ' '
         cur_val = quote_cli_str(cur_val)
      else
         cur_val = trim(adjustl(scr%get_value(trim(meta(m)%arg))))
         if (len(cur_val) == 0) cur_val = '0'
      end if
      mod_flag = (cur_val /= meta(m)%init_val)
   end function is_slot_modified

   subroutine select_argument_slot(slot_idx, move_focus)
      integer, intent(in) :: slot_idx
      logical, intent(in) :: move_focus
      integer             :: lidx, vis_rows

      if (slot_idx < 1 .or. slot_idx > n_form_widgets) return
      last_input_idx = slot_idx
      ! Place the selected argument at the TOP of the right-hand boxed panel
      form_scroll = slot_idx - 1

      lidx = scr%find_idx('/arglist/')
      if (lidx > 0) then
         select type (al => scr%widgets(lidx)%item)
          type is (arglist_t)
            al%selected = slot_idx
            vis_rows = max(1, al%height - 2)
            if (al%selected <= al%scroll_offset) then
               al%scroll_offset = max(0, al%selected - 1)
            else if (al%selected > al%scroll_offset + vis_rows) then
               al%scroll_offset = al%selected - vis_rows
            end if
         end select
      end if

      call layout_widgets(scr%term_rows, scr%term_cols)
      call sync_help_to_slot(slot_idx)

      if (move_focus .and. scr%widgets(slot_idx)%item%focusable) then
         call scr%set_focus(slot_idx)
      end if
   end subroutine select_argument_slot

   subroutine cli2_tui_menu(spec)
      type(cli_spec_t), intent(inout) :: spec
      integer                         :: i, k, n_total, exit_stat, btn_r, help_h, form_bot, vis_slots
      integer(c_int)                  :: tr, tc
      character(len=:), allocatable   :: raw_val
      character(len=256)              :: shell_cmd
      integer                         :: tty_u, ios
      logical                         :: opened_tty
      if (.not. allocated(spec%args)) return
      n_total = size(spec%args)
      if (allocated(spec%cmd)) then
         base_cmd = trim(spec%cmd)
      else
         base_cmd = 'command'
      end if
      call init_metadata(spec)
      if (allocated(spec%help) .and. size(spec%help) > 0) then
         call parse_help_and_metadata(spec%help)
      else
         if (allocated(clean_help)) deallocate(clean_help)
         allocate(clean_help(0))
      end if
      call sort_metadata_by_order()
      form_scroll = 0
      show_more_btns = .false.
      abort_program = .false.
      !<<<<<<<<<<<<<<<<<<<<<<<<<
      ! Instead of |scr = screen_t()|, explicitly deallocate |scr%widgets| and |scr%prev_buf%cells| and reset scalar fields:
      ! to completely avoids gfortran's polymorphic allocatable array assignment causing a segfault
      ! scr = screen_t()
      if (allocated(scr%widgets)) deallocate(scr%widgets)
      if (allocated(scr%prev_buf%cells)) deallocate(scr%prev_buf%cells)
      if (allocated(scr%curr_buf%cells)) deallocate(scr%curr_buf%cells)
      !>>>>>>>>>>>>>>>>>>>>>>>>>
      scr%focused_idx = 0
      scr%view_row    = 0
      scr%view_col    = 0
      scr%running     = .false.
      call get_term_size(tr, tc)
      if (tr > 0) scr%term_rows = int(tr)
      if (tc > 0) scr%term_cols = int(tc)
      scr%on_resize => layout_widgets
      scr%on_key => on_tui_key
      scr%on_wheel => on_tui_wheel
      call build_widgets(spec)
      if (size(clean_help) == 0) then
         show_help = .false.
      else
         btn_r = max(10, scr%term_rows - 2)
         help_h = max(5, (btn_r - 3) / 2)
         form_bot = btn_r - help_h - 2
         vis_slots = max(1, (form_bot - 2) / 3)
         show_help = (n_form_widgets <= vis_slots + 4)
      end if
      call layout_widgets(scr%term_rows, scr%term_cols)
      call sync_help_to_slot(1)
      do
         want_shell = .false.
         want_alt_input = .false.
         call scr%run_loop()
         if (want_alt_input) then
            call launch_alt_input_for_focused()
            call update_cmd_preview()
            cycle
         end if
         if (.not. want_shell) exit
         opened_tty = .false.
         open(newunit=tty_u, file='/dev/tty', status='old', action='read', iostat=ios)
         if (ios /= 0) then
            open(newunit=tty_u, file='CONIN$', status='old', action='read', iostat=ios)
         end if
         if (ios == 0) then
            opened_tty = .true.
         else
            tty_u = input_unit
         end if
         write(scr%ui_unit, '(A)', advance='no') &
            "Shell command (or ENTER for subshell): "
         flush(scr%ui_unit)
         read(tty_u, '(A)') shell_cmd
         if (len_trim(shell_cmd) == 0) shell_cmd = "${SHELL:-/bin/sh}"
         if (scr%ui_unit /= output_unit) then
            call execute_command_line(trim(shell_cmd) // ' </dev/tty >/dev/tty 2>&1', &
               wait=.true., exitstat=exit_stat)
         else
            call execute_command_line(trim(shell_cmd), wait=.true., exitstat=exit_stat)
         end if
         write(scr%ui_unit, '(/, A)', advance='no') &
            "Press ENTER to return to TUI..."
         flush(scr%ui_unit)
         read(tty_u, '(A)')
         if (opened_tty) close(tty_u)
      end do
      if (abort_program) stop 1
      do i = 1, size(meta)
         if (meta(i)%hide .or. meta(i)%readonly) cycle
         k = meta(i)%spec_idx
         if (k == 0) then
            raw_val = scr%get_value('unnamed')
            if (allocated(saved_subcmd)) then
               if (len(saved_subcmd) > 0) then
                  if (len_trim(raw_val) > 0) then
                     call split_tokens(saved_subcmd // ' ' // trim(raw_val), spec%unnamed)
                  else
                     call split_tokens(saved_subcmd, spec%unnamed)
                  end if
               else
                  call split_tokens(raw_val, spec%unnamed)
               end if
            else
               call split_tokens(raw_val, spec%unnamed)
            end if
         else if (len_trim(meta(i)%choices) > 0) then
            raw_val = trim(scr%get_selected_text(trim(meta(i)%arg)))
            if (meta(i)%ftype == TYPE_STR) then
               spec%args(k)%val = quote_cli_str(raw_val)
            else
               spec%args(k)%val = raw_val
            end if
         else if (meta(i)%ftype == TYPE_BOOL) then
            spec%args(k)%val = merge('T', 'F', scr%get_checked(trim(meta(i)%arg)))
         else if (meta(i)%ftype == TYPE_STR) then
            raw_val = scr%get_value(trim(meta(i)%arg))
            if (len_trim(raw_val) == 0) raw_val = ' '
            spec%args(k)%val = quote_cli_str(raw_val)
         else
            raw_val = trim(scr%get_value(trim(meta(i)%arg)))
            if (len_trim(raw_val) == 0) raw_val = '0'
            spec%args(k)%val = raw_val
         end if
      end do
   end subroutine cli2_tui_menu

   subroutine sync_help_to_slot(slot_idx)
      integer, intent(in) :: slot_idx
      integer             :: hidx, m, target_line
      if (slot_idx < 1 .or. slot_idx > n_form_widgets) return
      m = visible_meta_idx(slot_idx)
      target_line = meta(m)%help_line
      call update_cmd_preview()
      call update_desc_box()
      if (structured_help .and. show_help .and. target_line > 0) then
         hidx = scr%find_idx('/help/')
         if (hidx > 0) then
            select type (lg => scr%widgets(hidx)%item)
             type is (textlog_t)
               lg%scroll_offset = max(0, target_line - 1)
            end select
         end if
      end if
   end subroutine sync_help_to_slot

   subroutine sync_help_to_focused()
      integer :: fidx, lidx, vis_rows
      fidx = scr%focused_idx
      if (fidx < 1 .or. fidx > size(scr%widgets)) return
      if (fidx <= n_form_widgets) then
         last_input_idx = fidx
         form_scroll = fidx - 1
         lidx = scr%find_idx('/arglist/')
         if (lidx > 0) then
            select type (al => scr%widgets(lidx)%item)
             type is (arglist_t)
               al%selected = fidx
               vis_rows = max(1, al%height - 2)
               if (al%selected <= al%scroll_offset) then
                  al%scroll_offset = max(0, al%selected - 1)
               else if (al%selected > al%scroll_offset + vis_rows) then
                  al%scroll_offset = al%selected - vis_rows
               end if
            end select
         end if
         call layout_widgets(scr%term_rows, scr%term_cols)
         call sync_help_to_slot(fidx)
      else
         call update_cmd_preview()
         call update_desc_box()
      end if
   end subroutine sync_help_to_focused

   subroutine init_metadata(spec)
      type(cli_spec_t), intent(in)  :: spec
      integer                       :: i, n_total, sp, u_start
      character(len=:), allocatable :: key, s
      n_total = size(spec%args)
      if (allocated(meta)) deallocate(meta)
      allocate(meta(n_total + 1))
      do i = 1, n_total
         key = trim(spec%args(i)%name)
         meta(i)%spec_idx = i
         meta(i)%arg = key
         meta(i)%short = trim(spec%args(i)%short)
         meta(i)%label = key
         meta(i)%order = 1000 + i
         meta(i)%is_array = spec%args(i)%is_array
         s = trim(adjustl(spec%args(i)%val))
         meta(i)%init_val = s
         if (spec%args(i)%kind == 'S' .or. &
            (len(s) >= 2 .and. s(1:1) == '"' .and. s(len(s):len(s)) == '"')) then
            meta(i)%ftype = TYPE_STR
         else if (spec%args(i)%kind == 'L' .or. &
            s == 'T' .or. s == 'F' .or. s == 't' .or. s == 'f') then
            meta(i)%ftype = TYPE_BOOL
         else
            meta(i)%ftype = TYPE_NUM
         end if
      end do
      meta(n_total + 1)%spec_idx = 0
      meta(n_total + 1)%arg = 'unnamed'
      meta(n_total + 1)%short = ''
      meta(n_total + 1)%label = 'unnamed'
      meta(n_total + 1)%order = 9999
      meta(n_total + 1)%ftype = TYPE_STR
      saved_subcmd = ''
      u_start = 1
      sp = index(trim(base_cmd), ' ')
      if (sp > 0) then
         saved_subcmd = trim(adjustl(base_cmd(sp+1:)))
         if (allocated(spec%unnamed) .and. size(spec%unnamed) > 0) then
            if (trim(spec%unnamed(1)) == saved_subcmd) u_start = 2
         end if
      end if
      if (allocated(spec%unnamed) .and. size(spec%unnamed) >= u_start) then
         meta(n_total + 1)%init_val = join_tokens(spec%unnamed, u_start)
      else
         meta(n_total + 1)%init_val = ''
      end if
   end subroutine init_metadata


   subroutine parse_help_and_metadata(help)
      character(len=*), intent(in)  :: help(:)
      integer                       :: i, m, ios, clean_cnt, sp
      character(len=:), allocatable :: line, rest, nml_str
      character(len=64)             :: arg, label
      character(len=128)            :: description
      character(len=256)            :: choices
      character(len=16)             :: type
      integer                       :: order
      logical                       :: hide, secret, readonly
      namelist /help_nml/ arg, label, description, choices, order, &
         hide, secret, readonly, type
      structured_help = .false.
      if (allocated(clean_help)) deallocate(clean_help)
      allocate(clean_help(size(help)))
      clean_cnt = 0
      do i = 1, size(help)
         line = adjustl(help(i))
         if (len_trim(line) == 0) cycle
         if (index(line, '.help') == 1) structured_help = .true.
      end do
      do i = 1, size(help)
         line = adjustl(help(i))
         if (index(line, '.help') == 1) then
            arg = ''; label = ''; description = ''; choices = ''; type=''
            order = -1; hide = .false.; secret = .false.; readonly = .false.
            rest = adjustl(line(6:))
            if (len(rest) > 0) then
               if (rest(1:1) == ',') rest = adjustl(rest(2:))
            end if
            rest = fix_nml_spacing(rest)
            if (index(rest, 'arg=') == 0 .and. index(rest, 'ARG=') == 0) then
               sp = scan(rest, ' ,')
               if (sp == 0) then
                  nml_str = '&help_nml arg="' // trim(rest) // '" /'
               else
                  nml_str = '&help_nml arg="' // rest(1:sp-1) // '" ' // &
                     trim(rest(sp+1:)) // ' /'
               end if
            else
               nml_str = '&help_nml ' // trim(rest) // ' /'
            end if
            read(nml_str, nml=help_nml, iostat=ios)
            if (ios == 0 .and. len_trim(arg) > 0) then
               do m = 1, size(meta)
                  if (trim(meta(m)%arg) == trim(arg)) then
                     if (len_trim(label) > 0) meta(m)%label = trim(label)
                     if (len_trim(description) > 0) meta(m)%description = trim(description)
                     if (len_trim(choices) > 0) meta(m)%choices = trim(choices)
                     if (len_trim(type) > 0) meta(m)%widget_hint = trim(type)
                     if (order >= 0) meta(m)%order = order
                     meta(m)%hide = hide
                     meta(m)%secret = secret
                     meta(m)%readonly = readonly
                     meta(m)%help_line = clean_cnt + 1
                  end if
               end do
               clean_cnt = clean_cnt + 1
               if (len_trim(description) > 0) then
                  clean_help(clean_cnt) = '--- ' // trim(arg) // ': ' // &
                     trim(description) // ' ---'
               else
                  clean_help(clean_cnt) = '--- ' // trim(arg) // ' ---'
               end if
            end if
         else
            clean_cnt = clean_cnt + 1
            clean_help(clean_cnt) = help(i)
         end if
      end do
      clean_help = clean_help(1:clean_cnt)
   end subroutine parse_help_and_metadata


! Inserts a space if M_CLI2 line continuation glued a key= right onto a preceding token
   pure function fix_nml_spacing(s) result(out)
      character(len=*), intent(in)  :: s
      character(len=:), allocatable :: out
      integer                       :: k, n
      logical                       :: in_q
      character(len=1)              :: ch, prev
      n = len_trim(s)
      out = ''
      in_q = .false.
      prev = ' '
      do k = 1, n
         ch = s(k:k)
         if (ch == '"') in_q = .not. in_q
         if (.not. in_q .and. prev >= '0' .and. prev <= '9' .and. &
            ((ch >= 'a' .and. ch <= 'z') .or. (ch >= 'A' .and. ch <= 'Z'))) then
            out = out // ' ' // ch
         else
            out = out // ch
         end if
         prev = ch
      end do
   end function fix_nml_spacing

   subroutine sort_metadata_by_order()
      integer          :: i, j
      type(arg_meta_t) :: tmp
      do i = 2, size(meta)
         tmp = meta(i)
         j = i - 1
         do while (j >= 1)
            if (meta(j)%order <= tmp%order) exit
            meta(j + 1) = meta(j)
            j = j - 1
         end do
         meta(j + 1) = tmp
      end do
   end subroutine sort_metadata_by_order


   subroutine build_widgets(spec)
      type(cli_spec_t), intent(in)   :: spec
      integer                        :: i, k, j
      character(len=:), allocatable  :: raw_val, clean_val, box_title, menu_lbl
      character(len=64), allocatable :: choice_arr(:)
      type(textbox_t)                :: cmd_box, desc_box
      type(inputbox_t)               :: inp_box
      type(checkbox_t)               :: chk_box
      type(dropdown_t)               :: dd_box
      type(textlog_t)                :: hlp_log
      type(arglist_t)                :: arg_list
      n_form_widgets = 0
      if (allocated(visible_meta_idx)) deallocate(visible_meta_idx)
      allocate(visible_meta_idx(size(meta)))
! 1. Build right-hand boxed input widgets (indices 1 .. n_form_widgets)
      do i = 1, size(meta)
         if (meta(i)%hide) cycle
         k = meta(i)%spec_idx
         if (k == 0) then
            raw_val = meta(i)%init_val
         else
            raw_val = trim(adjustl(spec%args(k)%val))
         end if
         if (meta(i)%spec_idx == 0) then
            box_title = 'unnamed — ' // trim(meta(i)%label)
         else if (len_trim(meta(i)%short) == 1) then
            box_title = '-' // trim(meta(i)%short) // ', --' // trim(meta(i)%arg) // &
               ' — ' // trim(meta(i)%label)
         else
            box_title = '--' // trim(meta(i)%arg) // ' — ' // trim(meta(i)%label)
         end if
         n_form_widgets = n_form_widgets + 1
         visible_meta_idx(n_form_widgets) = i
         if (len_trim(meta(i)%choices) > 0) then
            call parse_csv_choices(meta(i)%choices, choice_arr)
            if (meta(i)%ftype == TYPE_STR .and. len(raw_val) >= 2) then
               clean_val = raw_val(2:len(raw_val)-1)
            else
               clean_val = raw_val
            end if
            call dd_box%init(row=3, col=30, width=48, title=box_title, &
               options=choice_arr, id=trim(meta(i)%arg))
            do j = 1, size(choice_arr)
               if (trim(choice_arr(j)) == trim(clean_val)) dd_box%selected = j
            end do
            dd_box%focusable = .not. meta(i)%readonly
            dd_box%on_focus => sync_help_to_focused
            call scr%add_widget(dd_box)
         else if (meta(i)%ftype == TYPE_BOOL) then
            call chk_box%init(row=3, col=30, width=48, label=box_title, &
               checked=(raw_val == 'T' .or. raw_val == 't'), &
               id=trim(meta(i)%arg))
            chk_box%focusable = .not. meta(i)%readonly
            chk_box%on_focus => sync_help_to_focused
            call scr%add_widget(chk_box)
         else
            if (k > 0 .and. meta(i)%ftype == TYPE_STR .and. len(raw_val) >= 2) then
               clean_val = raw_val(2:len(raw_val)-1)
            else
               clean_val = raw_val
            end if
            call inp_box%init(row=3, col=30, width=48, title=box_title, &
               initial_val=clean_val, id=trim(meta(i)%arg))
            inp_box%focusable = .not. meta(i)%readonly
            inp_box%secret = meta(i)%secret
            inp_box%on_focus => sync_help_to_focused
            call scr%add_widget(inp_box)
         end if
      end do
! 2. Build left-hand scrollable Argument Menu
      arg_list%row = 3; arg_list%col = 2; arg_list%width = 27; arg_list%height = 12
      arg_list%title = utf8_to_ucs4('Arguments')
      arg_list%focusable = .true.; arg_list%tab_stop = .true.
      arg_list%id = utf8_to_ucs4('/arglist/')
      allocate(arg_list%items(n_form_widgets))
      do j = 1, n_form_widgets
         i = visible_meta_idx(j)
         if (meta(i)%spec_idx == 0) then
            menu_lbl = 'unnamed'
         else if (len_trim(meta(i)%short) == 1) then
            menu_lbl = '-' // trim(meta(i)%short) // ' --' // trim(meta(i)%arg)
         else
            menu_lbl = '--' // trim(meta(i)%arg)
         end if
         if (meta(i)%readonly) menu_lbl = menu_lbl // ' [RO]'
         arg_list%items(j)%text = utf8_to_ucs4(menu_lbl)
      end do
      call scr%add_widget(arg_list)
! 3. Top shaded command preview bar & bottom shaded description bar
      call cmd_box%init(row=1, col=1, width=80, height=1, title='', &
         text=' $ ' // base_cmd, fg_color=global_theme%bar_fg, borderless=.true., &
         id='/cmd/')
      cmd_box%bg_color = global_theme%bar_bg
      cmd_box%inverse_bar = .false.
      call scr%add_widget(cmd_box)

      call desc_box%init(row=15, col=1, width=80, height=1, title='', &
         text='', fg_color=global_theme%bar_fg, borderless=.true., &
         id='/desc/')
      desc_box%bg_color = global_theme%bar_bg
      desc_box%inverse_bar = .false.
      call scr%add_widget(desc_box)
! 4. Help log & 1-row pill buttons
      call hlp_log%init(row=16, col=2, width=76, height=9, &
         title='Help (Arrows/PgUp/PgDn/Mouse Drag)', id='/help/')
      hlp_log%word_wrap = .false.
      do i = 1, size(clean_help)
         call hlp_log%append(trim(clean_help(i)))
      end do
      hlp_log%scroll_offset = 0
      call scr%add_widget(hlp_log)
      call add_tui_buttons()
! Start focus on the Left Argument Menu
      k = scr%find_idx('/arglist/')
      if (k > 0) call scr%set_focus(k)
   end subroutine build_widgets

   subroutine layout_widgets(rows, cols)
      integer, intent(in) :: rows, cols
      integer             :: i, f_idx, r, desc_r, form_bottom, help_top, help_h, btn_r
      integer             :: vis_slots, focused_slot, menu_w, right_col, right_w
      logical             :: has_help, p_vis, s_vis
      btn_r   = max(10, rows - 1)
      has_help = (size(clean_help) > 0)
      if (show_help .and. has_help) then
         help_h = max(5, (btn_r - 4) / 2)
         help_top = btn_r - help_h
         desc_r = help_top - 1
         form_bottom = desc_r - 1
      else
         help_h = 0
         help_top = btn_r
         desc_r = btn_r - 1
         form_bottom = desc_r - 1
      end if
      vis_slots = max(1, (form_bottom - 2) / 3)
      last_form_bot = form_bottom
      last_vis_slots = vis_slots
      menu_w    = min(28, max(18, cols / 4))
      right_col = menu_w + 3
      right_w   = max(24, cols - right_col)
      if (scr%focused_idx >= 1 .and. scr%focused_idx <= n_form_widgets) then
         focused_slot = scr%focused_idx - 1
         if (focused_slot < form_scroll) form_scroll = focused_slot
         if (focused_slot >= form_scroll + vis_slots) then
            form_scroll = focused_slot - vis_slots + 1
         end if
      end if
      form_scroll = max(0, min(max(0, n_form_widgets - vis_slots), form_scroll))
      p_vis = (.not. show_more_btns)
      s_vis = show_more_btns
      f_idx = 0
      r = 3
      do i = 1, size(scr%widgets)
         associate (w => scr%widgets(i)%item)
            if (w%id == ucs4_'/cmd/') then
               w%row = 1; w%col = 1; w%width = cols
               w%visible = .true.; w%tab_stop = .false.
            else if (w%id == ucs4_'/arglist/') then
               w%row = 3; w%col = 2; w%width = menu_w
               w%height = max(3, form_bottom - 2)
               w%visible = .true.; w%tab_stop = .true.
            else if (w%id == ucs4_'/desc/') then
               w%row = desc_r; w%col = 1; w%width = cols
               w%visible = .true.; w%tab_stop = .false.
            else if (w%id == ucs4_'/help/') then
               w%row = help_top; w%col = 2; w%width = max(24, cols - 3); w%height = help_h
               w%visible = (show_help .and. has_help)
               w%tab_stop = w%visible
            else if (w%id == ucs4_'/btn_run/') then
               w%row = btn_r; w%col = 2; w%visible = p_vis; w%tab_stop = p_vis
            else if (w%id == ucs4_'/btn_stop/') then
               w%row = btn_r; w%col = 12; w%visible = p_vis; w%tab_stop = p_vis
            else if (w%id == ucs4_'/btn_help/') then
               w%row = btn_r; w%col = 23
               w%visible = (p_vis .and. has_help); w%tab_stop = w%visible
            else if (w%id == ucs4_'/btn_prev/') then
               w%row = btn_r; w%col = 34
               w%visible = (p_vis .and. show_help .and. has_help)
               w%tab_stop = w%visible
            else if (w%id == ucs4_'/btn_next/') then
               w%row = btn_r; w%col = 45
               w%visible = (p_vis .and. show_help .and. has_help)
               w%tab_stop = w%visible
            else if (w%id == ucs4_'/btn_pad/') then
               w%row = btn_r; w%col = 56; w%visible = p_vis; w%tab_stop = p_vis
            else if (w%id == ucs4_'/btn_more/') then
               w%row = btn_r; w%col = 66; w%visible = p_vis; w%tab_stop = p_vis
            else if (w%id == ucs4_'/btn_color/') then
               w%row = btn_r; w%col = 2; w%visible = s_vis; w%tab_stop = s_vis
            else if (w%id == ucs4_'/btn_theme/') then
               w%row = btn_r; w%col = 15; w%visible = s_vis; w%tab_stop = s_vis
            else if (w%id == ucs4_'/btn_shell/') then
               w%row = btn_r; w%col = 28; w%visible = s_vis; w%tab_stop = s_vis
            else if (w%id == ucs4_'/btn_cap/') then
               w%row = btn_r; w%col = 41; w%visible = s_vis; w%tab_stop = s_vis
            else if (w%id == ucs4_'/btn_style/') then
               w%row = btn_r; w%col = 56; w%visible = s_vis; w%tab_stop = s_vis
            else if (w%id == ucs4_'/btn_back/') then
               w%row = btn_r; w%col = 69; w%visible = s_vis; w%tab_stop = s_vis
            else
               f_idx = f_idx + 1
               w%tab_stop = w%focusable
               if (f_idx > form_scroll .and. f_idx <= form_scroll + vis_slots) then
                  w%visible = .true.
                  w%row = r
                  w%col = right_col
                  w%width = right_w
                  r = r + 3
               else
                  w%visible = .false.
               end if
            end if
         end associate
      end do
      call update_cmd_preview()
      call update_desc_box()
   end subroutine layout_widgets

   subroutine update_desc_box()
      integer                       :: didx, m, slot_idx
      character(len=:), allocatable :: desc_txt, arg_tag
      character(len=32)             :: page_tag
      desc_txt = ' '
      slot_idx = max(1, min(n_form_widgets, last_input_idx))
      if (slot_idx >= 1 .and. slot_idx <= n_form_widgets) then
         m = visible_meta_idx(slot_idx)
         if (meta(m)%spec_idx == 0) then
            arg_tag = 'unnamed'
         else if (len_trim(meta(m)%short) == 1) then
            arg_tag = '-' // trim(meta(m)%short) // ', --' // trim(meta(m)%arg)
         else
            arg_tag = '--' // trim(meta(m)%arg)
         end if
         if (len_trim(meta(m)%description) > 0) then
            desc_txt = ' [' // arg_tag // '] ' // trim(meta(m)%label) // ': ' // trim(meta(m)%description)
         else
            desc_txt = ' [' // arg_tag // '] ' // trim(meta(m)%label)
         end if
      end if
      if (n_form_widgets > 1) then
         write(page_tag, '(" (", I0, "/", I0, ")")') slot_idx, n_form_widgets
         desc_txt = desc_txt // trim(page_tag)
      end if
      didx = scr%find_idx('/desc/')
      if (didx > 0) then
         select type (tb => scr%widgets(didx)%item)
          type is (textbox_t)
            call tb%set_text(desc_txt)
         end select
      end if
   end subroutine update_desc_box

   subroutine on_tui_key(key_code, handled)
      integer, intent(in)  :: key_code
      logical, intent(out) :: handled
      integer              :: nxt, lidx
      handled = .false.
      if (key_code == KEY_UP) then
         if (scr%focused_idx >= 1 .and. scr%focused_idx <= n_form_widgets) then
            nxt = scr%focused_idx - 1
            do while (nxt >= 1)
               if (scr%widgets(nxt)%item%focusable) exit
               nxt = nxt - 1
            end do
            if (nxt >= 1) call select_argument_slot(nxt, move_focus=.true.)
         end if
         handled = .true.
      else if (key_code == KEY_DOWN) then
         if (scr%focused_idx >= 1 .and. scr%focused_idx <= n_form_widgets) then
            nxt = scr%focused_idx + 1
            do while (nxt <= n_form_widgets)
               if (scr%widgets(nxt)%item%focusable) exit
               nxt = nxt + 1
            end do
            if (nxt <= n_form_widgets) call select_argument_slot(nxt, move_focus=.true.)
         end if
         handled = .true.
      else if (key_code == KEY_LEFT) then
! Jump back to the left Argument Menu from non-text right-hand widgets
         if (scr%focused_idx >= 1 .and. scr%focused_idx <= n_form_widgets) then
            lidx = scr%find_idx('/arglist/')
            if (lidx > 0) call scr%set_focus(lidx)
            handled = .true.
         end if
      else if (key_code == KEY_SLEFT .or. key_code == KEY_SRIGHT) then
         call scroll_cmd_preview(merge(-10, 10, key_code == KEY_SLEFT))
         handled = .true.
      else if (key_code == 11) then
         call on_alt_input()
         handled = .true.
      else if (key_code == 20) then ! Ctrl+T -> Switch TUI style
         call on_style_toggle()
         handled = .true.
      end if
      call update_cmd_preview()
   end subroutine on_tui_key

   subroutine on_tui_wheel(row, col, delta, handled)
      integer, intent(in)  :: row, col, delta
      logical, intent(out) :: handled
      integer              :: next_slot
      handled = .false.
      if (row == 1) then
         call scroll_cmd_preview(delta * 6)
         handled = .true.
         return
      end if
      if (row <= last_form_bot .and. n_form_widgets > 1) then
         next_slot = max(1, min(n_form_widgets, last_input_idx + delta))
         call select_argument_slot(next_slot, move_focus=.false.)
         handled = .true.
      end if
   end subroutine on_tui_wheel

   subroutine parse_csv_choices(csv, arr)
      character(len=*), intent(in)                :: csv
      character(len=64), allocatable, intent(out) :: arr(:)
      integer                                     :: p1, p2, n, cnt
      n = len_trim(csv)
      cnt = 1
      do p1 = 1, n
         if (csv(p1:p1) == ',') cnt = cnt + 1
      end do
      allocate(arr(cnt))
      p1 = 1; cnt = 0
      do
         p2 = index(csv(p1:n), ',')
         cnt = cnt + 1
         if (p2 == 0) then
            arr(cnt) = adjustl(csv(p1:n))
            exit
         else
            arr(cnt) = adjustl(csv(p1:p1+p2-2))
            p1 = p1 + p2
         end if
      end do
   end subroutine parse_csv_choices

   subroutine on_run(); call scr%quit(); end subroutine

   subroutine on_stop(); abort_program = .true.; call scr%quit(); end subroutine

   subroutine on_shell(); want_shell = .true.; call scr%quit(); end subroutine

   subroutine on_more_toggle()
      integer :: idx
      show_more_btns = .not. show_more_btns
      call layout_widgets(scr%term_rows, scr%term_cols)
      if (show_more_btns) then
         idx = scr%find_idx('/btn_color/')
      else
         idx = scr%find_idx('/btn_run/')
      end if
      if (idx > 0) call scr%set_focus(idx)
   end subroutine on_more_toggle

   subroutine on_color_toggle()
      global_monochrome = .not. global_monochrome
      scr%monochrome = global_monochrome
      if (allocated(scr%prev_buf%cells)) deallocate(scr%prev_buf%cells)
   end subroutine on_color_toggle

   subroutine on_capture()
      character(len=32) :: fname
      integer           :: seq, didx
      logical           :: exists
      do seq = 1, 999
         write(fname, '("tui_capture_", I3.3, ".ansi")') seq
         inquire(file=trim(fname), exist=exists)
         if (.not. exists) exit
      end do
      call scr%dump_ansi(trim(fname))
      didx = scr%find_idx('/desc/')
      if (didx > 0) then
         select type (tb => scr%widgets(didx)%item)
          type is (textbox_t)
            call tb%set_text(' Saved screenshot: ' // trim(fname))
         end select
      end if
   end subroutine on_capture

   subroutine on_help_toggle()
      if (size(clean_help) == 0) return
      show_help = .not. show_help
      call layout_widgets(scr%term_rows, scr%term_cols)
      call sync_help_to_slot(last_input_idx)
   end subroutine on_help_toggle

   subroutine on_help_prev()
      integer :: hidx
      hidx = scr%find_idx('/help/')
      if (hidx > 0) then
         select type (lg => scr%widgets(hidx)%item)
          type is (textlog_t)
            lg%scroll_offset = max(0, lg%scroll_offset - max(1, lg%height - 3))
         end select
      end if
   end subroutine on_help_prev

   subroutine on_help_next()
      integer :: hidx
      hidx = scr%find_idx('/help/')
      if (hidx > 0) then
         select type (lg => scr%widgets(hidx)%item)
          type is (textlog_t)
            if (allocated(lg%lines)) then
               lg%scroll_offset = min(max(0, size(lg%lines) - max(1, lg%height - 2)), &
                  lg%scroll_offset + max(1, lg%height - 3))
            end if
         end select
      end if
   end subroutine on_help_next

   subroutine update_cmd_preview()
      integer                       :: i, cidx
      character(len=:), allocatable :: cmd_str, cur_val, pos_val
      cidx = scr%find_idx('/cmd/')
      if (cidx <= 0) return
      cmd_str = ' $ ' // base_cmd
      pos_val = ''
      do i = 1, size(meta)
         if (meta(i)%hide .or. meta(i)%readonly .or. meta(i)%secret) cycle
         if (meta(i)%spec_idx == 0) then
            pos_val = trim(adjustl(scr%get_value('unnamed')))
         else if (len_trim(meta(i)%choices) > 0) then
            cur_val = trim(scr%get_selected_text(trim(meta(i)%arg)))
            if (meta(i)%ftype == TYPE_STR) cur_val = quote_cli_str(cur_val)
            if (cur_val /= meta(i)%init_val) then
               cmd_str = cmd_str // ' --' // trim(meta(i)%arg) // ' ' // cur_val
            end if
         else if (meta(i)%ftype == TYPE_BOOL) then
            cur_val = merge('T', 'F', scr%get_checked(trim(meta(i)%arg)))
            if (cur_val /= meta(i)%init_val) then
               if (cur_val == 'T') then
                  cmd_str = cmd_str // ' --' // trim(meta(i)%arg)
               else
                  cmd_str = cmd_str // ' --' // trim(meta(i)%arg) // ' F'
               end if
            end if
         else if (meta(i)%ftype == TYPE_STR) then
            cur_val = scr%get_value(trim(meta(i)%arg))
            if (len_trim(cur_val) == 0) cur_val = ' '
            cur_val = quote_cli_str(cur_val)
            if (cur_val /= meta(i)%init_val) then
               cmd_str = cmd_str // ' --' // trim(meta(i)%arg) // ' ' // cur_val
            end if
         else
            cur_val = trim(adjustl(scr%get_value(trim(meta(i)%arg))))
            if (len(cur_val) == 0) cur_val = '0'
            if (cur_val /= meta(i)%init_val) then
               cmd_str = cmd_str // ' --' // trim(meta(i)%arg) // ' ' // cur_val
            end if
         end if
      end do
      if (len_trim(pos_val) > 0) cmd_str = cmd_str // ' ' // pos_val
      select type (tb => scr%widgets(cidx)%item)
       type is (textbox_t)
         call tb%set_text(cmd_str)
         tb%scroll_offset = max(0, min(max(0, len(cmd_str) - tb%width), tb%scroll_offset))
      end select
   end subroutine update_cmd_preview

   pure function join_tokens(arr, start_idx) result(res)
      character(len=*), intent(in)  :: arr(:)
      integer, intent(in), optional :: start_idx
      character(len=:), allocatable :: res
      integer                       :: i, first
      first = 1
      if (present(start_idx)) first = start_idx
      res = ''
      do i = first, size(arr)
         if (len_trim(arr(i)) == 0) cycle
         if (len(res) > 0) res = res // ' '
         if (index(trim(arr(i)), ' ') > 0) then
            res = res // '"' // trim(arr(i)) // '"'
         else
            res = res // trim(arr(i))
         end if
      end do
   end function join_tokens

   subroutine split_tokens(line, arr)
      character(len=*), intent(in)               :: line
      character(len=:), allocatable, intent(out) :: arr(:)
      integer                                    :: i, n, cnt, start_p, max_w
      logical                                    :: in_q
      character(len=256), allocatable            :: tmp(:)
      n = len_trim(line)
      if (n == 0) then
         allocate(character(len=0) :: arr(0))
         return
      end if
      allocate(tmp(n))
      cnt = 0; i = 1; max_w = 1
      do while (i <= n)
         do while (i <= n)
            if (line(i:i) /= ' ') exit
            i = i + 1
         end do
         if (i > n) exit
         in_q = .false.
         if (line(i:i) == '"') then
            in_q = .true.; i = i + 1
         end if
         start_p = i
         do while (i <= n)
            if (in_q .and. line(i:i) == '"') exit
            if (.not. in_q .and. line(i:i) == ' ') exit
            i = i + 1
         end do
         cnt = cnt + 1
         tmp(cnt) = line(start_p:i-1)
         max_w = max(max_w, len_trim(tmp(cnt)))
         if (in_q .and. i <= n) i = i + 1
      end do
      allocate(character(len=max_w) :: arr(cnt))
      do i = 1, cnt
         arr(i) = trim(tmp(i))
      end do
   end subroutine split_tokens

   pure function quote_cli_str(s) result(q)
      character(len=*), intent(in)  :: s
      character(len=:), allocatable :: q
      integer                       :: k
      q = '"'
      do k = 1, len(s)
         if (s(k:k) == '"') then
            q = q // '""'
         else
            q = q // s(k:k)
         end if
      end do
      q = q // '"'
   end function quote_cli_str


   subroutine add_pill_btn(c, w, lbl, cb, fg, id)
      integer, intent(in)              :: c, w, fg
      character(len=*), intent(in)     :: lbl, id
      procedure(button_callback_iface) :: cb
      type(button_t)                   :: btn
      call btn%init(row=24, col=c, width=w, label=lbl, on_click=cb, fg_color=fg, id=id)
      btn%inline = .true.
      btn%height = 1
      call scr%add_widget(btn)
   end subroutine add_pill_btn


   subroutine add_tui_buttons()
      call add_pill_btn(2,  9,  'Run',     on_run,          COLOR_GREEN,  '/btn_run/')
      call add_pill_btn(12, 10, 'Stop',    on_stop,         COLOR_RED,    '/btn_stop/')
      call add_pill_btn(23, 10, 'Help',    on_help_toggle,  COLOR_CYAN,   '/btn_help/')
      call add_pill_btn(34, 10, 'Prev',    on_help_prev,    COLOR_CYAN,   '/btn_prev/')
      call add_pill_btn(45, 10, 'Next',    on_help_next,    COLOR_CYAN,   '/btn_next/')
      call add_pill_btn(56, 9,  'Pad',     on_alt_input,    COLOR_CYAN,   '/btn_pad/')
      call add_pill_btn(66, 10, 'More',    on_more_toggle,  COLOR_YELLOW, '/btn_more/')
      call add_pill_btn(2,  12, 'Color',   on_color_toggle, COLOR_CYAN,   '/btn_color/')
      call add_pill_btn(15, 12, 'Theme',   on_theme_cycle,  COLOR_CYAN,   '/btn_theme/')
      call add_pill_btn(28, 12, 'Shell',   on_shell,        COLOR_YELLOW, '/btn_shell/')
      call add_pill_btn(41, 14, 'Capture', on_capture,      COLOR_GREEN,  '/btn_cap/')
      call add_pill_btn(56, 12, 'Style',   on_style_toggle, COLOR_CYAN,   '/btn_style/')
      call add_pill_btn(69, 10, 'Back',    on_more_toggle,  COLOR_YELLOW, '/btn_back/')
   end subroutine add_tui_buttons

   subroutine on_theme_cycle()
      integer :: i, didx
      select case (trim(global_theme%name))
       case ('dark');  call set_theme('mc')
       case ('mc');    call set_theme('light')
       case ('light'); call set_theme('terminal')
       case default;   call set_theme('dark')
      end select
      do i = 1, size(scr%widgets)
         associate (w => scr%widgets(i)%item)
            if (w%id == ucs4_'/cmd/' .or. w%id == ucs4_'/desc/') then
               w%bg_color = global_theme%bar_bg
               w%fg_color = global_theme%bar_fg
            else
               w%bg_color = global_theme%panel_bg
               if (i <= n_form_widgets .or. w%id == ucs4_'/arglist/' .or. w%id == ucs4_'/help/') then
                  w%fg_color = global_theme%text_fg
               end if
            end if
         end associate
      end do
      if (allocated(scr%prev_buf%cells)) deallocate(scr%prev_buf%cells)
      didx = scr%find_idx('/desc/')
      if (didx > 0) then
         select type (tb => scr%widgets(didx)%item)
          type is (textbox_t)
            call tb%set_text(' Theme: ' // trim(global_theme%name))
         end select
      end if
   end subroutine on_theme_cycle

   subroutine on_alt_input()
      integer :: fidx
      if (scr%focused_idx >= 1 .and. scr%focused_idx <= n_form_widgets) then
         last_input_idx = scr%focused_idx
      end if
      fidx = last_input_idx
      if (fidx < 1 .or. fidx > n_form_widgets) return
      select type (w => scr%widgets(fidx)%item)
       type is (inputbox_t)
         if (w%focusable) then
            want_alt_input = .true.
            call scr%quit()
         end if
      end select
   end subroutine on_alt_input


   subroutine launch_alt_input_for_focused()
      integer                       :: fidx, m, ios
      character(len=:), allocatable :: active_id, cur_str, new_str, p_label
      character(len=64)             :: num_buf
      real(real64)                  :: cur_num, new_num
      logical                       :: cancelled
      fidx = last_input_idx
      if (fidx < 1 .or. fidx > n_form_widgets) return
      call scr%set_focus(fidx)
      active_id = ucs4_to_utf8(scr%widgets(fidx)%item%id)
      do m = 1, size(meta)
         if (trim(meta(m)%arg) /= trim(active_id)) cycle
         p_label = trim(meta(m)%label)
         if (len_trim(meta(m)%description) > 0) then
            p_label = p_label // ': ' // trim(meta(m)%description)
         end if
         select type (ib => scr%widgets(fidx)%item)
          type is (inputbox_t)
            cur_str = ucs4_to_utf8(ib%value)
            if (meta(m)%widget_hint == 'file' .or. meta(m)%widget_hint == 'dir') then
               call virtual_file_input(prompt=p_label, result_path=new_str, &
                  initial_path=cur_str, select_dir=(meta(m)%widget_hint == 'dir'), &
                  cancelled=cancelled)
               if (.not. cancelled) then
                  ib%value = utf8_to_ucs4(new_str)
                  ib%cursor_pos = len(ib%value)
               end if
            else if (meta(m)%widget_hint == 'date' .or. meta(m)%widget_hint == 'datetime') then
               call virtual_date_input(prompt=p_label, result_date=new_str, &
                  initial_date=cur_str, with_time=(meta(m)%widget_hint == 'datetime'), &
                  cancelled=cancelled)
               if (.not. cancelled) then
                  ib%value = utf8_to_ucs4(new_str)
                  ib%cursor_pos = len(ib%value)
               end if
            else if (meta(m)%ftype == TYPE_NUM .and. .not. meta(m)%is_array) then
               read(cur_str, *, iostat=ios) cur_num
               if (ios /= 0) cur_num = 0.0_real64
               new_num = virtual_number_input(prompt=p_label, &
                  initial_val=cur_num, cancelled=cancelled)
               if (.not. cancelled) then
                  write(num_buf, '(G0.14)') new_num
                  num_buf = adjustl(num_buf)
                  if (index(num_buf, '.') > 0 .and. index(num_buf, 'E') == 0 .and. index(num_buf, 'e') == 0) then
                     ios = len_trim(num_buf)
                     do while (ios > 1 .and. num_buf(ios:ios) == '0')
                        num_buf(ios:ios) = ' '; ios = ios - 1
                     end do
                     if (ios > 1 .and. num_buf(ios:ios) == '.') num_buf(ios:ios) = ' '
                  end if
                  ib%value = utf8_to_ucs4(trim(num_buf))
                  ib%cursor_pos = len(ib%value)
               end if
            else
               call virtual_keyboard_input(prompt=p_label, &
                  result_text=new_str, initial_text=cur_str, &
                  multiline=.false., secret=meta(m)%secret, cancelled=cancelled)
               if (.not. cancelled) then
                  ib%value = utf8_to_ucs4(new_str)
                  ib%cursor_pos = len(ib%value)
               end if
            end if
         end select
         exit
      end do
   end subroutine launch_alt_input_for_focused

   subroutine cli2_tui_export_shell(prototype, help_text, unit_num, prefix, format)
      character(len=*), intent(in)           :: prototype
      character(len=*), intent(in), optional :: help_text(:)
      integer, intent(in), optional          :: unit_num
      character(len=*), intent(in), optional :: prefix
      character(len=*), intent(in), optional :: format
      type(cli_spec_t)                       :: spec
      character(len=:), allocatable          :: tokens(:), tok, kname, vstr
      character(len=:), allocatable          :: arr_vals(:)
      integer                                :: i, n, cnt, u, colon_pos
      logical                                :: lval
      u = merge(unit_num, output_unit, present(unit_num))
      call tokenize_prototype(prototype, tokens)
      n = size(tokens)
      cnt = 0
      i = 1
      do while (i <= n)
         tok = trim(tokens(i))
         if (tok == '--') exit
         if (len(tok) >= 2 .and. tok(1:1) == '-' .and. &
            index('0123456789.', tok(2:2)) == 0) then
            cnt = cnt + 1
            i = i + 2
         else
            i = i + 1
         end if
      end do
      allocate(spec%args(cnt))
      cnt = 0
      i = 1
      do while (i <= n)
         tok = trim(tokens(i))
         if (tok == '--') exit
         if (len(tok) >= 2 .and. tok(1:1) == '-' .and. &
            index('0123456789.', tok(2:2)) == 0) then
            cnt = cnt + 1
            if (tok(1:2) == '--') then
               kname = tok(3:)
            else
               kname = tok(2:)
            end if
            colon_pos = index(kname, ':')
            if (colon_pos > 0) kname = kname(1:colon_pos-1)
            spec%args(cnt)%name = kname
            vstr = ''
            if (i + 1 <= n) vstr = trim(adjustl(tokens(i + 1)))
            if (len(vstr) >= 2 .and. vstr(1:1) == '"' .and. vstr(len(vstr):len(vstr)) == '"') then
               spec%args(cnt)%kind = 'S'
               spec%args(cnt)%is_array = .false.
               spec%args(cnt)%val = quote_cli_str(sget(kname))
            else if (vstr == 'T' .or. vstr == 'F' .or. vstr == 't' .or. vstr == 'f') then
               spec%args(cnt)%kind = 'L'
               spec%args(cnt)%is_array = .false.
               lval = lget(kname)
               spec%args(cnt)%val = merge('T', 'F', lval)
            else
               spec%args(cnt)%kind = 'R'
               spec%args(cnt)%is_array = (index(vstr, ',') > 0 .or. index(vstr, ':') > 0 .or. vstr == '[]')
               arr_vals = sgets(kname)
               spec%args(cnt)%val = join_csv_tokens(arr_vals)
            end if
            i = i + 2
         else
            i = i + 1
         end if
      end do
      spec%cmd = 'getargs'
      if (allocated(unnamed)) then
         allocate(character(len=max(1, len(unnamed))) :: spec%unnamed(size(unnamed)))
         spec%unnamed = unnamed
      else
         allocate(character(len=0) :: spec%unnamed(0))
      end if
      if (present(help_text)) then
         allocate(character(len=max(1, len(help_text))) :: spec%help(size(help_text)))
         spec%help = help_text
      else
         allocate(character(len=0) :: spec%help(0))
      end if
      call init_metadata(spec)
      if (size(spec%help) > 0) call parse_help_and_metadata(spec%help)
      call cli2_tui_write_shell(spec, unit_num=u, prefix=prefix, format=format)
   end subroutine cli2_tui_export_shell


   subroutine cli2_tui_write_shell(spec, unit_num, prefix, format)
      type(cli_spec_t), intent(in)           :: spec
      integer, intent(in), optional          :: unit_num
      character(len=*), intent(in), optional :: prefix
      character(len=*), intent(in), optional :: format
      integer                                :: u, i, k, j, vis_cnt, emitted
      character(len=:), allocatable          :: pfx, fmt, var_name, raw_val, unq_val
      character(len=:), allocatable          :: tokens(:)

      u   = merge(unit_num, output_unit, present(unit_num))
      pfx = merge(prefix, '', present(prefix))
      fmt = 'bash'
      if (present(format)) then
         if (len_trim(format) > 0) fmt = trim(adjustl(format))
      end if

      if (.not. allocated(meta)) then
         call init_metadata(spec)
         if (allocated(spec%help) .and. size(spec%help) > 0) then
            call parse_help_and_metadata(spec%help)
         end if
      end if

      if (fmt == 'json' .or. fmt == 'JSON') then
         vis_cnt = count(.not. meta%hide)
         emitted = 0
         write(u, '(A)') '{'
         do i = 1, size(meta)
            if (meta(i)%hide) cycle
            emitted = emitted + 1
            k = meta(i)%spec_idx
            if (k == 0) then
               var_name = sanitize_sh_ident(pfx // 'unnamed')
               write(u, '(A)', advance='no') '  ' // json_quote(var_name) // ': ['
               if (allocated(spec%unnamed)) then
                  do j = 1, size(spec%unnamed)
                     if (j > 1) write(u, '(A)', advance='no') ', '
                     write(u, '(A)', advance='no') json_quote(trim(spec%unnamed(j)))
                  end do
               end if
               write(u, '(A)') merge('],', '] ', emitted < vis_cnt)
               cycle
            end if
            var_name = sanitize_sh_ident(pfx // trim(meta(i)%arg))
            raw_val  = trim(adjustl(spec%args(k)%val))
            if (spec%args(k)%is_array) then
               if (meta(i)%ftype == TYPE_STR) then
                  call split_tokens(unquote_cli_str(raw_val), tokens)
               else
                  call split_csv_or_space(raw_val, tokens)
               end if
               write(u, '(A)', advance='no') '  ' // json_quote(var_name) // ': ['
               do j = 1, size(tokens)
                  if (j > 1) write(u, '(A)', advance='no') ', '
                  if (meta(i)%ftype == TYPE_STR) then
                     write(u, '(A)', advance='no') json_quote(trim(tokens(j)))
                  else if (meta(i)%ftype == TYPE_BOOL) then
                     write(u, '(A)', advance='no') trim(merge('true ', 'false', &
                        trim(tokens(j)) == 'T' .or. trim(tokens(j)) == 't'))
                  else
                     write(u, '(A)', advance='no') trim(tokens(j))
                  end if
               end do
               write(u, '(A)') merge('],', '] ', emitted < vis_cnt)
            else
               if (meta(i)%ftype == TYPE_STR) then
                  unq_val = json_quote(unquote_cli_str(raw_val))
               else if (meta(i)%ftype == TYPE_BOOL) then
                  unq_val = trim(merge('true ', 'false', raw_val == 'T' .or. raw_val == 't'))
               else
                  unq_val = raw_val
               end if
               write(u, '(A)') '  ' // json_quote(var_name) // ': ' // unq_val // &
                  merge(',', ' ', emitted < vis_cnt)
            end if
         end do
         write(u, '(A)') '}'
         return
      end if

      if (fmt == 'toml' .or. fmt == 'TOML') then
         do i = 1, size(meta)
            if (meta(i)%hide) cycle
            k = meta(i)%spec_idx
            if (k == 0) then
               var_name = sanitize_sh_ident(pfx // 'unnamed')
               write(u, '(A)', advance='no') var_name // ' = ['
               if (allocated(spec%unnamed)) then
                  do j = 1, size(spec%unnamed)
                     if (j > 1) write(u, '(A)', advance='no') ', '
                     write(u, '(A)', advance='no') json_quote(trim(spec%unnamed(j)))
                  end do
               end if
               write(u, '(A)') ']'
               cycle
            end if
            var_name = sanitize_sh_ident(pfx // trim(meta(i)%arg))
            raw_val  = trim(adjustl(spec%args(k)%val))
            if (spec%args(k)%is_array) then
               if (meta(i)%ftype == TYPE_STR) then
                  call split_tokens(unquote_cli_str(raw_val), tokens)
               else
                  call split_csv_or_space(raw_val, tokens)
               end if
               write(u, '(A)', advance='no') var_name // ' = ['
               do j = 1, size(tokens)
                  if (j > 1) write(u, '(A)', advance='no') ', '
                  if (meta(i)%ftype == TYPE_STR) then
                     write(u, '(A)', advance='no') json_quote(trim(tokens(j)))
                  else if (meta(i)%ftype == TYPE_BOOL) then
                     write(u, '(A)', advance='no') trim(merge('true ', 'false', &
                        trim(tokens(j)) == 'T' .or. trim(tokens(j)) == 't'))
                  else
                     write(u, '(A)', advance='no') trim(tokens(j))
                  end if
               end do
               write(u, '(A)') ']'
            else
               if (meta(i)%ftype == TYPE_STR) then
                  unq_val = json_quote(unquote_cli_str(raw_val))
               else if (meta(i)%ftype == TYPE_BOOL) then
                  unq_val = trim(merge('true ', 'false', raw_val == 'T' .or. raw_val == 't'))
               else
                  unq_val = raw_val
               end if
               write(u, '(A)') var_name // ' = ' // unq_val
            end if
         end do
         return
      end if

      ! Default: bash declare statements
      do i = 1, size(meta)
         if (meta(i)%hide) cycle
         k = meta(i)%spec_idx
         if (k == 0) then
            var_name = sanitize_sh_ident(pfx // 'unnamed')
            write(u, '(A)', advance='no') 'declare -a ' // var_name // '=('
            if (allocated(spec%unnamed)) then
               do j = 1, size(spec%unnamed)
                  if (j > 1) write(u, '(A)', advance='no') ' '
                  write(u, '(A)', advance='no') sh_single_quote(trim(spec%unnamed(j)))
               end do
            end if
            write(u, '(A)') ')'
            cycle
         end if
         var_name = sanitize_sh_ident(pfx // trim(meta(i)%arg))
         raw_val  = trim(adjustl(spec%args(k)%val))
         if (spec%args(k)%is_array) then
            if (meta(i)%ftype == TYPE_STR) then
               unq_val = unquote_cli_str(raw_val)
               call split_tokens(unq_val, tokens)
            else
               call split_csv_or_space(raw_val, tokens)
            end if
            write(u, '(A)', advance='no') 'declare -a ' // var_name // '=('
            do j = 1, size(tokens)
               if (j > 1) write(u, '(A)', advance='no') ' '
               write(u, '(A)', advance='no') sh_single_quote(trim(tokens(j)))
            end do
            write(u, '(A)') ')'
         else
            if (meta(i)%ftype == TYPE_STR) then
               unq_val = unquote_cli_str(raw_val)
            else if (meta(i)%ftype == TYPE_BOOL) then
               unq_val = trim(merge('true ', 'false', raw_val == 'T' .or. raw_val == 't'))
            else
               unq_val = raw_val
            end if
            write(u, '(A)') 'declare -- ' // var_name // '=' // sh_single_quote(unq_val)
         end if
      end do
   end subroutine cli2_tui_write_shell

   pure function json_quote(s) result(out)
      character(len=*), intent(in)  :: s
      character(len=:), allocatable :: out
      integer                       :: i, cp
      out = '"'
      do i = 1, len(s)
         cp = iachar(s(i:i))
         select case (cp)
          case (34); out = out // '\"'
          case (92); out = out // '\\'
          case (8);  out = out // '\b'
          case (9);  out = out // '\t'
          case (10); out = out // '\n'
          case (13); out = out // '\r'
          case default
            out = out // s(i:i)
         end select
      end do
      out = out // '"'
   end function json_quote

   pure function sh_single_quote(s) result(out)
      character(len=*), intent(in)  :: s
      character(len=:), allocatable :: out
      integer                       :: i
      out = "'"
      do i = 1, len(s)
         if (s(i:i) == "'") then
            out = out // "'\\''"
         else
            out = out // s(i:i)
         end if
      end do
      out = out // "'"
   end function sh_single_quote


   pure function sanitize_sh_ident(s) result(id)
      character(len=*), intent(in)  :: s
      character(len=:), allocatable :: id
      integer                       :: i
      character(len=1)              :: ch
      id = ''
      do i = 1, len_trim(s)
         ch = s(i:i)
         select case (ch)
          case ('a':'z', 'A':'Z', '0':'9', '_')
            id = id // ch
          case default
            id = id // '_'
         end select
      end do
      if (len(id) == 0) id = 'arg'
      if (id(1:1) >= '0' .and. id(1:1) <= '9') id = '_' // id
   end function sanitize_sh_ident

   pure function unquote_cli_str(s) result(out)
      character(len=*), intent(in)  :: s
      character(len=:), allocatable :: out
      integer                       :: i, n
      n = len(s)
      if (n >= 2 .and. s(1:1) == '"' .and. s(n:n) == '"') then
         out = ''
         i = 2
         do while (i <= n - 1)
            if (s(i:i) == '"' .and. i + 1 <= n - 1) then
               if (s(i+1:i+1) == '"') then
                  out = out // '"'
                  i = i + 2
                  cycle
               end if
            end if
            out = out // s(i:i)
            i = i + 1
         end do
      else
         out = s
      end if
   end function unquote_cli_str

   subroutine split_csv_or_space(line, arr)
      character(len=*), intent(in)               :: line
      character(len=:), allocatable, intent(out) :: arr(:)
      character(len=len(line))                   :: norm
      integer                                    :: i
      norm = line
      do i = 1, len(norm)
         if (norm(i:i) == ',') norm(i:i) = ' '
      end do
      call split_tokens(norm, arr)
   end subroutine split_csv_or_space

   subroutine tokenize_prototype(line, arr)
      character(len=*), intent(in)               :: line
      character(len=:), allocatable, intent(out) :: arr(:)
      integer                                    :: i, n, cnt, start_p, max_w
      logical                                    :: in_q
      character(len=512), allocatable            :: tmp(:)
      n = len_trim(line)
      if (n == 0) then
         allocate(character(len=0) :: arr(0))
         return
      end if
      allocate(tmp(n))
      cnt = 0; i = 1; max_w = 1
      do while (i <= n)
         do while (i <= n)
            if (line(i:i) /= ' ' .and. line(i:i) /= '=') exit
            i = i + 1
         end do
         if (i > n) exit
         in_q = .false.
         start_p = i
         do while (i <= n)
            if (line(i:i) == '"') then
               if (in_q .and. i + 1 <= n) then
                  if (line(i+1:i+1) == '"') then
                     i = i + 2
                     cycle
                  end if
               end if
               in_q = .not. in_q
            else if (.not. in_q .and. (line(i:i) == ' ' .or. line(i:i) == '=')) then
               exit
            end if
            i = i + 1
         end do
         cnt = cnt + 1
         tmp(cnt) = line(start_p:i-1)
         max_w = max(max_w, len_trim(tmp(cnt)))
      end do
      allocate(character(len=max_w) :: arr(cnt))
      do i = 1, cnt
         arr(i) = trim(tmp(i))
      end do
   end subroutine tokenize_prototype

   pure function join_csv_tokens(arr) result(res)
      character(len=*), intent(in)  :: arr(:)
      character(len=:), allocatable :: res
      integer                       :: i
      res = ''
      do i = 1, size(arr)
         if (len_trim(arr(i)) == 0) cycle
         if (len(res) > 0) res = res // ','
         res = res // trim(arr(i))
      end do
   end function join_csv_tokens

   subroutine on_style_toggle()
      switch_style_requested = .true.
      call scr%quit()
   end subroutine on_style_toggle

   subroutine scroll_cmd_preview(delta)
      integer, intent(in) :: delta
      integer             :: cidx, max_off
      cidx = scr%find_idx('/cmd/')
      if (cidx <= 0) return
      select type (tb => scr%widgets(cidx)%item)
       type is (textbox_t)
         if (allocated(tb%content)) then
            max_off = max(0, len(tb%content) - tb%width)
            tb%scroll_offset = max(0, min(max_off, tb%scroll_offset + delta))
         end if
      end select
   end subroutine scroll_cmd_preview

end module M_tui
