module M_tui
   use, intrinsic :: iso_fortran_env, only : output_unit, input_unit, real64
   use, intrinsic :: iso_c_binding, only : c_int
   use M_CLI2, only : cli_spec_t
   use M_boxes
   use M_keyboard, only : virtual_keyboard_input
   use M_numpad,   only : virtual_number_input
   implicit none
   private
   public :: cli2_tui_menu
   public :: init_metadata, parse_help_and_metadata, &
      sort_metadata_by_order, split_tokens, join_tokens, &
      meta, clean_help, base_cmd

   integer, parameter :: TYPE_BOOL = 1, TYPE_STR = 2, TYPE_NUM = 3

   type :: arg_meta_t
      integer                       :: spec_idx    = 0
      character(len=64)             :: arg         = ''
      character(len=64)             :: label       = ''
      character(len=128)            :: description = ''
      character(len=256)            :: choices     = ''
      character(len=:), allocatable :: init_val
      integer                       :: order       = 9999
      integer                       :: help_line   = 1
      logical                       :: hide        = .false.
      logical                       :: secret      = .false.
      logical                       :: readonly    = .false.
      integer                       :: ftype       = TYPE_NUM
   end type arg_meta_t

   type(screen_t), target, save          :: scr
   type(arg_meta_t), allocatable, save   :: meta(:)
   character(len=256), allocatable, save :: clean_help(:)
   character(len=:), allocatable, save   :: base_cmd
   character(len=:), allocatable, save   :: saved_subcmd
   logical, save                         :: structured_help = .false.
   logical, save                         :: show_help       = .false.
   logical, save                         :: show_more_btns  = .false.
   logical, save                         :: abort_program   = .false.
   logical, save                         :: want_shell      = .false.
   logical, save                         :: want_alt_input  = .false.
   integer, save                         :: form_scroll     = 0
   integer, save                         :: n_form_widgets  = 0
   integer, save                         :: last_input_idx  = 1
   integer, save                         :: last_form_bot   = 10
   integer, save                         :: last_vis_slots  = 1

contains

   subroutine cli2_tui_menu(spec)
      type(cli_spec_t), intent(inout) :: spec

      integer                         :: i, k, n_total, exit_stat, btn_r, help_h, form_bot, vis_slots
      integer(c_int)                  :: tr, tc
      character(len=:), allocatable   :: raw_val
      character(len=256)              :: shell_cmd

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

      form_scroll    = 0
      show_more_btns = .false.
      abort_program  = .false.

      scr = screen_t()
      call get_term_size(tr, tc)
      if (tr > 0) scr%term_rows = int(tr)
      if (tc > 0) scr%term_cols = int(tc)
      scr%on_resize => layout_widgets
      scr%on_key    => on_tui_key
      scr%on_wheel  => on_tui_wheel

      call build_widgets(spec)

      if (size(clean_help) == 0) then
         show_help = .false.
      else
         btn_r     = max(10, scr%term_rows - 2)
         help_h    = max(5, (btn_r - 3) / 2)
         form_bot  = btn_r - help_h - 2
         vis_slots = max(1, (form_bot - 2) / 3)
         show_help = (n_form_widgets <= vis_slots)
      end if

      call layout_widgets(scr%term_rows, scr%term_cols)
      call sync_help_to_focused()

      do
         want_shell     = .false.
         want_alt_input = .false.
         call scr%run_loop()

         if (want_alt_input) then
            call launch_alt_input_for_focused()
            call update_cmd_preview()
            cycle
         end if

         if (.not. want_shell) exit

         write(scr%ui_unit, '(A)', advance='no') &
            "Shell command (or ENTER for subshell): "
         flush(scr%ui_unit)
         read(input_unit, '(A)') shell_cmd
         if (len_trim(shell_cmd) == 0) shell_cmd = "${SHELL:-/bin/sh}"
         call execute_command_line(trim(shell_cmd), wait=.true., exitstat=exit_stat)
         write(scr%ui_unit, '(/, A)', advance='no') &
            "Press ENTER to return to TUI..."
         flush(scr%ui_unit)
         read(input_unit, '(A)')
      end do

      if (abort_program) stop 'Stopped by user from TUI'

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

   subroutine sync_help_to_focused()
      integer                       :: fidx, hidx, m, target_line
      character(len=:), allocatable :: active_id

      fidx = scr%focused_idx
      if (fidx < 1 .or. fidx > size(scr%widgets)) return

      if (fidx <= n_form_widgets) then
         last_input_idx = fidx
         call layout_widgets(scr%term_rows, scr%term_cols)
      else
         call update_cmd_preview()
         call update_desc_box()
      end if

      active_id = ucs4_to_utf8(scr%widgets(fidx)%item%id)
      target_line = 0
      do m = 1, size(meta)
         if (trim(meta(m)%arg) == trim(active_id)) then
            target_line = meta(m)%help_line
            exit
         end if
      end do

      if (structured_help .and. show_help .and. target_line > 0) then
         hidx = scr%find_idx('/help/')
         if (hidx > 0) then
            select type (lg => scr%widgets(hidx)%item)
             type is (textlog_t)
               lg%scroll_offset = max(0, target_line - 1)
            end select
         end if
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
         meta(i)%arg      = key
         meta(i)%label    = key
         meta(i)%order    = 1000 + i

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
      meta(n_total + 1)%arg      = 'unnamed'
      meta(n_total + 1)%label    = 'unnamed'
      meta(n_total + 1)%order    = 9999
      meta(n_total + 1)%ftype    = TYPE_STR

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
      integer                       :: order
      logical                       :: hide, secret, readonly
      namelist /help_nml/ arg, label, description, choices, order, &
         hide, secret, readonly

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
            arg = ''; label = ''; description = ''; choices = ''
            order = -1; hide = .false.; secret = .false.; readonly = .false.

            rest = adjustl(line(6:))
            if (len(rest) > 0) then
               if (rest(1:1) == ',') rest = adjustl(rest(2:))
            end if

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
                     if (len_trim(label) > 0)       meta(m)%label       = trim(label)
                     if (len_trim(description) > 0) meta(m)%description = trim(description)
                     if (len_trim(choices) > 0)     meta(m)%choices     = trim(choices)
                     if (order >= 0)                meta(m)%order       = order
                     meta(m)%hide      = hide
                     meta(m)%secret    = secret
                     meta(m)%readonly  = readonly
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
      character(len=:), allocatable  :: raw_val, clean_val, box_title
      character(len=64), allocatable :: choice_arr(:)
      type(textbox_t)                :: cmd_box, desc_box
      type(inputbox_t)               :: inp_box
      type(checkbox_t)               :: chk_box
      type(dropdown_t)               :: dd_box
      type(textlog_t)                :: hlp_log
      type(button_t)                 :: btn

      n_form_widgets = 0
      do i = 1, size(meta)
         if (meta(i)%hide) cycle
         k = meta(i)%spec_idx
         if (k == 0) then
            raw_val = meta(i)%init_val
         else
            raw_val = trim(adjustl(spec%args(k)%val))
         end if
         box_title = trim(meta(i)%label)
         n_form_widgets = n_form_widgets + 1

         if (len_trim(meta(i)%choices) > 0) then
            call parse_csv_choices(meta(i)%choices, choice_arr)
            if (meta(i)%ftype == TYPE_STR .and. len(raw_val) >= 2) then
               clean_val = raw_val(2:len(raw_val)-1)
            else
               clean_val = raw_val
            end if
            call dd_box%init(row=1, col=2, width=76, title=box_title, &
               options=choice_arr, id=trim(meta(i)%arg))
            do j = 1, size(choice_arr)
               if (trim(choice_arr(j)) == trim(clean_val)) dd_box%selected = j
            end do
            dd_box%focusable = .not. meta(i)%readonly
            dd_box%on_focus => sync_help_to_focused
            call scr%add_widget(dd_box)
         else if (meta(i)%ftype == TYPE_BOOL) then
            call chk_box%init(row=1, col=2, width=76, label=box_title, &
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
            call inp_box%init(row=1, col=2, width=76, title=box_title, &
               initial_val=clean_val, id=trim(meta(i)%arg))
            inp_box%focusable = .not. meta(i)%readonly
            inp_box%secret    = meta(i)%secret
            inp_box%on_focus  => sync_help_to_focused
            call scr%add_widget(inp_box)
         end if
      end do

      call cmd_box%init(row=1, col=2, width=76, height=1, title='', &
         text=base_cmd, fg_color=COLOR_GREEN, borderless=.true., &
         id='/cmd/')
      call scr%add_widget(cmd_box)

      call desc_box%init(row=11, col=2, width=76, height=1, title='', &
         text='', fg_color=COLOR_YELLOW, borderless=.true., &
         id='/desc/')
      call scr%add_widget(desc_box)

      call hlp_log%init(row=12, col=2, width=76, height=9, &
         title='Help (PgUp/PgDn)', id='/help/')
      hlp_log%word_wrap = .false.
      do i = 1, size(clean_help)
         call hlp_log%append(trim(clean_help(i)))
      end do
      hlp_log%scroll_offset = 0
      call scr%add_widget(hlp_log)

      call add_tui_buttons()

   end subroutine build_widgets

   subroutine layout_widgets(rows, cols)
      integer, intent(in) :: rows, cols
      integer             :: i, f_idx, r, desc_r, form_bottom, help_top, help_h, btn_r, field_w
      integer             :: vis_slots, focused_slot
      logical             :: has_help, p_vis, s_vis

      btn_r   = max(10, rows - 2)
      field_w = max(24, cols - 3)
      has_help = (size(clean_help) > 0)

      if (show_help .and. has_help) then
         help_h      = max(5, (btn_r - 3) / 2)
         help_top    = btn_r - help_h
         desc_r      = help_top - 1
         form_bottom = desc_r - 1
      else
         help_h      = 0
         help_top    = btn_r
         desc_r      = btn_r - 1
         form_bottom = desc_r - 1
      end if

      vis_slots      = max(1, (form_bottom - 2) / 3)
      last_form_bot  = form_bottom
      last_vis_slots = vis_slots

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
               w%row = 1; w%col = 2; w%width = field_w
               w%visible = .true.; w%tab_stop = .false.
            else if (w%id == ucs4_'/desc/') then
               w%row = desc_r; w%col = 2; w%width = field_w
               w%visible = .true.; w%tab_stop = .false.
            else if (w%id == ucs4_'/help/') then
               w%row = help_top; w%col = 2; w%width = field_w; w%height = help_h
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
            else if (w%id == ucs4_'/btn_shell/') then
               w%row = btn_r; w%col = 15; w%visible = s_vis; w%tab_stop = s_vis
            else if (w%id == ucs4_'/btn_cap/') then
               w%row = btn_r; w%col = 28; w%visible = s_vis; w%tab_stop = s_vis
            else if (w%id == ucs4_'/btn_back/') then
               w%row = btn_r; w%col = 43; w%visible = s_vis; w%tab_stop = s_vis
            else
               f_idx = f_idx + 1
               w%tab_stop = .true.
               if (f_idx > form_scroll .and. f_idx <= form_scroll + vis_slots) then
                  w%visible = .true.
                  w%row = r
                  w%col = 2
                  w%width = field_w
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
      integer                       :: fidx, didx, m
      character(len=:), allocatable :: active_id, desc_txt
      character(len=32)             :: page_tag

      desc_txt = ''
      fidx = scr%focused_idx
      if (fidx >= 1 .and. fidx <= size(scr%widgets)) then
         active_id = ucs4_to_utf8(scr%widgets(fidx)%item%id)
         do m = 1, size(meta)
            if (trim(meta(m)%arg) == trim(active_id)) then
               if (len_trim(meta(m)%description) > 0) then
                  desc_txt = trim(meta(m)%label) // ': ' // trim(meta(m)%description)
               else
                  desc_txt = trim(meta(m)%label)
               end if
               exit
            end if
         end do
      end if

      if (n_form_widgets > last_vis_slots) then
         write(page_tag, '(" [", I0, "-", I0, "/", I0, "]")') &
            form_scroll + 1, min(n_form_widgets, form_scroll + last_vis_slots), &
            n_form_widgets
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
      handled = .false.
      if (key_code == KEY_UP) then
         if (scr%focused_idx > 1 .and. scr%focused_idx <= n_form_widgets) then
            call scr%set_focus(scr%focused_idx - 1)
         end if
         handled = .true.
      else if (key_code == KEY_DOWN) then
         if (scr%focused_idx >= 1 .and. scr%focused_idx < n_form_widgets) then
            call scr%set_focus(scr%focused_idx + 1)
         end if
         handled = .true.
      else if (key_code == 11) then
         call on_alt_input()
         handled = .true.
      end if
      call update_cmd_preview()
   end subroutine on_tui_key

   subroutine on_tui_wheel(row, col, delta, handled)
      integer, intent(in)  :: row, col, delta
      logical, intent(out) :: handled
      integer              :: max_scroll, first_vis, last_vis, target_idx

      handled = .false.
      if (row <= last_form_bot .and. n_form_widgets > last_vis_slots) then
         max_scroll = max(0, n_form_widgets - last_vis_slots)
         form_scroll = max(0, min(max_scroll, form_scroll + delta))
         first_vis = form_scroll + 1
         last_vis  = min(n_form_widgets, form_scroll + last_vis_slots)
         if (scr%focused_idx >= 1 .and. scr%focused_idx <= n_form_widgets) then
            if (scr%focused_idx < first_vis .or. scr%focused_idx > last_vis) then
               target_idx = max(first_vis, min(last_vis, scr%focused_idx))
               call scr%set_focus(target_idx)
               handled = .true.
               return
            end if
         end if
         call layout_widgets(scr%term_rows, scr%term_cols)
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
            call tb%set_text('Saved screenshot: ' // trim(fname))
         end select
      end if
   end subroutine on_capture

   subroutine on_help_toggle()
      if (size(clean_help) == 0) return
      show_help = .not. show_help
      call layout_widgets(scr%term_rows, scr%term_cols)
      call sync_help_to_focused()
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

      cmd_str = base_cmd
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
         do while (i <= n .and. line(i:i) == ' ')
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

   subroutine add_tui_buttons()
      type(button_t) :: btn
      ! Primary bar (76 columns)
      call btn%init(row=22, col=2,  width=9,  label='Run',   on_click=on_run,         fg_color=COLOR_GREEN,  id='/btn_run/')
      call scr%add_widget(btn)
      call btn%init(row=22, col=12, width=10, label='Stop',  on_click=on_stop,        fg_color=COLOR_RED,    id='/btn_stop/')
      call scr%add_widget(btn)
      call btn%init(row=22, col=23, width=10, label='Help',  on_click=on_help_toggle, fg_color=COLOR_CYAN,   id='/btn_help/')
      call scr%add_widget(btn)
      call btn%init(row=22, col=34, width=10, label='Prev',  on_click=on_help_prev,   fg_color=COLOR_CYAN,   id='/btn_prev/')
      call scr%add_widget(btn)
      call btn%init(row=22, col=45, width=10, label='Next',  on_click=on_help_next,   fg_color=COLOR_CYAN,   id='/btn_next/')
      call scr%add_widget(btn)
      call btn%init(row=22, col=56, width=9,  label='Pad',   on_click=on_alt_input,   fg_color=COLOR_CYAN,   id='/btn_pad/')
      call scr%add_widget(btn)
      call btn%init(row=22, col=66, width=10, label='More',  on_click=on_more_toggle, fg_color=COLOR_YELLOW, id='/btn_more/')
      call scr%add_widget(btn)

      ! Secondary bar (shown when [ More ] is active)
      call btn%init(row=22, col=2,  width=12, label='Color',   on_click=on_color_toggle, fg_color=COLOR_CYAN,   id='/btn_color/')
      call scr%add_widget(btn)
      call btn%init(row=22, col=15, width=12, label='Shell',   on_click=on_shell,        fg_color=COLOR_YELLOW, id='/btn_shell/')
      call scr%add_widget(btn)
      call btn%init(row=22, col=28, width=14, label='Capture', on_click=on_capture,      fg_color=COLOR_GREEN,  id='/btn_cap/')
      call scr%add_widget(btn)
      call btn%init(row=22, col=43, width=11, label='Back',    on_click=on_more_toggle,  fg_color=COLOR_YELLOW, id='/btn_back/')
      call scr%add_widget(btn)
   end subroutine add_tui_buttons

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
            if (meta(m)%ftype == TYPE_NUM) then
               read(cur_str, *, iostat=ios) cur_num
               if (ios /= 0) cur_num = 0.0_real64
               new_num = virtual_number_input(prompt=p_label, &
                  initial_val=cur_num, cancelled=cancelled)
               if (.not. cancelled) then
                  write(num_buf, '(G0.14)') new_num
                  ib%value = utf8_to_ucs4(trim(adjustl(num_buf)))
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

end module M_tui
