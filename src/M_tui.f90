module M_tui
   use, intrinsic :: iso_fortran_env, only : output_unit, input_unit
   use M_boxes
   implicit none
   private
   public :: cli2_tui_menu

   integer, parameter :: TYPE_BOOL = 1, TYPE_STR = 2, TYPE_NUM = 3

   type :: arg_meta_t
      integer            :: dict_idx    = 0
      character(len=64)  :: arg         = ''
      character(len=64)  :: label       = ''
      character(len=128) :: description = ''
      character(len=256) :: choices     = ''
      integer            :: order       = 9999
      integer            :: help_line   = 1
      logical            :: hide        = .false.
      logical            :: secret      = .false.
      logical            :: readonly    = .false.
      integer            :: ftype       = TYPE_NUM
   end type arg_meta_t

   type(screen_t), target, save          :: scr
   type(arg_meta_t), allocatable, save   :: meta(:)
   character(len=256), allocatable, save :: clean_help(:)
   logical, save                         :: structured_help = .false.
   logical, save                         :: show_help       = .false.
   logical, save                         :: abort_program   = .false.
   logical, save                         :: want_shell      = .false.
   integer, save                         :: form_scroll     = 0
   integer, save                         :: n_form_widgets  = 0

contains

   subroutine cli2_tui_menu(labels, values, help)
      character(len=*), intent(in)                 :: labels(*)
      character(len=:), intent(inout), allocatable :: values(:)
      character(len=*), intent(in), optional       :: help(:)

      integer :: i, k, n_total, exit_stat
      character(len=:), allocatable :: raw_val
      character(len=256) :: shell_cmd

      n_total = size(values)
      if (n_total == 0) return

      call init_metadata(labels, values, n_total)
      if (present(help)) then
         call parse_help_and_metadata(help)
      else
         if (allocated(clean_help)) deallocate(clean_help)
         allocate(clean_help(0))
      end if
      call sort_metadata_by_order()

      show_help     = (size(clean_help) > 0)
      form_scroll   = 0
      abort_program = .false.

      scr = screen_t()
      scr%on_resize => layout_widgets

      call build_widgets(values)
      call layout_widgets(scr%term_rows, scr%term_cols)
      call sync_help_to_focused()

      do
         want_shell = .false.
         call scr%run_loop()
         if (.not. want_shell) exit

         write(output_unit, '(A)', advance='no') "Shell command (or ENTER for subshell): "
         flush(output_unit)
         read(input_unit, '(A)') shell_cmd
         if (len_trim(shell_cmd) == 0) shell_cmd = "${SHELL:-/bin/sh}"
         call execute_command_line(trim(shell_cmd), wait=.true., exitstat=exit_stat)
         write(output_unit, '(/, A)', advance='no') "Press ENTER to return to TUI..."
         flush(output_unit)
         read(input_unit, '(A)')
      end do

      if (abort_program) stop 'Stopped by user from TUI'

      do i = 1, size(meta)
         if (meta(i)%hide .or. meta(i)%readonly) cycle
         k = meta(i)%dict_idx
         if (len_trim(meta(i)%choices) > 0) then
            raw_val = trim(scr%get_selected_text(trim(meta(i)%arg)))
            if (meta(i)%ftype == TYPE_STR) then
               values(k) = '"' // raw_val // '"'
            else
               values(k) = raw_val
            end if
         else if (meta(i)%ftype == TYPE_BOOL) then
            values(k) = merge('T', 'F', scr%get_checked(trim(meta(i)%arg)))
         else if (meta(i)%ftype == TYPE_STR) then
            raw_val = scr%get_value(trim(meta(i)%arg))
            if (len_trim(raw_val) == 0) raw_val = ' '
            values(k) = '"' // raw_val // '"'
         else
            raw_val = trim(scr%get_value(trim(meta(i)%arg)))
            if (len(raw_val) == 0) raw_val = '0'
            values(k) = raw_val
         end if
      end do
   end subroutine cli2_tui_menu

   subroutine init_metadata(labels, values, n_total)
      character(len=*), intent(in) :: labels(*)
      character(len=*), intent(in) :: values(:)
      integer, intent(in)          :: n_total
      integer :: i, idx
      character(len=:), allocatable :: key, s

      if (allocated(meta)) deallocate(meta)
      allocate(meta(n_total))

      do i = 1, n_total
         idx = n_total - i + 1
         key = trim(labels(idx))
         meta(i)%dict_idx = idx
         meta(i)%arg      = key
         meta(i)%label    = key
         meta(i)%order    = 1000 + i

         select case (key)
          case ('edit', 'help', 'version', 'usage')
            meta(i)%hide = .true.
         end select

         s = trim(adjustl(values(idx)))
         if (len(s) >= 2 .and. s(1:1) == '"' .and. s(len(s):len(s)) == '"') then
            meta(i)%ftype = TYPE_STR
         else if (s == 'T' .or. s == 'F' .or. s == 't' .or. s == 'f') then
            meta(i)%ftype = TYPE_BOOL
         else
            meta(i)%ftype = TYPE_NUM
         end if
      end do
   end subroutine init_metadata

   subroutine parse_help_and_metadata(help)
      character(len=*), intent(in) :: help(:)
      integer :: i, m, ios, clean_cnt, sp
      character(len=:), allocatable :: line, rest, nml_str

      character(len=64)  :: arg, label
      character(len=128) :: description
      character(len=256) :: choices
      integer            :: order
      logical            :: hide, secret, readonly
      namelist /help_nml/ arg, label, description, choices, order, hide, secret, readonly

      structured_help = .false.
      if (allocated(clean_help)) deallocate(clean_help)
      allocate(clean_help(size(help)))
      clean_cnt = 0

      do i = 1, size(help)
         line = adjustl(help(i))
         if (len_trim(line) == 0) cycle
         if (index(line, '.help') == 1) structured_help = .true.
         exit
      end do

      do i = 1, size(help)
         line = adjustl(help(i))
         if (structured_help .and. index(line, '.help') == 1) then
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
                  nml_str = '&help_nml arg="' // rest(1:sp-1) // '" ' // trim(rest(sp+1:)) // ' /'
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
                  clean_help(clean_cnt) = '--- ' // trim(arg) // ': ' // trim(description) // ' ---'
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
      integer :: i, j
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

   subroutine build_widgets(values)
      character(len=*), intent(in) :: values(:)
      integer :: i, k
      character(len=:), allocatable :: raw_val, clean_val, box_title
      character(len=64), allocatable :: choice_arr(:)
      type(textbox_t)  :: desc_box
      type(inputbox_t) :: inp_box
      type(checkbox_t) :: chk_box
      type(dropdown_t) :: dd_box
      type(textlog_t)  :: hlp_log
      type(button_t)   :: btn

      n_form_widgets = 0
      do i = 1, size(meta)
         if (meta(i)%hide) cycle
         k = meta(i)%dict_idx
         raw_val = trim(adjustl(values(k)))
         box_title = trim(meta(i)%label)
         n_form_widgets = n_form_widgets + 1

         if (len_trim(meta(i)%choices) > 0) then
            call parse_csv_choices(meta(i)%choices, choice_arr)
            call dd_box%init(row=1, col=2, width=76, title=box_title, &
               options=choice_arr, id=trim(meta(i)%arg))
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
            if (meta(i)%ftype == TYPE_STR .and. len(raw_val) >= 2) then
               clean_val = raw_val(2:len(raw_val)-1)
            else
               clean_val = raw_val
            end if
            call inp_box%init(row=1, col=2, width=76, title=box_title, &
               initial_val=clean_val, id=trim(meta(i)%arg))
            inp_box%focusable = .not. meta(i)%readonly
            inp_box%secret = meta(i)%secret
            inp_box%on_focus => sync_help_to_focused
            call scr%add_widget(inp_box)
         end if
      end do
      call desc_box%init(row=11, col=2, width=76, height=1, title='', &
         text='', fg_color=COLOR_YELLOW, borderless=.true., id='/desc/')
      call scr%add_widget(desc_box)
      call hlp_log%init(row=12, col=2, width=76, height=9, &
         title='Help (PgUp/PgDn)', id='/help/')
      hlp_log%word_wrap = .false.
      do i = 1, size(clean_help)
         call hlp_log%append(trim(clean_help(i)))
      end do
      call scr%add_widget(hlp_log)
      call btn%init(row=22, col=2, width=11, label='Run', &
         on_click=on_run, fg_color=COLOR_GREEN, id='/btn_run/')
      call scr%add_widget(btn)
      call btn%init(row=22, col=14, width=11, label='Stop', &
         on_click=on_stop, fg_color=COLOR_RED, id='/btn_stop/')
      call scr%add_widget(btn)
      call btn%init(row=22, col=26, width=11, label='Shell', &
         on_click=on_shell, fg_color=COLOR_YELLOW, id='/btn_shell/')
      call scr%add_widget(btn)
      call btn%init(row=22, col=38, width=10, label='Help', &
         on_click=on_help_toggle, fg_color=COLOR_CYAN, id='/btn_help/')
      call scr%add_widget(btn)
      call btn%init(row=22, col=49, width=15, label='Help Prev', &
         on_click=on_help_prev, fg_color=COLOR_CYAN, id='/btn_prev/')
      call scr%add_widget(btn)
      call btn%init(row=22, col=65, width=15, label='Help Next', &
         on_click=on_help_next, fg_color=COLOR_CYAN, id='/btn_next/')
      call scr%add_widget(btn)
   end subroutine build_widgets
   subroutine layout_widgets(rows, cols)
      integer, intent(in) :: rows, cols
      integer :: i, f_idx, r, desc_r, form_bottom, help_top, help_h, btn_r, field_w
      integer :: vis_slots, focused_slot
      btn_r = max(10, rows - 2)
      field_w = max(24, cols - 3)
      if (show_help) then
         help_h = max(5, (btn_r - 3) / 2)
         help_top = btn_r - help_h
         desc_r = help_top - 1
         form_bottom = desc_r - 1
      else
         help_h = 0
         help_top = btn_r
         desc_r = btn_r - 1
         form_bottom = desc_r - 1
      end if
      vis_slots = max(1, (form_bottom - 1) / 3)
! Keep the currently focused form widget inside the visible scroll window
      if (scr%focused_idx >= 1 .and. scr%focused_idx <= n_form_widgets) then
         focused_slot = scr%focused_idx - 1
         if (focused_slot < form_scroll) form_scroll = focused_slot
         if (focused_slot >= form_scroll + vis_slots) form_scroll = focused_slot - vis_slots + 1
      end if
      form_scroll = max(0, min(max(0, n_form_widgets - vis_slots), form_scroll))
      f_idx = 0
      r = 2
      do i = 1, size(scr%widgets)
         associate (w => scr%widgets(i)%item)
            if (w%id == ucs4_'/desc/') then
               w%row = desc_r; w%col = 2; w%width = field_w; w%visible = .true.
            else if (w%id == ucs4_'/help/') then
               w%row = help_top; w%col = 2; w%width = field_w; w%height = help_h
               w%visible = show_help
            else if (w%id == ucs4_'/btn_run/') then
               w%row = btn_r; w%col = 2; w%visible = .true.
            else if (w%id == ucs4_'/btn_stop/') then
               w%row = btn_r; w%col = 14; w%visible = .true.
            else if (w%id == ucs4_'/btn_shell/') then
               w%row = btn_r; w%col = 26; w%visible = .true.
            else if (w%id == ucs4_'/btn_help/') then
               w%row = btn_r; w%col = 38; w%visible = (size(clean_help) > 0)
            else if (w%id == ucs4_'/btn_prev/') then
               w%row = btn_r; w%col = 49; w%visible = show_help
            else if (w%id == ucs4_'/btn_next/') then
               w%row = btn_r; w%col = 65; w%visible = show_help
            else
               f_idx = f_idx + 1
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
   end subroutine layout_widgets

   subroutine sync_help_to_focused()
      integer :: fidx, hidx, didx, m, target_line
      character(len=:), allocatable :: active_id, desc_txt
      fidx = scr%focused_idx
      if (fidx < 1 .or. fidx > size(scr%widgets)) return
! Re-run layout if focus moved to an off-screen form widget
      if (fidx <= n_form_widgets) then
         call layout_widgets(scr%term_rows, scr%term_cols)
      end if
      active_id = ucs4_to_utf8(scr%widgets(fidx)%item%id)
      target_line = 0
      desc_txt = ''
      do m = 1, size(meta)
         if (trim(meta(m)%arg) == trim(active_id)) then
            target_line = meta(m)%help_line
            if (len_trim(meta(m)%description) > 0) then
               desc_txt = trim(meta(m)%arg) // ': ' // trim(meta(m)%description)
            else
               desc_txt = trim(meta(m)%arg)
            end if
            exit
         end if
      end do
      didx = scr%find_idx('/desc/')
      if (didx > 0) then
         select type (tb => scr%widgets(didx)%item)
          type is (textbox_t)
            call tb%set_text(desc_txt)
         end select
      end if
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
   subroutine parse_csv_choices(csv, arr)
      character(len=*), intent(in) :: csv
      character(len=64), allocatable, intent(out) :: arr(:)
      integer :: p1, p2, n, cnt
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

   subroutine on_help_toggle()
      if (size(clean_help) == 0) return
      show_help = .not. show_help
      call layout_widgets(scr%term_rows, scr%term_cols)
      if (show_help) call sync_help_to_focused()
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

end module M_tui
