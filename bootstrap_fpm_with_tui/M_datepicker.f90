!> Calendar & Date-Time Picker
!
!  * *Interactive monthly grid*: Click any day cell (or use |←|/|→|/|↑|/|
!    ↓| arrows) to select a date.
!  * *Fast navigation*: |< Yr|, |< Mo|, |Today|, |Mo >|, |Yr >| buttons
!    (plus |PgUp|/|PgDn| for months, |[| / |]| for years).
!  * *Optional time controls* (|with_time=.true.| or |type="datetime"|):
!    |H-|/|H+|, |M-|/|M+|, |S-|/|S+| buttons to adjust |HH:MM:SS| and
!    output ISO-8601 |YYYY-MM-DDTHH:MM:SS| (or |YYYY-MM-DD| in date-only
!    mode).
!
module M_datepicker
   use M_boxes
   implicit none
   private
   public :: virtual_date_input

   type, extends(widget_t) :: calgrid_t
      integer :: year = 2026
      integer :: month = 1
      integer :: day = 1
   contains
      procedure :: handle_key   => cg_handle_key
      procedure :: handle_mouse => cg_handle_mouse
      procedure :: draw         => cg_draw
   end type calgrid_t

   type(screen_t), target, save :: dp_app
   integer, save :: sel_year = 2026, sel_month = 1, sel_day = 1
   integer, save :: sel_hour = 0, sel_min = 0, sel_sec = 0
   logical, save :: include_time = .false.
   logical, save :: accepted = .false.

   character(len=9), parameter :: MONTH_NAMES(12) = [ &
      "January  ", "February ", "March    ", "April    ", &
      "May      ", "June     ", "July     ", "August   ", &
      "September", "October  ", "November ", "December " ]

contains

   !> Interactive modal calendar & date-time picker returning YYYY-MM-DD or YYYY-MM-DDTHH:MM:SS.
   subroutine virtual_date_input(prompt, result_date, initial_date, with_time, cancelled)
      character(len=*), intent(in)               :: prompt
      character(len=:), allocatable, intent(out) :: result_date
      character(len=*), intent(in), optional     :: initial_date
      logical, intent(in), optional              :: with_time
      logical, intent(out), optional             :: cancelled

      type(textbox_t) :: title_lbl, preview_lbl
      type(calgrid_t) :: grid
      type(button_t)  :: b_py, b_pm, b_td, b_nm, b_ny
      type(button_t)  :: b_hm, b_hp, b_mm, b_mp, b_sm, b_sp
      type(button_t)  :: b_ok, b_can
      integer         :: dt(8), btn_r

      if (allocated(dp_app%widgets)) deallocate(dp_app%widgets)
      dp_app%focused_idx = 0
      dp_app%view_row = 0; dp_app%view_col = 0
      accepted     = .false.
      if(present(with_time))then; include_time=with_time; else; include_time=.false.; endif

      call date_and_time(values=dt)
      sel_year = dt(1); sel_month = dt(2); sel_day = dt(3)
      sel_hour = dt(5); sel_min = dt(6); sel_sec = dt(7)

      if (present(initial_date)) then
         call parse_iso_datetime(initial_date, sel_year, sel_month, sel_day, &
            sel_hour, sel_min, sel_sec, include_time)
      end if

      call title_lbl%init(row=1, col=2, width=56, title="", height=1, &
         text=prompt, fg_color=COLOR_CYAN, borderless=.true.)
      call dp_app%add_widget(title_lbl)

      call preview_lbl%init(row=2, col=2, width=56, title="Selected", height=3, &
         text=format_selected(), fg_color=COLOR_GREEN, id="dp_preview")
      call dp_app%add_widget(preview_lbl)

      ! Month / Year navigation bar
      call b_py%init(row=5, col=2,  width=9,  label="<<Yr",  on_click=on_prev_year,  fg_color=COLOR_CYAN,   id="dp_py")
      call b_pm%init(row=5, col=12, width=9,  label="<Mo",   on_click=on_prev_month, fg_color=COLOR_CYAN,   id="dp_pm")
      call b_td%init(row=5, col=22, width=14, label="Today", on_click=on_today,      fg_color=COLOR_YELLOW, id="dp_td")
      call b_nm%init(row=5, col=37, width=9,  label="Mo>",   on_click=on_next_month, fg_color=COLOR_CYAN,   id="dp_nm")
      call b_ny%init(row=5, col=47, width=11, label="Yr>>",  on_click=on_next_year,  fg_color=COLOR_CYAN,   id="dp_ny")
      call dp_app%add_widget(b_py)
      call dp_app%add_widget(b_pm)
      call dp_app%add_widget(b_td)
      call dp_app%add_widget(b_nm)
      call dp_app%add_widget(b_ny)

      ! Calendar Grid (rows 8..16: border + header + 6 week rows)
      grid%row = 8; grid%col = 2; grid%width = 56; grid%height = 9
      grid%year = sel_year; grid%month = sel_month; grid%day = sel_day
      grid%title = utf8_to_ucs4(trim(MONTH_NAMES(sel_month)) // " " // int_to_str(sel_year))
      grid%focusable = .true.; grid%tab_stop = .true.
      grid%id = utf8_to_ucs4("dp_grid")
      call dp_app%add_widget(grid)

      if (include_time) then
         call b_hm%init(row=17, col=2,  width=8, label="H-", on_click=on_h_dec, fg_color=COLOR_CYAN, id="dp_hm")
         call b_hp%init(row=17, col=11, width=8, label="H+", on_click=on_h_inc, fg_color=COLOR_CYAN, id="dp_hp")
         call b_mm%init(row=17, col=21, width=8, label="M-", on_click=on_m_dec, fg_color=COLOR_CYAN, id="dp_mm")
         call b_mp%init(row=17, col=30, width=8, label="M+", on_click=on_m_inc, fg_color=COLOR_CYAN, id="dp_mp")
         call b_sm%init(row=17, col=40, width=8, label="S-", on_click=on_s_dec, fg_color=COLOR_CYAN, id="dp_sm")
         call b_sp%init(row=17, col=49, width=9, label="S+", on_click=on_s_inc, fg_color=COLOR_CYAN, id="dp_sp")
         call dp_app%add_widget(b_hm)
         call dp_app%add_widget(b_hp)
         call dp_app%add_widget(b_mm)
         call dp_app%add_widget(b_mp)
         call dp_app%add_widget(b_sm)
         call dp_app%add_widget(b_sp)
         btn_r = 20
      else
         btn_r = 17
      end if

      call b_ok%init(row=btn_r, col=2,  width=27, label="Done",   on_click=on_dp_accept, fg_color=COLOR_GREEN, id="dp_ok")
      call b_can%init(row=btn_r, col=31, width=27, label="Cancel", on_click=on_dp_cancel, fg_color=COLOR_RED,   id="dp_can")
      call dp_app%add_widget(b_ok)
      call dp_app%add_widget(b_can)

      call dp_app%set_focus(dp_app%find_idx("dp_grid"))
      dp_app%on_key => on_dp_key
      call dp_app%run_loop()

      if (accepted) then
         result_date = format_selected()
      else if (present(initial_date) .and. len_trim(initial_date) > 0) then
         result_date = trim(initial_date)
      else
         result_date = ""
      end if
      if (present(cancelled)) cancelled = (.not. accepted)
   end subroutine virtual_date_input

   pure logical function is_leap_year(y)
      integer, intent(in) :: y
      is_leap_year = ((mod(y, 4) == 0 .and. mod(y, 100) /= 0) .or. mod(y, 400) == 0)
   end function is_leap_year

   pure integer function days_in_month(y, m)
      integer, intent(in) :: y, m
      integer, parameter :: dim_norm(12) = [31, 28, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31]
      if (m < 1 .or. m > 12) then
         days_in_month = 30
      else if (m == 2 .and. is_leap_year(y)) then
         days_in_month = 29
      else
         days_in_month = dim_norm(m)
      end if
   end function days_in_month

   !> Returns 0=Sunday .. 6=Saturday using Tomohiko Sakamoto's formula.
   pure integer function day_of_week(y, m, d)
      integer, intent(in) :: y, m, d
      integer, parameter :: t(12) = [0, 3, 2, 5, 0, 3, 5, 1, 4, 6, 2, 4]
      integer :: yy
      yy = y
      if (m < 3) yy = yy - 1
      day_of_week = mod(yy + yy/4 - yy/100 + yy/400 + t(m) + d, 7)
   end function day_of_week

   pure function int_to_str(v) result(s)
      integer, intent(in) :: v
      character(len=:), allocatable :: s
      character(len=16) :: buf
      write(buf, '(I0)') v
      s = trim(buf)
   end function int_to_str

   pure function format_selected() result(s)
      character(len=:), allocatable :: s
      character(len=32) :: buf
      if (include_time) then
         write(buf, '(I4.4, "-", I2.2, "-", I2.2, "T", I2.2, ":", I2.2, ":", I2.2)') &
            sel_year, sel_month, sel_day, sel_hour, sel_min, sel_sec
      else
         write(buf, '(I4.4, "-", I2.2, "-", I2.2)') sel_year, sel_month, sel_day
      end if
      s = trim(buf)
   end function format_selected

   subroutine parse_iso_datetime(str, y, m, d, hh, mm, ss, has_t)
      character(len=*), intent(in) :: str
      integer, intent(inout)       :: y, m, d, hh, mm, ss
      logical, intent(inout)       :: has_t
      character(len=:), allocatable :: s
      integer :: py, pm, pd, ph, pmi, ps, ios

      s = trim(adjustl(str))
      if (len(s) >= 10 .and. s(5:5) == '-' .and. s(8:8) == '-') then
         read(s(1:4), *, iostat=ios) py
         if (ios == 0 .and. py >= 1 .and. py <= 9999) y = py
         read(s(6:7), *, iostat=ios) pm
         if (ios == 0 .and. pm >= 1 .and. pm <= 12) m = pm
         read(s(9:10), *, iostat=ios) pd
         if (ios == 0 .and. pd >= 1 .and. pd <= days_in_month(y, m)) d = pd
      end if
      if (len(s) >= 16 .and. (s(11:11) == 'T' .or. s(11:11) == 't' .or. s(11:11) == ' ') .and. s(14:14) == ':') then
         has_t = .true.
         read(s(12:13), *, iostat=ios) ph
         if (ios == 0 .and. ph >= 0 .and. ph <= 23) hh = ph
         read(s(15:16), *, iostat=ios) pmi
         if (ios == 0 .and. pmi >= 0 .and. pmi <= 59) mm = pmi
         if (len(s) >= 19 .and. s(17:17) == ':') then
            read(s(18:19), *, iostat=ios) ps
            if (ios == 0 .and. ps >= 0 .and. ps <= 59) ss = ps
         end if
      end if
   end subroutine parse_iso_datetime

   subroutine sync_calendar_widgets()
      integer :: gidx, pidx
      sel_day = max(1, min(days_in_month(sel_year, sel_month), sel_day))
      gidx = dp_app%find_idx("dp_grid")
      if (gidx > 0) then
         select type (g => dp_app%widgets(gidx)%item)
          type is (calgrid_t)
            g%year  = sel_year
            g%month = sel_month
            g%day   = sel_day
            g%title = utf8_to_ucs4(trim(MONTH_NAMES(sel_month)) // " " // int_to_str(sel_year))
         end select
      end if
      pidx = dp_app%find_idx("dp_preview")
      if (pidx > 0) then
         select type (tb => dp_app%widgets(pidx)%item)
          type is (textbox_t)
            call tb%set_text(format_selected())
         end select
      end if
   end subroutine sync_calendar_widgets

   subroutine shift_days(delta)
      integer, intent(in) :: delta
      integer :: rem, dim
      rem = delta
      do while (rem > 0)
         dim = days_in_month(sel_year, sel_month)
         if (sel_day + rem <= dim) then
            sel_day = sel_day + rem
            rem = 0
         else
            rem = rem - (dim - sel_day + 1)
            sel_day = 1
            sel_month = sel_month + 1
            if (sel_month > 12) then
               sel_month = 1; sel_year = min(9999, sel_year + 1)
            end if
         end if
      end do
      do while (rem < 0)
         if (sel_day + rem >= 1) then

            sel_day = sel_day + rem
            rem = 0
         else
            rem = rem + sel_day
            sel_month = sel_month - 1
            if (sel_month < 1) then
               sel_month = 12; sel_year = max(1, sel_year - 1)
            end if
            sel_day = days_in_month(sel_year, sel_month)
         end if
      end do
      call sync_calendar_widgets()
   end subroutine shift_days
   subroutine on_prev_year()
      sel_year = max(1, sel_year - 1)
      call sync_calendar_widgets()
   end subroutine on_prev_year
   subroutine on_next_year()
      sel_year = min(9999, sel_year + 1)
      call sync_calendar_widgets()
   end subroutine on_next_year
   subroutine on_prev_month()
      sel_month = sel_month - 1
      if (sel_month < 1) then
         sel_month = 12; sel_year = max(1, sel_year - 1)
      end if
      call sync_calendar_widgets()
   end subroutine on_prev_month
   subroutine on_next_month()
      sel_month = sel_month + 1
      if (sel_month > 12) then
         sel_month = 1; sel_year = min(9999, sel_year + 1)
      end if
      call sync_calendar_widgets()
   end subroutine on_next_month
   subroutine on_today()
      integer :: dt(8)
      call date_and_time(values=dt)
      sel_year = dt(1); sel_month = dt(2); sel_day = dt(3)
      if (include_time) then
         sel_hour = dt(5); sel_min = dt(6); sel_sec = dt(7)
      end if
      call sync_calendar_widgets()
   end subroutine on_today

   subroutine on_h_dec(); sel_hour = mod(sel_hour + 23, 24); call sync_calendar_widgets(); end subroutine

   subroutine on_h_inc(); sel_hour = mod(sel_hour + 1, 24);  call sync_calendar_widgets(); end subroutine

   subroutine on_m_dec(); sel_min = mod(sel_min + 59, 60);   call sync_calendar_widgets(); end subroutine

   subroutine on_m_inc(); sel_min = mod(sel_min + 1, 60);    call sync_calendar_widgets(); end subroutine

   subroutine on_s_dec(); sel_sec = mod(sel_sec + 59, 60);   call sync_calendar_widgets(); end subroutine

   subroutine on_s_inc(); sel_sec = mod(sel_sec + 1, 60);    call sync_calendar_widgets(); end subroutine

   subroutine on_dp_accept()
      accepted = .true.
      call dp_app%quit()
   end subroutine on_dp_accept

   subroutine on_dp_cancel()
      accepted = .false.
      call dp_app%quit()
   end subroutine on_dp_cancel

   subroutine on_dp_key(key_code, handled)
      integer, intent(in) :: key_code
      logical, intent(out) :: handled
      handled = .false.
      if (key_code == KEY_PGUP) then
         call on_prev_month(); handled = .true.
      else if (key_code == KEY_PGDN) then
         call on_next_month(); handled = .true.
      else if (key_code == ichar('[')) then
         call on_prev_year(); handled = .true.
      else if (key_code == ichar(']')) then
         call on_next_year(); handled = .true.
      else if (key_code == ichar('t') .or. key_code == ichar('T')) then
         call on_today(); handled = .true.
      end if
   end subroutine on_dp_key
! --- Calendar Grid Widget Methods ---
   subroutine cg_handle_key(this, key_code, handled)
      class(calgrid_t), intent(inout) :: this
      integer, intent(in) :: key_code
      logical, intent(out) :: handled
      handled = .false.
      if (key_code == KEY_LEFT) then
         call shift_days(-1); handled = .true.
      else if (key_code == KEY_RIGHT) then
         call shift_days(1); handled = .true.
      else if (key_code == KEY_UP) then
         call shift_days(-7); handled = .true.
      else if (key_code == KEY_DOWN) then
         call shift_days(7); handled = .true.
      else if (key_code == KEY_ENTER) then
         accepted = .true.
         call dp_app%quit()
         handled = .true.
      end if
   end subroutine cg_handle_key
   subroutine cg_handle_mouse(this, mev, handled)
      class(calgrid_t), intent(inout) :: this
      type(mouse_event_t), intent(in) :: mev
      logical, intent(out) :: handled
      integer :: wk_row, dow_col, first_dow, cell_idx, picked_day
      handled = .false.
      if (mev%button == 64) then
         call on_prev_month(); handled = .true.; return
      else if (mev%button == 65) then
         call on_next_month(); handled = .true.; return
      end if
      if (.not. (mev%pressed .and. mev%button == 0)) return
! Rows: +1 is header ("Su Mo Tu We Th Fr Sa"), +2..+7 are weeks 1..6
      wk_row = mev%row - (this%row + 1)
      if (wk_row < 1 .or. wk_row > 6) return
! Columns: centered 7 columns * 7 chars wide starting at col + 4
      dow_col = (mev%col - (this%col + 4)) / 7
      if (dow_col < 0 .or. dow_col > 6) return
      first_dow = day_of_week(this%year, this%month, 1)
      cell_idx = (wk_row - 1) * 7 + dow_col
      picked_day = cell_idx - first_dow + 1
      if (picked_day >= 1 .and. picked_day <= days_in_month(this%year, this%month)) then
      if (sel_day == picked_day) then
         accepted = .true.
         call dp_app%quit()
      else
         sel_day = picked_day
         call sync_calendar_widgets()
      end if
      handled = .true.
   end if
end subroutine cg_handle_mouse

subroutine cg_draw(this, buf)
   class(calgrid_t), intent(in)      :: this
   type(screen_buf_t), intent(inout) :: buf
   integer                           :: first_dow, dim, d, cell_idx, wk, dow, r_pos, c_pos
   character(len=4)                  :: d_str
   logical                           :: is_sel
   call this%draw_border(buf)

   call buf%put_string(this%row + 1, this%col + 4, &
      utf8_to_ucs4("  Su     Mo     Tu     We     Th     Fr     Sa  "), &
      fg=COLOR_YELLOW, bg=this%bg_color, bold=.true.)

   first_dow = day_of_week(this%year, this%month, 1)
   dim = days_in_month(this%year, this%month)

   do d = 1, dim
      cell_idx = first_dow + d - 1
      wk = cell_idx / 7
      dow = mod(cell_idx, 7)
      r_pos = this%row + 2 + wk
      c_pos = this%col + 5 + dow * 7
      is_sel = (d == this%day)
      write(d_str, '(" ", I2, " ")') d
      call buf%put_string(r_pos, c_pos, utf8_to_ucs4(d_str), &
         fg=merge(COLOR_YELLOW, COLOR_WHITE, is_sel), &
         bg=this%bg_color, bold=is_sel, inverse=is_sel)
   end do

end subroutine cg_draw

end module M_datepicker
