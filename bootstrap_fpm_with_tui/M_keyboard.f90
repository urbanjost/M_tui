!> Supports |initial_text|, |multiline| (using inline |↵| glyphs converted
!> to |new_line('a')| on accept), |secret| password masking, |?123| / |ABC|
!> symbol switching, mouse cursor positioning, and physical keyboard
!> passthrough.
module M_keyboard
   use M_boxes
   implicit none
   private
   public :: virtual_keyboard_input

   type, extends(widget_t) :: keycap_t
      character(kind=ucs4, len=:), allocatable :: label
      character(kind=ucs4, len=:), allocatable :: shift_label
      character(kind=ucs4, len=:), allocatable :: sym_label
      logical :: active_mod = .false.
      procedure(button_callback_iface), pointer, nopass :: on_click => null()
   contains
      procedure :: init         => keycap_init
      procedure :: handle_key   => keycap_handle_key
      procedure :: handle_mouse => keycap_handle_mouse
      procedure :: draw         => keycap_draw
   end type keycap_t

   character(kind=ucs4, len=1), parameter :: NL_GLYPH = char(int(z'21B5'), ucs4) ! ↵

   type(screen_t), pointer, save :: active_app => null()
   logical, save :: shift_on   = .false.
   logical, save :: caps_on    = .false.
   logical, save :: sym_mode   = .false.
   logical, save :: allow_ml   = .false.
   logical, save :: accepted   = .false.

contains

   subroutine keycap_init(this, row, col, width, label, shift_label, sym_label, on_click, id)
      class(keycap_t), intent(inout) :: this
      integer, intent(in) :: row, col, width
      character(len=*), intent(in) :: label
      character(len=*), intent(in), optional :: shift_label, sym_label, id
      procedure(button_callback_iface), optional :: on_click

      this%row = row; this%col = col; this%width = width; this%height = 3
      this%label = utf8_to_ucs4(label)
      this%shift_label = this%label
      this%sym_label   = this%label
      if (present(shift_label)) this%shift_label = utf8_to_ucs4(shift_label)
      if (present(sym_label))   this%sym_label   = utf8_to_ucs4(sym_label)
      this%focusable = .true.
      this%tab_stop  = .false.
      if (present(on_click)) this%on_click => on_click
      if (present(id)) this%id = utf8_to_ucs4(id)
   end subroutine keycap_init

   subroutine keycap_handle_key(this, key_code, handled)
      class(keycap_t), intent(inout) :: this
      integer, intent(in) :: key_code
      logical, intent(out) :: handled
      handled = .false.
   end subroutine keycap_handle_key

   subroutine keycap_handle_mouse(this, mev, handled)
      class(keycap_t), intent(inout) :: this
      type(mouse_event_t), intent(in) :: mev
      logical, intent(out) :: handled
      handled = .false.
      if (mev%pressed .and. mev%button == 0) then
         if (associated(this%on_click)) call this%on_click()
         handled = .true.
      end if
   end subroutine keycap_handle_mouse

   subroutine keycap_draw(this, buf)
      class(keycap_t), intent(in) :: this
      type(screen_buf_t), intent(inout) :: buf
      integer :: inner_w, pad
      character(kind=ucs4, len=:), allocatable :: txt
      logical :: highlight

      call this%draw_border(buf)
      inner_w = this%width - 2
      if (inner_w <= 0) return

      txt = this%label
      if (len(txt) > inner_w) txt = txt(1:inner_w)
      pad = max(0, (inner_w - len(txt)) / 2)
      highlight = (this%has_focus .or. this%active_mod)

      call buf%put_string(this%row + 1, this%col + 1 + pad, txt, &
         fg=merge(COLOR_YELLOW, this%fg_color, highlight), &
         bg=this%bg_color, bold=highlight, inverse=highlight)
   end subroutine keycap_draw

   !> Interactive modal terminal keyboard for single-line, multi-line, or secret text entry.
   subroutine virtual_keyboard_input(prompt, result_text, initial_text, multiline, secret, cancelled)
      character(len=*), intent(in) :: prompt
      character(len=:), allocatable, intent(out) :: result_text
      character(len=*), intent(in), optional :: initial_text
      logical, intent(in), optional :: multiline
      logical, intent(in), optional :: secret
      logical, intent(out), optional :: cancelled

      type(screen_t), target :: app
      type(textbox_t)        :: header_lbl
      type(inputbox_t)       :: edit_box
      character(len=:), allocatable :: init_val, hint_str
      character(kind=ucs4, len=:), allocatable :: u_init, u_res
      integer :: disp_idx

      active_app => app
      shift_on = .false.
      caps_on  = .false.
      sym_mode = .false.
      accepted = .false.
      allow_ml = .false.
      if (present(multiline)) allow_ml = multiline

      init_val = ""
      if (present(initial_text)) init_val = initial_text
      u_init = lf_to_glyph(utf8_to_ucs4(init_val))

      if (allow_ml) then
         hint_str = "ENTER=Newline (↵) | Click DONE to submit | ESC=Cancel"
      else
         hint_str = "←/→ or click text to position cursor | ENTER/DONE=Submit | ESC=Cancel"
      end if

      call header_lbl%init(row=1, col=2, width=78, title="", height=1, &
         text=hint_str, fg_color=COLOR_CYAN, borderless=.true.)
      call app%add_widget(header_lbl)

      call edit_box%init(row=2, col=2, width=78, title=prompt, fg_color=COLOR_GREEN, id="display")
      if (present(secret)) edit_box%secret = secret
      call app%add_widget(edit_box)

      ! Load UCS-4 initial value directly so ↵ glyphs survive
      disp_idx = app%find_idx("display")
      if (disp_idx > 0) then
         select type (ib => app%widgets(disp_idx)%item)
          type is (inputbox_t)
            ib%value = u_init
            ib%cursor_pos = len(u_init)
            ib%scroll_offset = max(0, ib%cursor_pos - (ib%width - 5))
            ib%has_focus = .true.
         end select
      end if

      call build_full_keyboard(app)

      app%on_key => handle_physical_key
      call app%run_loop()

      if (accepted) then
         u_res = app%get_value("display")
         if (allow_ml) u_res = glyph_to_lf(u_res)
         result_text = ucs4_to_utf8(u_res)
      else
         result_text = init_val
      end if
      if (present(cancelled)) cancelled = .not. accepted
      nullify(active_app)
   end subroutine virtual_keyboard_input

   pure function lf_to_glyph(u) result(out)
      character(kind=ucs4, len=*), intent(in) :: u
      character(kind=ucs4, len=len(u)) :: out
      integer :: k
      do k = 1, len(u)
         if (ichar(u(k:k)) == 10) then
            out(k:k) = NL_GLYPH
         else
            out(k:k) = u(k:k)
         end if
      end do
   end function lf_to_glyph

   pure function glyph_to_lf(u) result(out)
      character(kind=ucs4, len=*), intent(in) :: u
      character(kind=ucs4, len=len(u)) :: out
      integer :: k
      do k = 1, len(u)
         if (u(k:k) == NL_GLYPH) then
            out(k:k) = char(10, kind=ucs4)
         else
            out(k:k) = u(k:k)
         end if
      end do
   end function glyph_to_lf

   subroutine add_key(app, r, c, w, norm, shft, sym, id_name, fg_col)
      type(screen_t), intent(inout) :: app
      integer, intent(in) :: r, c, w
      character(len=*), intent(in) :: norm, shft, sym, id_name
      integer, intent(in), optional :: fg_col
      type(keycap_t) :: k
      call k%init(row=r, col=c, width=w, label=norm, shift_label=shft, &
         sym_label=sym, on_click=on_virtual_key_click, id=id_name)
      if (present(fg_col)) k%fg_color = fg_col
      call app%add_widget(k)
   end subroutine add_key

   subroutine build_full_keyboard(app)
      type(screen_t), intent(inout) :: app
      character(len=13), parameter :: r1_n = '`1234567890-='
      character(len=13), parameter :: r1_s = '~!@#$%^&*()_+'
      character(len=13), parameter :: r1_m = '~!@#$%^&*()_+'

      character(len=13), parameter :: r2_n = 'qwertyuiop[]\'
      character(len=13), parameter :: r2_s = 'QWERTYUIOP{}|'
      character(len=13), parameter :: r2_m = '!@#$%^&*(){}?'

      character(len=11), parameter :: r3_n = "asdfghjkl;'"
      character(len=11), parameter :: r3_s = 'ASDFGHJKL:"'
      character(len=11), parameter :: r3_m = '-_=+\|/:;"`'

      character(len=10), parameter :: r4_n = 'zxcvbnm,./'
      character(len=10), parameter :: r4_s = 'ZXCVBNM<>?'
      character(len=10), parameter :: r4_m = "~<>[].,'!?'"
      integer :: i, col_pos

      ! Row 1: ` 1-0 - = Backspace
      col_pos = 2
      do i = 1, 13
         call add_key(app, 5, col_pos, 5, r1_n(i:i), r1_s(i:i), r1_m(i:i), "k_" // r1_n(i:i))
         col_pos = col_pos + 5
      end do
      call add_key(app, 5, col_pos, 13, "BKSP", "BKSP", "BKSP", "k_BKSP", COLOR_YELLOW)

      ! Row 2: Tab Q-P [ ] \
      call add_key(app, 8, 2, 8, "TAB", "TAB", "TAB", "k_TAB", COLOR_CYAN)
      col_pos = 10
      do i = 1, 13
         call add_key(app, 8, col_pos, 5, r2_n(i:i), r2_s(i:i), r2_m(i:i), "k_" // r2_n(i:i))
         col_pos = col_pos + 5
      end do

      ! Row 3: Caps A-L ; ' Enter
      call add_key(app, 11, 2, 10, "CAPS", "CAPS", "CAPS", "k_CAPS", COLOR_CYAN)
      col_pos = 12
      do i = 1, 11
         call add_key(app, 11, col_pos, 5, r3_n(i:i), r3_s(i:i), r3_m(i:i), "k_" // r3_n(i:i))
         col_pos = col_pos + 5
      end do
      call add_key(app, 11, col_pos, 13, "ENTER", "ENTER", "ENTER", "k_ENTER", COLOR_CYAN)

      ! Row 4: LShift Z-M , . / Up RShift
      call add_key(app, 14, 2, 13, "SHIFT", "SHIFT", "SHIFT", "k_LSHIFT", COLOR_CYAN)
      col_pos = 15
      do i = 1, 10
         call add_key(app, 14, col_pos, 5, r4_n(i:i), r4_s(i:i), r4_m(i:i), "k_" // r4_n(i:i))
         col_pos = col_pos + 5
      end do
      call add_key(app, 14, 65, 5, "CLR",  "CLR",  "CLR",  "k_CLR",  COLOR_RED)
      call add_key(app, 14, 70, 5, "HOME", "HOME", "HOME", "k_HOME", COLOR_CYAN)
      call add_key(app, 14, 75, 5, "END",  "END",  "END",  "k_END",  COLOR_CYAN)

      ! Row 5: ?123, Space, DONE, Left, Right
      call add_key(app, 17, 2,  8, "?123", "ABC",  "ABC",  "k_SYM",   COLOR_CYAN)
      call add_key(app, 17, 10, 46,"SPACE","SPACE","SPACE","k_SPACE", COLOR_WHITE)
      call add_key(app, 17, 56, 12,"DONE", "DONE", "DONE", "k_DONE",  COLOR_GREEN)
      call add_key(app, 17, 69, 5, "←",    "←",    "←",    "k_LEFT",  COLOR_CYAN)
      call add_key(app, 17, 75, 5, "→", "→", "→", "k_RIGHT", COLOR_CYAN)
   end subroutine build_full_keyboard

   subroutine refresh_key_legends()
      integer :: i
      logical :: use_shift, is_alpha
      character(kind=ucs4, len=1) :: base_ch
      if (.not. associated(active_app)) return
      if (.not. allocated(active_app%widgets)) return
      do i = 1, size(active_app%widgets)
         select type (k => active_app%widgets(i)%item)
          type is (keycap_t)
            if (k%id == ucs4_"k_LSHIFT") then
               k%active_mod = shift_on
            else if (k%id == ucs4_"k_CAPS") then
               k%active_mod = caps_on
            else if (k%id == ucs4_"k_SYM") then
               k%active_mod = sym_mode
               k%label = merge(ucs4_"ABC ", ucs4_"?123", sym_mode)
            else if (len(k%id) == 3) then
               base_ch = k%id(3:3)
               if (sym_mode) then
                  k%label = k%sym_label
               else
                  is_alpha = (ichar(base_ch) >= iachar('a') .and. ichar(base_ch) <= iachar('z'))
                  use_shift = merge(shift_on .neqv. caps_on, shift_on, is_alpha)
                  k%label = merge(k%shift_label, base_ch, use_shift)
               end if
            end if
         end select
      end do
   end subroutine refresh_key_legends
   subroutine send_to_inputbox(key_code)
      integer, intent(in) :: key_code
      integer :: disp_idx
      logical :: dummy
      if (.not. associated(active_app)) return
      disp_idx = active_app%find_idx("display")
      if (disp_idx > 0) then
         select type (ib => active_app%widgets(disp_idx)%item)
          type is (inputbox_t)
            call ib%handle_key(key_code, dummy)
            ib%has_focus = .true.
         end select
      end if
   end subroutine send_to_inputbox
   subroutine set_cursor_edge(to_end)
      logical, intent(in) :: to_end
      integer :: disp_idx
      if (.not. associated(active_app)) return
      disp_idx = active_app%find_idx("display")
      if (disp_idx > 0) then
         select type (ib => active_app%widgets(disp_idx)%item)
          type is (inputbox_t)
            if (to_end) then
               ib%cursor_pos = len(ib%value)
            else
               ib%cursor_pos = 0
               ib%scroll_offset = 0
            end if
            ib%has_focus = .true.
         end select
      end if
   end subroutine set_cursor_edge

   subroutine clear_inputbox()
      integer :: disp_idx
      if (.not. associated(active_app)) return
      disp_idx = active_app%find_idx("display")
      if (disp_idx > 0) then
         select type (ib => active_app%widgets(disp_idx)%item)
          type is (inputbox_t)
            ib%value = ucs4_""
            ib%cursor_pos = 0
            ib%scroll_offset = 0
            ib%has_focus = .true.
         end select
      end if
   end subroutine clear_inputbox
   subroutine handle_enter_action()
      if (allow_ml) then
         call send_to_inputbox(ichar(NL_GLYPH))
      else
         accepted = .true.
         call active_app%quit()
      end if
   end subroutine handle_enter_action
   subroutine on_virtual_key_click()
      character(kind=ucs4, len=:), allocatable :: active_id
      integer :: i
      if (.not. associated(active_app)) return
      if (active_app%focused_idx < 1) return
      active_id = active_app%widgets(active_app%focused_idx)%item%id
      if (.not. allocated(active_id)) return
      if (active_id == ucs4_"k_LSHIFT") then
         shift_on = .not. shift_on
         call refresh_key_legends()
      else if (active_id == ucs4_"k_CAPS") then
         caps_on = .not. caps_on
         call refresh_key_legends()
      else if (active_id == ucs4_"k_SYM") then
         sym_mode = .not. sym_mode
         call refresh_key_legends()
      else if (active_id == ucs4_"k_SPACE") then
         call send_to_inputbox(32)
      else if (active_id == ucs4_"k_TAB") then
         do i = 1, 4
            call send_to_inputbox(32)
         end do
      else if (active_id == ucs4_"k_BKSP") then
         call send_to_inputbox(127)
      else if (active_id == ucs4_"k_LEFT") then
         call send_to_inputbox(KEY_LEFT)
      else if (active_id == ucs4_"k_RIGHT") then
         call send_to_inputbox(KEY_RIGHT)
      else if (active_id == ucs4_"k_HOME") then
         call set_cursor_edge(.false.)
      else if (active_id == ucs4_"k_END") then
         call set_cursor_edge(.true.)
      else if (active_id == ucs4_"k_CLR") then
         call clear_inputbox()
      else if (active_id == ucs4_"k_ENTER") then
         call handle_enter_action()
      else if (active_id == ucs4_"k_DONE") then
         accepted = .true.
         call active_app%quit()
      else if (len(active_id) == 3) then
         select type (k => active_app%widgets(active_app%focused_idx)%item)
          type is (keycap_t)
            call send_to_inputbox(ichar(k%label(1:1)))
         end select
         if (shift_on) then
            shift_on = .false.
            call refresh_key_legends()
         end if
      end if
   end subroutine on_virtual_key_click

   subroutine handle_physical_key(key_code, handled)
      integer, intent(in)  :: key_code
      logical, intent(out) :: handled
      integer :: i, idx
      character(kind=ucs4, len=1) :: ch

      handled = .false.
      if (.not. associated(active_app)) return

      if (key_code == 32) then
         idx = active_app%find_idx("k_SPACE")
         if (idx > 0) call active_app%set_focus(idx)
         call send_to_inputbox(32)
         handled = .true.
      else if (key_code == 127 .or. key_code == 8) then
         idx = active_app%find_idx("k_BKSP")
         if (idx > 0) call active_app%set_focus(idx)
         call send_to_inputbox(127)
         handled = .true.
        else if (key_code == KEY_ENTER) then
          idx = active_app%find_idx("k_ENTER")
          if (idx > 0) call active_app%set_focus(idx)
          call handle_enter_action()
          handled = .true.
      else if (key_code == KEY_LEFT .or. key_code == KEY_RIGHT) then
         idx = merge(active_app%find_idx("k_LEFT"), active_app%find_idx("k_RIGHT"), key_code == KEY_LEFT)
         if (idx > 0) call active_app%set_focus(idx)
         call send_to_inputbox(key_code)
         handled = .true.
      else if (key_code >= 33 .and. key_code <= 126) then
         ch = char(key_code, kind=ucs4)
         if (allocated(active_app%widgets)) then
            do i = 1, size(active_app%widgets)
               select type (k => active_app%widgets(i)%item)
                type is (keycap_t)
                  if (len(k%id) == 3) then
                     if (k%label == ch .or. k%id(3:3) == ch .or. &
                         k%shift_label == ch .or. k%sym_label == ch) then
                        call active_app%set_focus(i)
                        exit
                     end if
                  end if
               end select
            end do
         end if
         call send_to_inputbox(key_code)
         handled = .true.
      end if
   end subroutine handle_physical_key

   pure function encode_newlines(u) result(res)
      character(kind=ucs4, len=*), intent(in) :: u
      character(kind=ucs4, len=:), allocatable :: res
      integer :: i
      allocate(character(kind=ucs4, len=len(u)) :: res)
      do i = 1, len(u)
         if (ichar(u(i:i)) == 10) then
            res(i:i) = NL_GLYPH
         else
            res(i:i) = u(i:i)
         end if
      end do
   end function encode_newlines

   pure function decode_newlines(u) result(res)
      character(kind=ucs4, len=*), intent(in) :: u
      character(kind=ucs4, len=:), allocatable :: res
      integer :: i
      allocate(character(kind=ucs4, len=len(u)) :: res)
      do i = 1, len(u)
         if (u(i:i) == NL_GLYPH) then
            res(i:i) = char(10, kind=ucs4)
         else
            res(i:i) = u(i:i)
         end if
      end do
   end function decode_newlines

end module M_keyboard
