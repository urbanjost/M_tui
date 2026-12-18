module M_numpad
   use, intrinsic :: iso_fortran_env, only: real64
   use M_boxes
   implicit none
   private
   public :: virtual_number_input

   real(real64), parameter :: PI_VAL = 3.14159265358979323846_real64
   real(real64), parameter :: E_VAL  = 2.71828182845904523536_real64

   type, extends(widget_t) :: numkey_t
      character(kind=ucs4, len=:), allocatable :: label
      procedure(button_callback_iface), pointer, nopass :: on_click => null()
   contains
      procedure :: init         => numkey_init
      procedure :: handle_key   => numkey_handle_key
      procedure :: handle_mouse => numkey_handle_mouse
      procedure :: draw         => numkey_draw
   end type numkey_t

   type(screen_t), target, save :: np_app
   character(len=64), save      :: expr_buf = ""
   real(real64), save           :: accumulator = 0.0_real64
   character(len=1), save       :: pending_op = " "
   logical, save                :: reset_on_next = .false.
   logical, save                :: accepted = .false.
   logical, save                :: inv_mode = .false.
   logical, save                :: deg_mode = .false.

contains

   subroutine numkey_init(this, row, col, width, label, fg_color, on_click, id)
      class(numkey_t), intent(inout) :: this
      integer, intent(in) :: row, col, width
      character(len=*), intent(in) :: label
      integer, intent(in), optional :: fg_color
      procedure(button_callback_iface), optional :: on_click
      character(len=*), intent(in), optional :: id

      this%row = row; this%col = col; this%width = width; this%height = 3
      this%label = utf8_to_ucs4(label)
      this%focusable = .true.; this%tab_stop = .false.
      if (present(fg_color)) this%fg_color = fg_color
      if (present(on_click)) this%on_click => on_click
      if (present(id)) this%id = utf8_to_ucs4(id)
   end subroutine numkey_init

   subroutine numkey_handle_key(this, key_code, handled)
      class(numkey_t), intent(inout) :: this
      integer, intent(in) :: key_code
      logical, intent(out) :: handled
      handled = .false.
      if (key_code == KEY_SPACE) then
         if (associated(this%on_click)) call this%on_click()
         handled = .true.
      end if
   end subroutine numkey_handle_key

   subroutine numkey_handle_mouse(this, mev, handled)
      class(numkey_t), intent(inout) :: this
      type(mouse_event_t), intent(in) :: mev
      logical, intent(out) :: handled
      handled = .false.
      if (mev%pressed .and. mev%button == 0) then
         if (associated(this%on_click)) call this%on_click()
         handled = .true.
      end if
   end subroutine numkey_handle_mouse

   subroutine numkey_draw(this, buf)
      class(numkey_t), intent(in) :: this
      type(screen_buf_t), intent(inout) :: buf
      integer :: inner_w, pad
      character(kind=ucs4, len=:), allocatable :: txt

      call this%draw_border(buf)
      inner_w = this%width - 2
      if (inner_w <= 0) return
      txt = this%label
      if (len(txt) > inner_w) txt = txt(1:inner_w)
      pad = max(0, (inner_w - len(txt)) / 2)

      call buf%put_string(this%row + 1, this%col + 1 + pad, txt, &
         fg=merge(COLOR_YELLOW, this%fg_color, this%has_focus), &
         bg=this%bg_color, bold=.true., inverse=this%has_focus)
   end subroutine numkey_draw

   !> Launches an interactive scientific calculator / numeric pad and returns real64.
   function virtual_number_input(prompt, initial_val, cancelled) result(val)
      character(len=*), intent(in), optional :: prompt
      real(real64), intent(in), optional     :: initial_val
      logical, intent(out), optional         :: cancelled
      real(real64) :: val

      type(textbox_t) :: title_lbl, readout
      character(len=:), allocatable :: p_str
      integer :: ios

      if (allocated(np_app%widgets)) deallocate(np_app%widgets)
      np_app%focused_idx = 0
      np_app%view_row = 0; np_app%view_col = 0
      accumulator = 0.0_real64
      pending_op = " "
      reset_on_next = .false.
      accepted = .false.
      inv_mode = .false.
      deg_mode = .false.

      if (present(initial_val)) then
         write(expr_buf, '(G0.12)') initial_val
         expr_buf = adjustl(expr_buf)
      else
         expr_buf = "0"
      end if

      p_str = "Numeric Input (SPACE/DONE=Accept, ESC=Cancel)"
      if (present(prompt)) p_str = prompt

      call title_lbl%init(row=1, col=2, width=54, title="", height=1, &
         text=p_str, fg_color=COLOR_CYAN, borderless=.true.)
      call np_app%add_widget(title_lbl)

      call readout%init(row=2, col=2, width=54, title="Value [RAD]", height=3, &
         text=trim(expr_buf), fg_color=COLOR_GREEN, id="readout")
      call np_app%add_widget(readout)

      call build_numpad_grid()
      np_app%on_key => handle_numpad_key
      call np_app%run_loop()

      if (accepted) then
         if (pending_op /= " ") call apply_pending_op()
         read(expr_buf, *, iostat=ios) val
         if (ios /= 0) val = 0.0_real64
      else if (present(initial_val)) then
         val = initial_val
      else
         val = 0.0_real64
      end if

      if (present(cancelled)) cancelled = (.not. accepted)

   end function virtual_number_input

   subroutine add_nkey(r, c, w, lbl, col_fg, id_str)
      integer, intent(in) :: r, c, w, col_fg
      character(len=*), intent(in) :: lbl, id_str
      type(numkey_t) :: k
      call k%init(row=r, col=c, width=w, label=lbl, fg_color=col_fg, &
         on_click=on_numkey_click, id=id_str)
      call np_app%add_widget(k)
   end subroutine add_nkey

   subroutine build_numpad_grid()
      ! Row 5: INV, RAD/DEG, C, BKSP, +/-, /
      call add_nkey(5,  2, 8, "INV",  COLOR_YELLOW, "n_INV")
      call add_nkey(5, 11, 8, "RAD",  COLOR_YELLOW, "n_DEG")
      call add_nkey(5, 20, 8, "CLR",  COLOR_RED,    "n_C")
      call add_nkey(5, 29, 8, "BKSP", COLOR_YELLOW, "n_BKSP")
      call add_nkey(5, 38, 8, "+/-",  COLOR_CYAN,   "n_SIGN")
      call add_nkey(5, 47, 9, "/",    COLOR_CYAN,   "n_DIV")

      ! Row 8: sin, ln, 7, 8, 9, *
      call add_nkey(8,  2, 8, "sin",  COLOR_CYAN,   "n_SIN")
      call add_nkey(8, 11, 8, "ln",   COLOR_CYAN,   "n_LOG")
      call add_nkey(8, 20, 8, "7",    COLOR_WHITE,  "n_7")
      call add_nkey(8, 29, 8, "8",    COLOR_WHITE,  "n_8")
      call add_nkey(8, 38, 8, "9",    COLOR_WHITE,  "n_9")
      call add_nkey(8, 47, 9, "*",    COLOR_CYAN,   "n_MUL")

      ! Row 11: cos, log10, 4, 5, 6, -
      call add_nkey(11,  2, 8, "cos",   COLOR_CYAN,  "n_COS")
      call add_nkey(11, 11, 8, "log10", COLOR_CYAN,  "n_LOG10")
      call add_nkey(11, 20, 8, "4",     COLOR_WHITE, "n_4")
      call add_nkey(11, 29, 8, "5",     COLOR_WHITE, "n_5")
      call add_nkey(11, 38, 8, "6",     COLOR_WHITE, "n_6")
      call add_nkey(11, 47, 9, "-",     COLOR_CYAN,  "n_SUB")

      ! Row 14: tan, sqrt, 1, 2, 3, +
      call add_nkey(14,  2, 8, "tan",   COLOR_CYAN,   "n_TAN")
      call add_nkey(14, 11, 8, "sqrt",  COLOR_CYAN,   "n_SQRT")
      call add_nkey(14, 20, 8, "1",     COLOR_WHITE,  "n_1")
      call add_nkey(14, 29, 8, "2",     COLOR_WHITE,  "n_2")
      call add_nkey(14, 38, 8, "3",     COLOR_WHITE,  "n_3")
      call add_nkey(14, 47, 9, "+",     COLOR_CYAN,   "n_ADD")

      ! Row 17: abs/nint, 1/x, 0, ., =, DONE
      call add_nkey(17,  2, 8, "abs",   COLOR_CYAN,   "n_ABS")
      call add_nkey(17, 11, 8, "1/x",   COLOR_CYAN,   "n_INVX")
      call add_nkey(17, 20, 8, "0",     COLOR_WHITE,  "n_0")
      call add_nkey(17, 29, 8, ".",     COLOR_WHITE,  "n_DOT")
      call add_nkey(17, 38, 8, "gamma", COLOR_CYAN,   "n_GAMMA")
      call add_nkey(17, 47, 9, "DONE",  COLOR_GREEN,  "n_DONE")

      ! Row 20: pi, e, EE, floor, ceil, gamma
      call add_nkey(20,  2, 8, "pi",    COLOR_CYAN,  "n_PI")
      call add_nkey(20, 11, 8, "e",     COLOR_CYAN,  "n_E")
      call add_nkey(20, 20, 8, "EE",    COLOR_CYAN,  "n_EE")
      call add_nkey(20, 29, 8, "floor", COLOR_CYAN,  "n_FLOOR")
      call add_nkey(20, 38, 8, "ceil",  COLOR_CYAN,  "n_CEIL")
      call add_nkey(20, 47, 9, "=",     COLOR_CYAN,  "n_EQ")
      
   end subroutine build_numpad_grid

   subroutine refresh_numpad_labels()
      integer :: i, r_idx
      if (.not. allocated(np_app%widgets)) return

      do i = 1, size(np_app%widgets)
         select type (k => np_app%widgets(i)%item)
          type is (numkey_t)
            select case (ucs4_to_utf8(k%id))
             case ("n_INV")
               k%label = merge(ucs4_"INV*", ucs4_"INV ", inv_mode)
             case ("n_DEG")
               k%label = merge(ucs4_"DEG", ucs4_"RAD", deg_mode)
             case ("n_SIN")
               k%label = merge(ucs4_"asin", ucs4_"sin ", inv_mode)
             case ("n_COS")
               k%label = merge(ucs4_"acos", ucs4_"cos ", inv_mode)
             case ("n_TAN")
               k%label = merge(ucs4_"atan", ucs4_"tan ", inv_mode)
             case ("n_LOG")
               k%label = merge(ucs4_"exp ", ucs4_"ln  ", inv_mode)
             case ("n_LOG10")
               k%label = merge(ucs4_"10^x ", ucs4_"log10", inv_mode)
             case ("n_SQRT")
               k%label = merge(ucs4_"x^2 ", ucs4_"sqrt", inv_mode)
             case ("n_ABS")
               k%label = merge(ucs4_"nint", ucs4_"abs ", inv_mode)
             case ("n_FLOOR")
               k%label = merge(ucs4_"anint", ucs4_"floor", inv_mode)
             case ("n_GAMMA")
               k%label = merge(ucs4_"lgama", ucs4_"gamma", inv_mode)
            end select
         end select
      end do

      r_idx = np_app%find_idx("readout")
      if (r_idx > 0) then
         call np_app%widgets(r_idx)%item%set_title( &
            merge("Value [DEG]", "Value [RAD]", deg_mode))
      end if
   end subroutine refresh_numpad_labels

   subroutine on_numkey_click()
      character(kind=ucs4, len=:), allocatable :: aid
      if (np_app%focused_idx < 1) return
      aid = np_app%widgets(np_app%focused_idx)%item%id
      if (allocated(aid)) call process_token(ucs4_to_utf8(aid))
   end subroutine on_numkey_click

   subroutine handle_numpad_key(key_code, handled)
      integer, intent(in)  :: key_code
      logical, intent(out) :: handled
      character(len=1) :: ch

      handled = .false.
      if (key_code == KEY_SPACE) then
         call trigger_id("n_DONE"); handled = .true.
      elseif (key_code == KEY_ENTER) then
         call trigger_id("n_EQ"); handled = .true.
      elseif(key_code.ge.0.and.key_code.le.127)then
         ch = achar(key_code)
         select case (ch)
          case ('0':'9');                   call trigger_id("n_" // ch);  handled = .true.
          case ('.');                       call trigger_id("n_DOT");     handled = .true.
          case ('+');                       call trigger_id("n_ADD");     handled = .true.
          case ('-');                       call trigger_id("n_SUB");     handled = .true.
          case ('*','x');                   call trigger_id("n_MUL");     handled = .true.
          case ('/');                       call trigger_id("n_DIV");     handled = .true.
          case (char(127),char(8));         call trigger_id("n_BKSP");    handled = .true.
          case ('=',char(10),char(13));     call trigger_id("n_EQ");      handled = .true.
          case ('c','C');                   call trigger_id("n_C");       handled = .true. ! clear
          case ('E');                       call trigger_id("n_EE");      handled = .true.
          case ('i','I');                   call trigger_id("n_INV");     handled = .true.
          case ('d','D');                   call trigger_id("n_DEG");     handled = .true.
          case ('s','S');                   call trigger_id("n_SIN");     handled = .true.
          case ('o','O');                   call trigger_id("n_COS");     handled = .true.
          case ('t','T');                   call trigger_id("n_TAN");     handled = .true.
          case ('l','L');                   call trigger_id("n_LOG");     handled = .true.
          case ('r','R');                   call trigger_id("n_SQRT");    handled = .true. ! root, radical
          ! The base of the natural logarithm system. "e" was named in honor of Euler, but is known as Napier's constant.
          case ('n','N');                   call trigger_id("n_E");       handled = .true. ! Napier's constant
          case ('p','P');                   call trigger_id("n_PI");      handled = .true.
          case ('q','Q',char(27));          call trigger_id("n_DONE");    handled = .true. ! quit
         end select
      else
         ! unknown keycode
      end if
   end subroutine handle_numpad_key

   subroutine trigger_id(id_str)
      character(len=*), intent(in) :: id_str
      integer :: idx
      idx = np_app%find_idx(id_str)
      if (idx > 0) call np_app%set_focus(idx)
      call process_token(id_str)
   end subroutine trigger_id

   subroutine process_token(tok)
      character(len=*), intent(in) :: tok
      integer :: ios, L, e_pos

      select case (tok)
       case ("n_DONE")
         accepted = .true.
         call np_app%quit()
       case ("n_INV")
         inv_mode = .not. inv_mode
         call refresh_numpad_labels()
       case ("n_DEG")
         deg_mode = .not. deg_mode
         call refresh_numpad_labels()
       case ("n_C")
         expr_buf = "0"; accumulator = 0.0_real64; pending_op = " "; reset_on_next = .false.
       case ("n_BKSP")
         if (reset_on_next) then
            expr_buf = "0"; reset_on_next = .false.
         else
            L = len_trim(expr_buf)
            if (L <= 1 .or. (L == 2 .and. expr_buf(1:1) == "-")) then
               expr_buf = "0"
            else
               expr_buf = expr_buf(1:L-1)
            end if
         end if
       case ("n_SIGN")
         e_pos = index(expr_buf, "E")
         if (e_pos > 0) then
            ! Toggle exponent sign if editing exponent
            if (e_pos < len_trim(expr_buf) .and. expr_buf(e_pos+1:e_pos+1) == "-") then
               expr_buf = expr_buf(1:e_pos) // expr_buf(e_pos+2:)
            else
               expr_buf = expr_buf(1:e_pos) // "-" // expr_buf(e_pos+1:)
            end if
         else if (trim(expr_buf) /= "0") then
            if (expr_buf(1:1) == "-") then
               expr_buf = expr_buf(2:)
            else
               expr_buf = "-" // trim(expr_buf)
            end if
         end if
       case ("n_DOT")
         if (reset_on_next) then
            expr_buf = "0."; reset_on_next = .false.
         else if (index(expr_buf, ".") == 0 .and. index(expr_buf, "E") == 0) then
            expr_buf = trim(expr_buf) // "."
         end if
       case ("n_EE")
         if (reset_on_next) then
            expr_buf = "1E"; reset_on_next = .false.
         else if (index(expr_buf, "E") == 0) then
            expr_buf = trim(expr_buf) // "E"
         end if
       case ("n_PI")
         write(expr_buf, '(G0.15)') PI_VAL
         expr_buf = adjustl(expr_buf); reset_on_next = .true.
       case ("n_E")
         write(expr_buf, '(G0.15)') E_VAL
         expr_buf = adjustl(expr_buf); reset_on_next = .true.
       case ("n_ADD", "n_SUB", "n_MUL", "n_DIV")
         if (pending_op /= " " .and. .not. reset_on_next) call apply_pending_op()
         read(expr_buf, *, iostat=ios) accumulator
         if (ios /= 0) accumulator = 0.0_real64
         if (tok == "n_ADD") pending_op = "+"
         if (tok == "n_SUB") pending_op = "-"
         if (tok == "n_MUL") pending_op = "*"
         if (tok == "n_DIV") pending_op = "/"
         reset_on_next = .true.
       case ("n_EQ")
         if (pending_op /= " ") then
            call apply_pending_op()
            pending_op = " "
            reset_on_next = .true.
         end if
       case ("n_SIN", "n_COS", "n_TAN", "n_LOG", "n_LOG10", "n_SQRT", &
          "n_ABS", "n_INVX", "n_FLOOR", "n_CEIL", "n_GAMMA")
         call apply_unary_intrinsic(tok)
       case default
         if (len(tok) == 3 .and. tok(1:2) == "n_") then
            if (reset_on_next .or. trim(expr_buf) == "0") then
               expr_buf = tok(3:3)
               reset_on_next = .false.
            else if (len_trim(expr_buf) < 28) then
               expr_buf = trim(expr_buf) // tok(3:3)
            end if
         end if
      end select

      call update_readout()
   end subroutine process_token

   subroutine apply_unary_intrinsic(tok)
      character(len=*), intent(in) :: tok
      real(real64) :: x, res
      integer :: ios
      logical :: ok

      read(expr_buf, *, iostat=ios) x
      if (ios /= 0) then
         expr_buf = "Error"; reset_on_next = .true.; return
      end if

      ok = .true.
      select case (tok)
       case ("n_SIN")
         if (.not. inv_mode) then
            res = sin(merge(x * PI_VAL / 180.0_real64, x, deg_mode))
         else if (abs(x) <= 1.0_real64) then
            res = asin(x)
            if (deg_mode) res = res * 180.0_real64 / PI_VAL
         else
            ok = .false.
         end if
       case ("n_COS")
         if (.not. inv_mode) then
            res = cos(merge(x * PI_VAL / 180.0_real64, x, deg_mode))
         else if (abs(x) <= 1.0_real64) then
            res = acos(x)
            if (deg_mode) res = res * 180.0_real64 / PI_VAL
         else
            ok = .false.
         end if
       case ("n_TAN")
         if (.not. inv_mode) then
            res = tan(merge(x * PI_VAL / 180.0_real64, x, deg_mode))
         else
            res = atan(x)
            if (deg_mode) res = res * 180.0_real64 / PI_VAL
         end if
       case ("n_LOG")
         if (.not. inv_mode) then
            if (x > 0.0_real64) then; res = log(x); else; ok = .false.; end if
         else
            res = exp(x)
         end if
       case ("n_LOG10")
         if (.not. inv_mode) then
            if (x > 0.0_real64) then; res = log10(x); else; ok = .false.; end if
         else
            res = 10.0_real64 ** x
         end if
       case ("n_SQRT")
         if (.not. inv_mode) then
            if (x >= 0.0_real64) then; res = sqrt(x); else; ok = .false.; end if
         else
            res = x * x
         end if
       case ("n_ABS")
         res = merge(real(nint(x), real64), abs(x), inv_mode)
       case ("n_INVX")
         if (abs(x) > tiny(1.0_real64)) then; res = 1.0_real64 / x; else; ok = .false.; end if
       case ("n_FLOOR")
         res = merge(anint(x), real(floor(x), real64), inv_mode)
       case ("n_CEIL")
         res = real(ceiling(x), real64)
       case ("n_GAMMA")
         if (.not. inv_mode) then
            res = gamma(x)
         else if (x > 0.0_real64) then
            res = log_gamma(x)
         else
            ok = .false.
         end if
      end select

      if (ok) then
         write(expr_buf, '(G0.14)') res
         expr_buf = adjustl(expr_buf)
      else
         expr_buf = "Domain Error"
      end if
      if (inv_mode) then
         inv_mode = .false.
         call refresh_numpad_labels()
      end if
      reset_on_next = .true.
   end subroutine apply_unary_intrinsic

   subroutine apply_pending_op()
      real(real64) :: rhs, res
      integer :: ios
      read(expr_buf, *, iostat=ios) rhs
      if (ios /= 0) rhs = 0.0_real64
      select case (pending_op)
       case ("+"); res = accumulator + rhs
       case ("-"); res = accumulator - rhs
       case ("*"); res = accumulator * rhs
       case ("/")
         if (abs(rhs) > tiny(1.0_real64)) then
            res = accumulator / rhs
         else
            expr_buf = "Div by Zero"; return
         end if
       case default; res = rhs
      end select
      write(expr_buf, '(G0.14)') res
      expr_buf = adjustl(expr_buf)
      accumulator = res
   end subroutine apply_pending_op
   subroutine update_readout()
      integer :: r_idx
      r_idx = np_app%find_idx("readout")
      if (r_idx > 0) then
         select type (w => np_app%widgets(r_idx)%item)
          type is (textbox_t)
            call w%set_text(trim(expr_buf))
         end select
      end if
   end subroutine update_readout
end module M_numpad
