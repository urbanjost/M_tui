module M_boxes
   use, intrinsic :: iso_c_binding
   use, intrinsic :: iso_fortran_env, only: output_unit, error_unit
   implicit none
   private

   integer, parameter, public :: ucs4 = selected_char_kind('ISO_10646')

   public :: widget_t, textbox_t, inputbox_t, progressbar_t
   public :: button_t, checkbox_t, textlog_t, radiogroup_t, dropdown_t
   public :: screen_t, screen_buf_t, mouse_event_t, ucs4_item_t
   public :: utf8_to_ucs4, ucs4_to_utf8, wrap_ucs4_lines
   public :: COLOR_DEFAULT, COLOR_RED, COLOR_GREEN, COLOR_YELLOW
   public :: COLOR_BLUE, COLOR_CYAN, COLOR_WHITE

   public :: button_callback_iface, checkbox_callback_iface
   public :: select_callback_iface, resize_callback_iface
   public :: key_callback_iface, wheel_callback_iface
   public :: get_term_size, stdin_is_tty

   character(kind=ucs4, len=1), parameter :: ESC = char(27, kind=ucs4)

   ! Unicode Box-Drawing & UI Glyphs
   character(kind=ucs4, len=1), parameter :: BOX_TL     = char(int(z'250C'), ucs4) ! ┌
   character(kind=ucs4, len=1), parameter :: BOX_TR     = char(int(z'2510'), ucs4) ! ┐
   character(kind=ucs4, len=1), parameter :: BOX_BL     = char(int(z'2514'), ucs4) ! └
   character(kind=ucs4, len=1), parameter :: BOX_BR     = char(int(z'2518'), ucs4) ! ┘
   character(kind=ucs4, len=1), parameter :: BOX_H      = char(int(z'2500'), ucs4) ! ─
   character(kind=ucs4, len=1), parameter :: BOX_V      = char(int(z'2502'), ucs4) ! │

   character(kind=ucs4, len=1), parameter :: DBOX_TL    = char(int(z'2554'), ucs4) ! ╔
   character(kind=ucs4, len=1), parameter :: DBOX_TR    = char(int(z'2557'), ucs4) ! ╗
   character(kind=ucs4, len=1), parameter :: DBOX_BL    = char(int(z'255A'), ucs4) ! ╚
   character(kind=ucs4, len=1), parameter :: DBOX_BR    = char(int(z'255D'), ucs4) ! ╝
   character(kind=ucs4, len=1), parameter :: DBOX_H     = char(int(z'2550'), ucs4) ! ═
   character(kind=ucs4, len=1), parameter :: DBOX_V     = char(int(z'2551'), ucs4) ! ║

   character(kind=ucs4, len=1), parameter :: BAR_FULL   = char(int(z'2588'), ucs4) ! █
   character(kind=ucs4, len=1), parameter :: BAR_EMPTY  = char(int(z'2591'), ucs4) ! ░
   character(kind=ucs4, len=1), parameter :: CHK_ON     = char(int(z'2611'), ucs4) ! ☑
   character(kind=ucs4, len=1), parameter :: CHK_OFF    = char(int(z'2610'), ucs4) ! ☐
   character(kind=ucs4, len=1), parameter :: SCR_THUMB  = char(int(z'2503'), ucs4) ! ┃
   character(kind=ucs4, len=1), parameter :: SCR_HTHUMB = char(int(z'2501'), ucs4) ! ━
   character(kind=ucs4, len=1), parameter :: RAD_ON     = char(int(z'25C9'), ucs4) ! ◉
   character(kind=ucs4, len=1), parameter :: RAD_OFF    = char(int(z'25CB'), ucs4) ! ○
   character(kind=ucs4, len=1), parameter :: DROP_ARR   = char(int(z'25BC'), ucs4) ! ▼
   character(kind=ucs4, len=1), parameter :: DROP_UP    = char(int(z'25B2'), ucs4) ! ▲
   character(kind=ucs4, len=1), parameter :: SCROLL_L   = char(int(z'25C2'), ucs4) ! ◂
   character(kind=ucs4, len=1), parameter :: SCROLL_R   = char(int(z'25B8'), ucs4) ! ▸

   ! Virtual Key & System Event Codes
   integer, parameter, public :: KEY_RESIZE = -2
   integer, parameter, public :: KEY_MOUSE  = -3
   integer, parameter, public :: KEY_ESC    = -27
   integer, parameter, public :: KEY_TAB    = -9
   integer, parameter, public :: KEY_ENTER  = -10
   integer, parameter, public :: KEY_SPACE  = -32
   integer, parameter, public :: KEY_UP     = -1000
   integer, parameter, public :: KEY_DOWN   = -1001
   integer, parameter, public :: KEY_RIGHT  = -1002
   integer, parameter, public :: KEY_LEFT   = -1003
   integer, parameter, public :: KEY_PGUP   = -1004
   integer, parameter, public :: KEY_PGDN   = -1005
   integer, parameter, public :: KEY_SLEFT  = -1006
   integer, parameter, public :: KEY_SRIGHT = -1007
   integer, parameter, public :: KEY_BTAB   = -1008

   ! ANSI Colors
   integer, parameter :: COLOR_DEFAULT = 39
   integer, parameter :: COLOR_RED     = 31
   integer, parameter :: COLOR_GREEN   = 32
   integer, parameter :: COLOR_YELLOW  = 33
   integer, parameter :: COLOR_BLUE    = 34
   integer, parameter :: COLOR_CYAN    = 36
   integer, parameter :: COLOR_WHITE   = 37

   logical, save, public :: global_monochrome = .false.
   logical, save, private :: mono_env_checked = .false.

   type :: ucs4_item_t
      character(kind=ucs4, len=:), allocatable :: text
   end type ucs4_item_t

   type :: mouse_event_t
      integer :: button = 0
      integer :: row = 0
      integer :: col = 0
      logical :: pressed = .false.
   end type mouse_event_t

   type :: cell_t
      character(kind=ucs4, len=1) :: ch = ucs4_" "
      integer :: fg = COLOR_WHITE
      integer :: bg = COLOR_DEFAULT
      logical :: bold = .false.
      logical :: inverse = .false.
   end type cell_t

   !> 2D virtual character cell buffer supporting diff rendering and ANSI export.
   type :: screen_buf_t
      integer :: rows = 0
      integer :: cols = 0
      type(cell_t), allocatable :: cells(:,:)
   contains
      procedure :: resize     => buf_resize
      procedure :: clear      => buf_clear
      procedure :: put_char   => buf_put_char
      procedure :: put_string => buf_put_string
   end type screen_buf_t

   abstract interface
      !> Callback signature for `button_t%on_click` and `screen_t%bind_button`.
      subroutine button_callback_iface()
      end subroutine button_callback_iface

      !> Callback signature for `checkbox_t%on_toggle`.
      subroutine checkbox_callback_iface(checked)
         logical, intent(in) :: checked !! New toggle state
      end subroutine checkbox_callback_iface

      !> Callback signature for `radiogroup_t%on_change` and `dropdown_t%on_change`.
      subroutine select_callback_iface(selected_idx, selected_text)
         import :: ucs4
         integer, intent(in) :: selected_idx !! 1-based index of selected item
         character(kind=ucs4, len=*), intent(in) :: selected_text !! UCS-4 label
      end subroutine select_callback_iface

      !> Callback signature for `screen_t%on_resize`.
      subroutine resize_callback_iface(rows, cols)
         integer, intent(in) :: rows !! Updated terminal row count
         integer, intent(in) :: cols !! Updated terminal column count
      end subroutine resize_callback_iface

      !> Callback signature for `screen_t%on_key` fallback handler.
      subroutine key_callback_iface(key_code, handled)
         integer, intent(in)  :: key_code
         logical, intent(out) :: handled
      end subroutine key_callback_iface

      !> Callback signature for `screen_t%on_wheel` fallback handler.
      subroutine wheel_callback_iface(row, col, delta, handled)
         integer, intent(in)  :: row, col, delta
         logical, intent(out) :: handled
      end subroutine wheel_callback_iface

   end interface

   interface
      subroutine enable_raw_mode() bind(C, name="enable_raw_mode")
      end subroutine enable_raw_mode

      subroutine disable_raw_mode() bind(C, name="disable_raw_mode")
      end subroutine disable_raw_mode

      integer(c_int) function stdout_is_tty() bind(C, name="stdout_is_tty")
         import :: c_int
      end function stdout_is_tty

      integer(c_int) function stdin_is_tty() bind(C, name="stdin_is_tty")
         import :: c_int
      end function stdin_is_tty

      subroutine get_term_size(rows, cols) bind(C, name="get_term_size")
         import :: c_int
         integer(c_int), intent(out) :: rows, cols
      end subroutine get_term_size



      integer(c_int) function read_key_byte(timeout_ms) bind(C, name="read_key_byte")
         import :: c_int
         integer(c_int), value :: timeout_ms
      end function read_key_byte

   end interface

   !> Abstract base class for all terminal UI widgets.
   type, abstract :: widget_t
      character(kind=ucs4, len=:), allocatable :: id !! Unique lookup identifier
      integer :: row = 1      !! Top row on the virtual canvas (1-based)
      integer :: col = 1      !! Left column on the virtual canvas (1-based)
      integer :: width = 20   !! Outer widget width in terminal cells
      integer :: height = 3   !! Outer widget height in terminal cells
      integer :: fg_color = COLOR_WHITE, bg_color = COLOR_DEFAULT
      logical :: has_focus = .false., focusable = .false., borderless = .false.
      logical :: visible = .true., tab_stop = .true.
      character(kind=ucs4, len=:), allocatable :: title
      procedure(button_callback_iface), pointer, nopass :: on_focus => null()
   contains
      procedure, private :: set_title_ucs4  => widget_set_title_ucs4
      procedure, private :: set_title_ascii => widget_set_title_ascii
      generic :: set_title => set_title_ucs4, set_title_ascii
      procedure :: contains     => widget_contains
      procedure :: draw_border  => widget_draw_border
      procedure :: handle_key   => widget_handle_key
      procedure :: handle_mouse => widget_handle_mouse
      procedure(draw_interface), deferred :: draw
   end type widget_t

   abstract interface
      subroutine draw_interface(this, buf)
         import :: widget_t, screen_buf_t
         class(widget_t), intent(in) :: this
         type(screen_buf_t), intent(inout) :: buf
      end subroutine draw_interface
   end interface

   type, extends(widget_t) :: textbox_t
      character(kind=ucs4, len=:), allocatable :: content
      logical :: word_wrap = .true.
      integer :: scroll_offset = 0
   contains
      procedure, private :: init_ucs4  => textbox_init_ucs4
      procedure, private :: init_ascii => textbox_init_ascii
      generic :: init => init_ucs4, init_ascii
      procedure, private :: set_text_ucs4  => textbox_set_text_ucs4
      procedure, private :: set_text_ascii => textbox_set_text_ascii
      generic :: set_text => set_text_ucs4, set_text_ascii
      procedure :: draw => textbox_draw
   end type textbox_t

   type, extends(widget_t) :: inputbox_t
      character(kind=ucs4, len=:), allocatable :: value
      integer                                  :: cursor_pos = 0, scroll_offset = 0
      integer                                  :: max_len = 256
      logical                                  :: secret = .false.
   contains
      procedure, private :: init_ucs4  => inputbox_init_ucs4
      procedure, private :: init_ascii => inputbox_init_ascii
      generic :: init => init_ucs4, init_ascii
      procedure :: handle_key => inputbox_handle_key
      procedure :: handle_mouse => inputbox_handle_mouse
      procedure :: draw => inputbox_draw
   end type inputbox_t

   type, extends(widget_t) :: button_t
      character(kind=ucs4, len=:), allocatable :: label
      logical :: brackets = .true.
      procedure(button_callback_iface), pointer, nopass :: on_click => null()
   contains
      procedure, private :: init_ucs4 => button_init_ucs4
      procedure, private :: init_ascii => button_init_ascii
      generic :: init => init_ucs4, init_ascii
      procedure :: handle_key => button_handle_key
      procedure :: handle_mouse => button_handle_mouse
      procedure :: draw => button_draw
   end type button_t

   type, extends(widget_t) :: checkbox_t
      character(kind=ucs4, len=:), allocatable :: label
      logical :: checked = .false.
      procedure(checkbox_callback_iface), pointer, nopass :: on_toggle => null()
   contains
      procedure, private :: init_ucs4 => checkbox_init_ucs4
      procedure, private :: init_ascii => checkbox_init_ascii
      generic :: init => init_ucs4, init_ascii
      procedure :: handle_key => checkbox_handle_key
      procedure :: handle_mouse => checkbox_handle_mouse
      procedure :: draw => checkbox_draw
   end type checkbox_t

   type, extends(widget_t) :: textlog_t
      type(ucs4_item_t), allocatable :: lines(:)
      integer :: scroll_offset = 0
      logical :: word_wrap = .true.
   contains
      procedure, private :: init_ucs4 => textlog_init_ucs4
      procedure, private :: init_ascii => textlog_init_ascii
      generic :: init => init_ucs4, init_ascii
      procedure, private :: append_ucs4 => textlog_append_ucs4
      procedure, private :: append_ascii => textlog_append_ascii
      generic :: append => append_ucs4, append_ascii
      procedure :: clear => textlog_clear
      procedure :: handle_key => textlog_handle_key
      procedure :: handle_mouse => textlog_handle_mouse
      procedure :: draw => textlog_draw
   end type textlog_t

   type, extends(widget_t) :: progressbar_t
      real, private :: progress = 0.0
   contains
      procedure, private :: init_ucs4 => pb_init_ucs4
      procedure, private :: init_ascii => pb_init_ascii
      generic :: init => init_ucs4, init_ascii
      procedure :: set_progress => pb_set_progress
      procedure :: draw => pb_draw
   end type progressbar_t

   type, extends(widget_t) :: radiogroup_t
      type(ucs4_item_t), allocatable :: options(:)
      integer :: selected = 1
      logical :: horizontal = .false.
      procedure(select_callback_iface), pointer, nopass :: on_change => null()
   contains
      procedure, private :: init_ucs4 => rg_init_ucs4
      procedure, private :: init_ascii => rg_init_ascii
      generic :: init => init_ucs4, init_ascii
      procedure :: handle_key => rg_handle_key
      procedure :: handle_mouse => rg_handle_mouse
      procedure :: draw => rg_draw
   end type radiogroup_t

   type, extends(widget_t) :: dropdown_t
      type(ucs4_item_t), allocatable :: options(:)
      integer :: selected = 1
      logical :: expanded = .false.
      procedure(select_callback_iface), pointer, nopass :: on_change => null()
   contains
      procedure, private :: init_ucs4 => dd_init_ucs4
      procedure, private :: init_ascii => dd_init_ascii
      generic :: init => init_ucs4, init_ascii
      procedure :: contains => dd_contains
      procedure :: handle_key => dd_handle_key
      procedure :: handle_mouse => dd_handle_mouse
      procedure :: draw => dd_draw
   end type dropdown_t

   type :: widget_holder_t
      class(widget_t), allocatable :: item
   end type widget_holder_t

!> Polymorphic screen manager with 2D viewport scrolling, diff rendering, and ANSI export.
   type :: screen_t
      type(widget_holder_t), allocatable :: widgets(:)
      integer :: focused_idx = 0
      integer :: term_rows = 24, term_cols = 80
      integer :: view_row = 0, view_col = 0
      integer :: ui_unit = output_unit
      logical :: running = .false.
      logical :: monochrome = .false.
      type(screen_buf_t) :: curr_buf, prev_buf
      procedure(resize_callback_iface), pointer, nopass :: on_resize => null()
      procedure(key_callback_iface), pointer, nopass :: on_key => null()
      procedure(wheel_callback_iface), pointer, nopass :: on_wheel => null()
   contains
      procedure :: ensure_visible => screen_ensure_visible
      procedure :: scroll_view => screen_scroll_view
      procedure :: add_widget => screen_add_widget
      procedure, private :: load_form_ucs4 => screen_load_form_ucs4
      procedure, private :: load_form_ascii => screen_load_form_ascii
      generic :: load_form => load_form_ucs4, load_form_ascii
      procedure, private :: find_idx_ucs4 => screen_find_idx_ucs4
      procedure, private :: find_idx_ascii => screen_find_idx_ascii
      generic :: find_idx => find_idx_ucs4, find_idx_ascii
      procedure, private :: get_value_ucs4 => screen_get_value_ucs4
      procedure, private :: get_value_ascii => screen_get_value_ascii
      generic :: get_value => get_value_ucs4, get_value_ascii
      procedure, private :: get_checked_ucs4 => screen_get_checked_ucs4
      procedure, private :: get_checked_ascii => screen_get_checked_ascii
      generic :: get_checked => get_checked_ucs4, get_checked_ascii
      procedure, private :: get_selected_ucs4 => screen_get_selected_ucs4
      procedure, private :: get_selected_ascii => screen_get_selected_ascii
      generic :: get_selected => get_selected_ucs4, get_selected_ascii
      procedure, private :: get_selected_text_ucs4 => screen_get_selected_text_ucs4
      procedure, private :: get_selected_text_ascii => screen_get_selected_text_ascii
      generic :: get_selected_text => get_selected_text_ucs4, get_selected_text_ascii
      procedure, private :: set_progress_ucs4 => screen_set_progress_ucs4
      procedure, private :: set_progress_ascii => screen_set_progress_ascii
      generic :: set_progress => set_progress_ucs4, set_progress_ascii
      procedure, private :: log_append_ucs4 => screen_log_append_ucs4
      procedure, private :: log_append_ascii => screen_log_append_ascii
      generic :: log_append => log_append_ucs4, log_append_ascii
      procedure, private :: bind_button_ucs4 => screen_bind_button_ucs4
      procedure, private :: bind_button_ascii => screen_bind_button_ascii
      generic :: bind_button => bind_button_ucs4, bind_button_ascii
      procedure :: compose => screen_compose
      procedure :: flush_unit => screen_flush_unit
      procedure :: dump_ansi => screen_dump_ansi
      procedure :: cycle_focus => screen_cycle_focus
      procedure :: set_focus => screen_set_focus
      procedure :: render => screen_render
      procedure :: run_loop => screen_run_loop
      procedure :: quit => screen_quit
   end type screen_t
contains

! --- UTF-8 <-> ISO_10646 Converters ---

   pure function utf8_to_ucs4(s) result(u)
      character(len=*), intent(in)             :: s
      character(kind=ucs4, len=:), allocatable :: u
      integer                                  :: i, n, b1, b2, b3, b4, cp, out_len
      character(kind=ucs4, len=len(s))         :: buf
      n = len(s); i = 1; out_len = 0
      do while (i <= n)
         b1 = iachar(s(i:i))
         if (b1 < 128) then
            cp = b1; i = i + 1
         else if (iand(b1, int(z'E0')) == int(z'C0') .and. i + 1 <= n) then
            b2 = iachar(s(i+1:i+1))
            cp = ior(ishft(iand(b1, int(z'1F')), 6), iand(b2, int(z'3F')))
            i = i + 2
         else if (iand(b1, int(z'F0')) == int(z'E0') .and. i + 2 <= n) then
            b2 = iachar(s(i+1:i+1)); b3 = iachar(s(i+2:i+2))
            cp = ior(ishft(iand(b1, int(z'0F')), 12), &
               ior(ishft(iand(b2, int(z'3F')), 6), iand(b3, int(z'3F'))))
            i = i + 3
         else if (iand(b1, int(z'F8')) == int(z'F0') .and. i + 3 <= n) then
            b2 = iachar(s(i+1:i+1)); b3 = iachar(s(i+2:i+2)); b4 = iachar(s(i+3:i+3))
            cp = ior(ishft(iand(b1, int(z'07')), 18), &
               ior(ishft(iand(b2, int(z'3F')), 12), &
               ior(ishft(iand(b3, int(z'3F')), 6), iand(b4, int(z'3F')))))
            i = i + 4
         else
            cp = int(z'FFFD'); i = i + 1
         end if
         out_len = out_len + 1
         buf(out_len:out_len) = char(cp, kind=ucs4)
      end do
      u = buf(1:out_len)
   end function utf8_to_ucs4


   pure function ucs4_to_utf8(u) result(s)
      character(kind=ucs4, len=*), intent(in) :: u
      character(len=:), allocatable           :: s
      integer                                 :: i, cp, out_len
      character(len=len(u)*4)                 :: buf
      out_len = 0
      do i = 1, len(u)
         cp = ichar(u(i:i))
         if (cp < int(z'80')) then
            out_len = out_len + 1
            buf(out_len:out_len) = achar(cp)
         else if (cp < int(z'800')) then
            buf(out_len+1:out_len+1) = achar(ior(int(z'C0'), ishft(cp, -6)))
            buf(out_len+2:out_len+2) = achar(ior(int(z'80'), iand(cp, int(z'3F'))))
            out_len = out_len + 2
         else if (cp < int(z'10000')) then
            buf(out_len+1:out_len+1) = achar(ior(int(z'E0'), ishft(cp, -12)))
            buf(out_len+2:out_len+2) = achar(ior(int(z'80'), iand(ishft(cp, -6), int(z'3F'))))
            buf(out_len+3:out_len+3) = achar(ior(int(z'80'), iand(cp, int(z'3F'))))
            out_len = out_len + 3
         else
            buf(out_len+1:out_len+1) = achar(ior(int(z'F0'), ishft(cp, -18)))
            buf(out_len+2:out_len+2) = achar(ior(int(z'80'), iand(ishft(cp, -12), int(z'3F'))))
            buf(out_len+3:out_len+3) = achar(ior(int(z'80'), iand(ishft(cp, -6), int(z'3F'))))
            buf(out_len+4:out_len+4) = achar(ior(int(z'80'), iand(cp, int(z'3F'))))
            out_len = out_len + 4
         end if
      end do
      s = buf(1:out_len)
   end function ucs4_to_utf8


! --- Word-Aligned Wrapping Helper ---
   subroutine wrap_ucs4_lines(text, max_width, lines_out)
      character(kind=ucs4, len=*), intent(in)     :: text
      integer, intent(in)                         :: max_width
      type(ucs4_item_t), allocatable, intent(out) :: lines_out(:)
      type(ucs4_item_t), allocatable              :: temp(:), grow(:)
      integer                                     :: pos, n, chunk_end, break_pos, cnt
      n = len(text)
      if (max_width < 1 .or. n == 0) then
         allocate(lines_out(1))
         lines_out(1)%text = ucs4_""
         return
      end if
      allocate(temp(n / max(1, max_width) + 4))
      cnt = 0; pos = 1
      do while (pos <= n)
         do while (pos <= n .and. text(pos:pos) == ucs4_" ")
            pos = pos + 1
         end do
         if (pos > n) exit
         chunk_end = min(n, pos + max_width - 1)
         if (chunk_end < n .and. text(chunk_end+1:chunk_end+1) /= ucs4_" ") then
            do break_pos = chunk_end, pos, -1
               if (text(break_pos:break_pos) == ucs4_" ") exit
            end do
            if (break_pos > pos) chunk_end = break_pos - 1
         end if
         cnt = cnt + 1
         if (cnt > size(temp)) then
            allocate(grow(size(temp) * 2))
            grow(1:size(temp)) = temp
            call move_alloc(grow, temp)
         end if
         temp(cnt)%text = trim(text(pos:chunk_end))
         pos = chunk_end + 1
      end do
      if (cnt == 0) then
         allocate(lines_out(1)); lines_out(1)%text = ucs4_""
      else
         allocate(lines_out(cnt)); lines_out(1:cnt) = temp(1:cnt)
      end if
   end subroutine wrap_ucs4_lines


! --- Screen Buffer Methods ---
   subroutine buf_resize(this, rows, cols)
      class(screen_buf_t), intent(inout) :: this
      integer, intent(in)                :: rows, cols
      if (this%rows == rows .and. this%cols == cols .and. allocated(this%cells)) return
      if (allocated(this%cells)) deallocate(this%cells)
      this%rows = max(1, rows); this%cols = max(1, cols)
      allocate(this%cells(this%rows, this%cols))
   end subroutine buf_resize


   subroutine buf_clear(this)
      class(screen_buf_t), intent(inout) :: this
      if (allocated(this%cells)) this%cells = cell_t()
   end subroutine buf_clear


   subroutine buf_put_char(this, r, c, ch, fg, bg, bold, inverse)
      class(screen_buf_t), intent(inout)      :: this
      integer, intent(in)                     :: r, c
      character(kind=ucs4, len=1), intent(in) :: ch
      integer, intent(in), optional           :: fg, bg
      logical, intent(in), optional           :: bold, inverse
      if (r < 1 .or. r > this%rows .or. c < 1 .or. c > this%cols) return
      this%cells(r, c)%ch = ch
      this%cells(r, c)%fg = COLOR_WHITE; this%cells(r, c)%bg = COLOR_DEFAULT
      this%cells(r, c)%bold = .false.; this%cells(r, c)%inverse = .false.
      if (present(fg)) this%cells(r, c)%fg = fg
      if (present(bg)) this%cells(r, c)%bg = bg
      if (present(bold)) this%cells(r, c)%bold = bold
      if (present(inverse)) this%cells(r, c)%inverse = inverse
   end subroutine buf_put_char


   subroutine buf_put_string(this, r, c, str, fg, bg, bold, inverse)
      class(screen_buf_t), intent(inout)      :: this
      integer, intent(in)                     :: r, c
      character(kind=ucs4, len=*), intent(in) :: str
      integer, intent(in), optional           :: fg, bg
      logical, intent(in), optional           :: bold, inverse
      integer                                 :: k
      do k = 1, len(str)
         if (c + k - 1 > this%cols) exit
         call this%put_char(r, c + k - 1, str(k:k), fg, bg, bold, inverse)
      end do
   end subroutine buf_put_string


! --- SGR Mouse & UTF-8 Input Decoder ---
   integer function read_input_event(mev) result(code)
      type(mouse_event_t), intent(out) :: mev
      integer(c_int)                   :: b1, b2, b3, b4
      integer                          :: nums(3), idx, val
      mev = mouse_event_t()
      b1 = read_key_byte(-1)
      if (b1 == -2) then
         code = KEY_RESIZE; return
      else if (b1 < 0) then
         code = -1; return
      end if
      if (b1 == 27) then
         b2 = read_key_byte(25)
         if (b2 == -1) then
            code = KEY_ESC; return
         else if (b2 == ichar('[')) then
            b3 = read_key_byte(25)
            if (b3 == ichar('<')) then
               nums = 0; idx = 1; val = 0
               do
                  b4 = read_key_byte(25)
                  if (b4 < 0) exit
                  if (b4 >= ichar('0') .and. b4 <= ichar('9')) then
                     val = val * 10 + (int(b4) - ichar('0'))
                  else if (b4 == ichar(';')) then
                     if (idx <= 3) nums(idx) = val
                     idx = idx + 1; val = 0
                  else if (b4 == ichar('M') .or. b4 == ichar('m')) then
                     if (idx <= 3) nums(idx) = val
                     mev%button = nums(1); mev%col = nums(2); mev%row = nums(3)
                     mev%pressed = (b4 == ichar('M'))
                     code = KEY_MOUSE; return
                  end if
               end do
            end if
            select case (b3)
             case (ichar('A')); code = KEY_UP
             case (ichar('B')); code = KEY_DOWN
             case (ichar('C')); code = KEY_RIGHT
             case (ichar('D')); code = KEY_LEFT
             case (ichar('Z')); code = KEY_BTAB
             case (ichar('1'))
               b4 = read_key_byte(25) ! ';'
               b4 = read_key_byte(25) ! '2'
               b4 = read_key_byte(25) ! 'C' or 'D'
               if (b4 == ichar('C')) code = KEY_SRIGHT
               if (b4 == ichar('D')) code = KEY_SLEFT
             case (ichar('5'))
               b4 = read_key_byte(25); code = KEY_PGUP
             case (ichar('6'))
               b4 = read_key_byte(25); code = KEY_PGDN
             case default; code = -1
            end select
            return
         end if
      end if
      if (b1 == 9) then
         code = KEY_TAB; return
      end if
      if (b1 == 10 .or. b1 == 13) then
         code = KEY_ENTER; return
      end if
      if (b1 < 128) then
         code = int(b1)
      else if (iand(b1, int(z'E0')) == int(z'C0')) then
         b2 = read_key_byte(25)
         code = ior(ishft(iand(int(b1), int(z'1F')), 6), iand(int(b2), int(z'3F')))
      else if (iand(b1, int(z'F0')) == int(z'E0')) then
         b2 = read_key_byte(25); b3 = read_key_byte(25)
         code = ior(ishft(iand(int(b1), int(z'0F')), 12), &
            ior(ishft(iand(int(b2), int(z'3F')), 6), iand(int(b3), int(z'3F'))))
      else if (iand(b1, int(z'F8')) == int(z'F0')) then
         b2 = read_key_byte(25); b3 = read_key_byte(25); b4 = read_key_byte(25)
         code = ior(ishft(iand(int(b1), int(z'07')), 18), &
            ior(ishft(iand(int(b2), int(z'3F')), 12), &
            ior(ishft(iand(int(b3), int(z'3F')), 6), iand(int(b4), int(z'3F')))))
      else
         code = -1
      end if
   end function read_input_event


! --- Base Widget ---
   subroutine widget_set_title_ucs4(this, title)
      class(widget_t), intent(inout)          :: this
      character(kind=ucs4, len=*), intent(in) :: title
      this%title = title
   end subroutine widget_set_title_ucs4


   subroutine widget_set_title_ascii(this, title)
      class(widget_t), intent(inout) :: this
      character(len=*), intent(in)   :: title
      this%title = utf8_to_ucs4(title)
   end subroutine widget_set_title_ascii


   logical function widget_contains(this, r, c) result(inside)
      class(widget_t), intent(in) :: this
      integer, intent(in)         :: r, c
      if (.not. this%visible) then
         inside = .false.
         return
      end if
      inside = (r >= this%row .and. r <= this%row + this%height - 1 .and. &
         c >= this%col .and. c <= this%col + this%width - 1)
   end function widget_contains


   subroutine widget_draw_border(this, buf)
      class(widget_t), intent(in)       :: this
      type(screen_buf_t), intent(inout) :: buf
      integer                           :: i, border_fg, max_t
      character(kind=ucs4, len=1)       :: tl, tr, bl, br, h, v
      if (this%borderless .or. this%width < 4 .or. this%height < 3) return
      if (this%has_focus) then
         border_fg = COLOR_YELLOW
         tl = DBOX_TL; tr = DBOX_TR; bl = DBOX_BL; br = DBOX_BR; h = DBOX_H; v = DBOX_V
      else
         border_fg = this%fg_color
         tl = BOX_TL; tr = BOX_TR; bl = BOX_BL; br = BOX_BR; h = BOX_H; v = BOX_V
      end if
      call buf%put_string(this%row, this%col, tl // repeat(h, this%width - 2) // tr, &
         fg=border_fg, bg=this%bg_color, bold=this%has_focus)
      if (allocated(this%title) .and. this%width > 6) then
         max_t = min(len(this%title), this%width - 6)
         call buf%put_string(this%row, this%col + 2, &
            ucs4_" " // this%title(1:max_t) // ucs4_" ", &
            fg=border_fg, bg=this%bg_color, bold=this%has_focus)
      end if
      do i = 1, this%height - 2
         call buf%put_string(this%row + i, this%col, &
            v // repeat(ucs4_" ", this%width - 2) // v, &
            fg=border_fg, bg=this%bg_color, bold=this%has_focus)
      end do
      call buf%put_string(this%row + this%height - 1, this%col, &
         bl // repeat(h, this%width - 2) // br, &
         fg=border_fg, bg=this%bg_color, bold=this%has_focus)
   end subroutine widget_draw_border


   subroutine widget_handle_key(this, key_code, handled)
      class(widget_t), intent(inout) :: this
      integer, intent(in)            :: key_code
      logical, intent(out)           :: handled
      handled = .false.
   end subroutine widget_handle_key


   subroutine widget_handle_mouse(this, mev, handled)
      class(widget_t), intent(inout)  :: this
      type(mouse_event_t), intent(in) :: mev
      logical, intent(out)            :: handled
      handled = .false.
   end subroutine widget_handle_mouse


! --- TextBox (Supports Word-Aligned Wrapping) ---
   subroutine textbox_init_ucs4(this, row, col, width, height, title, text, &
      fg_color, borderless, word_wrap, id)
      class(textbox_t), intent(inout)                   :: this
      integer, intent(in)                               :: row, col, width
      integer, intent(in), optional                     :: height, fg_color
      character(kind=ucs4, len=*), intent(in), optional :: title, text, id
      logical, intent(in), optional                     :: borderless, word_wrap

      this%row = row; this%col = col; this%width = width; this%height = 3
      if (present(height)) this%height = height
      if (present(title)) this%title = title
      if (present(text)) this%content = text
      if (present(fg_color)) this%fg_color = fg_color
      if (present(borderless)) this%borderless = borderless
      if (present(word_wrap)) this%word_wrap = word_wrap
      if (present(id)) this%id = id

   end subroutine textbox_init_ucs4


   subroutine textbox_init_ascii(this, row, col, width, title, height, text, &
      fg_color, borderless, word_wrap, id)
      class(textbox_t), intent(inout)        :: this
      integer, intent(in)                    :: row, col, width
      character(len=*), intent(in)           :: title
      integer, intent(in), optional          :: height, fg_color
      character(len=*), intent(in), optional :: text, id
      logical, intent(in), optional          :: borderless, word_wrap

      this%row = row; this%col = col; this%width = width; this%height = 3
      this%title = utf8_to_ucs4(title)
      if (present(height)) this%height = height
      if (present(text)) this%content = utf8_to_ucs4(text)
      if (present(fg_color)) this%fg_color = fg_color
      if (present(borderless)) this%borderless = borderless
      if (present(word_wrap)) this%word_wrap = word_wrap
      if (present(id)) this%id = utf8_to_ucs4(id)

   end subroutine textbox_init_ascii


   subroutine textbox_set_text_ucs4(this, text)
      class(textbox_t), intent(inout)         :: this
      character(kind=ucs4, len=*), intent(in) :: text

      this%content = text

   end subroutine textbox_set_text_ucs4


   subroutine textbox_set_text_ascii(this, text)
      class(textbox_t), intent(inout) :: this
      character(len=*), intent(in)    :: text

      this%content = utf8_to_ucs4(text)

   end subroutine textbox_set_text_ascii


   subroutine textbox_draw(this, buf)
      class(textbox_t), intent(in)      :: this
      type(screen_buf_t), intent(inout) :: buf
      integer                           :: max_c, r_off, c_off, vis_rows, i
      type(ucs4_item_t), allocatable    :: wrapped(:)
      call this%draw_border(buf)
      if (.not. allocated(this%content)) return
      r_off = merge(0, 1, this%borderless)
      c_off = merge(0, 2, this%borderless)
      max_c = this%width - c_off * 2
      if (max_c <= 0) return
      vis_rows = merge(1, max(1, this%height - 2), this%borderless)

      if (this%word_wrap .and. vis_rows > 1) then
         call wrap_ucs4_lines(this%content, max_c, wrapped)
         do i = 1, min(vis_rows, size(wrapped))
            call buf%put_string(this%row + r_off + i - 1, this%col + c_off, &
               wrapped(i)%text, fg=this%fg_color, bg=this%bg_color, bold=this%borderless)
         end do
      else
          block
             integer :: total_len, scr, end_idx
             total_len = len(this%content)
             scr = max(0, min(max(0, total_len - max_c), this%scroll_offset))
             end_idx = min(total_len, scr + max_c)
             if (end_idx >= scr + 1) then
                call buf%put_string(this%row + r_off, this%col + c_off, &
                   this%content(scr + 1:end_idx), &
                   fg=this%fg_color, bg=this%bg_color, bold=this%borderless)
             end if
             if (scr > 0) then
                call buf%put_char(this%row + r_off, this%col + c_off, SCROLL_L, &
                   fg=COLOR_YELLOW, bg=this%bg_color, bold=.true.)
             end if
             if (end_idx < total_len) then
                call buf%put_char(this%row + r_off, this%col + c_off + max_c - 1, SCROLL_R, &
                   fg=COLOR_YELLOW, bg=this%bg_color, bold=.true.)
             end if
          end block
      end if
   end subroutine textbox_draw

! --- InputBox (with Horizontal Scrolling & Overflow Indicators) ---
   subroutine inputbox_init_ucs4(this, row, col, width, title, initial_val, fg_color, id)
      class(inputbox_t), intent(inout)                  :: this
      integer, intent(in)                               :: row, col, width
      character(kind=ucs4, len=*), intent(in)           :: title
      character(kind=ucs4, len=*), intent(in), optional :: initial_val, id
      integer, intent(in), optional                     :: fg_color
      this%row = row; this%col = col; this%width = width; this%height = 3
      this%title = title; this%focusable = .true.
      if (present(fg_color)) this%fg_color = fg_color
      if (present(id)) this%id = id
      if (present(initial_val)) then
         this%value = initial_val
      else
         this%value = ucs4_""
      end if
      this%cursor_pos = len(this%value)
      this%scroll_offset = max(0, this%cursor_pos - max(1, width - 5))
   end subroutine inputbox_init_ucs4


   subroutine inputbox_init_ascii(this, row, col, width, title, initial_val, fg_color, id)
      class(inputbox_t), intent(inout)       :: this
      integer, intent(in)                    :: row, col, width
      character(len=*), intent(in)           :: title
      character(len=*), intent(in), optional :: initial_val, id
      integer, intent(in), optional          :: fg_color
      if (present(initial_val) .and. present(id)) then
         call this%init_ucs4(row, col, width, utf8_to_ucs4(title), &
            utf8_to_ucs4(initial_val), fg_color, utf8_to_ucs4(id))
      else if (present(initial_val)) then
         call this%init_ucs4(row, col, width, utf8_to_ucs4(title), &
            initial_val=utf8_to_ucs4(initial_val), fg_color=fg_color)
      else if (present(id)) then
         call this%init_ucs4(row, col, width, utf8_to_ucs4(title), &
            fg_color=fg_color, id=utf8_to_ucs4(id))
      else
         call this%init_ucs4(row, col, width, utf8_to_ucs4(title), fg_color=fg_color)
      end if
   end subroutine inputbox_init_ascii


   subroutine inputbox_handle_key(this, key_code, handled)
      class(inputbox_t), intent(inout) :: this
      integer, intent(in)              :: key_code
      logical, intent(out)             :: handled
      integer                          :: cur_len
      handled = .false.
      if (.not. allocated(this%value)) this%value = ucs4_""
      cur_len = len(this%value)
      if (key_code == KEY_LEFT) then
         if (this%cursor_pos > 0) this%cursor_pos = this%cursor_pos - 1
         handled = .true.
      else if (key_code == KEY_RIGHT) then
         if (this%cursor_pos < cur_len) this%cursor_pos = this%cursor_pos + 1
         handled = .true.
      else if (key_code == 127 .or. key_code == 8) then
         if (this%cursor_pos > 0 .and. cur_len > 0) then
            this%value = this%value(1:this%cursor_pos-1) // &
               this%value(this%cursor_pos+1:cur_len)
            this%cursor_pos = this%cursor_pos - 1
         end if
         handled = .true.
      else if (key_code >= 32 .and. key_code /= 127) then
         if (cur_len < this%max_len) then
            this%value = this%value(1:this%cursor_pos) // char(key_code, kind=ucs4) // &
               this%value(this%cursor_pos+1:cur_len)
            this%cursor_pos = this%cursor_pos + 1
         end if
         handled = .true.
      end if
      if (handled) then
         if (this%cursor_pos < this%scroll_offset) this%scroll_offset = this%cursor_pos
         if (this%cursor_pos >= this%scroll_offset + max(1, this%width - 4)) then
            this%scroll_offset = this%cursor_pos - max(1, this%width - 4) + 1
         end if
      end if
   end subroutine inputbox_handle_key


   subroutine inputbox_handle_mouse(this, mev, handled)
      class(inputbox_t), intent(inout) :: this
      type(mouse_event_t), intent(in)  :: mev
      logical, intent(out)             :: handled
      integer                          :: rel_col
      handled = .false.
      if (.not. allocated(this%value)) this%value = ucs4_""
      if (mev%pressed .and. mev%button == 0) then
         rel_col = mev%col - (this%col + 2) + this%scroll_offset
         this%cursor_pos = max(0, min(len(this%value), rel_col))
         handled = .true.
      end if
   end subroutine inputbox_handle_mouse


   subroutine inputbox_draw(this, buf)
      class(inputbox_t), intent(in)     :: this
      type(screen_buf_t), intent(inout) :: buf
      integer                           :: vis_w, scr, val_len, i, idx, c_pos
      character(kind=ucs4, len=1)       :: ch
      logical                           :: is_cur
      call this%draw_border(buf)
      vis_w = this%width - 4
      if (vis_w <= 1) return
      val_len = 0
      if (allocated(this%value)) val_len = len(this%value)
      scr = this%scroll_offset
      if (this%cursor_pos < scr) scr = this%cursor_pos
      if (this%cursor_pos >= scr + vis_w) scr = this%cursor_pos - vis_w + 1
      scr = max(0, scr)
      if (scr > 0) call buf%put_char(this%row + 1, this%col + 1, SCROLL_L, fg=COLOR_YELLOW, bg=this%bg_color, bold=.true.)
      if (scr + vis_w < val_len) &
      call buf%put_char(this%row + 1, this%col + this%width - 2, SCROLL_R, fg=COLOR_YELLOW, bg=this%bg_color, bold=.true.)
      do i = 0, vis_w - 1
         idx = scr + i + 1
         c_pos = this%col + 2 + i
         ch = ucs4_" "
         if (idx <= val_len) then
            if (this%secret) then
               ch = ucs4_"*"
            else
               ch = this%value(idx:idx)
            end if
         end if
         is_cur = (this%has_focus .and. (scr + i == this%cursor_pos))
         if (idx <= val_len .or. is_cur) then
            call buf%put_char(this%row + 1, c_pos, ch, fg=COLOR_CYAN, &
               bg=this%bg_color, bold=this%has_focus, inverse=is_cur)
         end if
      end do
   end subroutine inputbox_draw



   ! --- Button ---
   subroutine button_init_ucs4(this, row, col, width, label, on_click, fg_color, id)
      class(button_t), intent(inout)                    :: this
      integer, intent(in)                               :: row, col, width
      character(kind=ucs4, len=*), intent(in)           :: label
      procedure(button_callback_iface), optional        :: on_click
      integer, intent(in), optional                     :: fg_color
      character(kind=ucs4, len=*), intent(in), optional :: id

      this%row = row; this%col = col; this%width = width; this%height = 3
      this%label = label; this%focusable = .true.
      this%on_click => null()
      this%on_focus => null()
      if (present(on_click)) this%on_click => on_click
      if (present(fg_color)) this%fg_color = fg_color
      if (present(id)) this%id = id

   end subroutine button_init_ucs4


   subroutine button_init_ascii(this, row, col, width, label, on_click, fg_color, id)
      class(button_t), intent(inout)             :: this
      integer, intent(in)                        :: row, col, width
      character(len=*), intent(in)               :: label
      procedure(button_callback_iface), optional :: on_click
      integer, intent(in), optional              :: fg_color
      character(len=*), intent(in), optional     :: id

      if (present(id)) then
         call this%init_ucs4(row, col, width, utf8_to_ucs4(label), on_click, fg_color, utf8_to_ucs4(id))
      else
         call this%init_ucs4(row, col, width, utf8_to_ucs4(label), on_click, fg_color)
      end if
   end subroutine button_init_ascii



   subroutine button_handle_key(this, key_code, handled)
      class(button_t), intent(inout) :: this
      integer, intent(in)            :: key_code
      logical, intent(out)           :: handled

      handled = .false.
      if (key_code == KEY_ENTER .or. key_code == 32) then
         if (associated(this%on_click)) call this%on_click()
         handled = .true.
      end if
   end subroutine button_handle_key



   subroutine button_handle_mouse(this, mev, handled)
      class(button_t), intent(inout)  :: this
      type(mouse_event_t), intent(in) :: mev
      logical, intent(out)            :: handled

      handled = .false.
      if (mev%pressed .and. mev%button == 0) then
         if (associated(this%on_click)) call this%on_click()
         handled = .true.
      end if
   end subroutine button_handle_mouse



   subroutine button_draw(this, buf)
      class(button_t), intent(in)              :: this
      type(screen_buf_t), intent(inout)        :: buf
      integer                                  :: pad, inner_w
      character(kind=ucs4, len=:), allocatable :: text_out

      call this%draw_border(buf)
      inner_w = this%width - 2
      if (inner_w <= 2) return

      if (this%brackets) then
         text_out = ucs4_"[ " // this%label // ucs4_" ]"
      else
         text_out = this%label
      end if
      if (len(text_out) > inner_w) text_out = text_out(1:inner_w)
      pad = max(0, (inner_w - len(text_out)) / 2)

      if (this%has_focus) then
         call buf%put_string(this%row + 1, this%col + 1 + pad, text_out, &
            fg=COLOR_YELLOW, bg=this%bg_color, bold=.true., inverse=.true.)
      else
         call buf%put_string(this%row + 1, this%col + 1 + pad, text_out, &
            fg=this%fg_color, bg=this%bg_color, bold=.true.)
      end if
   end subroutine button_draw


   ! --- Checkbox ---
   subroutine checkbox_init_ucs4(this, row, col, width, label, checked, on_toggle, fg_color, id)
      class(checkbox_t), intent(inout)                  :: this
      integer, intent(in)                               :: row, col, width
      character(kind=ucs4, len=*), intent(in)           :: label
      logical, intent(in)                               :: checked
      procedure(checkbox_callback_iface), optional      :: on_toggle
      integer, intent(in), optional                     :: fg_color
      character(kind=ucs4, len=*), intent(in), optional :: id

      this%row = row; this%col = col; this%width = width; this%height = 3
      this%label = label; this%checked = checked; this%focusable = .true.
      this%on_toggle => null()
      this%on_focus  => null()
      if (present(on_toggle)) this%on_toggle => on_toggle
      if (present(fg_color)) this%fg_color = fg_color
      if (present(id)) this%id = id
   end subroutine checkbox_init_ucs4


   subroutine checkbox_init_ascii(this, row, col, width, label, checked, on_toggle, fg_color, id)
      class(checkbox_t), intent(inout)             :: this
      integer, intent(in)                          :: row, col, width
      character(len=*), intent(in)                 :: label
      logical, intent(in)                          :: checked
      procedure(checkbox_callback_iface), optional :: on_toggle
      integer, intent(in), optional                :: fg_color
      character(len=*), intent(in), optional       :: id

      if (present(id)) then
         call this%init_ucs4(row, col, width, utf8_to_ucs4(label), checked, on_toggle, fg_color, utf8_to_ucs4(id))
      else
         call this%init_ucs4(row, col, width, utf8_to_ucs4(label), checked, on_toggle, fg_color)
      end if
   end subroutine checkbox_init_ascii



   subroutine checkbox_handle_key(this, key_code, handled)
      class(checkbox_t), intent(inout) :: this
      integer, intent(in)              :: key_code
      logical, intent(out)             :: handled

      handled = .false.
      if (key_code == KEY_ENTER .or. key_code == 32) then
         this%checked = .not. this%checked
         if (associated(this%on_toggle)) call this%on_toggle(this%checked)
         handled = .true.
      end if
   end subroutine checkbox_handle_key



   subroutine checkbox_handle_mouse(this, mev, handled)
      class(checkbox_t), intent(inout) :: this
      type(mouse_event_t), intent(in)  :: mev
      logical, intent(out)             :: handled

      handled = .false.
      if (mev%pressed .and. mev%button == 0) then
         this%checked = .not. this%checked
         if (associated(this%on_toggle)) call this%on_toggle(this%checked)
         handled = .true.
      end if
   end subroutine checkbox_handle_mouse



   subroutine checkbox_draw(this, buf)
      class(checkbox_t), intent(in)            :: this
      type(screen_buf_t), intent(inout)        :: buf
      character(kind=ucs4, len=1)              :: box_icon
      character(kind=ucs4, len=:), allocatable :: line
      integer                                  :: max_c

      call this%draw_border(buf)
      if (this%width <= 4) return

      box_icon = merge(CHK_ON, CHK_OFF, this%checked)
      line = box_icon // ucs4_" " // this%label
      max_c = min(len(line), this%width - 4)

      call buf%put_string(this%row + 1, this%col + 2, line(1:max_c), &
         fg=merge(COLOR_GREEN, this%fg_color, this%checked), &
         bg=this%bg_color, bold=this%has_focus)
   end subroutine checkbox_draw



   ! --- TextLog (Word-Aligned Wrapping + Scrollbar) ---
   subroutine textlog_init_ucs4(this, row, col, width, height, title, fg_color, word_wrap, id)
      class(textlog_t), intent(inout)                   :: this
      integer, intent(in)                               :: row, col, width, height
      character(kind=ucs4, len=*), intent(in)           :: title
      integer, intent(in), optional                     :: fg_color
      logical, intent(in), optional                     :: word_wrap
      character(kind=ucs4, len=*), intent(in), optional :: id

      call this%clear()
      this%row = row; this%col = col; this%width = width; this%height = height
      this%title = title; this%focusable = .true.
      this%on_focus => null()
      if (present(fg_color)) this%fg_color = fg_color
      if (present(word_wrap)) this%word_wrap = word_wrap
      if (present(id)) this%id = id
   end subroutine textlog_init_ucs4


   subroutine textlog_init_ascii(this, row, col, width, height, title, fg_color, word_wrap, id)
      class(textlog_t), intent(inout)        :: this
      integer, intent(in)                    :: row, col, width, height
      character(len=*), intent(in)           :: title
      integer, intent(in), optional          :: fg_color
      logical, intent(in), optional          :: word_wrap
      character(len=*), intent(in), optional :: id

      if (present(id)) then
         call this%init_ucs4(row, col, width, height, utf8_to_ucs4(title), fg_color, word_wrap, utf8_to_ucs4(id))
      else
         call this%init_ucs4(row, col, width, height, utf8_to_ucs4(title), fg_color, word_wrap)
      end if
   end subroutine textlog_init_ascii



   subroutine textlog_clear(this)
      class(textlog_t), intent(inout) :: this
      if (allocated(this%lines)) deallocate(this%lines)
      this%scroll_offset = 0
   end subroutine textlog_clear


   subroutine textlog_append_ucs4(this, text)
      class(textlog_t), intent(inout)         :: this
      character(kind=ucs4, len=*), intent(in) :: text
      type(ucs4_item_t), allocatable          :: temp(:), wrapped(:)
      integer                                 :: n, m, visible_rows, wrap_w
      wrap_w = max(8, this%width - 5)
      if (this%word_wrap .and. len(text) > wrap_w) then
         call wrap_ucs4_lines(text, wrap_w, wrapped)
      else
         allocate(wrapped(1))
         wrapped(1)%text = text
      end if
      m = size(wrapped)
      if (.not. allocated(this%lines)) then
         allocate(this%lines(m))
         this%lines(1:m) = wrapped(1:m)
         n = m
      else
         n = size(this%lines) + m
         allocate(temp(n))
         temp(1:n-m) = this%lines
         temp(n-m+1:n) = wrapped(1:m)
         call move_alloc(temp, this%lines)
      end if
      visible_rows = max(1, this%height - 2)
      this%scroll_offset = max(0, n - visible_rows)
   end subroutine textlog_append_ucs4


   subroutine textlog_append_ascii(this, text)
      class(textlog_t), intent(inout) :: this
      character(len=*), intent(in)    :: text
      call this%append_ucs4(utf8_to_ucs4(text))
   end subroutine textlog_append_ascii


   subroutine textlog_handle_key(this, key_code, handled)
      class(textlog_t), intent(inout) :: this
      integer, intent(in)             :: key_code
      logical, intent(out)            :: handled
      integer                         :: max_scroll, visible_rows
      handled = .false.
      if (.not. allocated(this%lines)) return
      visible_rows = max(1, this%height - 2)
      max_scroll = max(0, size(this%lines) - visible_rows)
      if (key_code == KEY_UP) then
         this%scroll_offset = max(0, this%scroll_offset - 1)
         handled = .true.
      else if (key_code == KEY_DOWN) then
         this%scroll_offset = min(max_scroll, this%scroll_offset + 1)
         handled = .true.
      end if
   end subroutine textlog_handle_key


   subroutine textlog_handle_mouse(this, mev, handled)
      class(textlog_t), intent(inout) :: this
      type(mouse_event_t), intent(in) :: mev
      logical, intent(out)            :: handled
      integer                         :: max_scroll, visible_rows
      handled = .false.
      if (.not. allocated(this%lines)) return
      visible_rows = max(1, this%height - 2)
      max_scroll = max(0, size(this%lines) - visible_rows)
      if (mev%button == 64) then
         this%scroll_offset = max(0, this%scroll_offset - 2)
         handled = .true.
      else if (mev%button == 65) then
         this%scroll_offset = min(max_scroll, this%scroll_offset + 2)
         handled = .true.
      end if
   end subroutine textlog_handle_mouse


   subroutine textlog_draw(this, buf)
      class(textlog_t), intent(in)      :: this
      type(screen_buf_t), intent(inout) :: buf
      integer :: visible_rows, i, line_idx, max_c, total_lines, thumb_row
      call this%draw_border(buf)
      visible_rows = this%height - 2
      if (visible_rows <= 0 .or. this%width <= 5) return
      if (.not. allocated(this%lines)) return
      total_lines = size(this%lines)
      do i = 1, visible_rows
         line_idx = this%scroll_offset + i
         if (line_idx <= total_lines) then
            max_c = min(len(this%lines(line_idx)%text), this%width - 5)
            call buf%put_string(this%row + i, this%col + 2, this%lines(line_idx)%text(1:max_c), &
               fg=this%fg_color, bg=this%bg_color)
         end if
      end do
      if (total_lines > visible_rows) then
         thumb_row = 1 + nint(real(this%scroll_offset) / real(total_lines - visible_rows) * (visible_rows - 1))
         call buf%put_char(this%row + thumb_row, this%col + this%width - 2, SCR_THUMB, &
            fg=COLOR_YELLOW, bg=this%bg_color, bold=.true.)
      end if
   end subroutine textlog_draw


! --- ProgressBar ---
   subroutine pb_init_ucs4(this, row, col, width, title, initial_val, fg_color, id)
      class(progressbar_t), intent(inout)               :: this
      integer, intent(in)                               :: row, col, width
      character(kind=ucs4, len=*), intent(in), optional :: title, id
      real, intent(in), optional                        :: initial_val
      integer, intent(in), optional                     :: fg_color
      this%row = row; this%col = col; this%width = width; this%height = 3
      if (present(title)) this%title = title
      if (present(initial_val)) call this%set_progress(initial_val)
      if (present(fg_color)) this%fg_color = fg_color
      if (present(id)) this%id = id
   end subroutine pb_init_ucs4


   subroutine pb_init_ascii(this, row, col, width, title, initial_val, fg_color, id)
      class(progressbar_t), intent(inout)    :: this
      integer, intent(in)                    :: row, col, width
      character(len=*), intent(in)           :: title
      real, intent(in), optional             :: initial_val
      integer, intent(in), optional          :: fg_color
      character(len=*), intent(in), optional :: id
      this%row = row; this%col = col; this%width = width; this%height = 3
      this%title = utf8_to_ucs4(title)
      if (present(initial_val)) call this%set_progress(initial_val)
      if (present(fg_color)) this%fg_color = fg_color
      if (present(id)) this%id = utf8_to_ucs4(id)
   end subroutine pb_init_ascii


   subroutine pb_set_progress(this, val)
      class(progressbar_t), intent(inout) :: this
      real, intent(in)                    :: val
      this%progress = max(0.0, min(1.0, val))
   end subroutine pb_set_progress


   subroutine pb_draw(this, buf)
      class(progressbar_t), intent(in)  :: this
      type(screen_buf_t), intent(inout) :: buf
      integer                           :: bar_width, filled
      call this%draw_border(buf)
      bar_width = this%width - 4
      if (bar_width <= 0) return
      filled = nint(this%progress * bar_width)
      call buf%put_string(this%row + 1, this%col + 2, &
         repeat(BAR_FULL, filled) // repeat(BAR_EMPTY, bar_width - filled), &
         fg=COLOR_GREEN, bg=this%bg_color, bold=.true.)
   end subroutine pb_draw


! --- RadioGroup ---
   subroutine rg_init_ucs4(this, row, col, width, title, options, selected, horizontal, on_change, fg_color, id)
      class(radiogroup_t), intent(inout)                :: this
      integer, intent(in)                               :: row, col, width
      character(kind=ucs4, len=*), intent(in)           :: title
      character(kind=ucs4, len=*), intent(in)           :: options(:)
      integer, intent(in), optional                     :: selected, fg_color
      logical, intent(in), optional                     :: horizontal
      procedure(select_callback_iface), optional        :: on_change
      character(kind=ucs4, len=*), intent(in), optional :: id
      integer                                           :: i, n
      n = size(options)
      this%row = row; this%col = col; this%width = width
      this%title = title; this%focusable = .true.
      this%horizontal = .false.
      this%on_change => null()
      this%on_focus  => null()
      if (present(horizontal)) this%horizontal = horizontal
      this%height = merge(3, n + 2, this%horizontal)
      if (allocated(this%options)) deallocate(this%options)
      allocate(this%options(n))
      do i = 1, n
         this%options(i)%text = trim(options(i))
      end do
      this%selected = 1
      if (present(selected)) this%selected = max(1, min(n, selected))
      if (present(on_change)) this%on_change => on_change
      if (present(fg_color)) this%fg_color = fg_color
      if (present(id)) this%id = id
   end subroutine rg_init_ucs4

   subroutine rg_init_ascii(this, row, col, width, title, options, selected, horizontal, on_change, fg_color, id)
      class(radiogroup_t), intent(inout)                  :: this
      integer, intent(in)                                 :: row, col, width
      character(len=*), intent(in)                        :: title
      character(len=*), intent(in)                        :: options(:)
      integer, intent(in), optional                       :: selected, fg_color
      logical, intent(in), optional                       :: horizontal
      procedure(select_callback_iface), optional          :: on_change
      character(len=*), intent(in), optional              :: id
      character(kind=ucs4, len=len(options)), allocatable :: u_opts(:)
      integer                                             :: i
      allocate(u_opts(size(options)))
      do i = 1, size(options)
         u_opts(i) = utf8_to_ucs4(options(i))
      end do
      if (present(id)) then
         call this%init_ucs4(row, col, width, utf8_to_ucs4(title), u_opts, selected, &
            horizontal, on_change, fg_color, utf8_to_ucs4(id))
      else
         call this%init_ucs4(row, col, width, utf8_to_ucs4(title), u_opts, selected, &
            horizontal, on_change, fg_color)
      end if
   end subroutine rg_init_ascii


   subroutine rg_handle_key(this, key_code, handled)
      class(radiogroup_t), intent(inout) :: this
      integer, intent(in)                :: key_code
      logical, intent(out)               :: handled
      integer                            :: n, prev
      handled = .false.
      if (.not. allocated(this%options)) return
      n = size(this%options); prev = this%selected
      if (key_code == KEY_UP .or. key_code == KEY_LEFT) then
         this%selected = merge(n, this%selected - 1, this%selected <= 1)
         handled = .true.
      else if (key_code == KEY_DOWN .or. key_code == KEY_RIGHT .or. key_code == 32) then
         this%selected = merge(1, this%selected + 1, this%selected >= n)
         handled = .true.
      end if
      if (handled .and. this%selected /= prev .and. associated(this%on_change)) then
         call this%on_change(this%selected, this%options(this%selected)%text)
      end if
   end subroutine rg_handle_key


   subroutine rg_handle_mouse(this, mev, handled)
      class(radiogroup_t), intent(inout) :: this
      type(mouse_event_t), intent(in)    :: mev
      logical, intent(out)               :: handled
      integer                            :: idx, i, cur_c, item_w, prev
      handled = .false.
      if (.not. (mev%pressed .and. mev%button == 0) .or. .not. allocated(this%options)) return
      prev = this%selected
      if (.not. this%horizontal) then
         idx = mev%row - this%row
         if (idx >= 1 .and. idx <= size(this%options)) then
            this%selected = idx; handled = .true.
         end if
      else
         cur_c = this%col + 2
         do i = 1, size(this%options)
            item_w = len(this%options(i)%text) + 4
            if (mev%col >= cur_c .and. mev%col < cur_c + item_w) then
               this%selected = i; handled = .true.; exit
            end if
            cur_c = cur_c + item_w
         end do
      end if
      if (handled .and. this%selected /= prev .and. associated(this%on_change)) then
         call this%on_change(this%selected, this%options(this%selected)%text)
      end if
   end subroutine rg_handle_mouse


   subroutine rg_draw(this, buf)
      class(radiogroup_t), intent(in)          :: this
      type(screen_buf_t), intent(inout)        :: buf
      integer                                  :: i, cur_c, max_c, fg
      character(kind=ucs4, len=1)              :: icon
      character(kind=ucs4, len=:), allocatable :: item_str
      call this%draw_border(buf)
      if (.not. allocated(this%options) .or. this%width <= 4) return
      cur_c = this%col + 2
      do i = 1, size(this%options)
         icon = merge(RAD_ON, RAD_OFF, i == this%selected)
         fg = merge(COLOR_GREEN, this%fg_color, i == this%selected)
         item_str = icon // ucs4_" " // this%options(i)%text
         if (.not. this%horizontal) then
            max_c = min(len(item_str), this%width - 4)
            call buf%put_string(this%row + i, this%col + 2, item_str(1:max_c), &
               fg=fg, bg=this%bg_color, bold=(i == this%selected))
         else
            if (cur_c + len(item_str) <= this%col + this%width - 2) then
               call buf%put_string(this%row + 1, cur_c, item_str, &
                  fg=fg, bg=this%bg_color, bold=(i == this%selected))
            end if
            cur_c = cur_c + len(item_str) + 2
         end if
      end do
   end subroutine rg_draw


! --- Dropdown ---
   subroutine dd_init_ucs4(this, row, col, width, title, options, selected, on_change, fg_color, id)
      class(dropdown_t), intent(inout)                  :: this
      integer, intent(in)                               :: row, col, width
      character(kind=ucs4, len=*), intent(in)           :: title
      character(kind=ucs4, len=*), intent(in)           :: options(:)
      integer, intent(in), optional                     :: selected, fg_color
      procedure(select_callback_iface), optional        :: on_change
      character(kind=ucs4, len=*), intent(in), optional :: id
      integer                                           :: i, n
      n = size(options)
      this%row = row; this%col = col; this%width = width; this%height = 3
      this%title = title; this%focusable = .true.
      this%expanded  = .false.
      this%on_change => null()
      this%on_focus  => null()
      if (allocated(this%options)) deallocate(this%options)
      allocate(this%options(n))
      do i = 1, n
         this%options(i)%text = trim(options(i))
      end do
      this%selected = 1
      if (present(selected)) this%selected = max(1, min(n, selected))
      if (present(on_change)) this%on_change => on_change
      if (present(fg_color)) this%fg_color = fg_color
      if (present(id)) this%id = id
   end subroutine dd_init_ucs4


   subroutine dd_init_ascii(this, row, col, width, title, options, selected, on_change, fg_color, id)
      class(dropdown_t), intent(inout)                    :: this
      integer, intent(in)                                 :: row, col, width
      character(len=*), intent(in)                        :: title
      character(len=*), intent(in)                        :: options(:)
      integer, intent(in), optional                       :: selected, fg_color
      procedure(select_callback_iface), optional          :: on_change
      character(len=*), intent(in), optional              :: id
      character(kind=ucs4, len=len(options)), allocatable :: u_opts(:)
      integer                                             :: i
      allocate(u_opts(size(options)))
      do i = 1, size(options)
         u_opts(i) = utf8_to_ucs4(options(i))
      end do
      if (present(id)) then
         call this%init_ucs4(row, col, width, utf8_to_ucs4(title), u_opts, selected, &
            on_change, fg_color, utf8_to_ucs4(id))
      else
         call this%init_ucs4(row, col, width, utf8_to_ucs4(title), u_opts, selected, &
            on_change, fg_color)
      end if
   end subroutine dd_init_ascii


   logical function dd_contains(this, r, c) result(inside)
      class(dropdown_t), intent(in) :: this
      integer, intent(in)           :: r, c
      integer                       :: eff_h
      if (.not. this%visible) then
         inside = .false.
         return
      end if
      eff_h = this%height
      if (this%expanded .and. allocated(this%options)) eff_h = 3 + size(this%options) + 1
      inside = (r >= this%row .and. r <= this%row + eff_h - 1 .and. &
         c >= this%col .and. c <= this%col + this%width - 1)
   end function dd_contains


   subroutine dd_handle_key(this, key_code, handled)
      class(dropdown_t), intent(inout) :: this
      integer, intent(in)              :: key_code
      logical, intent(out)             :: handled
      integer                          :: n, prev
      handled = .false.
      if (.not. allocated(this%options)) return
      n = size(this%options); prev = this%selected
      if (key_code == KEY_ENTER .or. key_code == 32) then
         this%expanded = .not. this%expanded
         handled = .true.
      else if (key_code == KEY_UP) then
         this%selected = merge(n, this%selected - 1, this%selected <= 1)
         handled = .true.
      else if (key_code == KEY_DOWN) then
         this%selected = merge(1, this%selected + 1, this%selected >= n)
         handled = .true.
      end if
      if (handled .and. this%selected /= prev .and. associated(this%on_change)) then
         call this%on_change(this%selected, this%options(this%selected)%text)
      end if
   end subroutine dd_handle_key


   subroutine dd_handle_mouse(this, mev, handled)
      class(dropdown_t), intent(inout) :: this
      type(mouse_event_t), intent(in)  :: mev
      logical, intent(out)             :: handled
      integer                          :: pick, prev
      handled = .false.
      if (.not. (mev%pressed .and. mev%button == 0) .or. .not. allocated(this%options)) return
      if (mev%row <= this%row + 2) then
         this%expanded = .not. this%expanded
         handled = .true.
      else if (this%expanded) then
         pick = mev%row - (this%row + 2)
         if (pick >= 1 .and. pick <= size(this%options)) then
            prev = this%selected
            this%selected = pick
            this%expanded = .false.
            if (this%selected /= prev .and. associated(this%on_change)) then
               call this%on_change(this%selected, this%options(this%selected)%text)
            end if
         else
            this%expanded = .false.
         end if
         handled = .true.
      end if
   end subroutine dd_handle_mouse


   subroutine dd_draw(this, buf)
      class(dropdown_t), intent(in)            :: this
      type(screen_buf_t), intent(inout)        :: buf
      integer                                  :: max_c, i, list_r
      character(kind=ucs4, len=1)              :: arrow
      character(kind=ucs4, len=:), allocatable :: cur_txt, row_txt
      call this%draw_border(buf)
      if (.not. allocated(this%options) .or. this%width <= 6) return
      arrow = merge(DROP_UP, DROP_ARR, this%expanded)
      cur_txt = this%options(this%selected)%text
      max_c = min(len(cur_txt), this%width - 6)
      call buf%put_string(this%row + 1, this%col + 2, cur_txt(1:max_c), &
         fg=COLOR_CYAN, bg=this%bg_color, bold=this%has_focus)
      call buf%put_char(this%row + 1, this%col + this%width - 3, arrow, &
         fg=COLOR_YELLOW, bg=this%bg_color, bold=.true.)
      if (this%expanded) then
         do i = 1, size(this%options)
            list_r = this%row + 2 + i
            row_txt = repeat(ucs4_" ", this%width - 2)
            max_c = min(len(this%options(i)%text), this%width - 4)
            row_txt(2:1+max_c) = this%options(i)%text(1:max_c)
            call buf%put_string(list_r, this%col, BOX_V // row_txt // BOX_V, &
               fg=COLOR_YELLOW, bg=this%bg_color, &
               bold=(i == this%selected), inverse=(i == this%selected))
         end do
         call buf%put_string(this%row + 3 + size(this%options), this%col, &
            BOX_BL // repeat(BOX_H, this%width - 2) // BOX_BR, &
            fg=COLOR_YELLOW, bg=this%bg_color, bold=.true.)
      end if
   end subroutine dd_draw


! --- Screen Manager, 2D Viewport Diff Engine & ANSI File Capture ---
   subroutine screen_add_widget(this, w)
      class(screen_t), intent(inout) :: this
      class(widget_t), intent(in)    :: w
      integer                        :: n
      call grow_widget_array(this%widgets, w)
      if (allocated(this%widgets)) then
         n = size(this%widgets)
         if (this%focused_idx == 0 .and. this%widgets(n)%item%focusable) then
            this%focused_idx = n
            this%widgets(n)%item%has_focus = .true.
         end if
      end if
   end subroutine screen_add_widget


   subroutine grow_widget_array(widgets, w)
      type(widget_holder_t), allocatable, intent(inout) :: widgets(:)
      class(widget_t), intent(in)                       :: w
      type(widget_holder_t), allocatable                :: temp(:)
      integer                                           :: i, n
      if (.not. allocated(widgets)) then
         allocate(widgets(1))
         allocate(widgets(1)%item, source=w)
      else
         n = size(widgets) + 1
         allocate(temp(n))
         do i = 1, n - 1
            if (allocated(widgets(i)%item)) then
               allocate(temp(i)%item, source=widgets(i)%item)
            end if
         end do
         allocate(temp(n)%item, source=w)
         call move_alloc(temp, widgets)
      end if
   end subroutine grow_widget_array


   subroutine screen_compose(this)
      class(screen_t), intent(inout) :: this
      integer                        :: i, max_r, max_c, w_bot, w_right
      logical                        :: is_open_dd
      max_r = this%term_rows
      max_c = this%term_cols
      if (allocated(this%widgets)) then
         do i = 1, size(this%widgets)
            if (.not. this%widgets(i)%item%visible) cycle
            w_bot = this%widgets(i)%item%row + this%widgets(i)%item%height
            select type (w => this%widgets(i)%item)
             type is (dropdown_t)
               if (w%expanded .and. allocated(w%options)) w_bot = w_bot + size(w%options) + 1
            end select
            w_right = this%widgets(i)%item%col + this%widgets(i)%item%width
            max_r = max(max_r, w_bot)
            max_c = max(max_c, w_right)
         end do
      end if
      call this%curr_buf%resize(max_r, max_c)
      call this%curr_buf%clear()
      if (.not. allocated(this%widgets)) return
      do i = 1, size(this%widgets)
         if (.not. this%widgets(i)%item%visible) cycle
         is_open_dd = .false.
         select type (w => this%widgets(i)%item)
          type is (dropdown_t)
            is_open_dd = w%expanded
         end select
         if (.not. is_open_dd) call this%widgets(i)%item%draw(this%curr_buf)
      end do
      do i = 1, size(this%widgets)
         if (.not. this%widgets(i)%item%visible) cycle
         select type (w => this%widgets(i)%item)
          type is (dropdown_t)
            if (w%expanded) call w%draw(this%curr_buf)
         end select
      end do
   end subroutine screen_compose

   subroutine screen_flush_unit(this, unit_num, full_redraw)
      class(screen_t), intent(inout) :: this
      integer, intent(in)            :: unit_num
      logical, intent(in)            :: full_redraw
      integer                        :: r, c, vr, vc, out_rows, out_cols, max_vr, max_vc
      integer                        :: last_r, last_c, cur_fg, cur_bg, b_code, inv_code, actual_bg, thumb_pos
      logical                        :: cur_bold, cur_inv, need_diff, changed, attr_changed
      type(cell_t)                   :: cell, prev_cell
      if (full_redraw) then
         out_rows = this%curr_buf%rows
         out_cols = this%curr_buf%cols
         this%view_row = 0; this%view_col = 0
      else
         out_rows = this%term_rows
         out_cols = this%term_cols
         max_vr = max(0, this%curr_buf%rows - out_rows)
         max_vc = max(0, this%curr_buf%cols - out_cols)
         this%view_row = max(0, min(max_vr, this%view_row))
         this%view_col = max(0, min(max_vc, this%view_col))
      end if
      need_diff = (.not. full_redraw) .and. allocated(this%prev_buf%cells) .and. &
         (this%prev_buf%rows == out_rows) .and. &
         (this%prev_buf%cols == out_cols)
      if (.not. need_diff) then
         write(unit_num, '(A, "[2J", A, "[H")', advance='no') ESC, ESC
      end if
      last_r = -1; last_c = -1
      cur_fg = -1; cur_bg = -1
      cur_bold = .false.; cur_inv = .false.
      do r = 1, out_rows
         vr = r + this%view_row
         do c = 1, out_cols
            vc = c + this%view_col
            if (vr <= this%curr_buf%rows .and. vc <= this%curr_buf%cols) then
               cell = this%curr_buf%cells(vr, vc)
            else
               cell = cell_t()
            end if
            if (.not. full_redraw .and. c == out_cols .and. this%curr_buf%rows > out_rows) then
               max_vr = this%curr_buf%rows - out_rows
               thumb_pos = 1 + nint(real(this%view_row) / real(max_vr) * (out_rows - 1))
               if (r == thumb_pos) then
                  cell%ch = SCR_THUMB; cell%fg = COLOR_YELLOW; cell%bold = .true.
               end if
            end if
            if (.not. full_redraw .and. r == out_rows .and. this%curr_buf%cols > out_cols) then
               max_vc = this%curr_buf%cols - out_cols
               thumb_pos = 1 + nint(real(this%view_col) / real(max_vc) * (out_cols - 1))
               if (c == thumb_pos) then
                  cell%ch = SCR_HTHUMB; cell%fg = COLOR_YELLOW; cell%bold = .true.
               end if
            end if
            if (need_diff) then
               prev_cell = this%prev_buf%cells(r, c)
               changed = (cell%ch /= prev_cell%ch) .or. (cell%fg /= prev_cell%fg) .or. &
                  (cell%bg /= prev_cell%bg) .or. (cell%bold .neqv. prev_cell%bold) .or. &
                  (cell%inverse .neqv. prev_cell%inverse)
               if (.not. changed) cycle
            end if
            if (r /= last_r .or. c /= last_c + 1) then
               write(unit_num, '(A, "[", I0, ";", I0, "H")', advance='no') ESC, r, c
            end if
            attr_changed = (cell%fg /= cur_fg) .or. (cell%bg /= cur_bg) .or. &
               (cell%bold .neqv. cur_bold) .or. (cell%inverse .neqv. cur_inv)
            if (attr_changed) then
               b_code = merge(1, 0, cell%bold)
               inv_code = merge(7, 27, cell%inverse)
               if (this%monochrome .or. global_monochrome) then
                  write(unit_num, '(A, "[", I0, ";", I0, ";39;49m")', advance='no') &
                     ESC, b_code, inv_code
               else
                  actual_bg = cell%bg
                  if (actual_bg >= 30 .and. actual_bg <= 39) actual_bg = actual_bg + 10
                  write(unit_num, '(A, "[", I0, ";", I0, ";", I0, ";", I0, "m")', advance='no') &
                     ESC, b_code, inv_code, cell%fg, actual_bg
               end if
               cur_fg = cell%fg; cur_bg = cell%bg
               cur_bold = cell%bold; cur_inv = cell%inverse
            end if
            write(unit_num, '(A)', advance='no') cell%ch
            last_r = r; last_c = c
         end do
         if (full_redraw) then
            write(unit_num, '(A, "[0m")') ESC
            cur_fg = -1; cur_bg = -1; cur_bold = .false.; cur_inv = .false.
            last_r = -1; last_c = -1
         end if
      end do
      write(unit_num, '(A, "[0m")', advance='no') ESC
      flush(unit_num)
   end subroutine screen_flush_unit

!> Writes the full virtual screen canvas with ANSI SGR escape sequences and
!> UTF-8 box-drawing characters to |filename| for HTML or SVG conversion.
   subroutine screen_dump_ansi(this, filename, rows, cols)
      class(screen_t), intent(inout) :: this
      character(len=*), intent(in)   :: filename
      integer, intent(in), optional  :: rows, cols
      integer                        :: unit_num
      if (present(rows)) this%term_rows = rows
      if (present(cols)) this%term_cols = cols
      call this%compose()
      open(newunit=unit_num, file=filename, status='replace', action='write', encoding='UTF-8')
      call this%flush_unit(unit_num, full_redraw=.true.)
      close(unit_num)
   end subroutine screen_dump_ansi


   subroutine screen_ensure_visible(this, idx)
      class(screen_t), intent(inout) :: this
      integer, intent(in)            :: idx
      integer                        :: top_r, bot_r, left_c, right_c
      if (.not. allocated(this%widgets)) return
      if (idx < 1 .or. idx > size(this%widgets)) return
      top_r = this%widgets(idx)%item%row
      bot_r = top_r + this%widgets(idx)%item%height - 1
      left_c = this%widgets(idx)%item%col
      right_c = left_c + this%widgets(idx)%item%width - 1
      if (top_r - 1 < this%view_row) this%view_row = max(0, top_r - 2)
      if (bot_r > this%view_row + this%term_rows) this%view_row = bot_r - this%term_rows + 1
      if (left_c - 1 < this%view_col) this%view_col = max(0, left_c - 2)
      if (right_c > this%view_col + this%term_cols) this%view_col = right_c - this%term_cols + 1
   end subroutine screen_ensure_visible


   subroutine screen_scroll_view(this, dr, dc)
      class(screen_t), intent(inout) :: this
      integer, intent(in)            :: dr, dc
      integer                        :: max_vr, max_vc
      max_vr = max(0, this%curr_buf%rows - this%term_rows)
      max_vc = max(0, this%curr_buf%cols - this%term_cols)
      this%view_row = max(0, min(max_vr, this%view_row + dr))
      this%view_col = max(0, min(max_vc, this%view_col + dc))
   end subroutine screen_scroll_view


!> Parses a declarative ASCII/UTF-8 form blueprint into positioned widgets.
   subroutine screen_load_form_ucs4(this, template, start_row, start_col)
      class(screen_t), intent(inout)            :: this
      character(kind=ucs4, len=*), intent(in)   :: template(:)
      integer, intent(in), optional             :: start_row, start_col
      integer                                   :: i, r, c, base_r, max_right_col, p1, p2, pos
      integer                                   :: cur_col, n_opts, h_rows, pct_val
      character(kind=ucs4, len=:), allocatable  :: line, lbl, body, id_str
      character(kind=ucs4, len=64), allocatable :: opts(:)
      type(textbox_t)                           :: tb
      type(inputbox_t)                          :: ib
      type(checkbox_t)                          :: cb
      type(button_t)                            :: btn
      type(progressbar_t)                       :: pb
      type(textlog_t)                           :: tl
      type(radiogroup_t)                        :: rg
      type(dropdown_t)                          :: dd
      r = 2; c = 3
      if (present(start_row)) r = start_row
      if (present(start_col)) c = start_col
      base_r = r; max_right_col = c
      do i = 1, size(template)
         line = trim(template(i))
         if (len(line) == 0) then
            r = r + 1; cycle
         end if
         if (len(line) >= 2 .and. line(1:2) == ucs4_"||") then
            r = base_r
            if (len(line) > 2) then
               c = extract_first_int(line(3:), default_val=max_right_col + 3)
            else
               c = max_right_col + 3
            end if
            cycle
         end if
         if (line(1:1) == ucs4_"#") then
            lbl = trim(adjustl(line(2:)))
            call tb%init(row=r, col=c, width=len(lbl)+2, height=1, text=lbl, &
               fg_color=COLOR_GREEN, borderless=.true.)
            call this%add_widget(tb)
            r = r + 2
         else if (len(line) >= 4 .and. line(1:1) == ucs4_"[" .and. line(3:3) == ucs4_"]") then
            lbl = trim(adjustl(line(4:)))
            id_str = to_lower_ucs4(lbl)
            call cb%init(row=r, col=c, width=len(lbl)+8, label=lbl, &
               checked=(line(2:2) == ucs4_"x" .or. line(2:2) == ucs4_"X"), id=id_str)
            call this%add_widget(cb)
            r = r + 3
         else if (index(line, ucs4_"(o)") > 0 .or. index(line, ucs4_"( )") > 0) then
            call parse_radio_line(line, opts, n_opts, h_rows)
            if (n_opts > 0) then
               id_str = to_lower_ucs4(trim(opts(1)))
               call rg%init(row=r, col=c, width=max(24, len(line)+4), title=ucs4_"Select Option", &
                  options=opts(1:n_opts), selected=h_rows, horizontal=.true., id=id_str)
               call this%add_widget(rg)
               r = r + 3
            end if
         else if (index(line, ucs4_"[[") > 1 .and. index(line, ucs4_"]]") > index(line, ucs4_"[[")) then
            p1 = index(line, ucs4_"[["); p2 = index(line, ucs4_"]]")
            lbl = extract_label(line(1:p1-1))
            id_str = to_lower_ucs4(lbl)
            body = trim(adjustl(line(p1+2:p2-1)))
            h_rows = extract_first_int(body, default_val=6)
            call tl%init(row=r, col=c, width=max(36, (p2 - p1) + 6), height=h_rows+2, title=lbl, id=id_str)
            call this%add_widget(tl)
            r = r + h_rows + 2
         else if (index(line, ucs4_"[") > 1 .and. index(line, ucs4_"]") > index(line, ucs4_"[")) then
            p1 = index(line, ucs4_"["); p2 = index(line, ucs4_"]")
            lbl = extract_label(line(1:p1-1))
            id_str = to_lower_ucs4(lbl)
            body = trim(adjustl(line(p1+1:p2-1)))
            if (index(body, ucs4_"|") > 0) then
               if (body(len(body):len(body)) == ucs4_"v" .or. body(len(body):len(body)) == ucs4_"V") then
                  body = trim(body(1:len(body)-1))
               end if
               call split_pipe_options(body, opts, n_opts)
               call dd%init(row=r, col=c, width=max(20, (p2 - p1) + 4), title=lbl, &
                  options=opts(1:n_opts), id=id_str)
               call this%add_widget(dd)
            else if (index(body, ucs4_"=") > 0 .and. index(body, ucs4_"%") > 0) then
               pct_val = extract_first_int(body, default_val=0)
               call pb%init(row=r, col=c, width=max(20, (p2 - p1) + 4), title=lbl, &
                  initial_val=real(pct_val)/100.0, id=id_str)
               call this%add_widget(pb)
            else
               call ib%init(row=r, col=c, width=max(16, (p2 - p1) + 4), title=lbl, id=id_str)
               call this%add_widget(ib)
            end if
            r = r + 3
         else if (index(line, ucs4_"{") > 1 .and. index(line, ucs4_"}") > index(line, ucs4_"{")) then
            p1 = index(line, ucs4_"{"); p2 = index(line, ucs4_"}")
            lbl = extract_label(line(1:p1-1))
            id_str = to_lower_ucs4(lbl)
            body = trim(adjustl(line(p1+1:p2-1)))
            call tb%init(row=r, col=c, width=max(30, (p2 - p1) + 4), height=4, title=lbl, text=body, id=id_str)
            call this%add_widget(tb)
            r = r + 4
         else
            pos = 1; cur_col = c
            do
               p1 = index(line(pos:), ucs4_"<")
               if (p1 == 0) exit
               p1 = pos + p1 - 1
               p2 = index(line(p1:), ucs4_">")
               if (p2 == 0) exit
               p2 = p1 + p2 - 1
               lbl = trim(adjustl(line(p1+1:p2-1)))
               id_str = to_lower_ucs4(lbl)
               call btn%init(row=r, col=cur_col, width=len(lbl)+6, label=lbl, id=id_str)
               call this%add_widget(btn)
               cur_col = cur_col + len(lbl) + 8
               pos = p2 + 1
            end do
            if (cur_col > c) r = r + 3
         end if
         if (allocated(this%widgets)) then
            p1 = size(this%widgets)
            max_right_col = max(max_right_col, this%widgets(p1)%item%col + this%widgets(p1)%item%width - 1)
         end if
      end do
   end subroutine screen_load_form_ucs4


   subroutine screen_load_form_ascii(this, template, start_row, start_col)
      class(screen_t), intent(inout)                       :: this
      character(len=*), intent(in)                         :: template(:)
      integer, intent(in), optional                        :: start_row, start_col
      character(kind=ucs4, len=len(template)), allocatable :: u_tmpl(:)
      integer                                              :: i
      allocate(u_tmpl(size(template)))
      do i = 1, size(template)
         u_tmpl(i) = utf8_to_ucs4(template(i))
      end do
      call this%load_form_ucs4(u_tmpl, start_row, start_col)
   end subroutine screen_load_form_ascii


   pure function extract_label(raw) result(lbl)
      character(kind=ucs4, len=*), intent(in)  :: raw
      character(kind=ucs4, len=:), allocatable :: lbl
      lbl = trim(adjustl(raw))
      if (len(lbl) > 0) then
         if (lbl(len(lbl):len(lbl)) == ucs4_":") lbl = trim(lbl(1:len(lbl)-1))
      end if
   end function extract_label


   integer function extract_first_int(s, default_val) result(val)
      character(kind=ucs4, len=*), intent(in) :: s
      integer, intent(in)                     :: default_val
      integer                                 :: k, cp
      logical                                 :: found
      val = 0; found = .false.
      do k = 1, len(s)
         cp = ichar(s(k:k))
         if (cp >= 48 .and. cp <= 57) then
            val = val * 10 + (cp - 48)
            found = .true.
         else if (found) then
            exit
         end if
      end do
      if (.not. found) val = default_val
   end function extract_first_int


   subroutine split_pipe_options(s, opts, n_opts)
      character(kind=ucs4, len=*), intent(in)                :: s
      character(kind=ucs4, len=64), allocatable, intent(out) :: opts(:)
      integer, intent(out)                                   :: n_opts
      integer                                                :: pos, bar_pos, k, max_items
      max_items = 1
      do k = 1, len(s)
         if (s(k:k) == ucs4_"|") max_items = max_items + 1
      end do
      allocate(opts(max_items))
      n_opts = 0; pos = 1
      do
         bar_pos = index(s(pos:), ucs4_"|")
         n_opts = n_opts + 1
         if (bar_pos == 0) then
            opts(n_opts) = trim(adjustl(s(pos:)))
            exit
         else
            opts(n_opts) = trim(adjustl(s(pos:pos+bar_pos-2)))
            pos = pos + bar_pos
         end if
      end do
   end subroutine split_pipe_options


   subroutine parse_radio_line(line, opts, n_opts, selected_idx)
      character(kind=ucs4, len=*), intent(in)                :: line
      character(kind=ucs4, len=64), allocatable, intent(out) :: opts(:)
      integer, intent(out)                                   :: n_opts, selected_idx
      integer                                                :: pos, p_on, p_off, p_cur, p_next, p_next2, k, max_items
      logical                                                :: is_on
      max_items = 1
      do k = 1, len(line) - 2
         if (line(k:k+2) == ucs4_"(o)" .or. line(k:k+2) == ucs4_"( )") then
            max_items = max_items + 1
         end if
      end do
      allocate(opts(max_items))
      n_opts = 0; selected_idx = 1; pos = 1
      do
         p_on = index(line(pos:), ucs4_"(o)")
         p_off = index(line(pos:), ucs4_"( )")
         if (p_on == 0 .and. p_off == 0) exit
         if (p_on > 0 .and. (p_off == 0 .or. p_on < p_off)) then
            p_cur = pos + p_on - 1; is_on = .true.
         else
            p_cur = pos + p_off - 1; is_on = .false.
         end if
         pos = p_cur + 3
         p_next = index(line(pos:), ucs4_"(o)")
         p_next2 = index(line(pos:), ucs4_"( )")
         if (p_next > 0 .and. (p_next2 == 0 .or. p_next < p_next2)) then
            n_opts = n_opts + 1
            opts(n_opts) = trim(adjustl(line(pos:pos+p_next-2)))
         else if (p_next2 > 0) then
            n_opts = n_opts + 1
            opts(n_opts) = trim(adjustl(line(pos:pos+p_next2-2)))
         else
            n_opts = n_opts + 1
            opts(n_opts) = trim(adjustl(line(pos:)))
            if (is_on) selected_idx = n_opts
            exit
         end if
         if (is_on) selected_idx = n_opts
      end do
   end subroutine parse_radio_line


   function to_lower_ucs4(s) result(res)
      character(kind=ucs4, len=*), intent(in) :: s
      character(kind=ucs4, len=len(s))        :: res
      integer                                 :: k, cp
      do k = 1, len(s)
         cp = ichar(s(k:k))
         if (cp >= 65 .and. cp <= 90) then
            res(k:k) = char(cp + 32, kind=ucs4)
         else
            res(k:k) = s(k:k)
         end if
      end do
   end function to_lower_ucs4


! --- State & Value Accessors ---
   integer function screen_find_idx_ucs4(this, id) result(idx)
      class(screen_t), intent(in)             :: this
      character(kind=ucs4, len=*), intent(in) :: id
      integer                                 :: i
      idx = 0
      if (.not. allocated(this%widgets)) return
      do i = 1, size(this%widgets)
         if (allocated(this%widgets(i)%item%id)) then
            if (this%widgets(i)%item%id == id) then
               idx = i; return
            end if
         end if
      end do
   end function screen_find_idx_ucs4


   integer function screen_find_idx_ascii(this, id) result(idx)
      class(screen_t), intent(in)  :: this
      character(len=*), intent(in) :: id
      idx = this%find_idx_ucs4(utf8_to_ucs4(id))
   end function screen_find_idx_ascii


   function screen_get_value_ucs4(this, id) result(val)
      class(screen_t), intent(in)              :: this
      character(kind=ucs4, len=*), intent(in)  :: id
      character(kind=ucs4, len=:), allocatable :: val
      integer                                  :: idx
      val = ucs4_""
      idx = this%find_idx_ucs4(id)
      if (idx > 0) then
         select type (w => this%widgets(idx)%item)
          type is (inputbox_t)
            if (allocated(w%value)) val = w%value
         end select
      end if
   end function screen_get_value_ucs4


   function screen_get_value_ascii(this, id) result(val)
      class(screen_t), intent(in)             :: this
      character(len=*), intent(in)            :: id
      character(len=:), allocatable           :: val
      val = ucs4_to_utf8(this%get_value_ucs4(utf8_to_ucs4(id)))
   end function screen_get_value_ascii


   logical function screen_get_checked_ucs4(this, id) result(chk)
      class(screen_t), intent(in)             :: this
      character(kind=ucs4, len=*), intent(in) :: id
      integer                                 :: idx
      chk = .false.
      idx = this%find_idx_ucs4(id)
      if (idx > 0) then
         select type (w => this%widgets(idx)%item)
          type is (checkbox_t)
            chk = w%checked
         end select
      end if
   end function screen_get_checked_ucs4


   logical function screen_get_checked_ascii(this, id) result(chk)
      class(screen_t), intent(in)             :: this
      character(len=*), intent(in)            :: id
      chk = this%get_checked_ucs4(utf8_to_ucs4(id))
   end function screen_get_checked_ascii


   integer function screen_get_selected_ucs4(this, id) result(sel)
      class(screen_t), intent(in)             :: this
      character(kind=ucs4, len=*), intent(in) :: id
      integer                                 :: idx
      sel = 0
      idx = this%find_idx_ucs4(id)
      if (idx > 0) then
         select type (w => this%widgets(idx)%item)
          type is (radiogroup_t)
            sel = w%selected
          type is (dropdown_t)
            sel = w%selected
         end select
      end if
   end function screen_get_selected_ucs4


   integer function screen_get_selected_ascii(this, id) result(sel)
      class(screen_t), intent(in)              :: this
      character(len=*), intent(in)             :: id
      sel = this%get_selected_ucs4(utf8_to_ucs4(id))
   end function screen_get_selected_ascii


   function screen_get_selected_text_ucs4(this, id) result(txt)
      class(screen_t), intent(in)              :: this
      character(kind=ucs4, len=*), intent(in)  :: id
      character(kind=ucs4, len=:), allocatable :: txt
      integer                                  :: idx
      txt = ucs4_""
      idx = this%find_idx_ucs4(id)
      if (idx > 0) then
         select type (w => this%widgets(idx)%item)
          type is (radiogroup_t)
            if (allocated(w%options) .and. w%selected >= 1 .and. w%selected <= size(w%options)) then
               txt = w%options(w%selected)%text
            end if
          type is (dropdown_t)
            if (allocated(w%options) .and. w%selected >= 1 .and. w%selected <= size(w%options)) then
               txt = w%options(w%selected)%text
            end if
         end select
      end if
   end function screen_get_selected_text_ucs4


   function screen_get_selected_text_ascii(this, id) result(txt)
      class(screen_t), intent(in)              :: this
      character(len=*), intent(in)             :: id
      character(len=:), allocatable            :: txt
      txt = ucs4_to_utf8(this%get_selected_text_ucs4(utf8_to_ucs4(id)))
   end function screen_get_selected_text_ascii


   subroutine screen_set_progress_ucs4(this, id, val)
      class(screen_t), intent(inout)          :: this
      character(kind=ucs4, len=*), intent(in) :: id
      real, intent(in)                        :: val
      integer                                 :: idx
      idx = this%find_idx_ucs4(id)
      if (idx > 0) then
         select type (w => this%widgets(idx)%item)
          type is (progressbar_t)
            call w%set_progress(val)
         end select
      end if
   end subroutine screen_set_progress_ucs4


   subroutine screen_set_progress_ascii(this, id, val)
      class(screen_t), intent(inout)          :: this
      character(len=*), intent(in)            :: id
      real, intent(in)                        :: val
      call this%set_progress_ucs4(utf8_to_ucs4(id), val)
   end subroutine screen_set_progress_ascii


   subroutine screen_log_append_ucs4(this, id, msg)
      class(screen_t), intent(inout)          :: this
      character(kind=ucs4, len=*), intent(in) :: id, msg
      integer                                 :: idx
      idx = this%find_idx_ucs4(id)
      if (idx > 0) then
         select type (w => this%widgets(idx)%item)
          type is (textlog_t)
            call w%append(msg)
         end select
      end if
   end subroutine screen_log_append_ucs4


   subroutine screen_log_append_ascii(this, id, msg)
      class(screen_t), intent(inout)          :: this
      character(len=*), intent(in)            :: id, msg
      call this%log_append_ucs4(utf8_to_ucs4(id), utf8_to_ucs4(msg))
   end subroutine screen_log_append_ascii


   subroutine screen_bind_button_ucs4(this, id, handler)
      class(screen_t), intent(inout)          :: this
      character(kind=ucs4, len=*), intent(in) :: id
      procedure(button_callback_iface)        :: handler
      integer                                 :: idx
      idx = this%find_idx_ucs4(id)
      if (idx > 0) then
         select type (w => this%widgets(idx)%item)
          type is (button_t)
            w%on_click => handler
         end select
      end if
   end subroutine screen_bind_button_ucs4


   subroutine screen_bind_button_ascii(this, id, handler)
      class(screen_t), intent(inout)          :: this
      character(len=*), intent(in)            :: id
      procedure(button_callback_iface)        :: handler
      call this%bind_button_ucs4(utf8_to_ucs4(id), handler)
   end subroutine screen_bind_button_ascii


! --- Focus, 2D Viewport Rendering & Event Loop ---
   subroutine screen_set_focus(this, idx)
      class(screen_t), intent(inout) :: this
      integer, intent(in)            :: idx
      if (.not. allocated(this%widgets)) return
      if (idx < 1 .or. idx > size(this%widgets)) return
      if (.not. this%widgets(idx)%item%focusable) return
      if (this%focused_idx > 0) this%widgets(this%focused_idx)%item%has_focus = .false.
      this%focused_idx = idx
      this%widgets(idx)%item%has_focus = .true.
      call this%ensure_visible(idx)
      if (associated(this%widgets(idx)%item%on_focus)) call this%widgets(idx)%item%on_focus()
   end subroutine screen_set_focus


   subroutine screen_cycle_focus(this, backward)
      class(screen_t), intent(inout) :: this
      logical, intent(in), optional  :: backward
      integer                        :: i, n, candidate, step
      if (.not. allocated(this%widgets)) return
      n = size(this%widgets)
      step = 1
      if (present(backward)) then
         if (backward) step = -1
      end if
      do i = 1, n
         candidate = mod(this%focused_idx - 1 + i * step + n * n, n) + 1
         if (this%widgets(candidate)%item%focusable .and. this%widgets(candidate)%item%tab_stop) then
            call this%set_focus(candidate)
            exit
         end if
      end do
   end subroutine screen_cycle_focus

   subroutine screen_render(this)
      class(screen_t), intent(inout) :: this
      integer                        :: r, c, vr, vc
      write(this%ui_unit, '(A, "[?25l")', advance='no') ESC
      call this%compose()
      call this%flush_unit(this%ui_unit, full_redraw=.false.)
      call this%prev_buf%resize(this%term_rows, this%term_cols)
      do r = 1, this%term_rows
         vr = r + this%view_row
         do c = 1, this%term_cols
            vc = c + this%view_col
            if (vr <= this%curr_buf%rows .and. vc <= this%curr_buf%cols) then
               this%prev_buf%cells(r, c) = this%curr_buf%cells(vr, vc)
            else
               this%prev_buf%cells(r, c) = cell_t()
            end if
         end do
      end do
   end subroutine screen_render

   subroutine screen_quit(this)
      class(screen_t), intent(inout) :: this
      this%running = .false.
   end subroutine screen_quit

   subroutine screen_run_loop(this)
      class(screen_t), intent(inout) :: this
      integer                        :: key, i, env_len
      integer(c_int)                 :: r, c
      type(mouse_event_t)            :: mev
      logical                        :: handled, hit

      if (.not. mono_env_checked) then
         call get_environment_variable('NO_COLOR', length=env_len)
         if (env_len > 0) global_monochrome = .true.
         call get_environment_variable('M_BOXES_MONO', length=env_len)
         if (env_len > 0) global_monochrome = .true.
         mono_env_checked = .true.
      end if
      this%monochrome = global_monochrome

      ! Force a full initial render whenever run_loop() is entered or re-entered
      if (allocated(this%prev_buf%cells)) deallocate(this%prev_buf%cells)
      this%ui_unit = merge(output_unit, error_unit, stdout_is_tty() /= 0)
      open(unit=this%ui_unit, encoding='UTF-8')
      call enable_raw_mode()
      write(this%ui_unit, '(A, "[?1000h", A, "[?1006h")', advance='no') ESC, ESC
      call get_term_size(r, c)
      this%term_rows = int(r); this%term_cols = int(c)
      if (associated(this%on_resize)) call this%on_resize(this%term_rows, this%term_cols)
      this%running = .true.
      do while (this%running)
         call this%render()
         key = read_input_event(mev)
         if (key == KEY_RESIZE) then
            call get_term_size(r, c)
            this%term_rows = int(r); this%term_cols = int(c)
            if (associated(this%on_resize)) call this%on_resize(this%term_rows, this%term_cols)
            if (allocated(this%prev_buf%cells)) deallocate(this%prev_buf%cells)
            cycle
         end if
         if (key == KEY_ESC .or. key == 17) exit

         if (key == 12) then ! Ctrl+L -> Toggle global monochrome / color and redraw
            global_monochrome = .not. global_monochrome
            this%monochrome = global_monochrome
            if (allocated(this%prev_buf%cells)) deallocate(this%prev_buf%cells)
            cycle
         end if

         if (key == 19) then ! Ctrl+S -> Save full virtual canvas ANSI screenshot
            call save_numbered_capture(this)
            cycle
         end if
         if (key == KEY_PGUP) then
            call this%scroll_view(-max(1, this%term_rows / 2), 0)
            cycle
         else if (key == KEY_PGDN) then
            call this%scroll_view(max(1, this%term_rows / 2), 0)
            cycle
         else if (key == KEY_SLEFT) then
            call this%scroll_view(0, -8)
            cycle
         else if (key == KEY_SRIGHT) then
            call this%scroll_view(0, 8)
            cycle
         end if
         if (key == KEY_TAB) then
            call this%cycle_focus()
            cycle
         else if (key == KEY_BTAB) then
            call this%cycle_focus(backward=.true.)
            cycle
         end if
         if (key == KEY_MOUSE .and. allocated(this%widgets)) then
            mev%row = mev%row + this%view_row
            mev%col = mev%col + this%view_col
            hit = .false.
            handled = .false.
            do i = size(this%widgets), 1, -1
               select type (w => this%widgets(i)%item)
                type is (dropdown_t)
                  if (w%expanded .and. w%contains(mev%row, mev%col)) then
                     call this%set_focus(i)
                     call w%handle_mouse(mev, handled)
                     hit = .true.; exit
                  end if
               end select
            end do
            if (.not. hit) then
               do i = size(this%widgets), 1, -1
                  if (this%widgets(i)%item%contains(mev%row, mev%col)) then
                     if (this%widgets(i)%item%focusable) call this%set_focus(i)
                     call this%widgets(i)%item%handle_mouse(mev, handled)
                     exit
                  end if
               end do
            end if
            if (.not. handled) then
               if (mev%button == 64 .or. mev%button == 65) then
                  if (associated(this%on_wheel)) then
                     call this%on_wheel(mev%row, mev%col, merge(-1, 1, mev%button == 64), handled)
                  end if
                  if (.not. handled) call this%scroll_view(merge(-3, 3, mev%button == 64), 0)
               else if (mev%button == 68 .or. mev%button == 69) then
                  call this%scroll_view(0, merge(-6, 6, mev%button == 68))
               end if
            end if
            cycle
         end if
         handled = .false.
         if (this%focused_idx > 0) then
            call this%widgets(this%focused_idx)%item%handle_key(key, handled)
         end if
         if (.not. handled .and. associated(this%on_key)) then
            call this%on_key(key, handled)
         end if
      end do
      write(this%ui_unit, '(A, "[?1006l", A, "[?1000l")', advance='no') ESC, ESC
      call disable_raw_mode()
      write(this%ui_unit, '(A, "[2J", A, "[H", A, "[?25h")') ESC, ESC, ESC
   end subroutine screen_run_loop


   subroutine save_numbered_capture(scr)
      class(screen_t), intent(inout) :: scr
      character(len=32)              :: fname
      integer                        :: seq
      logical                        :: exists
      do seq = 1, 999
         write(fname, '("tui_capture_", I3.3, ".ansi")') seq
         inquire(file=trim(fname), exist=exists)
         if (.not. exists) exit
      end do
      call scr%dump_ansi(trim(fname))
   end subroutine save_numbered_capture

end module M_boxes
