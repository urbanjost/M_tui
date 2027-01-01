! filepicker widget
!
!  * *Live prefix and glob (|*|, |?|) filtering* as you type in the
!    Filter box (case-insensitive; plain text matches prefixes, while
!    |*text*| matches substrings anywhere in the filename).
!
!  * *Directory traversal*: click or press |ENTER| on |../| or any |
!    subdir/| to descend; |Up| button goes up a directory; |Hidden| toggle
!    shows/hides dotfiles.
!
!  * *Mouse & Keyboard friendly*: click any entry to select, double-click
!    (or click *Select* / press |ENTER| on a file) to accept, mouse wheel
!    scrolls the file list.
!
!  * *Dynamic terminal resizing*: scales smoothly to any terminal width
!    and height.
!
!  * *Sorted cleanly*: directories first (alphabetical), followed by
!    files (alphabetical).
!
module M_filepicker
   use, intrinsic :: iso_c_binding, only: c_char, c_int, c_null_char
   use M_boxes
   implicit none
   private
   public :: virtual_file_input

   interface
      integer(c_int) function c_list_dir_entries(path, buf, buf_size) bind(C, name="list_dir_entries")
         import :: c_char, c_int
         character(kind=c_char), intent(in)  :: path(*)
         character(kind=c_char), intent(out) :: buf(*)
         integer(c_int), value               :: buf_size
      end function c_list_dir_entries
   end interface

   type, extends(widget_t) :: filelist_t
      type(ucs4_item_t), allocatable :: items(:)
      logical, allocatable           :: is_dir(:)
      integer                        :: selected = 1
      integer                        :: scroll_offset = 0
      procedure(button_callback_iface), pointer, nopass :: on_activate => null()
   contains
      procedure :: handle_key   => fl_handle_key
      procedure :: handle_mouse => fl_handle_mouse
      procedure :: draw         => fl_draw
   end type filelist_t

   type(screen_t), target, save :: fp_app
   character(len=1024), save    :: cur_dir = "."
   character(len=1024), save    :: chosen_path = ""
   character(len=128), save     :: last_filter = ""
   logical, save                :: show_hidden = .false.
   logical, save                :: dirs_only = .false.
   logical, save                :: accepted = .false.

contains

   !> Interactive modal terminal file/directory browser with prefix & glob filtering.
   subroutine virtual_file_input(prompt, result_path, initial_path, select_dir, cancelled)
      character(len=*), intent(in)               :: prompt
      character(len=:), allocatable, intent(out) :: result_path
      character(len=*), intent(in), optional     :: initial_path
      logical, intent(in), optional              :: select_dir
      logical, intent(out), optional             :: cancelled

      type(textbox_t)     :: title_lbl, path_lbl
      type(inputbox_t)    :: filter_box
      type(filelist_t)    :: flist
      type(button_t)      :: btn_up, btn_hid, btn_ok, btn_can
      character(len=1024) :: init_p, init_pat
      integer             :: sep_pos
      integer(c_int)      :: tr, tc

      if (allocated(fp_app%widgets)) deallocate(fp_app%widgets)
      if (allocated(fp_app%prev_buf%cells)) deallocate(fp_app%prev_buf%cells)
      fp_app%focused_idx = 0
      fp_app%view_row = 0; fp_app%view_col = 0
      accepted    = .false.
      show_hidden = .false.
      if (present(select_dir)) then
         dirs_only = select_dir
      else
         dirs_only = .false.
      end if
      cur_dir  = "."
      init_pat = ""

      if (present(initial_path)) then
         init_p = trim(adjustl(initial_path))
         if (len_trim(init_p) > 0) then
            sep_pos = scan(init_p, '/\', back=.true.)
            if (sep_pos > 0) then
               cur_dir  = init_p(1:max(1, sep_pos - 1))
               if (sep_pos == 1 .and. init_p(1:1) == '/') cur_dir = '/'
               init_pat = init_p(sep_pos+1:)
            else if (index(init_p, '*') > 0 .or. index(init_p, '?') > 0) then
               init_pat = init_p
            else
               if (dir_exists(init_p)) then
                  cur_dir = init_p
               else
                  init_pat = init_p
               end if
            end if
         end if
      end if

      call resolve_abs_dir(cur_dir)
      last_filter = char(1)

      call get_term_size(tr, tc)
      fp_app%term_rows = merge(int(tr), 24, tr > 0)
      fp_app%term_cols = merge(int(tc), 80, tc > 0)
      fp_app%on_resize => on_fp_resize
      fp_app%on_key    => on_fp_key

      call title_lbl%init(row=1, col=2, width=76, title="", height=1, &
         text=prompt, fg_color=global_theme%value_fg, borderless=.true., id="fp_title")
      call fp_app%add_widget(title_lbl)
      fp_app%widgets(size(fp_app%widgets))%item%bg_color = global_theme%canvas_bg

      call path_lbl%init(row=2, col=2, width=76, title="", height=1, &
         text="Dir: " // trim(cur_dir), fg_color=global_theme%ok_fg, borderless=.true., &
         word_wrap=.false., id="fp_dir")
      call fp_app%add_widget(path_lbl)
      fp_app%widgets(size(fp_app%widgets))%item%bg_color = global_theme%canvas_bg

      call filter_box%init(row=3, col=2, width=76, title="Filter (prefix, or * / ? glob)", &
         initial_val=trim(init_pat), fg_color=COLOR_CYAN, id="fp_filter")
      call fp_app%add_widget(filter_box)

      flist%row = 6; flist%col = 2; flist%width = 76; flist%height = 14
      flist%title = utf8_to_ucs4("Entries (ENTER=Open/Select, ↑/↓/PgUp/PgDn=Move)")
      flist%focusable = .true.; flist%tab_stop = .true.
      flist%id = utf8_to_ucs4("fp_list")
      flist%on_activate => on_fp_activate
      call fp_app%add_widget(flist)

      call btn_up%init(row=20, col=2, width=12, label="Up ..", &
         on_click=on_fp_up, fg_color=COLOR_YELLOW, id="fp_up")
      call fp_app%add_widget(btn_up)

      call btn_hid%init(row=20, col=15, width=16, label="Hidden:Off", &
         on_click=on_fp_toggle_hidden, fg_color=COLOR_CYAN, id="fp_hid")
      call fp_app%add_widget(btn_hid)

      call btn_ok%init(row=20, col=52, width=12, label="Select", &
         on_click=on_fp_select, fg_color=COLOR_GREEN, id="fp_ok")
      call fp_app%add_widget(btn_ok)

      call btn_can%init(row=20, col=65, width=13, label="Cancel", &
         on_click=on_fp_cancel, fg_color=COLOR_RED, id="fp_can")
      call fp_app%add_widget(btn_can)

      call on_fp_resize(fp_app%term_rows, fp_app%term_cols)
      call reload_directory(trim(init_pat))
      call fp_app%run_loop()

      if (accepted) then
         result_path = trim(chosen_path)
      else if (present(initial_path)) then
         result_path = trim(initial_path)
      else
         result_path = ""
      end if
      if (present(cancelled)) cancelled = (.not. accepted)
   end subroutine virtual_file_input

   subroutine on_fp_resize(rows, cols)
      integer, intent(in) :: rows, cols
      integer             :: w_box, list_h, btn_r, idx, ok_col, can_col

      w_box  = max(44, cols - 2)
      list_h = max(4, rows - 8)
      btn_r  = max(10, 6 + list_h)

      idx = fp_app%find_idx("fp_title")
      if (idx > 0) fp_app%widgets(idx)%item%width = w_box

      idx = fp_app%find_idx("fp_dir")
      if (idx > 0) fp_app%widgets(idx)%item%width = w_box

      idx = fp_app%find_idx("fp_filter")
      if (idx > 0) fp_app%widgets(idx)%item%width = w_box

      idx = fp_app%find_idx("fp_list")
      if (idx > 0) then
         fp_app%widgets(idx)%item%width  = w_box
         fp_app%widgets(idx)%item%height = list_h
         select type (fl => fp_app%widgets(idx)%item)
          type is (filelist_t)
            if (allocated(fl%items)) then
               if (fl%selected > fl%scroll_offset + max(1, list_h - 2)) then
                  fl%scroll_offset = max(0, fl%selected - max(1, list_h - 2))
               end if
            end if
         end select
      end if

      idx = fp_app%find_idx("fp_up")
      if (idx > 0) then
         fp_app%widgets(idx)%item%row = btn_r
         fp_app%widgets(idx)%item%col = 2
      end if

      idx = fp_app%find_idx("fp_hid")
      if (idx > 0) then
         fp_app%widgets(idx)%item%row = btn_r
         fp_app%widgets(idx)%item%col = 15
      end if

      can_col = max(44, 2 + w_box - 13)
      ok_col  = max(31, can_col - 13)

      idx = fp_app%find_idx("fp_ok")
      if (idx > 0) then
         fp_app%widgets(idx)%item%row = btn_r
         fp_app%widgets(idx)%item%col = ok_col
      end if

      idx = fp_app%find_idx("fp_can")
      if (idx > 0) then
         fp_app%widgets(idx)%item%row = btn_r
         fp_app%widgets(idx)%item%col = can_col
      end if
   end subroutine on_fp_resize

   logical function dir_exists(p)
      character(len=*), intent(in)        :: p
      character(kind=c_char), allocatable :: c_p(:), c_b(:)
      integer(c_int)                      :: rc
      allocate(c_p(len_trim(p) + 1), c_b(64))
      call str_to_c(trim(p), c_p)
      rc = c_list_dir_entries(c_p, c_b, 64_c_int)
      dir_exists = (rc >= 0)
   end function dir_exists

   subroutine resolve_abs_dir(d)
      character(len=*), intent(inout) :: d
      character(len=:), allocatable   :: cwd
      cwd = get_env('PWD')
      if (trim(d) == "." .and. len_trim(cwd) > 0) then
         d = trim(cwd)
      end if
   end subroutine resolve_abs_dir

   subroutine str_to_c(fstr, cstr)
      character(len=*), intent(in)        :: fstr
      character(kind=c_char), intent(out) :: cstr(*)
      integer :: i, n
      n = len(fstr)
      do i = 1, n
         cstr(i) = fstr(i:i)
      end do
      cstr(n + 1) = c_null_char
   end subroutine str_to_c

   subroutine reload_directory(pat)
      character(len=*), intent(in)        :: pat
      integer, parameter                  :: BUF_SZ = 262144
      character(kind=c_char), allocatable :: c_path(:), c_buf(:)
      character(len=256), allocatable     :: dirs(:), files(:)
      character(len=256)                  :: entry, clean_name
      integer(c_int)                      :: nbytes
      integer                             :: i, start_p, nd, nf, lidx, didx, total
      logical                             :: is_d

      allocate(c_path(len_trim(cur_dir) + 1))
      allocate(c_buf(BUF_SZ))
      call str_to_c(trim(cur_dir), c_path)
      nbytes = c_list_dir_entries(c_path, c_buf, int(BUF_SZ, c_int))

      allocate(dirs(512), files(2048))
      nd = 1
      dirs(1) = "../"
      nf = 0

      if (nbytes > 0) then
         start_p = 1
         do i = 1, int(nbytes)
            if (c_buf(i) == achar(10)) then
               if (i > start_p) then
                  call copy_c_slice(c_buf, start_p, i - 1, entry)
                  clean_name = trim(entry)
                  is_d = (clean_name(len_trim(clean_name):len_trim(clean_name)) == '/')
                  if (.not. show_hidden .and. clean_name(1:1) == '.') then
                     ! skip dotfile
                  else if (is_d) then
                     if (.not. dirs_only .or. matches_filter(clean_name(1:len_trim(clean_name)-1), pat)) then
                        if (nd < size(dirs)) then
                           nd = nd + 1
                           dirs(nd) = clean_name
                        end if
                     end if
                  else if (.not. dirs_only) then
                     if (matches_filter(clean_name, pat)) then
                        if (nf < size(files)) then
                           nf = nf + 1
                           files(nf) = clean_name
                        end if
                     end if
                  end if
               end if
               start_p = i + 1
            end if
         end do
      end if
      if (nd > 2) call sort_names(dirs(2:nd))
      if (nf > 1) call sort_names(files(1:nf))
      total = nd + nf
      lidx = fp_app%find_idx("fp_list")
      if (lidx > 0) then
         select type (fl => fp_app%widgets(lidx)%item)
          type is (filelist_t)
            if (allocated(fl%items)) deallocate(fl%items)
            if (allocated(fl%is_dir)) deallocate(fl%is_dir)
            allocate(fl%items(total), fl%is_dir(total))
            do i = 1, nd
               fl%items(i)%text = utf8_to_ucs4(trim(dirs(i)))
               fl%is_dir(i) = .true.
            end do
            do i = 1, nf
               fl%items(nd + i)%text = utf8_to_ucs4(trim(files(i)))
               fl%is_dir(nd + i) = .false.
            end do
            if (nf > 0 .and. len_trim(pat) > 0) then
               fl%selected = nd + 1
            else
               fl%selected = merge(2, 1, total >= 2 .and. trim(pat) /= "")
            end if
            fl%scroll_offset = max(0, fl%selected - max(1, fl%height - 2))
         end select
      end if
      didx = fp_app%find_idx("fp_dir")
      if (didx > 0) then
         select type (tb => fp_app%widgets(didx)%item)
          type is (textbox_t)
            call tb%set_text("Dir: " // trim(cur_dir))
         end select
      end if
      last_filter = pat
   end subroutine reload_directory

   subroutine copy_c_slice(cbuf, i1, i2, out)
      character(kind=c_char), intent(in) :: cbuf(*)
      integer, intent(in) :: i1, i2
      character(len=*), intent(out) :: out
      integer :: k, m
      out = ''
      m = min(len(out), i2 - i1 + 1)
      do k = 1, m
         out(k:k) = cbuf(i1 + k - 1)
      end do
   end subroutine copy_c_slice

   subroutine sort_names(arr)
      character(len=*), intent(inout) :: arr(:)
      character(len=len(arr)) :: tmp
      integer :: i, j
      do i = 2, size(arr)
         tmp = arr(i)
         j = i - 1
         do while (j >= 1)
            if (arr(j) <= tmp) exit
            arr(j + 1) = arr(j)
            j = j - 1
         end do
         arr(j + 1) = tmp
      end do
   end subroutine sort_names

!> Supports * and ? globs, or case-insensitive prefix match when no wildcards exist.
   pure logical function matches_filter(name, pat)
      character(len=*), intent(in) :: name, pat
      character(len=:), allocatable :: n_low, p_low
      p_low = to_lower_ascii(trim(adjustl(pat)))
      if (len(p_low) == 0) then
         matches_filter = .true.
         return
      end if
      n_low = to_lower_ascii(trim(name))
      if (index(p_low, '*') > 0 .or. index(p_low, '?') > 0) then
         matches_filter = glob_match(n_low, p_low)
      else
         matches_filter = (index(n_low, p_low) == 1)
      end if
   end function matches_filter

   pure logical function glob_match(str, pat)
      character(len=*), intent(in) :: str, pat
      integer :: s, p, ns, np, star_p, match_s
      ns = len(str); np = len(pat)
      s = 1; p = 1; star_p = 0; match_s = 1
      do while (s <= ns)
         if (p <= np .and. (pat(p:p) == '?' .or. pat(p:p) == str(s:s))) then
            s = s + 1; p = p + 1
         else if (p <= np .and. pat(p:p) == '*') then
            star_p = p; match_s = s; p = p + 1
         else if (star_p > 0) then
            p = star_p + 1; match_s = match_s + 1; s = match_s
         else
            glob_match = .false.
            return
         end if
      end do
      do while (p <= np .and. pat(p:p) == '*')
         p = p + 1
      end do
      glob_match = (p > np)
   end function glob_match

   pure function to_lower_ascii(s) result(res)
      character(len=*), intent(in) :: s
      character(len=len(s)) :: res
      integer :: i, c
      do i = 1, len(s)
         c = iachar(s(i:i))
         if (c >= 65 .and. c <= 90) then
            res(i:i) = achar(c + 32)
         else
            res(i:i) = s(i:i)
         end if
      end do
   end function to_lower_ascii

   subroutine sync_filter_if_changed()
      character(len=:), allocatable :: cur_f
      cur_f = fp_app%get_value("fp_filter")
      if (trim(cur_f) /= trim(last_filter)) then
         call reload_directory(cur_f)
      end if
   end subroutine sync_filter_if_changed

   subroutine on_fp_key(key_code, handled)
      integer, intent(in) :: key_code
      logical, intent(out) :: handled
      integer :: lidx, fidx
      handled = .false.
      call sync_filter_if_changed()
      lidx = fp_app%find_idx("fp_list")
      fidx = fp_app%find_idx("fp_filter")
      if (key_code == KEY_UP .or. key_code == KEY_DOWN .or. &
         key_code == KEY_PGUP .or. key_code == KEY_PGDN) then
         if (lidx > 0) then
            call fp_app%widgets(lidx)%item%handle_key(key_code, handled)
         end if
      else if (key_code == KEY_ENTER) then
         if (fp_app%focused_idx == fidx .and. lidx > 0) then
            call fp_app%set_focus(lidx)
            handled = .true.
         else if (fp_app%focused_idx == lidx) then
            call on_fp_activate()
            handled = .true.
         end if
      end if
   end subroutine on_fp_key

   subroutine on_fp_up()
      integer             :: sep_pos
      character(len=1024) :: d
      d = trim(cur_dir)
      if (len_trim(d) == 0 .or. trim(d) == "/") return
      if (len_trim(d) > 1 .and. (d(len_trim(d):len_trim(d)) == '/' .or. &
         d(len_trim(d):len_trim(d)) == '\')) then
         d = d(1:len_trim(d)-1)
      end if
      if (trim(d) == "/") return

      ! Prevent Cygwin /cygdrive root enumeration hang on unmounted/network drives
      if (len_trim(d) == 11 .and. d(1:10) == "/cygdrive/") then
         cur_dir = "/"
         call reload_directory(fp_app%get_value("fp_filter"))
         return
      end if

      sep_pos = scan(d, '/\', back=.true.)
      if (sep_pos > 1) then
         if (sep_pos == 3 .and. d(2:2) == ':') then
            cur_dir = d(1:3)   ! Windows drive root e.g. C:\
         else if (d(sep_pos+1:) == "..") then
            cur_dir = trim(d) // "/.."
         else
            cur_dir = d(1:sep_pos-1)
         end if
      else if (sep_pos == 1) then
         cur_dir = d(1:1)
      else if (trim(d) == ".") then
         cur_dir = ".."
      else
         cur_dir = trim(d) // "/.."
      end if
      call reload_directory(fp_app%get_value("fp_filter"))
   end subroutine on_fp_up

   subroutine on_fp_toggle_hidden()
      integer :: bidx
      show_hidden = .not. show_hidden
      bidx = fp_app%find_idx("fp_hid")
      if (bidx > 0) then
         select type (b => fp_app%widgets(bidx)%item)
          type is (button_t)
            b%label = utf8_to_ucs4(merge("Hidden:On ", "Hidden:Off", show_hidden))
         end select
      end if
      call reload_directory(fp_app%get_value("fp_filter"))
   end subroutine on_fp_toggle_hidden

   subroutine on_fp_activate()
      integer :: lidx
      character(len=:), allocatable :: entry
      lidx = fp_app%find_idx("fp_list")
      if (lidx <= 0) return
      select type (fl => fp_app%widgets(lidx)%item)
       type is (filelist_t)
         if (.not. allocated(fl%items)) return
         if (fl%selected < 1 .or. fl%selected > size(fl%items)) return
         entry = ucs4_to_utf8(fl%items(fl%selected)%text)
         if (fl%is_dir(fl%selected)) then
            if (trim(entry) == "../") then
               call on_fp_up()
            else
               entry = entry(1:len_trim(entry)-1)
               if (trim(cur_dir) == "/") then
                  cur_dir = "/" // trim(entry)
               else
                  cur_dir = trim(cur_dir) // "/" // trim(entry)
               end if
               call reload_directory(fp_app%get_value("fp_filter"))
            end if
         else
            call finalize_selection(trim(entry))
         end if
      end select
   end subroutine on_fp_activate

   subroutine on_fp_select()
      integer :: lidx
      character(len=:), allocatable :: entry, ftxt
      lidx = fp_app%find_idx("fp_list")
      if (lidx <= 0) return
      ftxt = trim(adjustl(fp_app%get_value("fp_filter")))
      select type (fl => fp_app%widgets(lidx)%item)
       type is (filelist_t)
         if (.not. allocated(fl%items) .or. size(fl%items) == 0) then
            if (dirs_only) then
               call finalize_selection("")
            else if (len(ftxt) > 0 .and. index(ftxt, '*') == 0 .and. index(ftxt, '?') == 0) then
               call finalize_selection(ftxt)
            end if
            return
         end if
         entry = ucs4_to_utf8(fl%items(fl%selected)%text)
         if (fl%is_dir(fl%selected)) then
            if (dirs_only) then
               if (trim(entry) == "../") then
                  call finalize_selection("")
               else
                  entry = entry(1:len_trim(entry)-1)
                  call finalize_selection(trim(entry))
               end if
            else if (len(ftxt) > 0 .and. index(ftxt, '*') == 0 .and. index(ftxt, '?') == 0) then
               call finalize_selection(ftxt)
            else
               call on_fp_activate()
            end if
         else
            call finalize_selection(trim(entry))
         end if
      end select
   end subroutine on_fp_select

   subroutine finalize_selection(leaf)
      character(len=*), intent(in) :: leaf
      if (len_trim(leaf) == 0) then
         chosen_path = trim(cur_dir)
      else if (trim(cur_dir) == "/") then
         chosen_path = "/" // trim(leaf)
      else
         chosen_path = trim(cur_dir) // "/" // trim(leaf)
      end if
      accepted = .true.
      call fp_app%quit()
   end subroutine finalize_selection

   subroutine on_fp_cancel()
      accepted = .false.
      call fp_app%quit()
   end subroutine on_fp_cancel

! --- FileList Widget Methods ---
   subroutine fl_handle_key(this, key_code, handled)
      class(filelist_t), intent(inout) :: this
      integer, intent(in)              :: key_code
      logical, intent(out)             :: handled
      integer                          :: n, vis_rows
      handled = .false.
      if (.not. allocated(this%items)) return
      n = size(this%items)
      if (n == 0) return
      vis_rows = max(1, this%height - 2)
      if (key_code == KEY_UP) then
         this%selected = max(1, this%selected - 1)
         handled = .true.
      else if (key_code == KEY_DOWN) then
         this%selected = min(n, this%selected + 1)
         handled = .true.
      else if (key_code == KEY_PGUP) then
         this%selected = max(1, this%selected - vis_rows)
         handled = .true.
      else if (key_code == KEY_PGDN) then
         this%selected = min(n, this%selected + vis_rows)
         handled = .true.
      else if (key_code == KEY_ENTER) then
         if (associated(this%on_activate)) call this%on_activate()
         handled = .true.
      end if
      if (this%selected <= this%scroll_offset) then
         this%scroll_offset = this%selected - 1
      else if (this%selected > this%scroll_offset + vis_rows) then
         this%scroll_offset = this%selected - vis_rows
      end if
   end subroutine fl_handle_key

   subroutine fl_handle_mouse(this, mev, handled)
      class(filelist_t), intent(inout) :: this
      type(mouse_event_t), intent(in)  :: mev
      logical, intent(out)             :: handled
      integer                          :: vis_rows, max_scr, row_hit, idx
      handled = .false.
      if (.not. allocated(this%items)) return
      vis_rows = max(1, this%height - 2)
      max_scr = max(0, size(this%items) - vis_rows)
      if (mev%button == 64) then
         this%scroll_offset = max(0, this%scroll_offset - 2)
         handled = .true.
      else if (mev%button == 65) then
         this%scroll_offset = min(max_scr, this%scroll_offset + 2)
         handled = .true.
      else if (mev%pressed .and. mev%button == 0) then
         row_hit = mev%row - this%row
         if (row_hit >= 1 .and. row_hit <= vis_rows) then
            idx = this%scroll_offset + row_hit
            if (idx >= 1 .and. idx <= size(this%items)) then
               this%selected = idx
               if (associated(this%on_activate)) call this%on_activate()
               handled = .true.
            end if
         end if
      end if
   end subroutine fl_handle_mouse

   subroutine fl_draw(this, buf)
      class(filelist_t), intent(in)     :: this
      type(screen_buf_t), intent(inout) :: buf
      integer                           :: vis_rows, i, idx, total, max_c, thumb_r, fg
      logical                           :: is_sel
      call this%draw_border(buf)
      vis_rows = this%height - 2
      if (vis_rows <= 0 .or. this%width <= 5) return
      if (.not. allocated(this%items)) return
      total = size(this%items)

      do i = 1, vis_rows
         idx = this%scroll_offset + i
         if (idx <= total) then
            is_sel = (idx == this%selected)
            fg = merge(global_theme%value_fg, this%fg_color, this%is_dir(idx))
            if (is_sel) fg = global_theme%focus_fg
            max_c = min(len(this%items(idx)%text), this%width - 5)
            call buf%put_string(this%row + i, this%col + 2, &
               repeat(ucs4_" ", this%width - 4), fg=fg, bg=this%bg_color, inverse=is_sel)
            call buf%put_string(this%row + i, this%col + 2, &
               this%items(idx)%text(1:max_c), &
               fg=fg, bg=this%bg_color, bold=(this%is_dir(idx) .or. is_sel), inverse=is_sel)
         else
            call buf%put_string(this%row + i, this%col + 2, &
               repeat(ucs4_" ", this%width - 4), fg=this%fg_color, bg=this%bg_color)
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

   end subroutine fl_draw

end module M_filepicker
