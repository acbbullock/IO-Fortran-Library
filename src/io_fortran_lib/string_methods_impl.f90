#include "iofl_config.inc"
submodule (io_fortran_lib) io_string_methods
  !---------------------------------------------------------------------------------------------------------------------
  !! This submodule provides module procedure implementations for the **type-bound procedures** of type `String`.
  !---------------------------------------------------------------------------------------------------------------------
  use io_strings, only: starts => starts_with, ends => ends_with, find_in => find
  implicit none (type, external)

  integer, parameter :: ENDS_COLUMN = 1, ENDS_ROW = 2, ENDS_FILE = 3 ! What ended a cell
  integer, parameter :: ROW_BLOCK = 128                               ! Rows read_file fills at a time

  type :: cell_bounds
    integer(i64) :: l = 1_i64, r = 0_i64, tail_l = 1_i64, tail_r = 0_i64
    integer      :: ends = ENDS_FILE
    logical      :: quoted = .false., escaped = .false.
  end type cell_bounds

  ! Definitions and interfaces ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  character(len=1), parameter :: LINE_FEED = LF
  logical,          target :: NO_APPEND = .false.

  contains ! Procedure bodies for module subprograms <><><><><><><><><><><><><><><><><><><><><><><><><><><><><><><><><><

  module procedure as_str
    if ( self%len64() < 1_i64 ) then
      string_slice = EMPTY_STR
    else
      string_slice = self%buf(:self%n)
    end if
  end procedure as_str

  module procedure count_substring_chars
    if ( allocated(self%buf) ) then
      occurrences = int(count_of(self%buf(:self%n), match))
    else
      occurrences = int(count_of(EMPTY_STR, match))
    end if
  end procedure count_substring_chars

  module procedure count64_chars
    if ( allocated(self%buf) ) then
      occurrences = count_of(self%buf(:self%n), match)
    else
      occurrences = count_of(EMPTY_STR, match)
    end if
  end procedure count64_chars

  module procedure count_substring_string
    if ( allocated(self%buf) ) then
      occurrences = int(count_of(self%buf(:self%n), match%as_str()))
    else
      occurrences = int(count_of(EMPTY_STR, match%as_str()))
    end if
  end procedure count_substring_string

  module procedure count64_string
    if ( allocated(self%buf) ) then
      occurrences = count_of(self%buf(:self%n), match%as_str())
    else
      occurrences = count_of(EMPTY_STR, match%as_str())
    end if
  end procedure count64_string

  module procedure empty
    self%buf = EMPTY_STR; self%n = len(self%buf, kind=i64)
  end procedure empty

  module procedure join_into_self
    character(len=:), allocatable :: separator_
    integer(i64)                  :: num_tokens

    num_tokens = size(tokens, kind=i64)

    if ( num_tokens == 1_i64 ) then
      if ( tokens(1_i64)%len64() < 1_i64 ) then
        self%buf = EMPTY_STR; self%n = len(self%buf, kind=i64); return
      else
        self%buf = tokens(1_i64)%buf(:tokens(1_i64)%n); self%n = len(self%buf, kind=i64); return
      end if
    end if

    if ( .not. present(separator) ) then
      separator_ = SPACE
    else
      separator_ = separator
    end if

    call self%join_base(tokens=tokens, separator=separator_)
  end procedure join_into_self

  module procedure join_base
    character(len=:), allocatable :: text
    integer(i64)                  :: num_tokens, sep_len, total_length, pos, n, i

    num_tokens = size(tokens, kind=i64)
    sep_len    = len(separator, kind=i64)

    if ( num_tokens == 0_i64 ) then
      self%buf = EMPTY_STR; self%n = len(self%buf, kind=i64); return
    end if

    total_length = (num_tokens - 1_i64)*sep_len

    do i = 1_i64, num_tokens
      total_length = total_length + max(tokens(i)%len64(), 0_i64)
    end do

    allocate( character(len=total_length) :: text )

    pos = 1_i64

    do i = 1_i64, num_tokens
      n = max(tokens(i)%len64(), 0_i64)

      if ( n > 0_i64 ) then
        text(pos:pos+n-1_i64) = tokens(i)%buf(:tokens(i)%n)
        pos = pos + n
      end if

      if ( (i < num_tokens) .and. (sep_len > 0_i64) ) then
        text(pos:pos+sep_len-1_i64) = separator
        pos = pos + sep_len
      end if
    end do

    self%n = total_length
    call move_alloc(text, self%buf)
  end procedure join_base

  module procedure length
    if ( .not. allocated(self%buf) ) then
      self_len = -1
    else
      self_len = int(self%n)
    end if
  end procedure length

  module procedure length64
    if ( .not. allocated(self%buf) ) then
      self_len = -1_i64
    else
      self_len = self%n
    end if
  end procedure length64

  module procedure push_chars
    call append(self, substring)
  end procedure push_chars

  module procedure push_string
    if ( allocated(substring%buf) ) then
      call append(self, substring%buf(:substring%n))
    else
      call append(self, EMPTY_STR)
    end if
  end procedure push_string

  module procedure read_file
    character(len=:), pointer :: errmsg_
    integer, pointer :: stat_

    character(len=1024), target :: dummy_msg
    integer,          target :: dummy_stat

    character(len=:), allocatable :: row_separator_, column_separator_
    type(cell_table)              :: cells
    integer                       :: block_start, row, col

    if ( .not. present(stat) ) then
      stat_ => dummy_stat
    else
      stat_ => stat
    end if

    if ( .not. present(errmsg) ) then
      errmsg_ => dummy_msg
    else
      errmsg_ => errmsg
    end if

    stat_=0; errmsg_=EMPTY_STR

    call load_file(self%buf, self%n, file, format_of(file, format), stat_, errmsg_)

    if ( stat_ /= 0 ) then
      call stop_if_unhandled(stat_, errmsg_, present(stat))
      return
    end if

    if ( .not. present(cell_array) ) then
      if ( present(row_separator)    ) write(*,"(a)") LF//'WARNING: Row separator was provided for read of file "'// &
                                                      file//'" without a cell array output. Ignoring argument...'
      if ( present(column_separator) ) write(*,"(a)") LF//'WARNING: Column separator was provided for read of file "'//&
                                                      file//'" without a cell array output. Ignoring argument...'
      return
    end if

    row_separator_    = optval(row_separator, LINE_FEED)
    column_separator_ = optval(column_separator, default_delim(file, LOCALES(1)))

    if ( len(row_separator_) == 0 ) then
      stat_   = ARG_ERR
      errmsg_ = 'Error: Cannot populate a cell array with the contents of file "'//file//'" '// &
                "using an empty row separator."
    else if ( len(column_separator_) == 0 ) then
      stat_   = ARG_ERR
      errmsg_ = 'Error: Cannot populate a cell array with the contents of file "'//file//'" '// &
                "using an empty column separator."
    else
      call locate_cells(self%buf(:self%n), file, row_separator_, column_separator_, .false., cells, stat_, errmsg_)
    end if

    if ( stat_ == 0 ) then
      allocate( cell_array(cells%nrows,cells%ncols), stat=stat_, errmsg=errmsg_ )
      if ( stat_ /= 0 ) stat_ = ALLOC_ERR
    end if

    if ( stat_ /= 0 ) then
      call stop_if_unhandled(stat_, errmsg_, present(stat))
      return
    end if

    ! Filled a block of rows at a time, by column in each block, so that the text being copied stays in cache and
    ! the cells lie in memory close to array element order, which makes deallocating them faster
    do block_start = 1, cells%nrows, ROW_BLOCK
      do col = 1, cells%ncols
        do row = block_start, min(block_start + ROW_BLOCK - 1, cells%nrows)
          call get_cell(self%buf(:self%n), cells, row, col, cell_array(row,col))
        end do
      end do
    end do
  end procedure read_file

  module procedure find_cells
    call load_file(self%buf, self%n, file, "text", stat, errmsg)
    if ( stat == 0 ) call locate_cells(self%buf(:self%n), file, LF, column_separator, pairs, cells, stat, errmsg)
  end procedure find_cells

  module procedure get_cell
    integer(i64) :: k, l, r

    k = int(row - 1, i64)*int(cells%ncols, i64) + int(col, i64)
    l = cells%first(k); r = cells%final(k)

    if ( allocated(cell%buf) ) deallocate(cell%buf)

    if ( l > 0_i64 ) then
      allocate( character(len=max(r - l + 1_i64, 0_i64)) :: cell%buf )   ! Faster with flang than assigning
      cell%buf(:) = text(l:r)
      cell%n      = len(cell%buf, kind=i64)
    else
      call unquote(text(-l:r), cell)
    end if
  end procedure get_cell

  module procedure replace_ch_copy
    call replace_all(self, match, substring, optval(back, .false.), new)
  end procedure replace_ch_copy

  module procedure replace_st_copy
    call replace_all(self, match%as_str(), substring%as_str(), optval(back, .false.), new)
  end procedure replace_st_copy

  module procedure replace_chst_copy
    call replace_all(self, match, substring%as_str(), optval(back, .false.), new)
  end procedure replace_chst_copy

  module procedure replace_stch_copy
    call replace_all(self, match%as_str(), substring, optval(back, .false.), new)
  end procedure replace_stch_copy

  module procedure replace_ch_inplace
    type(String) :: new

    call replace_all(self, match, substring, optval(back, .false.), new)
    call move_alloc(new%buf, self%buf); self%n = new%n
  end procedure replace_ch_inplace

  module procedure replace_st_inplace
    type(String) :: new

    call replace_all(self, match%as_str(), substring%as_str(), optval(back, .false.), new)
    call move_alloc(new%buf, self%buf); self%n = new%n
  end procedure replace_st_inplace

  module procedure replace_chst_inplace
    type(String) :: new

    call replace_all(self, match, substring%as_str(), optval(back, .false.), new)
    call move_alloc(new%buf, self%buf); self%n = new%n
  end procedure replace_chst_inplace

  module procedure replace_stch_inplace
    type(String) :: new

    call replace_all(self, match%as_str(), substring, optval(back, .false.), new)
    call move_alloc(new%buf, self%buf); self%n = new%n
  end procedure replace_stch_inplace

  module procedure trim_copy
    integer(i64) :: l, r

    call trimmed_bounds(self, l, r, chars)
    call copy_text(self, l, r, new)
  end procedure trim_copy

  module procedure trim_inplace
    type(String) :: new
    integer(i64) :: l, r

    call trimmed_bounds(self, l, r, chars)
    if ( (l == 1_i64) .and. (r > 0_i64) .and. (r == self%n) ) return                                  ! Nothing to trim

    call copy_text(self, l, r, new)
    call move_alloc(new%buf, self%buf); self%n = new%n
  end procedure trim_inplace

  module procedure starts_with_chars
    if ( allocated(self%buf) ) then
      res = starts(self%buf(:self%n), substring)
    else
      res = starts(EMPTY_STR, substring)
    end if
  end procedure starts_with_chars

  module procedure starts_with_string
    res = self%starts_with(substring%as_str())
  end procedure starts_with_string

  module procedure ends_with_chars
    if ( allocated(self%buf) ) then
      res = ends(self%buf(:self%n), substring)
    else
      res = ends(EMPTY_STR, substring)
    end if
  end procedure ends_with_chars

  module procedure ends_with_string
    res = self%ends_with(substring%as_str())
  end procedure ends_with_string

  module procedure find_chars
    if ( allocated(self%buf) ) then
      position = find_in(self%buf(:self%n), pattern, occurrence, consider_overlapping)
    else
      position = find_in(EMPTY_STR, pattern, occurrence, consider_overlapping)
    end if
  end procedure find_chars

  module procedure find_string
    position = self%find(pattern%as_str(), occurrence, consider_overlapping)
  end procedure find_string

  module procedure to_upper_copy
    call shift_letters(self, iachar("a"), -32, new)
  end procedure to_upper_copy

  module procedure to_lower_copy
    call shift_letters(self, iachar("A"), 32, new)
  end procedure to_lower_copy

  module procedure optval_chars
    if ( present(x) ) then
      value = x
    else
      value = default
    end if
  end procedure optval_chars

  module procedure optval_int
    value = default
    if ( present(x) ) value = x
  end procedure optval_int

  module procedure optval_logical
    value = default
    if ( present(x) ) value = x
  end procedure optval_logical

  module procedure stop_if_unhandled
    if ( (stat /= 0) .and. (.not. handled) ) error stop errmsg(:len_trim(errmsg))
  end procedure stop_if_unhandled

  module procedure open_file
    character(len=9) :: action
    character(len=7) :: status
    character(len=6) :: position
    integer          :: ignored
    logical          :: exists
#ifdef IOFL_ASK_BEFORE_OPEN
    character(len=7) :: allowed
#endif

    action = "write"; status = "replace"; position = "asis"; unit = output_unit

    select case (purpose)
      case ("read");   action = "read";      status = "old";     position = "rewind"; unit = input_unit
      case ("append"); action = "write";     status = "unknown"; position = "append"
      case ("update"); action = "readwrite"; status = "old"
      case ("create"); action = "readwrite"; status = "new"
    end select

#ifdef IOFL_ASK_BEFORE_OPEN
    ! flang 23 deletes a file that it fails to open, so stop here if the file exists and permission is missing
    allowed = "UNKNOWN"

    select case (action)
      case ("read");  inquire(file=file, read=allowed, iostat=ignored)
      case ("write"); inquire(file=file, write=allowed, iostat=ignored)
      case default;   inquire(file=file, readwrite=allowed, iostat=ignored)
    end select

    if ( allowed == "NO" ) then
      stat   = merge(READ_ERR, WRITE_ERR, purpose == "read")
      errmsg = 'Error opening file "'//file//'". Permission denied.'
      return
    end if
#endif

    open( newunit=unit, file=file, status=status, form="unformatted", action=action, access="stream", &
          position=position, iostat=stat, iomsg=errmsg )

    if ( stat == 0 ) return

    if ( purpose /= "read" ) then
      stat = WRITE_ERR; return
    end if

    stat = READ_ERR; exists = .true.
    inquire(file=file, exist=exists, iostat=ignored)          ! Only now, as this can take longer than opening the file
    if ( .not. exists ) errmsg = 'Error reading file "'//file//'". No such file exists.'
  end procedure open_file

  module procedure flush_written
    ! gfortran never reports that a flush failed, and it writes one byte too many when it tries again. So with gfortran,
    ! only `close_written` flushes, once.
#ifndef __GFORTRAN__
    if ( stat == 0 ) flush(unit=unit, iostat=stat, iomsg=errmsg)
#endif
  end procedure flush_written

  module procedure close_written
#ifdef __GFORTRAN__
    integer, parameter :: EBADF = 9, EINVAL = 22

    integer(i64) :: next, length
    logical      :: appended
#endif

    call flush_written(unit, stat, errmsg)

#ifdef __GFORTRAN__
    ! gfortran doesn't report that a close failed either. An endfile does, but it cuts the file, which could lose what
    ! another process has appended to it. After an append, the size of the closed file is checked instead. An
    ! endfile fails for a device or a pipe with EINVAL or EBADF, which is no error.
    appended = .false.
    if ( present(start) ) appended = (start > 1_i64)

    if ( stat == 0 ) then
      if ( appended ) then
        inquire(unit=unit, pos=next)
      else
        endfile(unit=unit, iostat=stat, iomsg=errmsg)
        if ( (stat == EBADF) .or. (stat == EINVAL) ) stat = 0
      end if
    end if
#endif

    if ( stat /= 0 ) then
      call close_quietly(unit)
    else
      close(unit=unit, iostat=stat, iomsg=errmsg)
    end if

#ifdef __GFORTRAN__
    if ( appended .and. (stat == 0) ) then
      inquire(file=file, size=length)                                   ! -1 if the file is gone

      if ( (length >= 0_i64) .and. (length < next - 1_i64) ) then
        stat   = WRITE_ERR
        errmsg = 'Error writing file "'//file//'": it is shorter than what was written to it. The disk may be full.'
      end if
    end if
#endif

    if ( stat /= 0 ) then
      stat = WRITE_ERR
    else
      errmsg = EMPTY_STR
    end if
  end procedure close_written

  module procedure close_quietly
    integer :: ignored

    close(unit=unit, iostat=ignored)
  end procedure close_quietly

  module procedure set_text
    integer(i64) :: l1, l2, l3

    l1 = len(first, kind=i64); l2 = len(second, kind=i64); l3 = 0_i64
    if ( present(third) ) l3 = len(third, kind=i64)

    if ( allocated(cell%buf) ) deallocate(cell%buf)
    allocate( character(len=l1+l2+l3) :: cell%buf )

    cell%n = l1 + l2 + l3
    cell%buf(:l1) = first
    cell%buf(l1+1_i64:l1+l2) = second
    if ( present(third) ) cell%buf(l1+l2+1_i64:) = third
  end procedure set_text

  module procedure write_file
    call write_cells(self, .false., cell_array, file, row_separator, column_separator, append, stat, errmsg, format)
  end procedure write_file

  module procedure open_writer
    integer(i64), parameter :: BLOCK_SIZE = 2_i64**20

    writer%delim   = delim
    writer%pairs   = pairs
    writer%special = special_characters(LF//delim)

    allocate( character(len=max(min(most, BLOCK_SIZE), 256_i64)) :: writer%block, &
              stat=writer%stat, errmsg=writer%errmsg )

    if ( writer%stat /= 0 ) then
      writer%stat = ALLOC_ERR; return
    end if

    call open_file(file, "replace", writer%unit, writer%stat, writer%errmsg)
  end procedure open_writer

  module procedure write_cell
    integer(i64) :: length, needed, n

    if ( writer%stat /= 0 ) return

    length = len(text, kind=i64)

    if ( check ) then
      if ( needs_quotes(text, writer%special, writer%pairs) ) length = length + 2_i64 + quote_count(text)
    end if

    needed = length + len(writer%delim, kind=i64) + 1_i64

    if ( writer%n + needed > len(writer%block, kind=i64) ) then
      call write_block(writer)
      if ( writer%stat /= 0 ) return

      if ( needed > len(writer%block, kind=i64) ) then
        deallocate(writer%block)
        allocate( character(len=needed) :: writer%block, stat=writer%stat, errmsg=writer%errmsg )

        if ( writer%stat /= 0 ) then
          writer%stat = ALLOC_ERR
          call close_quietly(writer%unit)
          return
        end if
      end if
    end if

    n = writer%n

    if ( length == len(text, kind=i64) ) then
      writer%block(n+1_i64:n+length) = text
    else
      call write_quoted(text, writer%block(n+1_i64:n+length))
    end if

    n = n + length

    if ( ends_row ) then
      n = n + 1_i64
      writer%block(n:n) = LF
    else
      writer%block(n+1_i64:n+len(writer%delim, kind=i64)) = writer%delim
      n = n + len(writer%delim, kind=i64)
    end if

    writer%n = n
  end procedure write_cell

  module procedure close_writer
    call write_block(writer)

    if ( writer%stat == 0 ) call close_written(writer%unit, writer%stat, writer%errmsg)

    stat = writer%stat
    if ( stat /= 0 ) errmsg = writer%errmsg
  end procedure close_writer

  module procedure write_cells
    character(len=:), allocatable :: ext

    character(len=:), allocatable :: row_separator_, column_separator_
    character(len=:), pointer :: errmsg_
    logical :: append_
    integer, pointer :: stat_

    character(len=1024), target :: dummy_msg
    integer,          target :: dummy_stat

    integer(i64), allocatable :: lengths(:,:)
    logical,      allocatable :: quoted(:,:)

    logical :: special(0:255)

    integer(i64) :: total_len, pos, start
    integer      :: file_unit, nrows, ncols, row_sep_len, col_sep_len, row, col

    dummy_msg=EMPTY_STR; dummy_stat=0
    total_len=0_i64; pos=0_i64
    file_unit=0; nrows=0; ncols=0; row_sep_len=0; col_sep_len=0; row=0; col=0

    ext = ext_of(file)

    if ( .not. present(stat) ) then
      stat_ => dummy_stat
    else
      stat_ => stat
    end if

    if ( .not. present(errmsg) ) then
      errmsg_ => dummy_msg
    else
      errmsg_ => errmsg
    end if

    stat_=0; errmsg_=EMPTY_STR

    if ( format_of(file, format) /= "text" ) then
      stat_ = ARG_ERR
      errmsg_ = 'Cannot write to file "'//file//'" due to unsupported file extension "'//ext//'". '// &
                'Supported file extensions: '//join(TEXT_EXT)
      call stop_if_unhandled(stat_, errmsg_, present(stat))
      return
    end if

    row_separator_ = optval(row_separator, LINE_FEED)

    column_separator_ = optval(column_separator, default_delim(file, LOCALES(1)))

    append_ = optval(append, NO_APPEND)

    nrows = size(cell_array, dim=1)
    ncols = size(cell_array, dim=2)
    row_sep_len = len(row_separator_)
    col_sep_len = len(column_separator_)

    if ( allocated(self%buf) ) deallocate(self%buf, stat=stat_, errmsg=errmsg_)

    if ( stat_ /= 0 ) then
      stat_ = ALLOC_ERR
      call stop_if_unhandled(stat_, errmsg_, present(stat))
      return
    end if

    allocate( lengths(nrows,ncols), quoted(nrows,ncols), stat=stat_, errmsg=errmsg_ )

    if ( stat_ /= 0 ) then
      stat_ = ALLOC_ERR
      call stop_if_unhandled(stat_, errmsg_, present(stat))
      return
    end if

    special = special_characters(row_separator_//column_separator_)

    do col = 1, ncols
      do row = 1, nrows
        lengths(row,col) = 0_i64
        quoted(row,col)  = (ncols == 1) .and. (row == nrows)            ! An empty last row would read as a blank line

        if ( quoted(row,col) ) lengths(row,col) = 2_i64

        if ( .not. allocated(cell_array(row,col)%buf) ) cycle
        if ( cell_array(row,col)%n == 0_i64 ) cycle

        associate ( cell => cell_array(row,col) )
          lengths(row,col) = cell%n
          quoted(row,col)  = needs_quotes(cell%buf(:cell%n), special, pairs)

          if ( quoted(row,col) ) lengths(row,col) = cell%n + 2_i64 + quote_count(cell%buf(:cell%n))
        end associate
      end do
    end do

    total_len = sum(lengths) + int(nrows, kind=i64)*row_sep_len + &
                int(nrows, kind=i64)*(ncols - 1)*col_sep_len
    if ( ncols == 0 ) total_len = 0_i64

    allocate( character(len=total_len) :: self%buf, stat=stat_, errmsg=errmsg_ )
    self%n = total_len

    if ( stat_ /= 0 ) then
      stat_ = ALLOC_ERR
      call stop_if_unhandled(stat_, errmsg_, present(stat))
      return
    end if

    row = 1; col = 1; pos = 1_i64; positional_transfers: do while ( (nrows > 0) .and. (ncols > 0) )
      if ( quoted(row,col) .and. (lengths(row,col) == 2_i64) ) then
        self%buf(pos:pos+1_i64) = QQUOTE//QQUOTE
        pos = pos + 2_i64
      else if ( lengths(row,col) > 0_i64 ) then
        associate ( cell => cell_array(row,col) )
          if ( quoted(row,col) ) then
            call write_quoted(cell%buf(:cell%n), self%buf(pos:pos+lengths(row,col)-1_i64))
          else
            self%buf(pos:pos+lengths(row,col)-1_i64) = cell%buf(:cell%n)
          end if
        end associate

        pos = pos + lengths(row,col)
      end if

      if ( col < ncols ) then
        if ( col_sep_len > 0 ) self%buf(pos:pos+col_sep_len-1_i64) = column_separator_
        pos = pos + col_sep_len; col = col + 1; cycle
      else
        if ( row_sep_len > 0 ) self%buf(pos:pos+row_sep_len-1_i64) = row_separator_

        if ( row < nrows ) then
          pos = pos + row_sep_len; row = row + 1; col = 1; cycle
        else
          exit
        end if
      end if
    end do positional_transfers

    call open_file(file, merge("append ", "replace", append_), file_unit, stat_, errmsg_)

    if ( stat_ /= 0 ) then
      call stop_if_unhandled(stat_, errmsg_, present(stat))
      return
    end if

    inquire(unit=file_unit, pos=start)
    write(unit=file_unit, iostat=stat_, iomsg=errmsg_) self%buf(:self%n)
    call close_written(file_unit, stat_, errmsg_, file, start)
    call stop_if_unhandled(stat_, errmsg_, present(stat))
  end procedure write_cells

  module procedure read_line
    character(len=256)  :: chunk
    character(len=1024) :: message
    integer             :: count, status

    call self%empty()

    message = EMPTY_STR
    if ( present(stat) ) stat = 0
    if ( present(errmsg) ) errmsg = EMPTY_STR

    do
      read(unit=unit, fmt="(a)", advance="no", size=count, iostat=status, iomsg=message) chunk

      if ( (status == 0) .or. is_iostat_eor(status) ) call append(self, chunk(:count))

      if ( status == 0 ) cycle
      if ( is_iostat_eor(status) ) return

      exit
    end do

    if ( present(errmsg) ) errmsg = message
    if ( present(stat) ) stat = status

    call stop_if_unhandled(status, message, present(stat))
  end procedure read_line

  module procedure write_string
    if ( substring%len64() < 1_i64 ) then
      write(unit=unit, fmt="(a)", iostat=iostat, iomsg=iomsg) EMPTY_STR
    else
      write(unit=unit, fmt="(a)", iostat=iostat, iomsg=iomsg) substring%buf(:substring%n)
    end if
  end procedure write_string

  ! Delimited text ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  subroutine load_file(text, length, file, format, status, message)
    !-------------------------------------------------------------------------------------------------------------------
    !! Reads a whole text file into `text`, which it leaves as it was if the file can't be opened or is empty.
    !-------------------------------------------------------------------------------------------------------------------
    character(len=:), allocatable, intent(inout) :: text
    integer(i64),                  intent(inout) :: length
    character(len=*),              intent(in)    :: file, format
    integer,                       intent(out)   :: status
    character(len=*),              intent(inout) :: message

    integer(i64) :: file_length
    integer      :: file_unit

    if ( format /= "text" ) then
      status  = ARG_ERR
      message = 'Error reading file "'//file//'" with extension "'//ext_of(file)//'". To use read_file, the data '// &
                "to be read into a String must be formatted as text with one of the following file extensions: "// &
                join(TEXT_EXT)
      return
    end if

    call open_file(file, "read", file_unit, status, message)
    if ( status /= 0 ) return

    inquire(unit=file_unit, size=file_length, iostat=status, iomsg=message)

    if ( status /= 0 ) then
      status = READ_ERR
      call close_quietly(file_unit)
      return
    end if

    if ( file_length == 0_i64 ) then
      status  = READ_ERR
      message = 'Error reading file "'//file//'". File is empty.'
      call close_quietly(file_unit)
      return
    end if

    if ( allocated(text) ) deallocate(text)
    length = 0_i64
    allocate( character(len=file_length) :: text, stat=status, errmsg=message )

    if ( status /= 0 ) then
      status = ALLOC_ERR
      call close_quietly(file_unit)
      return
    end if

    length = file_length
    read(unit=file_unit, iostat=status, iomsg=message) text(:)

    if ( status /= 0 ) then
      status = READ_ERR
      call close_quietly(file_unit)
      return
    end if

    close(unit=file_unit, iostat=status, iomsg=message)
    if ( status /= 0 ) status = READ_ERR
  end subroutine load_file

  subroutine locate_cells(text, file, row_sep, col_sep, pairs, cells, status, message)
    !-------------------------------------------------------------------------------------------------------------------
    !! Finds every cell of `text`, which was read from `file`, in one pass. A short row is padded with empty cells.
    !-------------------------------------------------------------------------------------------------------------------
    character(len=*), intent(in)    :: text, file, row_sep, col_sep
    logical,          intent(in)    :: pairs
    type(cell_table), intent(out)   :: cells
    integer,          intent(out)   :: status
    character(len=*), intent(inout) :: message

    type(cell_bounds) :: cell
    integer(i64)      :: last, pos, start, k, l, r
    integer           :: ncols, row, col, ends, row_code, col_code
    logical           :: strip_cr, simple, found

    status   = 0
    strip_cr = (row_sep == LF)
    last     = end_of_data(text, row_sep, strip_cr)

    if ( last < 1_i64 ) then
      status  = READ_ERR
      message = 'Error reading file "'//file//'". File has no data.'
      return
    end if

    simple   = (len(row_sep) == 1) .and. (len(col_sep) == 1) .and. (.not. pairs)
    row_code = iachar(row_sep(1:1)); col_code = iachar(col_sep(1:1))

    ncols = 0; row = 1; col = 1; pos = 1_i64; k = 0_i64

    do
      start = pos

      found = .false.
      if ( simple ) call scan_simple_cell(text, last, pos, row_code, col_code, strip_cr, l, r, ends, found)

      if ( .not. found ) then
        call scan_cell(text, last, pos, row_sep, col_sep, strip_cr, pairs, cell, status)

        if ( status /= 0 ) then
          message = 'Error reading file "'//file//'". Quote in row '//str(row)//", column "//str(col)// &
                    " is not closed."
          return
        end if

        l = cell%l; r = cell%r; ends = cell%ends

        if ( cell%escaped .or. (cell%tail_l <= cell%tail_r) ) then
          l = -start; r = cell%tail_r
        end if
      end if

      if ( (row == 1) .or. (col == 1) ) then   ! After the first row, for the whole row at once
        call reserve(cells%first, cells%final, k + int(max(ncols, 1), i64), real(pos)/real(last), status, message)

        if ( status /= 0 ) then
          status = ALLOC_ERR; return
        end if
      end if

      if ( (row == 1) .or. (col <= ncols) ) then
        k = k + 1_i64
        cells%first(k) = l; cells%final(k) = r
      end if

      if ( ends == ENDS_COLUMN ) then
        col = col + 1; cycle
      end if

      if ( row == 1 ) ncols = col

      if ( col > ncols ) then
        status  = READ_ERR
        message = 'Error reading file "'//file//'". Row '//str(row)//" has "//str(col)// &
                  " columns, but the first row has "//str(ncols)//"."
        return
      end if

      cells%first(k+1_i64:k+ncols-col) = 1_i64; cells%final(k+1_i64:k+ncols-col) = 0_i64   ! Empty cells
      k = k + (ncols - col)

      if ( ends == ENDS_FILE ) exit

      row = row + 1; col = 1
    end do

    cells%nrows = row; cells%ncols = ncols
  end subroutine locate_cells

  pure function end_of_data(text, row_sep, strip_cr) result(last)
    !-------------------------------------------------------------------------------------------------------------------
    !! Returns the position of the last character of `text` that is not part of a trailing row separator.
    !-------------------------------------------------------------------------------------------------------------------
    character(len=*), intent(in) :: text, row_sep
    logical,          intent(in) :: strip_cr
    integer(i64)                 :: last

    integer(i64) :: n

    last = len(text, kind=i64); n = len(row_sep, kind=i64)

    do while ( last >= n )
      if ( text(last-n+1_i64:last) /= row_sep ) exit
      last = last - n

      if ( strip_cr .and. (last >= 1_i64) ) then
        if ( text(last:last) == CR ) last = last - 1_i64
      end if
    end do
  end function end_of_data

  pure subroutine scan_simple_cell(text, last, pos, row_code, col_code, strip_cr, l, r, ends, found)
    !-------------------------------------------------------------------------------------------------------------------
    !! Does what `scan_cell` does, but faster, for most cells in a text whose separators are one character each: a cell
    !! without quotes, or one in quotes with nothing between the closing quote and the separator. For any other cell,
    !! `found` is false and `pos` stays as it is.
    !-------------------------------------------------------------------------------------------------------------------
    character(len=*), intent(in)    :: text
    integer(i64),     intent(in)    :: last
    integer(i64),     intent(inout) :: pos
    integer,          intent(in)    :: row_code, col_code
    logical,          intent(in)    :: strip_cr
    integer(i64),     intent(out)   :: l, r
    integer,          intent(out)   :: ends
    logical,          intent(out)   :: found

    integer      :: code
    integer(i64) :: i

    l = pos; r = last; ends = ENDS_FILE; found = .false.; code = row_code
    if ( pos > last ) return

    i = pos
    if ( iachar(text(i:i)) == iachar(QQUOTE) ) then
      do i = pos + 1_i64, last
        if ( iachar(text(i:i)) == iachar(QQUOTE) ) exit
      end do

      if ( i > last ) return
      l = pos + 1_i64; r = i - 1_i64; i = i + 1_i64

      if ( i <= last ) then
        code = iachar(text(i:i))
        if ( (code /= col_code) .and. (code /= row_code) ) return
      end if
    else
      do i = pos, last
        code = iachar(text(i:i))
        if ( (code == col_code) .or. (code == row_code) ) exit
      end do

      r = i - 1_i64

      if ( strip_cr .and. (r >= l) .and. ((i > last) .or. (code /= col_code)) ) then
        if ( text(r:r) == CR ) r = r - 1_i64
      end if
    end if

    if ( i <= last ) ends = merge(ENDS_COLUMN, ENDS_ROW, code == col_code)
    pos = min(i, last) + 1_i64; found = .true.
  end subroutine scan_simple_cell

  pure subroutine scan_cell(text, last, pos, row_sep, col_sep, strip_cr, pairs, cell, status)
    !-------------------------------------------------------------------------------------------------------------------
    !! Finds the cell starting at `pos` and moves `pos` to the start of the next one. A cell that starts with a double
    !! quote runs to the closing quote, with two double quotes inside it standing for one, and separators inside it are
    !! data. Any other cell runs to the next separator. Text between a closing quote and the separator is kept as is.
    !! With `pairs`, separators are also data up to the closing parenthesis of a cell that starts with one.
    !-------------------------------------------------------------------------------------------------------------------
    character(len=*),  intent(in)    :: text, row_sep, col_sep
    integer(i64),      intent(in)    :: last
    integer(i64),      intent(inout) :: pos
    logical,           intent(in)    :: strip_cr, pairs
    type(cell_bounds), intent(out)   :: cell
    integer,           intent(out)   :: status

    integer      :: code, col_first, row_first
    integer(i64) :: i, start, finish, col_len, row_len
    logical      :: found

    status = 0
    col_len = len(col_sep, kind=i64); row_len = len(row_sep, kind=i64)
    col_first = iachar(col_sep(1:1)); row_first = iachar(row_sep(1:1))

    if ( pos <= last ) then
      if ( text(pos:pos) == QQUOTE ) then
        cell%quoted = .true.; cell%l = pos + 1_i64
        i = pos + 1_i64

        do
          if ( i > last ) then
            status = READ_ERR; return
          end if

          if ( text(i:i) /= QQUOTE ) then
            i = i + 1_i64; cycle
          end if

          if ( i < last ) then
            if ( text(i+1_i64:i+1_i64) == QQUOTE ) then
              cell%escaped = .true.; i = i + 2_i64; cycle
            end if
          end if

          exit
        end do

        cell%r = i - 1_i64; pos = i + 1_i64
      end if
    end if

    start = pos; i = pos; cell%ends = ENDS_FILE; finish = last

    if ( pairs .and. (.not. cell%quoted) .and. (pos <= last) ) then
      if ( text(pos:pos) == "(" ) i = pos + index(text(pos:last), ")", kind=i64)
    end if

    do while ( i <= last )   ! Only a separator of several characters is compared as text, which is slower
      code = iachar(text(i:i))

      if ( code == col_first ) then
        found = (col_len == 1_i64)
        if ( (.not. found) .and. (i + col_len - 1_i64 <= last) ) found = (text(i:i+col_len-1_i64) == col_sep)

        if ( found ) then
          cell%ends = ENDS_COLUMN; finish = i - 1_i64; pos = i + col_len; exit
        end if
      end if

      if ( code == row_first ) then
        found = (row_len == 1_i64)
        if ( (.not. found) .and. (i + row_len - 1_i64 <= last) ) found = (text(i:i+row_len-1_i64) == row_sep)

        if ( found ) then
          cell%ends = ENDS_ROW; finish = i - 1_i64; pos = i + row_len; exit
        end if
      end if

      i = i + 1_i64
    end do

    if ( cell%ends == ENDS_FILE ) pos = last + 1_i64

    if ( strip_cr .and. (cell%ends /= ENDS_COLUMN) .and. (finish >= start) ) then
      if ( text(finish:finish) == CR ) finish = finish - 1_i64
    end if

    if ( cell%quoted ) then
      cell%tail_l = start; cell%tail_r = finish
    else
      cell%l = start; cell%r = finish
    end if
  end subroutine scan_cell

  pure subroutine reserve(first, final, needed, done, status, message)
    !-------------------------------------------------------------------------------------------------------------------
    !! Makes `first` and `final` hold at least `needed` elements, keeping their contents. They start at 1024 elements.
    !! When they grow, they get room for the whole text if the rest is like the part `done`, from 0 to 1, but at least
    !! 2 and at most 16 times as many elements as they had. Growing less often touches less new memory.
    !-------------------------------------------------------------------------------------------------------------------
    integer(i64), allocatable, intent(inout) :: first(:), final(:)
    integer(i64),              intent(in)    :: needed
    real,                      intent(in)    :: done
    integer,                   intent(out)   :: status
    character(len=*),          intent(inout) :: message

    integer(i64), allocatable :: grown(:)
    integer(i64)              :: n, new_size

    status = 0; n = 0_i64
    if ( allocated(first) ) n = size(first, kind=i64)
    if ( needed <= n ) return

    new_size = int(min(1.05*real(needed)/max(done, tiny(done)), 16.0*real(n)), i64)
    new_size = max(needed, new_size, 2_i64*n, 1024_i64)

    allocate( grown(new_size), stat=status, errmsg=message )
    if ( status /= 0 ) return
    if ( n > 0_i64 ) grown(:n) = first
    call move_alloc(grown, first)

    allocate( grown(new_size), stat=status, errmsg=message )
    if ( status /= 0 ) return
    if ( n > 0_i64 ) grown(:n) = final
    call move_alloc(grown, final)
  end subroutine reserve

  pure subroutine unquote(raw, cell)
    !-------------------------------------------------------------------------------------------------------------------
    !! Sets `cell` to the text of a quoted cell: what is between its quotes, with two double quotes there standing for
    !! one, then any text after the closing quote. `scan_cell` has checked that there is a closing quote.
    !-------------------------------------------------------------------------------------------------------------------
    character(len=*), intent(in)    :: raw
    type(String),     intent(inout) :: cell

    integer(i64) :: i, n, length
    logical      :: open

    if ( allocated(cell%buf) ) deallocate(cell%buf)

    n = len(raw, kind=i64)
    allocate( character(len=n) :: cell%buf )

    i = 2_i64; length = 0_i64; open = .true.

    do while ( i <= n )
      if ( open .and. (raw(i:i) == QQUOTE) ) then
        i = i + 1_i64
        if ( i > n ) exit

        if ( raw(i:i) /= QQUOTE ) then
          open = .false.; cycle
        end if
      end if

      length = length + 1_i64
      cell%buf(length:length) = raw(i:i)
      i = i + 1_i64
    end do

    cell%n = length
  end subroutine unquote

  subroutine write_block(writer)
    type(cell_writer), intent(inout) :: writer

    if ( (writer%stat /= 0) .or. (writer%n == 0_i64) ) return

    write(unit=writer%unit, iostat=writer%stat, iomsg=writer%errmsg) writer%block(:writer%n)
    call flush_written(writer%unit, writer%stat, writer%errmsg)
    writer%n = 0_i64

    if ( writer%stat /= 0 ) then
      writer%stat = WRITE_ERR
      call close_quietly(writer%unit)
    end if
  end subroutine write_block

  pure function special_characters(separators) result(special)
    !-------------------------------------------------------------------------------------------------------------------
    !! Finds which characters a cell needs quotes for: quotes, the ends of lines, and every character of a separator,
    !! since part of a separator next to a whole one is ambiguous.
    !-------------------------------------------------------------------------------------------------------------------
    character(len=*), intent(in) :: separators
    logical                      :: special(0:255)

    integer :: i

    special = .false.
    special(iachar(QQUOTE)) = .true.; special(iachar(CR)) = .true.; special(iachar(LF)) = .true.

    do i = 1, len(separators)
      special(iand(ichar(separators(i:i)), 255)) = .true.
    end do
  end function special_characters

  pure function needs_quotes(text, special, pairs) result(needed)
    character(len=*), intent(in) :: text
    logical,          intent(in) :: special(0:255), pairs
    logical                      :: needed

    integer(i64) :: i

    needed = .false.

    if ( pairs .and. (len(text) >= 2) ) then
      if ( (text(1:1) == "(") .and. (text(len(text):len(text)) == ")") ) return
    end if

    do i = 1_i64, len(text, kind=i64)
      if ( special(iand(ichar(text(i:i)), 255)) ) then
        needed = .true.; return
      end if
    end do
  end function needs_quotes

  pure function quote_count(text) result(n)
    character(len=*), intent(in) :: text
    integer(i64)                 :: n

    integer(i64) :: i

    n = 0_i64

    do i = 1_i64, len(text, kind=i64)
      if ( text(i:i) == QQUOTE ) n = n + 1_i64
    end do
  end function quote_count

  pure subroutine write_quoted(text, quoted_text)
    character(len=*), intent(in)  :: text
    character(len=*), intent(out) :: quoted_text

    integer(i64) :: i, o

    quoted_text(1:1) = QQUOTE
    o = 1_i64

    do i = 1_i64, len(text, kind=i64)
      o = o + 1_i64; quoted_text(o:o) = text(i:i)

      if ( text(i:i) == QQUOTE ) then
        o = o + 1_i64; quoted_text(o:o) = QQUOTE
      end if
    end do

    quoted_text(o+1_i64:o+1_i64) = QQUOTE
  end subroutine write_quoted

  pure subroutine shift_letters(old, first, shift, new)
    !-------------------------------------------------------------------------------------------------------------------
    !! Gives the text of `old` with `shift` added to the codes of 26 letters, of which `first` is the first one. This,
    !! `replace_all` and `copy_text` write to `new` directly, since ifx and flang put the text of a function result on
    !! the stack, where a large one doesn't fit.
    !-------------------------------------------------------------------------------------------------------------------
    class(String), intent(in)    :: old
    integer,       intent(in)    :: first, shift
    type(String),  intent(inout) :: new

    integer(i64) :: i
    integer      :: code

    call copy_text(old, 1_i64, old%len64(), new)

    do i = 1_i64, new%n
      code = iachar(new%buf(i:i))
      if ( (code >= first) .and. (code < first + 26) ) new%buf(i:i) = achar(code + shift)
    end do
  end subroutine shift_letters

  pure subroutine copy_text(old, l, r, new)
    !-------------------------------------------------------------------------------------------------------------------
    !! Gives characters `l` to `r` of `old`, which may be unallocated if `l > r`.
    !-------------------------------------------------------------------------------------------------------------------
    class(String), intent(in)    :: old
    integer(i64),  intent(in)    :: l, r
    type(String),  intent(inout) :: new

    if ( allocated(new%buf) ) deallocate(new%buf)

    new%n = max(r - l + 1_i64, 0_i64)
    allocate( character(len=new%n) :: new%buf )
    if ( new%n > 0_i64 ) new%buf(:) = old%buf(l:r)
  end subroutine copy_text

  pure subroutine trimmed_bounds(text, l, r, chars)
    !-------------------------------------------------------------------------------------------------------------------
    !! Finds the first and last characters of `text` that aren't in `chars`, or aren't whitespace. If there are none,
    !! `r` is zero.
    !-------------------------------------------------------------------------------------------------------------------
    class(String),    intent(in)           :: text
    integer(i64),     intent(out)          :: l, r
    character(len=*), intent(in), optional :: chars

    l = 1_i64; r = max(text%len64(), 0_i64)
    if ( r == 0_i64 ) return

    if ( present(chars) ) then
      l = verify(text%buf(:r), chars, kind=i64)
      if ( l > 0_i64 ) r = verify(text%buf(:r), chars, back=.true., kind=i64)
    else
      do while ( l <= r )
        if ( .not. is_whitespace(iachar(text%buf(l:l))) ) exit
        l = l + 1_i64
      end do

      if ( l > r ) l = 0_i64

      do while ( l > 0_i64 )
        if ( .not. is_whitespace(iachar(text%buf(r:r))) ) exit
        r = r - 1_i64
      end do
    end if

    if ( l == 0_i64 ) then
      l = 1_i64; r = 0_i64
    end if
  end subroutine trimmed_bounds

  pure logical function is_whitespace(code)
    !-------------------------------------------------------------------------------------------------------------------
    !! Whether `code` is a space, a tab, a line feed, a vertical tab, a form feed or a carriage return.
    !-------------------------------------------------------------------------------------------------------------------
    integer, intent(in) :: code

    is_whitespace = (code == iachar(SPACE)) .or. ((code >= iachar(TAB)) .and. (code <= iachar(CR)))
  end function is_whitespace

  pure subroutine replace_all(old, match, substring, back, new)
    !-------------------------------------------------------------------------------------------------------------------
    !! Gives the text of `old` with non-overlapping occurrences of `match` replaced. Matches are taken from the start,
    !! or from the end with `back`, which matters when they could overlap.
    !-------------------------------------------------------------------------------------------------------------------
    class(String),    intent(in)    :: old
    character(len=*), intent(in)    :: match, substring
    logical,          intent(in)    :: back
    type(String),     intent(inout) :: new

    integer(i64) :: old_len

    old_len = max(old%len64(), 0_i64)

    if ( (len(match) == 0) .or. (len(match, kind=i64) > old_len) ) then
      call copy_text(old, 1_i64, old_len, new)
    else if ( back ) then
      call replace_from_end(old%buf(:old_len), match, substring, new)
    else
      call replace_from_start(old%buf(:old_len), match, substring, new)
    end if
  end subroutine replace_all

  pure subroutine replace_from_start(text, match, substring, new)
    !-------------------------------------------------------------------------------------------------------------------
    !! One pass counts the matches, and one copies the text before each match in one piece. Codes of characters are
    !! compared first, since ifx calls its runtime library to compare text.
    !-------------------------------------------------------------------------------------------------------------------
    character(len=*), intent(in)    :: text, match, substring
    type(String),     intent(inout) :: new

    integer(i64) :: match_len, sub_len, last, i, o, copied
    integer      :: code

    match_len = len(match, kind=i64); sub_len = len(substring, kind=i64)

    if ( allocated(new%buf) ) deallocate(new%buf)

    new%n = len(text, kind=i64) + count_of(text, match)*(sub_len - match_len)
    allocate( character(len=new%n) :: new%buf )

    code = iachar(match(1:1)); last = len(text, kind=i64) - match_len + 1_i64
    i = 1_i64; o = 0_i64; copied = 0_i64

    do while ( i <= last )
      if ( iachar(text(i:i)) == code ) then
        if ( text(i:i+match_len-1_i64) == match ) then
          new%buf(o+1_i64:o+i-1_i64-copied) = text(copied+1_i64:i-1_i64)
          o = o + i - 1_i64 - copied
          new%buf(o+1_i64:o+sub_len) = substring
          o = o + sub_len; i = i + match_len; copied = i - 1_i64
          cycle
        end if
      end if

      i = i + 1_i64
    end do

    new%buf(o+1_i64:) = text(copied+1_i64:)
  end subroutine replace_from_start

  pure subroutine replace_from_end(text, match, substring, new)
    !-------------------------------------------------------------------------------------------------------------------
    !! The same from the end of `text`: `text(left:)` has been copied to `new%buf(o:)`.
    !-------------------------------------------------------------------------------------------------------------------
    character(len=*), intent(in)    :: text, match, substring
    type(String),     intent(inout) :: new

    integer(i64) :: match_len, sub_len, matches, i, o, left
    integer      :: code, pass

    match_len = len(match, kind=i64); sub_len = len(substring, kind=i64)
    code = iachar(match(match_len:match_len)); matches = 0_i64

    if ( allocated(new%buf) ) deallocate(new%buf)

    do pass = 1, 2
      if ( pass == 2 ) then
        new%n = len(text, kind=i64) + matches*(sub_len - match_len)
        allocate( character(len=new%n) :: new%buf )
      end if

      i = len(text, kind=i64); left = i + 1_i64; o = new%n + 1_i64

      do while ( i >= match_len )
        if ( iachar(text(i:i)) == code ) then
          if ( text(i-match_len+1_i64:i) == match ) then
            if ( pass == 1 ) then
              matches = matches + 1_i64
            else
              new%buf(o-left+i+1_i64:o-1_i64) = text(i+1_i64:left-1_i64)
              o = o - left + i + 1_i64
              new%buf(o-sub_len:o-1_i64) = substring
              o = o - sub_len; left = i - match_len + 1_i64
            end if

            i = i - match_len
            cycle
          end if
        end if

        i = i - 1_i64
      end do
    end do

    new%buf(:o-1_i64) = text(:left-1_i64)
  end subroutine replace_from_end

  pure subroutine append(self, text)
    !-------------------------------------------------------------------------------------------------------------------
    !! Appends in place when there is room, or else at least doubles the capacity, so that repeated appends are linear.
    !-------------------------------------------------------------------------------------------------------------------
    class(String),    intent(inout) :: self
    character(len=*), intent(in)    :: text

    character(len=:), allocatable :: grown
    integer(i64)                  :: old_len, new_len

    old_len = 0_i64
    if ( allocated(self%buf) ) old_len = self%n

    new_len = old_len + len(text, kind=i64)

    if ( allocated(self%buf) ) then
      if ( new_len <= len(self%buf, kind=i64) ) then
        self%buf(old_len+1_i64:new_len) = text
        self%n = new_len; return
      end if
    end if

    allocate( character(len=max(new_len, 2_i64*old_len, 32_i64)) :: grown )

    if ( old_len > 0_i64 ) grown(:old_len) = self%buf(:old_len)
    grown(old_len+1_i64:new_len) = text

    call move_alloc(grown, self%buf)
    self%n = new_len
  end subroutine append

  pure function count_of(text, match) result(occurrences)
    !-------------------------------------------------------------------------------------------------------------------
    !! Returns the number of non-overlapping occurrences of `match` in `text`. The empty string occurs once in itself.
    !-------------------------------------------------------------------------------------------------------------------
    character(len=*), intent(in) :: text, match
    integer(i64)                 :: occurrences

    integer(i64) :: i, last, match_len
    integer      :: code

    occurrences = 0_i64
    match_len   = len(match, kind=i64)

    if ( len(text, kind=i64) < 1_i64 ) then
      if ( match_len == 0_i64 ) occurrences = 1_i64
      return
    end if

    if ( match_len == 0_i64 ) return

    last = len(text, kind=i64) - match_len + 1_i64
    i    = 1_i64
    code = iachar(match(1:1))

    do while ( i <= last )
      if ( iachar(text(i:i)) == code ) then
        if ( text(i:i+match_len-1_i64) == match ) then
          occurrences = occurrences + 1_i64
          i = i + match_len
          cycle
        end if
      end if

      i = i + 1_i64
    end do
  end function count_of
end submodule io_string_methods
