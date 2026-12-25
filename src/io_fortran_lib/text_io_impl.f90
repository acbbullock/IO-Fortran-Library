! Generated from fypp/io_fortran_lib/text_io_impl.fypp by fypp/generate.sh. Edit that file, not this one.
#include "iofl_config.inc"
submodule (io_fortran_lib) io_text
  !---------------------------------------------------------------------------------------------------------------------
  !! This submodule provides module procedure implementations for the **public interface** `echo` and the **private
  !! interfaces** `to_text` and `from_text`.
  !---------------------------------------------------------------------------------------------------------------------
  use, intrinsic :: ieee_arithmetic, only: ieee_is_negative
  implicit none (type, external)

  ! Definitions and interfaces ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  character(len=1), parameter :: LINE_FEED = LF
  logical,          target :: APPEND_TO_FILE = .true.

  contains ! Procedure bodies for module subprograms <><><><><><><><><><><><><><><><><><><><><><><><><><><><><><><><><><

  ! Writing Procedures ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  module procedure echo_chars
    character(len=:), allocatable :: ext

    character(len=:), allocatable :: terminator_
    character(len=:), pointer :: errmsg_
    integer, pointer :: stat_
    logical :: append_

    character(len=1024), target :: dummy_msg
    integer,          target :: dummy_stat

    logical :: exists
    integer :: file_unit

    exists=.false.; file_unit=0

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
      stat_   = ARG_ERR
      errmsg_ = 'Error writing to file "'//file//'" due to unsupported file extension "'//ext//'". '// &
                "Supported file extensions: "//join(TEXT_EXT)
      call stop_if_unhandled(stat_, errmsg_, present(stat))
      return
    end if

    append_ = optval(append, APPEND_TO_FILE)

    terminator_ = optval(terminator, LINE_FEED)

    inquire(file=file, exist=exists, iostat=stat_, iomsg=errmsg_)

    if ( stat_ /= 0 ) then
      stat_ = WRITE_ERR
      call stop_if_unhandled(stat_, errmsg_, present(stat))
      return
    end if

    file_unit = output_unit

    if ( .not. exists ) then
      open( newunit=file_unit, file=file, status="new", form="unformatted", &
            action="write", access="stream", iostat=stat_, iomsg=errmsg_ )
    else
      if ( .not. append_ ) then
        open( newunit=file_unit, file=file, status="replace", form="unformatted", &
              action="write", access="stream", iostat=stat_, iomsg=errmsg_ )
      else
        open( newunit=file_unit, file=file, status="old", form="unformatted", &
              action="write", access="stream", position="append", iostat=stat_, iomsg=errmsg_ )
      end if
    end if

    if ( stat_ /= 0 ) then
      stat_ = WRITE_ERR
      call stop_if_unhandled(stat_, errmsg_, present(stat))
      return
    end if

    write(unit=file_unit, iostat=stat_, iomsg=errmsg_) substring

    if ( stat_ /= 0 ) then
      stat_ = WRITE_ERR
      call close_quietly(file_unit)
      call stop_if_unhandled(stat_, errmsg_, present(stat))
      return
    end if

    write(unit=file_unit, iostat=stat_, iomsg=errmsg_) terminator_

    if ( stat_ /= 0 ) then
      stat_ = WRITE_ERR
      call close_quietly(file_unit)
      call stop_if_unhandled(stat_, errmsg_, present(stat))
      return
    end if

    close(unit=file_unit, iostat=stat_, iomsg=errmsg_)

    if ( stat_ /= 0 ) then
      stat_ = WRITE_ERR
      call stop_if_unhandled(stat_, errmsg_, present(stat))
      return
    end if

    call stop_if_unhandled(stat_, errmsg_, present(stat))
  end procedure echo_chars

  module procedure echo_string
    character(len=:), allocatable :: ext

    character(len=:), allocatable :: terminator_
    character(len=:), pointer :: errmsg_
    integer, pointer :: stat_
    logical :: append_

    character(len=1024), target :: dummy_msg
    integer,          target :: dummy_stat

    logical :: exists
    integer :: file_unit

    exists=.false.; file_unit=0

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
      stat_   = ARG_ERR
      errmsg_ = 'Error writing to file "'//file//'" due to unsupported file extension "'//ext//'". '// &
                "Supported file extensions: "//join(TEXT_EXT)
      call stop_if_unhandled(stat_, errmsg_, present(stat))
      return
    end if

    append_ = optval(append, APPEND_TO_FILE)

    terminator_ = optval(terminator, LINE_FEED)

    inquire(file=file, exist=exists, iostat=stat_, iomsg=errmsg_)

    if ( stat_ /= 0 ) then
      stat_ = WRITE_ERR
      call stop_if_unhandled(stat_, errmsg_, present(stat))
      return
    end if

    file_unit = output_unit

    if ( .not. exists ) then
      open( newunit=file_unit, file=file, status="new", form="unformatted", &
            action="write", access="stream", iostat=stat_, iomsg=errmsg_ )
    else
      if ( .not. append_ ) then
        open( newunit=file_unit, file=file, status="replace", form="unformatted", &
              action="write", access="stream", iostat=stat_, iomsg=errmsg_ )
      else
        open( newunit=file_unit, file=file, status="old", form="unformatted", &
              action="write", access="stream", position="append", iostat=stat_, iomsg=errmsg_ )
      end if
    end if

    if ( stat_ /= 0 ) then
      stat_ = WRITE_ERR
      call stop_if_unhandled(stat_, errmsg_, present(stat))
      return
    end if

    if ( allocated(substring%buf) ) write(unit=file_unit, iostat=stat_, iomsg=errmsg_) substring%buf(:substring%n)

    if ( stat_ /= 0 ) then
      stat_ = WRITE_ERR
      call close_quietly(file_unit)
      call stop_if_unhandled(stat_, errmsg_, present(stat))
      return
    end if

    write(unit=file_unit, iostat=stat_, iomsg=errmsg_) terminator_

    if ( stat_ /= 0 ) then
      stat_ = WRITE_ERR
      call close_quietly(file_unit)
      call stop_if_unhandled(stat_, errmsg_, present(stat))
      return
    end if

    close(unit=file_unit, iostat=stat_, iomsg=errmsg_)

    if ( stat_ /= 0 ) then
      stat_ = WRITE_ERR
      call stop_if_unhandled(stat_, errmsg_, present(stat))
      return
    end if

    call stop_if_unhandled(stat_, errmsg_, present(stat))
  end procedure echo_string

#ifdef IOFL_HAS_R128
  module procedure to_text_c128
    integer, parameter :: PARTS = 2, MOST_CELLS = MOST_TEXTS/PARTS

    type(cell_writer)         :: writer
    character(len=TEXT_WIDTH) :: texts(MOST_TEXTS)
    integer                   :: lengths(MOST_TEXTS)
    real(r128)                 :: numbers(MOST_TEXTS)
    character(len=2*TEXT_WIDTH+len(im)+8) :: cell
    integer                   :: length
    logical                   :: pair, plus
    integer                   :: nrows, ncols, row, col, i, j, n
    integer(i64)              :: written, total
    logical                   :: check, ends_row, header_present

    select rank(x)
      rank(1); nrows = size(x); ncols = 1
      rank(2); nrows = size(x, dim=1); ncols = size(x, dim=2)
    end select

    total  = int(nrows, i64)*int(ncols, i64)
    errmsg = EMPTY_STR

    call open_writer(writer, file, delim, .true., &
                     (total + ncols)*(TEXT_WIDTH*PARTS + len(delim)))

    header_present = .false.
    if ( present(header) ) header_present = len(header) /= 0

    if ( header_present ) then
      do j = 1, ncols
        if ( size(header) > 1 ) then
          call write_cell(writer, trim(header(j)), j == ncols, .true.)
        else if ( rank(x) == 2 ) then
          call write_cell(writer, trim(header(1))//str(j), j == ncols, .true.)
        else if ( (nrows == 0) .and. (len_trim(header(1)) == 0) ) then
          call write_cell(writer, QQUOTE//QQUOTE, .true., .false.)       ! An empty last row would read as a blank line
        else
          call write_cell(writer, trim(header(1)), .true., .true.)
        end if
      end do
    end if

    ! A number needs quotes only with an unusual delimiter or imaginary unit
    check = number_needs_check(writer%special, locale, im)
    pair  = (len_trim(im) == 0)

    col = 1; written = 0_i64

    do while ( written < total )
      n = int(min(total - written, int(MOST_CELLS, i64)))

      select rank(x)
        rank(1)
          do i = 1, n
            numbers(2*i-1) = real(x(int(written)+i), kind=r128); numbers(2*i) = aimag(x(int(written)+i))
          end do
        rank(2)
          row = int(written/ncols) + 1; j = col

          do i = 1, n
            numbers(2*i-1) = real(x(row,j), kind=r128); numbers(2*i) = aimag(x(row,j))
            j = j + 1

            if ( j > ncols ) then
              j = 1; row = row + 1
            end if
          end do
      end select

      call format_numbers(numbers(:n*PARTS), locale, fmt, decimals, texts, lengths)

      do i = 1, n
        ends_row = (col == ncols)

        if ( (lengths(2*i-1) == 0) .or. (lengths(2*i) == 0) ) then
          call write_cell(writer, str(cmplx(numbers(2*i-1), numbers(2*i), kind=r128), locale, fmt, decimals, im), &
                          ends_row, check .and. (.not. pair))
        else
          associate ( re => texts(2*i-1)(:lengths(2*i-1)), im_part => texts(2*i)(:lengths(2*i)) )
            if ( pair ) then
              length = len(re) + len(im_part) + 3
              cell(1:1) = "("
              cell(2:len(re)+1) = re
              cell(len(re)+2:len(re)+2) = merge(SEMICOLON, COMMA, locale == "EU")
              cell(len(re)+3:length-1) = im_part
              cell(length:length) = ")"
            else
              plus   = (fmt == "z") .or. (.not. ieee_is_negative(numbers(2*i)))
              length = len(re)
              cell(:length) = re

              if ( plus ) then
                length = length + 1; cell(length:length) = "+"
              end if

              cell(length+1:length+len(im_part)) = im_part
              length = length + len(im_part)
              cell(length+1:length+len(im)) = im
              length = length + len(im)
            end if
          end associate

          call write_cell(writer, cell(:length), ends_row, check .and. (.not. pair))
        end if

        col = col + 1
        if ( ends_row ) col = 1
      end do

      written = written + n
    end do

    call close_writer(writer, stat, errmsg)
  end procedure to_text_c128
#endif

  module procedure to_text_c64
    integer, parameter :: PARTS = 2, MOST_CELLS = MOST_TEXTS/PARTS

    type(cell_writer)         :: writer
    character(len=TEXT_WIDTH) :: texts(MOST_TEXTS)
    integer                   :: lengths(MOST_TEXTS)
    real(r64)                 :: numbers(MOST_TEXTS)
    character(len=2*TEXT_WIDTH+len(im)+8) :: cell
    integer                   :: length
    logical                   :: pair, plus
    integer                   :: nrows, ncols, row, col, i, j, n
    integer(i64)              :: written, total
    logical                   :: check, ends_row, header_present

    select rank(x)
      rank(1); nrows = size(x); ncols = 1
      rank(2); nrows = size(x, dim=1); ncols = size(x, dim=2)
    end select

    total  = int(nrows, i64)*int(ncols, i64)
    errmsg = EMPTY_STR

    call open_writer(writer, file, delim, .true., &
                     (total + ncols)*(TEXT_WIDTH*PARTS + len(delim)))

    header_present = .false.
    if ( present(header) ) header_present = len(header) /= 0

    if ( header_present ) then
      do j = 1, ncols
        if ( size(header) > 1 ) then
          call write_cell(writer, trim(header(j)), j == ncols, .true.)
        else if ( rank(x) == 2 ) then
          call write_cell(writer, trim(header(1))//str(j), j == ncols, .true.)
        else if ( (nrows == 0) .and. (len_trim(header(1)) == 0) ) then
          call write_cell(writer, QQUOTE//QQUOTE, .true., .false.)       ! An empty last row would read as a blank line
        else
          call write_cell(writer, trim(header(1)), .true., .true.)
        end if
      end do
    end if

    ! A number needs quotes only with an unusual delimiter or imaginary unit
    check = number_needs_check(writer%special, locale, im)
    pair  = (len_trim(im) == 0)

    col = 1; written = 0_i64

    do while ( written < total )
      n = int(min(total - written, int(MOST_CELLS, i64)))

      select rank(x)
        rank(1)
          do i = 1, n
            numbers(2*i-1) = real(x(int(written)+i), kind=r64); numbers(2*i) = aimag(x(int(written)+i))
          end do
        rank(2)
          row = int(written/ncols) + 1; j = col

          do i = 1, n
            numbers(2*i-1) = real(x(row,j), kind=r64); numbers(2*i) = aimag(x(row,j))
            j = j + 1

            if ( j > ncols ) then
              j = 1; row = row + 1
            end if
          end do
      end select

      call format_numbers(numbers(:n*PARTS), locale, fmt, decimals, texts, lengths)

      do i = 1, n
        ends_row = (col == ncols)

        if ( (lengths(2*i-1) == 0) .or. (lengths(2*i) == 0) ) then
          call write_cell(writer, str(cmplx(numbers(2*i-1), numbers(2*i), kind=r64), locale, fmt, decimals, im), &
                          ends_row, check .and. (.not. pair))
        else
          associate ( re => texts(2*i-1)(:lengths(2*i-1)), im_part => texts(2*i)(:lengths(2*i)) )
            if ( pair ) then
              length = len(re) + len(im_part) + 3
              cell(1:1) = "("
              cell(2:len(re)+1) = re
              cell(len(re)+2:len(re)+2) = merge(SEMICOLON, COMMA, locale == "EU")
              cell(len(re)+3:length-1) = im_part
              cell(length:length) = ")"
            else
              plus   = (fmt == "z") .or. (.not. ieee_is_negative(numbers(2*i)))
              length = len(re)
              cell(:length) = re

              if ( plus ) then
                length = length + 1; cell(length:length) = "+"
              end if

              cell(length+1:length+len(im_part)) = im_part
              length = length + len(im_part)
              cell(length+1:length+len(im)) = im
              length = length + len(im)
            end if
          end associate

          call write_cell(writer, cell(:length), ends_row, check .and. (.not. pair))
        end if

        col = col + 1
        if ( ends_row ) col = 1
      end do

      written = written + n
    end do

    call close_writer(writer, stat, errmsg)
  end procedure to_text_c64

  module procedure to_text_c32
    integer, parameter :: PARTS = 2, MOST_CELLS = MOST_TEXTS/PARTS

    type(cell_writer)         :: writer
    character(len=TEXT_WIDTH) :: texts(MOST_TEXTS)
    integer                   :: lengths(MOST_TEXTS)
    real(r32)                 :: numbers(MOST_TEXTS)
    character(len=2*TEXT_WIDTH+len(im)+8) :: cell
    integer                   :: length
    logical                   :: pair, plus
    integer                   :: nrows, ncols, row, col, i, j, n
    integer(i64)              :: written, total
    logical                   :: check, ends_row, header_present

    select rank(x)
      rank(1); nrows = size(x); ncols = 1
      rank(2); nrows = size(x, dim=1); ncols = size(x, dim=2)
    end select

    total  = int(nrows, i64)*int(ncols, i64)
    errmsg = EMPTY_STR

    call open_writer(writer, file, delim, .true., &
                     (total + ncols)*(TEXT_WIDTH*PARTS + len(delim)))

    header_present = .false.
    if ( present(header) ) header_present = len(header) /= 0

    if ( header_present ) then
      do j = 1, ncols
        if ( size(header) > 1 ) then
          call write_cell(writer, trim(header(j)), j == ncols, .true.)
        else if ( rank(x) == 2 ) then
          call write_cell(writer, trim(header(1))//str(j), j == ncols, .true.)
        else if ( (nrows == 0) .and. (len_trim(header(1)) == 0) ) then
          call write_cell(writer, QQUOTE//QQUOTE, .true., .false.)       ! An empty last row would read as a blank line
        else
          call write_cell(writer, trim(header(1)), .true., .true.)
        end if
      end do
    end if

    ! A number needs quotes only with an unusual delimiter or imaginary unit
    check = number_needs_check(writer%special, locale, im)
    pair  = (len_trim(im) == 0)

    col = 1; written = 0_i64

    do while ( written < total )
      n = int(min(total - written, int(MOST_CELLS, i64)))

      select rank(x)
        rank(1)
          do i = 1, n
            numbers(2*i-1) = real(x(int(written)+i), kind=r32); numbers(2*i) = aimag(x(int(written)+i))
          end do
        rank(2)
          row = int(written/ncols) + 1; j = col

          do i = 1, n
            numbers(2*i-1) = real(x(row,j), kind=r32); numbers(2*i) = aimag(x(row,j))
            j = j + 1

            if ( j > ncols ) then
              j = 1; row = row + 1
            end if
          end do
      end select

      call format_numbers(numbers(:n*PARTS), locale, fmt, decimals, texts, lengths)

      do i = 1, n
        ends_row = (col == ncols)

        if ( (lengths(2*i-1) == 0) .or. (lengths(2*i) == 0) ) then
          call write_cell(writer, str(cmplx(numbers(2*i-1), numbers(2*i), kind=r32), locale, fmt, decimals, im), &
                          ends_row, check .and. (.not. pair))
        else
          associate ( re => texts(2*i-1)(:lengths(2*i-1)), im_part => texts(2*i)(:lengths(2*i)) )
            if ( pair ) then
              length = len(re) + len(im_part) + 3
              cell(1:1) = "("
              cell(2:len(re)+1) = re
              cell(len(re)+2:len(re)+2) = merge(SEMICOLON, COMMA, locale == "EU")
              cell(len(re)+3:length-1) = im_part
              cell(length:length) = ")"
            else
              plus   = (fmt == "z") .or. (.not. ieee_is_negative(numbers(2*i)))
              length = len(re)
              cell(:length) = re

              if ( plus ) then
                length = length + 1; cell(length:length) = "+"
              end if

              cell(length+1:length+len(im_part)) = im_part
              length = length + len(im_part)
              cell(length+1:length+len(im)) = im
              length = length + len(im)
            end if
          end associate

          call write_cell(writer, cell(:length), ends_row, check .and. (.not. pair))
        end if

        col = col + 1
        if ( ends_row ) col = 1
      end do

      written = written + n
    end do

    call close_writer(writer, stat, errmsg)
  end procedure to_text_c32

#ifdef IOFL_HAS_R128
  module procedure to_text_r128
    integer, parameter :: PARTS = 1, MOST_CELLS = MOST_TEXTS/PARTS

    type(cell_writer)         :: writer
    character(len=TEXT_WIDTH) :: texts(MOST_TEXTS)
    integer                   :: lengths(MOST_TEXTS)
    real(r128)                 :: numbers(MOST_TEXTS)
    integer                   :: nrows, ncols, row, col, i, j, n
    integer(i64)              :: written, total
    logical                   :: check, ends_row, header_present

    select rank(x)
      rank(1); nrows = size(x); ncols = 1
      rank(2); nrows = size(x, dim=1); ncols = size(x, dim=2)
    end select

    total  = int(nrows, i64)*int(ncols, i64)
    errmsg = EMPTY_STR

    call open_writer(writer, file, delim, .false., &
                     (total + ncols)*(TEXT_WIDTH*PARTS + len(delim)))

    header_present = .false.
    if ( present(header) ) header_present = len(header) /= 0

    if ( header_present ) then
      do j = 1, ncols
        if ( size(header) > 1 ) then
          call write_cell(writer, trim(header(j)), j == ncols, .true.)
        else if ( rank(x) == 2 ) then
          call write_cell(writer, trim(header(1))//str(j), j == ncols, .true.)
        else if ( (nrows == 0) .and. (len_trim(header(1)) == 0) ) then
          call write_cell(writer, QQUOTE//QQUOTE, .true., .false.)       ! An empty last row would read as a blank line
        else
          call write_cell(writer, trim(header(1)), .true., .true.)
        end if
      end do
    end if

    ! A number needs quotes only with an unusual delimiter or imaginary unit
    check = number_needs_check(writer%special, locale, EMPTY_STR)

    col = 1; written = 0_i64

    do while ( written < total )
      n = int(min(total - written, int(MOST_CELLS, i64)))

      select rank(x)
        rank(1)
          do i = 1, n
            numbers(i) = x(int(written)+i)
          end do
        rank(2)
          row = int(written/ncols) + 1; j = col

          do i = 1, n
            numbers(i) = x(row,j)
            j = j + 1

            if ( j > ncols ) then
              j = 1; row = row + 1
            end if
          end do
      end select

      call format_numbers(numbers(:n*PARTS), locale, fmt, decimals, texts, lengths)

      do i = 1, n
        ends_row = (col == ncols)

        if ( lengths(i) > 0 ) then
          call write_cell(writer, texts(i)(:lengths(i)), ends_row, check)
        else
          call write_cell(writer, str(numbers(i), locale, fmt, decimals), ends_row, check)
        end if

        col = col + 1
        if ( ends_row ) col = 1
      end do

      written = written + n
    end do

    call close_writer(writer, stat, errmsg)
  end procedure to_text_r128
#endif

  module procedure to_text_r64
    integer, parameter :: PARTS = 1, MOST_CELLS = MOST_TEXTS/PARTS

    type(cell_writer)         :: writer
    character(len=TEXT_WIDTH) :: texts(MOST_TEXTS)
    integer                   :: lengths(MOST_TEXTS)
    real(r64)                 :: numbers(MOST_TEXTS)
    integer                   :: nrows, ncols, row, col, i, j, n
    integer(i64)              :: written, total
    logical                   :: check, ends_row, header_present

    select rank(x)
      rank(1); nrows = size(x); ncols = 1
      rank(2); nrows = size(x, dim=1); ncols = size(x, dim=2)
    end select

    total  = int(nrows, i64)*int(ncols, i64)
    errmsg = EMPTY_STR

    call open_writer(writer, file, delim, .false., &
                     (total + ncols)*(TEXT_WIDTH*PARTS + len(delim)))

    header_present = .false.
    if ( present(header) ) header_present = len(header) /= 0

    if ( header_present ) then
      do j = 1, ncols
        if ( size(header) > 1 ) then
          call write_cell(writer, trim(header(j)), j == ncols, .true.)
        else if ( rank(x) == 2 ) then
          call write_cell(writer, trim(header(1))//str(j), j == ncols, .true.)
        else if ( (nrows == 0) .and. (len_trim(header(1)) == 0) ) then
          call write_cell(writer, QQUOTE//QQUOTE, .true., .false.)       ! An empty last row would read as a blank line
        else
          call write_cell(writer, trim(header(1)), .true., .true.)
        end if
      end do
    end if

    ! A number needs quotes only with an unusual delimiter or imaginary unit
    check = number_needs_check(writer%special, locale, EMPTY_STR)

    col = 1; written = 0_i64

    do while ( written < total )
      n = int(min(total - written, int(MOST_CELLS, i64)))

      select rank(x)
        rank(1)
          do i = 1, n
            numbers(i) = x(int(written)+i)
          end do
        rank(2)
          row = int(written/ncols) + 1; j = col

          do i = 1, n
            numbers(i) = x(row,j)
            j = j + 1

            if ( j > ncols ) then
              j = 1; row = row + 1
            end if
          end do
      end select

      call format_numbers(numbers(:n*PARTS), locale, fmt, decimals, texts, lengths)

      do i = 1, n
        ends_row = (col == ncols)

        if ( lengths(i) > 0 ) then
          call write_cell(writer, texts(i)(:lengths(i)), ends_row, check)
        else
          call write_cell(writer, str(numbers(i), locale, fmt, decimals), ends_row, check)
        end if

        col = col + 1
        if ( ends_row ) col = 1
      end do

      written = written + n
    end do

    call close_writer(writer, stat, errmsg)
  end procedure to_text_r64

  module procedure to_text_r32
    integer, parameter :: PARTS = 1, MOST_CELLS = MOST_TEXTS/PARTS

    type(cell_writer)         :: writer
    character(len=TEXT_WIDTH) :: texts(MOST_TEXTS)
    integer                   :: lengths(MOST_TEXTS)
    real(r32)                 :: numbers(MOST_TEXTS)
    integer                   :: nrows, ncols, row, col, i, j, n
    integer(i64)              :: written, total
    logical                   :: check, ends_row, header_present

    select rank(x)
      rank(1); nrows = size(x); ncols = 1
      rank(2); nrows = size(x, dim=1); ncols = size(x, dim=2)
    end select

    total  = int(nrows, i64)*int(ncols, i64)
    errmsg = EMPTY_STR

    call open_writer(writer, file, delim, .false., &
                     (total + ncols)*(TEXT_WIDTH*PARTS + len(delim)))

    header_present = .false.
    if ( present(header) ) header_present = len(header) /= 0

    if ( header_present ) then
      do j = 1, ncols
        if ( size(header) > 1 ) then
          call write_cell(writer, trim(header(j)), j == ncols, .true.)
        else if ( rank(x) == 2 ) then
          call write_cell(writer, trim(header(1))//str(j), j == ncols, .true.)
        else if ( (nrows == 0) .and. (len_trim(header(1)) == 0) ) then
          call write_cell(writer, QQUOTE//QQUOTE, .true., .false.)       ! An empty last row would read as a blank line
        else
          call write_cell(writer, trim(header(1)), .true., .true.)
        end if
      end do
    end if

    ! A number needs quotes only with an unusual delimiter or imaginary unit
    check = number_needs_check(writer%special, locale, EMPTY_STR)

    col = 1; written = 0_i64

    do while ( written < total )
      n = int(min(total - written, int(MOST_CELLS, i64)))

      select rank(x)
        rank(1)
          do i = 1, n
            numbers(i) = x(int(written)+i)
          end do
        rank(2)
          row = int(written/ncols) + 1; j = col

          do i = 1, n
            numbers(i) = x(row,j)
            j = j + 1

            if ( j > ncols ) then
              j = 1; row = row + 1
            end if
          end do
      end select

      call format_numbers(numbers(:n*PARTS), locale, fmt, decimals, texts, lengths)

      do i = 1, n
        ends_row = (col == ncols)

        if ( lengths(i) > 0 ) then
          call write_cell(writer, texts(i)(:lengths(i)), ends_row, check)
        else
          call write_cell(writer, str(numbers(i), locale, fmt, decimals), ends_row, check)
        end if

        col = col + 1
        if ( ends_row ) col = 1
      end do

      written = written + n
    end do

    call close_writer(writer, stat, errmsg)
  end procedure to_text_r32

  module procedure to_text_i64
    integer, parameter :: PARTS = 1, MOST_CELLS = MOST_TEXTS/PARTS

    type(cell_writer)         :: writer
    character(len=TEXT_WIDTH) :: texts(MOST_TEXTS)
    integer                   :: lengths(MOST_TEXTS)
    integer(i64)              :: numbers(MOST_TEXTS)
    integer                   :: nrows, ncols, row, col, i, j, n
    integer(i64)              :: written, total
    logical                   :: check, ends_row, header_present

    select rank(x)
      rank(1); nrows = size(x); ncols = 1
      rank(2); nrows = size(x, dim=1); ncols = size(x, dim=2)
    end select

    total  = int(nrows, i64)*int(ncols, i64)
    errmsg = EMPTY_STR

    call open_writer(writer, file, delim, .false., &
                     (total + ncols)*(TEXT_WIDTH*PARTS + len(delim)))

    header_present = .false.
    if ( present(header) ) header_present = len(header) /= 0

    if ( header_present ) then
      do j = 1, ncols
        if ( size(header) > 1 ) then
          call write_cell(writer, trim(header(j)), j == ncols, .true.)
        else if ( rank(x) == 2 ) then
          call write_cell(writer, trim(header(1))//str(j), j == ncols, .true.)
        else if ( (nrows == 0) .and. (len_trim(header(1)) == 0) ) then
          call write_cell(writer, QQUOTE//QQUOTE, .true., .false.)       ! An empty last row would read as a blank line
        else
          call write_cell(writer, trim(header(1)), .true., .true.)
        end if
      end do
    end if

    ! A number needs quotes only with an unusual delimiter or imaginary unit
    check = number_needs_check(writer%special, LOCALES(1), EMPTY_STR)

    col = 1; written = 0_i64

    do while ( written < total )
      n = int(min(total - written, int(MOST_CELLS, i64)))

      select rank(x)
        rank(1)
          do i = 1, n
            numbers(i) = int(x(int(written)+i), kind=i64)
          end do
        rank(2)
          row = int(written/ncols) + 1; j = col

          do i = 1, n
            numbers(i) = int(x(row,j), kind=i64)
            j = j + 1

            if ( j > ncols ) then
              j = 1; row = row + 1
            end if
          end do
      end select

      call format_numbers(numbers(:n), int(bit_size(0_i64)), fmt, texts, lengths)

      do i = 1, n
        ends_row = (col == ncols)

        if ( lengths(i) > 0 ) then
          call write_cell(writer, texts(i)(:lengths(i)), ends_row, check)
        end if

        col = col + 1
        if ( ends_row ) col = 1
      end do

      written = written + n
    end do

    call close_writer(writer, stat, errmsg)
  end procedure to_text_i64

  module procedure to_text_i32
    integer, parameter :: PARTS = 1, MOST_CELLS = MOST_TEXTS/PARTS

    type(cell_writer)         :: writer
    character(len=TEXT_WIDTH) :: texts(MOST_TEXTS)
    integer                   :: lengths(MOST_TEXTS)
    integer(i64)              :: numbers(MOST_TEXTS)
    integer                   :: nrows, ncols, row, col, i, j, n
    integer(i64)              :: written, total
    logical                   :: check, ends_row, header_present

    select rank(x)
      rank(1); nrows = size(x); ncols = 1
      rank(2); nrows = size(x, dim=1); ncols = size(x, dim=2)
    end select

    total  = int(nrows, i64)*int(ncols, i64)
    errmsg = EMPTY_STR

    call open_writer(writer, file, delim, .false., &
                     (total + ncols)*(TEXT_WIDTH*PARTS + len(delim)))

    header_present = .false.
    if ( present(header) ) header_present = len(header) /= 0

    if ( header_present ) then
      do j = 1, ncols
        if ( size(header) > 1 ) then
          call write_cell(writer, trim(header(j)), j == ncols, .true.)
        else if ( rank(x) == 2 ) then
          call write_cell(writer, trim(header(1))//str(j), j == ncols, .true.)
        else if ( (nrows == 0) .and. (len_trim(header(1)) == 0) ) then
          call write_cell(writer, QQUOTE//QQUOTE, .true., .false.)       ! An empty last row would read as a blank line
        else
          call write_cell(writer, trim(header(1)), .true., .true.)
        end if
      end do
    end if

    ! A number needs quotes only with an unusual delimiter or imaginary unit
    check = number_needs_check(writer%special, LOCALES(1), EMPTY_STR)

    col = 1; written = 0_i64

    do while ( written < total )
      n = int(min(total - written, int(MOST_CELLS, i64)))

      select rank(x)
        rank(1)
          do i = 1, n
            numbers(i) = int(x(int(written)+i), kind=i64)
          end do
        rank(2)
          row = int(written/ncols) + 1; j = col

          do i = 1, n
            numbers(i) = int(x(row,j), kind=i64)
            j = j + 1

            if ( j > ncols ) then
              j = 1; row = row + 1
            end if
          end do
      end select

      call format_numbers(numbers(:n), int(bit_size(0_i32)), fmt, texts, lengths)

      do i = 1, n
        ends_row = (col == ncols)

        if ( lengths(i) > 0 ) then
          call write_cell(writer, texts(i)(:lengths(i)), ends_row, check)
        end if

        col = col + 1
        if ( ends_row ) col = 1
      end do

      written = written + n
    end do

    call close_writer(writer, stat, errmsg)
  end procedure to_text_i32

  module procedure to_text_i16
    integer, parameter :: PARTS = 1, MOST_CELLS = MOST_TEXTS/PARTS

    type(cell_writer)         :: writer
    character(len=TEXT_WIDTH) :: texts(MOST_TEXTS)
    integer                   :: lengths(MOST_TEXTS)
    integer(i64)              :: numbers(MOST_TEXTS)
    integer                   :: nrows, ncols, row, col, i, j, n
    integer(i64)              :: written, total
    logical                   :: check, ends_row, header_present

    select rank(x)
      rank(1); nrows = size(x); ncols = 1
      rank(2); nrows = size(x, dim=1); ncols = size(x, dim=2)
    end select

    total  = int(nrows, i64)*int(ncols, i64)
    errmsg = EMPTY_STR

    call open_writer(writer, file, delim, .false., &
                     (total + ncols)*(TEXT_WIDTH*PARTS + len(delim)))

    header_present = .false.
    if ( present(header) ) header_present = len(header) /= 0

    if ( header_present ) then
      do j = 1, ncols
        if ( size(header) > 1 ) then
          call write_cell(writer, trim(header(j)), j == ncols, .true.)
        else if ( rank(x) == 2 ) then
          call write_cell(writer, trim(header(1))//str(j), j == ncols, .true.)
        else if ( (nrows == 0) .and. (len_trim(header(1)) == 0) ) then
          call write_cell(writer, QQUOTE//QQUOTE, .true., .false.)       ! An empty last row would read as a blank line
        else
          call write_cell(writer, trim(header(1)), .true., .true.)
        end if
      end do
    end if

    ! A number needs quotes only with an unusual delimiter or imaginary unit
    check = number_needs_check(writer%special, LOCALES(1), EMPTY_STR)

    col = 1; written = 0_i64

    do while ( written < total )
      n = int(min(total - written, int(MOST_CELLS, i64)))

      select rank(x)
        rank(1)
          do i = 1, n
            numbers(i) = int(x(int(written)+i), kind=i64)
          end do
        rank(2)
          row = int(written/ncols) + 1; j = col

          do i = 1, n
            numbers(i) = int(x(row,j), kind=i64)
            j = j + 1

            if ( j > ncols ) then
              j = 1; row = row + 1
            end if
          end do
      end select

      call format_numbers(numbers(:n), int(bit_size(0_i16)), fmt, texts, lengths)

      do i = 1, n
        ends_row = (col == ncols)

        if ( lengths(i) > 0 ) then
          call write_cell(writer, texts(i)(:lengths(i)), ends_row, check)
        end if

        col = col + 1
        if ( ends_row ) col = 1
      end do

      written = written + n
    end do

    call close_writer(writer, stat, errmsg)
  end procedure to_text_i16

  module procedure to_text_i8
    integer, parameter :: PARTS = 1, MOST_CELLS = MOST_TEXTS/PARTS

    type(cell_writer)         :: writer
    character(len=TEXT_WIDTH) :: texts(MOST_TEXTS)
    integer                   :: lengths(MOST_TEXTS)
    integer(i64)              :: numbers(MOST_TEXTS)
    integer                   :: nrows, ncols, row, col, i, j, n
    integer(i64)              :: written, total
    logical                   :: check, ends_row, header_present

    select rank(x)
      rank(1); nrows = size(x); ncols = 1
      rank(2); nrows = size(x, dim=1); ncols = size(x, dim=2)
    end select

    total  = int(nrows, i64)*int(ncols, i64)
    errmsg = EMPTY_STR

    call open_writer(writer, file, delim, .false., &
                     (total + ncols)*(TEXT_WIDTH*PARTS + len(delim)))

    header_present = .false.
    if ( present(header) ) header_present = len(header) /= 0

    if ( header_present ) then
      do j = 1, ncols
        if ( size(header) > 1 ) then
          call write_cell(writer, trim(header(j)), j == ncols, .true.)
        else if ( rank(x) == 2 ) then
          call write_cell(writer, trim(header(1))//str(j), j == ncols, .true.)
        else if ( (nrows == 0) .and. (len_trim(header(1)) == 0) ) then
          call write_cell(writer, QQUOTE//QQUOTE, .true., .false.)       ! An empty last row would read as a blank line
        else
          call write_cell(writer, trim(header(1)), .true., .true.)
        end if
      end do
    end if

    ! A number needs quotes only with an unusual delimiter or imaginary unit
    check = number_needs_check(writer%special, LOCALES(1), EMPTY_STR)

    col = 1; written = 0_i64

    do while ( written < total )
      n = int(min(total - written, int(MOST_CELLS, i64)))

      select rank(x)
        rank(1)
          do i = 1, n
            numbers(i) = int(x(int(written)+i), kind=i64)
          end do
        rank(2)
          row = int(written/ncols) + 1; j = col

          do i = 1, n
            numbers(i) = int(x(row,j), kind=i64)
            j = j + 1

            if ( j > ncols ) then
              j = 1; row = row + 1
            end if
          end do
      end select

      call format_numbers(numbers(:n), int(bit_size(0_i8)), fmt, texts, lengths)

      do i = 1, n
        ends_row = (col == ncols)

        if ( lengths(i) > 0 ) then
          call write_cell(writer, texts(i)(:lengths(i)), ends_row, check)
        end if

        col = col + 1
        if ( ends_row ) col = 1
      end do

      written = written + n
    end do

    call close_writer(writer, stat, errmsg)
  end procedure to_text_i8

  ! Reading Procedures ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#ifdef IOFL_HAS_R128
  module procedure from_text_c128
    type(String)     :: text_file, cell
    type(cell_table) :: cells
    integer          :: skip, nrows, ncols, col, bad(2)

    call find_cells(text_file, file, len(im) == 0, delim, cells, stat, errmsg)
    if ( stat /= 0 ) return

    skip = 0
    if ( header ) skip = 1

    nrows = cells%nrows - skip; ncols = cells%ncols

    if ( nrows == 0 ) then
      stat   = ARG_ERR
      errmsg = 'Error reading file "'//file//'". File read with one line, but header was specified as present.'
      return
    end if

    if ( present(column_names) ) then
      allocate( column_names(ncols) )

      do col = 1, ncols
        call get_cell(text_file%buf(:text_file%n), cells, 1, col, column_names(col))
      end do
    end if

    select rank(into)
      rank(1)
        if ( ncols > 1 ) then
          stat   = ARG_ERR
          errmsg = 'Error reading file "'//file//'". Data has more than one column but actual argument is a '//&
                   "one-dimensional array. Try reading into a two-dimensional array instead."
          return
        end if

        allocate( into(nrows), stat=stat, errmsg=errmsg )

        if ( stat == 0 ) then
          call read_numbers_c128(text_file%buf(:text_file%n), cells, skip, nrows, 1, locale, fmt, im, into, bad)
        end if
      rank(2)
        allocate( into(nrows,ncols), stat=stat, errmsg=errmsg )

        if ( stat == 0 ) then
          call read_numbers_c128(text_file%buf(:text_file%n), cells, skip, nrows, ncols, locale, fmt, im, into, bad)
        end if
    end select

    if ( stat /= 0 ) then
      stat = ALLOC_ERR; return
    end if

    if ( bad(1) > 0 ) then
      call get_cell(text_file%buf(:text_file%n), cells, bad(1), bad(2), cell)
      stat   = READ_ERR
      errmsg = 'Error reading file "'//file//'". Invalid number "'//cell%buf(:cell%n)//'" at row '// &
               str(bad(1))//", column "//str(bad(2))//"."
    end if
  end procedure from_text_c128
#endif

  module procedure from_text_c64
    type(String)     :: text_file, cell
    type(cell_table) :: cells
    integer          :: skip, nrows, ncols, col, bad(2)

    call find_cells(text_file, file, len(im) == 0, delim, cells, stat, errmsg)
    if ( stat /= 0 ) return

    skip = 0
    if ( header ) skip = 1

    nrows = cells%nrows - skip; ncols = cells%ncols

    if ( nrows == 0 ) then
      stat   = ARG_ERR
      errmsg = 'Error reading file "'//file//'". File read with one line, but header was specified as present.'
      return
    end if

    if ( present(column_names) ) then
      allocate( column_names(ncols) )

      do col = 1, ncols
        call get_cell(text_file%buf(:text_file%n), cells, 1, col, column_names(col))
      end do
    end if

    select rank(into)
      rank(1)
        if ( ncols > 1 ) then
          stat   = ARG_ERR
          errmsg = 'Error reading file "'//file//'". Data has more than one column but actual argument is a '//&
                   "one-dimensional array. Try reading into a two-dimensional array instead."
          return
        end if

        allocate( into(nrows), stat=stat, errmsg=errmsg )

        if ( stat == 0 ) then
          call read_numbers_c64(text_file%buf(:text_file%n), cells, skip, nrows, 1, locale, fmt, im, into, bad)
        end if
      rank(2)
        allocate( into(nrows,ncols), stat=stat, errmsg=errmsg )

        if ( stat == 0 ) then
          call read_numbers_c64(text_file%buf(:text_file%n), cells, skip, nrows, ncols, locale, fmt, im, into, bad)
        end if
    end select

    if ( stat /= 0 ) then
      stat = ALLOC_ERR; return
    end if

    if ( bad(1) > 0 ) then
      call get_cell(text_file%buf(:text_file%n), cells, bad(1), bad(2), cell)
      stat   = READ_ERR
      errmsg = 'Error reading file "'//file//'". Invalid number "'//cell%buf(:cell%n)//'" at row '// &
               str(bad(1))//", column "//str(bad(2))//"."
    end if
  end procedure from_text_c64

  module procedure from_text_c32
    type(String)     :: text_file, cell
    type(cell_table) :: cells
    integer          :: skip, nrows, ncols, col, bad(2)

    call find_cells(text_file, file, len(im) == 0, delim, cells, stat, errmsg)
    if ( stat /= 0 ) return

    skip = 0
    if ( header ) skip = 1

    nrows = cells%nrows - skip; ncols = cells%ncols

    if ( nrows == 0 ) then
      stat   = ARG_ERR
      errmsg = 'Error reading file "'//file//'". File read with one line, but header was specified as present.'
      return
    end if

    if ( present(column_names) ) then
      allocate( column_names(ncols) )

      do col = 1, ncols
        call get_cell(text_file%buf(:text_file%n), cells, 1, col, column_names(col))
      end do
    end if

    select rank(into)
      rank(1)
        if ( ncols > 1 ) then
          stat   = ARG_ERR
          errmsg = 'Error reading file "'//file//'". Data has more than one column but actual argument is a '//&
                   "one-dimensional array. Try reading into a two-dimensional array instead."
          return
        end if

        allocate( into(nrows), stat=stat, errmsg=errmsg )

        if ( stat == 0 ) then
          call read_numbers_c32(text_file%buf(:text_file%n), cells, skip, nrows, 1, locale, fmt, im, into, bad)
        end if
      rank(2)
        allocate( into(nrows,ncols), stat=stat, errmsg=errmsg )

        if ( stat == 0 ) then
          call read_numbers_c32(text_file%buf(:text_file%n), cells, skip, nrows, ncols, locale, fmt, im, into, bad)
        end if
    end select

    if ( stat /= 0 ) then
      stat = ALLOC_ERR; return
    end if

    if ( bad(1) > 0 ) then
      call get_cell(text_file%buf(:text_file%n), cells, bad(1), bad(2), cell)
      stat   = READ_ERR
      errmsg = 'Error reading file "'//file//'". Invalid number "'//cell%buf(:cell%n)//'" at row '// &
               str(bad(1))//", column "//str(bad(2))//"."
    end if
  end procedure from_text_c32

#ifdef IOFL_HAS_R128
  module procedure from_text_r128
    type(String)     :: text_file, cell
    type(cell_table) :: cells
    integer          :: skip, nrows, ncols, col, bad(2)

    call find_cells(text_file, file, .false., delim, cells, stat, errmsg)
    if ( stat /= 0 ) return

    skip = 0
    if ( header ) skip = 1

    nrows = cells%nrows - skip; ncols = cells%ncols

    if ( nrows == 0 ) then
      stat   = ARG_ERR
      errmsg = 'Error reading file "'//file//'". File read with one line, but header was specified as present.'
      return
    end if

    if ( present(column_names) ) then
      allocate( column_names(ncols) )

      do col = 1, ncols
        call get_cell(text_file%buf(:text_file%n), cells, 1, col, column_names(col))
      end do
    end if

    select rank(into)
      rank(1)
        if ( ncols > 1 ) then
          stat   = ARG_ERR
          errmsg = 'Error reading file "'//file//'". Data has more than one column but actual argument is a '//&
                   "one-dimensional array. Try reading into a two-dimensional array instead."
          return
        end if

        allocate( into(nrows), stat=stat, errmsg=errmsg )

        if ( stat == 0 ) then
          call read_numbers_r128(text_file%buf(:text_file%n), cells, skip, nrows, 1, locale, fmt, into, bad)
        end if
      rank(2)
        allocate( into(nrows,ncols), stat=stat, errmsg=errmsg )

        if ( stat == 0 ) then
          call read_numbers_r128(text_file%buf(:text_file%n), cells, skip, nrows, ncols, locale, fmt, into, bad)
        end if
    end select

    if ( stat /= 0 ) then
      stat = ALLOC_ERR; return
    end if

    if ( bad(1) > 0 ) then
      call get_cell(text_file%buf(:text_file%n), cells, bad(1), bad(2), cell)
      stat   = READ_ERR
      errmsg = 'Error reading file "'//file//'". Invalid number "'//cell%buf(:cell%n)//'" at row '// &
               str(bad(1))//", column "//str(bad(2))//"."
    end if
  end procedure from_text_r128
#endif

  module procedure from_text_r64
    type(String)     :: text_file, cell
    type(cell_table) :: cells
    integer          :: skip, nrows, ncols, col, bad(2)

    call find_cells(text_file, file, .false., delim, cells, stat, errmsg)
    if ( stat /= 0 ) return

    skip = 0
    if ( header ) skip = 1

    nrows = cells%nrows - skip; ncols = cells%ncols

    if ( nrows == 0 ) then
      stat   = ARG_ERR
      errmsg = 'Error reading file "'//file//'". File read with one line, but header was specified as present.'
      return
    end if

    if ( present(column_names) ) then
      allocate( column_names(ncols) )

      do col = 1, ncols
        call get_cell(text_file%buf(:text_file%n), cells, 1, col, column_names(col))
      end do
    end if

    select rank(into)
      rank(1)
        if ( ncols > 1 ) then
          stat   = ARG_ERR
          errmsg = 'Error reading file "'//file//'". Data has more than one column but actual argument is a '//&
                   "one-dimensional array. Try reading into a two-dimensional array instead."
          return
        end if

        allocate( into(nrows), stat=stat, errmsg=errmsg )

        if ( stat == 0 ) then
          call read_numbers_r64(text_file%buf(:text_file%n), cells, skip, nrows, 1, locale, fmt, into, bad)
        end if
      rank(2)
        allocate( into(nrows,ncols), stat=stat, errmsg=errmsg )

        if ( stat == 0 ) then
          call read_numbers_r64(text_file%buf(:text_file%n), cells, skip, nrows, ncols, locale, fmt, into, bad)
        end if
    end select

    if ( stat /= 0 ) then
      stat = ALLOC_ERR; return
    end if

    if ( bad(1) > 0 ) then
      call get_cell(text_file%buf(:text_file%n), cells, bad(1), bad(2), cell)
      stat   = READ_ERR
      errmsg = 'Error reading file "'//file//'". Invalid number "'//cell%buf(:cell%n)//'" at row '// &
               str(bad(1))//", column "//str(bad(2))//"."
    end if
  end procedure from_text_r64

  module procedure from_text_r32
    type(String)     :: text_file, cell
    type(cell_table) :: cells
    integer          :: skip, nrows, ncols, col, bad(2)

    call find_cells(text_file, file, .false., delim, cells, stat, errmsg)
    if ( stat /= 0 ) return

    skip = 0
    if ( header ) skip = 1

    nrows = cells%nrows - skip; ncols = cells%ncols

    if ( nrows == 0 ) then
      stat   = ARG_ERR
      errmsg = 'Error reading file "'//file//'". File read with one line, but header was specified as present.'
      return
    end if

    if ( present(column_names) ) then
      allocate( column_names(ncols) )

      do col = 1, ncols
        call get_cell(text_file%buf(:text_file%n), cells, 1, col, column_names(col))
      end do
    end if

    select rank(into)
      rank(1)
        if ( ncols > 1 ) then
          stat   = ARG_ERR
          errmsg = 'Error reading file "'//file//'". Data has more than one column but actual argument is a '//&
                   "one-dimensional array. Try reading into a two-dimensional array instead."
          return
        end if

        allocate( into(nrows), stat=stat, errmsg=errmsg )

        if ( stat == 0 ) then
          call read_numbers_r32(text_file%buf(:text_file%n), cells, skip, nrows, 1, locale, fmt, into, bad)
        end if
      rank(2)
        allocate( into(nrows,ncols), stat=stat, errmsg=errmsg )

        if ( stat == 0 ) then
          call read_numbers_r32(text_file%buf(:text_file%n), cells, skip, nrows, ncols, locale, fmt, into, bad)
        end if
    end select

    if ( stat /= 0 ) then
      stat = ALLOC_ERR; return
    end if

    if ( bad(1) > 0 ) then
      call get_cell(text_file%buf(:text_file%n), cells, bad(1), bad(2), cell)
      stat   = READ_ERR
      errmsg = 'Error reading file "'//file//'". Invalid number "'//cell%buf(:cell%n)//'" at row '// &
               str(bad(1))//", column "//str(bad(2))//"."
    end if
  end procedure from_text_r32

  module procedure from_text_i64
    type(String)     :: text_file, cell
    type(cell_table) :: cells
    integer          :: skip, nrows, ncols, col, bad(2)

    call find_cells(text_file, file, .false., delim, cells, stat, errmsg)
    if ( stat /= 0 ) return

    skip = 0
    if ( header ) skip = 1

    nrows = cells%nrows - skip; ncols = cells%ncols

    if ( nrows == 0 ) then
      stat   = ARG_ERR
      errmsg = 'Error reading file "'//file//'". File read with one line, but header was specified as present.'
      return
    end if

    if ( present(column_names) ) then
      allocate( column_names(ncols) )

      do col = 1, ncols
        call get_cell(text_file%buf(:text_file%n), cells, 1, col, column_names(col))
      end do
    end if

    select rank(into)
      rank(1)
        if ( ncols > 1 ) then
          stat   = ARG_ERR
          errmsg = 'Error reading file "'//file//'". Data has more than one column but actual argument is a '//&
                   "one-dimensional array. Try reading into a two-dimensional array instead."
          return
        end if

        allocate( into(nrows), stat=stat, errmsg=errmsg )

        if ( stat == 0 ) then
          call read_numbers_i64(text_file%buf(:text_file%n), cells, skip, nrows, 1, fmt, into, bad)
        end if
      rank(2)
        allocate( into(nrows,ncols), stat=stat, errmsg=errmsg )

        if ( stat == 0 ) then
          call read_numbers_i64(text_file%buf(:text_file%n), cells, skip, nrows, ncols, fmt, into, bad)
        end if
    end select

    if ( stat /= 0 ) then
      stat = ALLOC_ERR; return
    end if

    if ( bad(1) > 0 ) then
      call get_cell(text_file%buf(:text_file%n), cells, bad(1), bad(2), cell)
      stat   = READ_ERR
      errmsg = 'Error reading file "'//file//'". Invalid number "'//cell%buf(:cell%n)//'" at row '// &
               str(bad(1))//", column "//str(bad(2))//"."
    end if
  end procedure from_text_i64

  module procedure from_text_i32
    type(String)     :: text_file, cell
    type(cell_table) :: cells
    integer          :: skip, nrows, ncols, col, bad(2)

    call find_cells(text_file, file, .false., delim, cells, stat, errmsg)
    if ( stat /= 0 ) return

    skip = 0
    if ( header ) skip = 1

    nrows = cells%nrows - skip; ncols = cells%ncols

    if ( nrows == 0 ) then
      stat   = ARG_ERR
      errmsg = 'Error reading file "'//file//'". File read with one line, but header was specified as present.'
      return
    end if

    if ( present(column_names) ) then
      allocate( column_names(ncols) )

      do col = 1, ncols
        call get_cell(text_file%buf(:text_file%n), cells, 1, col, column_names(col))
      end do
    end if

    select rank(into)
      rank(1)
        if ( ncols > 1 ) then
          stat   = ARG_ERR
          errmsg = 'Error reading file "'//file//'". Data has more than one column but actual argument is a '//&
                   "one-dimensional array. Try reading into a two-dimensional array instead."
          return
        end if

        allocate( into(nrows), stat=stat, errmsg=errmsg )

        if ( stat == 0 ) then
          call read_numbers_i32(text_file%buf(:text_file%n), cells, skip, nrows, 1, fmt, into, bad)
        end if
      rank(2)
        allocate( into(nrows,ncols), stat=stat, errmsg=errmsg )

        if ( stat == 0 ) then
          call read_numbers_i32(text_file%buf(:text_file%n), cells, skip, nrows, ncols, fmt, into, bad)
        end if
    end select

    if ( stat /= 0 ) then
      stat = ALLOC_ERR; return
    end if

    if ( bad(1) > 0 ) then
      call get_cell(text_file%buf(:text_file%n), cells, bad(1), bad(2), cell)
      stat   = READ_ERR
      errmsg = 'Error reading file "'//file//'". Invalid number "'//cell%buf(:cell%n)//'" at row '// &
               str(bad(1))//", column "//str(bad(2))//"."
    end if
  end procedure from_text_i32

  module procedure from_text_i16
    type(String)     :: text_file, cell
    type(cell_table) :: cells
    integer          :: skip, nrows, ncols, col, bad(2)

    call find_cells(text_file, file, .false., delim, cells, stat, errmsg)
    if ( stat /= 0 ) return

    skip = 0
    if ( header ) skip = 1

    nrows = cells%nrows - skip; ncols = cells%ncols

    if ( nrows == 0 ) then
      stat   = ARG_ERR
      errmsg = 'Error reading file "'//file//'". File read with one line, but header was specified as present.'
      return
    end if

    if ( present(column_names) ) then
      allocate( column_names(ncols) )

      do col = 1, ncols
        call get_cell(text_file%buf(:text_file%n), cells, 1, col, column_names(col))
      end do
    end if

    select rank(into)
      rank(1)
        if ( ncols > 1 ) then
          stat   = ARG_ERR
          errmsg = 'Error reading file "'//file//'". Data has more than one column but actual argument is a '//&
                   "one-dimensional array. Try reading into a two-dimensional array instead."
          return
        end if

        allocate( into(nrows), stat=stat, errmsg=errmsg )

        if ( stat == 0 ) then
          call read_numbers_i16(text_file%buf(:text_file%n), cells, skip, nrows, 1, fmt, into, bad)
        end if
      rank(2)
        allocate( into(nrows,ncols), stat=stat, errmsg=errmsg )

        if ( stat == 0 ) then
          call read_numbers_i16(text_file%buf(:text_file%n), cells, skip, nrows, ncols, fmt, into, bad)
        end if
    end select

    if ( stat /= 0 ) then
      stat = ALLOC_ERR; return
    end if

    if ( bad(1) > 0 ) then
      call get_cell(text_file%buf(:text_file%n), cells, bad(1), bad(2), cell)
      stat   = READ_ERR
      errmsg = 'Error reading file "'//file//'". Invalid number "'//cell%buf(:cell%n)//'" at row '// &
               str(bad(1))//", column "//str(bad(2))//"."
    end if
  end procedure from_text_i16

  module procedure from_text_i8
    type(String)     :: text_file, cell
    type(cell_table) :: cells
    integer          :: skip, nrows, ncols, col, bad(2)

    call find_cells(text_file, file, .false., delim, cells, stat, errmsg)
    if ( stat /= 0 ) return

    skip = 0
    if ( header ) skip = 1

    nrows = cells%nrows - skip; ncols = cells%ncols

    if ( nrows == 0 ) then
      stat   = ARG_ERR
      errmsg = 'Error reading file "'//file//'". File read with one line, but header was specified as present.'
      return
    end if

    if ( present(column_names) ) then
      allocate( column_names(ncols) )

      do col = 1, ncols
        call get_cell(text_file%buf(:text_file%n), cells, 1, col, column_names(col))
      end do
    end if

    select rank(into)
      rank(1)
        if ( ncols > 1 ) then
          stat   = ARG_ERR
          errmsg = 'Error reading file "'//file//'". Data has more than one column but actual argument is a '//&
                   "one-dimensional array. Try reading into a two-dimensional array instead."
          return
        end if

        allocate( into(nrows), stat=stat, errmsg=errmsg )

        if ( stat == 0 ) then
          call read_numbers_i8(text_file%buf(:text_file%n), cells, skip, nrows, 1, fmt, into, bad)
        end if
      rank(2)
        allocate( into(nrows,ncols), stat=stat, errmsg=errmsg )

        if ( stat == 0 ) then
          call read_numbers_i8(text_file%buf(:text_file%n), cells, skip, nrows, ncols, fmt, into, bad)
        end if
    end select

    if ( stat /= 0 ) then
      stat = ALLOC_ERR; return
    end if

    if ( bad(1) > 0 ) then
      call get_cell(text_file%buf(:text_file%n), cells, bad(1), bad(2), cell)
      stat   = READ_ERR
      errmsg = 'Error reading file "'//file//'". Invalid number "'//cell%buf(:cell%n)//'" at row '// &
               str(bad(1))//", column "//str(bad(2))//"."
    end if
  end procedure from_text_i8


  pure function number_needs_check(special, locale, im) result(needed)
    !-------------------------------------------------------------------------------------------------------------------
    !! Finds whether the text of a number can have a `special` character in it.
    !-------------------------------------------------------------------------------------------------------------------
    logical,          intent(in) :: special(0:255)
    character(len=*), intent(in) :: locale, im
    logical                      :: needed

    character(len=*), parameter :: IN_NUMBERS = "0123456789+-abcdefxNInf"

    integer :: i

    needed = special(iachar(merge(COMMA, POINT, locale == "EU")))

    do i = 1, len(IN_NUMBERS)
      needed = needed .or. special(iachar(IN_NUMBERS(i:i)))
    end do

    do i = 1, len(im)
      needed = needed .or. special(iand(ichar(im(i:i)), 255))
    end do
  end function number_needs_check
end submodule io_text
