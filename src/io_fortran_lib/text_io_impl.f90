! Generated from fypp/io_fortran_lib/text_io_impl.fypp by fypp/generate.sh. Edit that file, not this one.
#include "iofl_config.inc"
submodule (io_fortran_lib) io_text
  !---------------------------------------------------------------------------------------------------------------------
  !! This submodule provides module procedure implementations for the **public interface** `echo` and the **private
  !! interfaces** `to_text` and `from_text`.
  !---------------------------------------------------------------------------------------------------------------------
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
    type(String)                      :: text_file
    type(String), allocatable, target :: cells(:,:)
    type(String), pointer             :: numerical_data(:,:)

    integer :: nrows, ncols, j
    logical :: header_present

    j=0; header_present=.false.

    select rank(x)
      rank(1); nrows = size(x); ncols = 1
      rank(2); nrows = size(x, dim=1); ncols = size(x, dim=2)
    end select

    if ( present(header) ) header_present = len(header) /= 0
    if ( header_present ) nrows = nrows + 1

    allocate( cells(nrows,ncols), stat=stat, errmsg=errmsg )

    if ( stat /= 0 ) then
      stat = ALLOC_ERR; return
    end if

    if ( header_present ) then
      select rank(x)
        rank(1)
          cells(1,1)%buf = trim(header(1)); cells(1,1)%n = len(cells(1,1)%buf, kind=i64)
        rank(2)
          if ( size(header) == 1 ) then
            do j = 1, ncols
              cells(1,j)%buf = trim(header(1))//str(j); cells(1,j)%n = len(cells(1,j)%buf, kind=i64)
            end do
          else
            do j = 1, ncols
              cells(1,j)%buf = trim(header(j)); cells(1,j)%n = len(cells(1,j)%buf, kind=i64)
            end do
          end if
      end select
    end if

    numerical_data => cells
    if ( header_present ) numerical_data => cells(2:,:)

    select rank(x)
      rank(1)
        call cast_column(x, numerical_data(:,1), locale, fmt, decimals, im)
      rank(2)
        do j = 1, ncols
          call cast_column(x(:,j), numerical_data(:,j), locale, fmt, decimals, im)
        end do
    end select

    call write_cells(text_file, .true., cells, file, NL, delim, .false., stat, errmsg, "text")
  end procedure to_text_c128
#endif

  module procedure to_text_c64
    type(String)                      :: text_file
    type(String), allocatable, target :: cells(:,:)
    type(String), pointer             :: numerical_data(:,:)

    integer :: nrows, ncols, j
    logical :: header_present

    j=0; header_present=.false.

    select rank(x)
      rank(1); nrows = size(x); ncols = 1
      rank(2); nrows = size(x, dim=1); ncols = size(x, dim=2)
    end select

    if ( present(header) ) header_present = len(header) /= 0
    if ( header_present ) nrows = nrows + 1

    allocate( cells(nrows,ncols), stat=stat, errmsg=errmsg )

    if ( stat /= 0 ) then
      stat = ALLOC_ERR; return
    end if

    if ( header_present ) then
      select rank(x)
        rank(1)
          cells(1,1)%buf = trim(header(1)); cells(1,1)%n = len(cells(1,1)%buf, kind=i64)
        rank(2)
          if ( size(header) == 1 ) then
            do j = 1, ncols
              cells(1,j)%buf = trim(header(1))//str(j); cells(1,j)%n = len(cells(1,j)%buf, kind=i64)
            end do
          else
            do j = 1, ncols
              cells(1,j)%buf = trim(header(j)); cells(1,j)%n = len(cells(1,j)%buf, kind=i64)
            end do
          end if
      end select
    end if

    numerical_data => cells
    if ( header_present ) numerical_data => cells(2:,:)

    select rank(x)
      rank(1)
        call cast_column(x, numerical_data(:,1), locale, fmt, decimals, im)
      rank(2)
        do j = 1, ncols
          call cast_column(x(:,j), numerical_data(:,j), locale, fmt, decimals, im)
        end do
    end select

    call write_cells(text_file, .true., cells, file, NL, delim, .false., stat, errmsg, "text")
  end procedure to_text_c64

  module procedure to_text_c32
    type(String)                      :: text_file
    type(String), allocatable, target :: cells(:,:)
    type(String), pointer             :: numerical_data(:,:)

    integer :: nrows, ncols, j
    logical :: header_present

    j=0; header_present=.false.

    select rank(x)
      rank(1); nrows = size(x); ncols = 1
      rank(2); nrows = size(x, dim=1); ncols = size(x, dim=2)
    end select

    if ( present(header) ) header_present = len(header) /= 0
    if ( header_present ) nrows = nrows + 1

    allocate( cells(nrows,ncols), stat=stat, errmsg=errmsg )

    if ( stat /= 0 ) then
      stat = ALLOC_ERR; return
    end if

    if ( header_present ) then
      select rank(x)
        rank(1)
          cells(1,1)%buf = trim(header(1)); cells(1,1)%n = len(cells(1,1)%buf, kind=i64)
        rank(2)
          if ( size(header) == 1 ) then
            do j = 1, ncols
              cells(1,j)%buf = trim(header(1))//str(j); cells(1,j)%n = len(cells(1,j)%buf, kind=i64)
            end do
          else
            do j = 1, ncols
              cells(1,j)%buf = trim(header(j)); cells(1,j)%n = len(cells(1,j)%buf, kind=i64)
            end do
          end if
      end select
    end if

    numerical_data => cells
    if ( header_present ) numerical_data => cells(2:,:)

    select rank(x)
      rank(1)
        call cast_column(x, numerical_data(:,1), locale, fmt, decimals, im)
      rank(2)
        do j = 1, ncols
          call cast_column(x(:,j), numerical_data(:,j), locale, fmt, decimals, im)
        end do
    end select

    call write_cells(text_file, .true., cells, file, NL, delim, .false., stat, errmsg, "text")
  end procedure to_text_c32


#ifdef IOFL_HAS_R128
  module procedure to_text_r128
    type(String)                      :: text_file
    type(String), allocatable, target :: cells(:,:)
    type(String), pointer             :: numerical_data(:,:)

    integer :: nrows, ncols, j
    logical :: header_present

    j=0; header_present=.false.

    select rank(x)
      rank(1); nrows = size(x); ncols = 1
      rank(2); nrows = size(x, dim=1); ncols = size(x, dim=2)
    end select

    if ( present(header) ) header_present = len(header) /= 0
    if ( header_present ) nrows = nrows + 1

    allocate( cells(nrows,ncols), stat=stat, errmsg=errmsg )

    if ( stat /= 0 ) then
      stat = ALLOC_ERR; return
    end if

    if ( header_present ) then
      select rank(x)
        rank(1)
          cells(1,1)%buf = trim(header(1)); cells(1,1)%n = len(cells(1,1)%buf, kind=i64)
        rank(2)
          if ( size(header) == 1 ) then
            do j = 1, ncols
              cells(1,j)%buf = trim(header(1))//str(j); cells(1,j)%n = len(cells(1,j)%buf, kind=i64)
            end do
          else
            do j = 1, ncols
              cells(1,j)%buf = trim(header(j)); cells(1,j)%n = len(cells(1,j)%buf, kind=i64)
            end do
          end if
      end select
    end if

    numerical_data => cells
    if ( header_present ) numerical_data => cells(2:,:)

    select rank(x)
      rank(1)
        call cast_column(x, numerical_data(:,1), locale, fmt, decimals)
      rank(2)
        do j = 1, ncols
          call cast_column(x(:,j), numerical_data(:,j), locale, fmt, decimals)
        end do
    end select

    call text_file%write_file(cells, file, NL, delim, .false., stat, errmsg, "text")
  end procedure to_text_r128
#endif

  module procedure to_text_r64
    type(String)                      :: text_file
    type(String), allocatable, target :: cells(:,:)
    type(String), pointer             :: numerical_data(:,:)

    integer :: nrows, ncols, j
    logical :: header_present

    j=0; header_present=.false.

    select rank(x)
      rank(1); nrows = size(x); ncols = 1
      rank(2); nrows = size(x, dim=1); ncols = size(x, dim=2)
    end select

    if ( present(header) ) header_present = len(header) /= 0
    if ( header_present ) nrows = nrows + 1

    allocate( cells(nrows,ncols), stat=stat, errmsg=errmsg )

    if ( stat /= 0 ) then
      stat = ALLOC_ERR; return
    end if

    if ( header_present ) then
      select rank(x)
        rank(1)
          cells(1,1)%buf = trim(header(1)); cells(1,1)%n = len(cells(1,1)%buf, kind=i64)
        rank(2)
          if ( size(header) == 1 ) then
            do j = 1, ncols
              cells(1,j)%buf = trim(header(1))//str(j); cells(1,j)%n = len(cells(1,j)%buf, kind=i64)
            end do
          else
            do j = 1, ncols
              cells(1,j)%buf = trim(header(j)); cells(1,j)%n = len(cells(1,j)%buf, kind=i64)
            end do
          end if
      end select
    end if

    numerical_data => cells
    if ( header_present ) numerical_data => cells(2:,:)

    select rank(x)
      rank(1)
        call cast_column(x, numerical_data(:,1), locale, fmt, decimals)
      rank(2)
        do j = 1, ncols
          call cast_column(x(:,j), numerical_data(:,j), locale, fmt, decimals)
        end do
    end select

    call text_file%write_file(cells, file, NL, delim, .false., stat, errmsg, "text")
  end procedure to_text_r64

  module procedure to_text_r32
    type(String)                      :: text_file
    type(String), allocatable, target :: cells(:,:)
    type(String), pointer             :: numerical_data(:,:)

    integer :: nrows, ncols, j
    logical :: header_present

    j=0; header_present=.false.

    select rank(x)
      rank(1); nrows = size(x); ncols = 1
      rank(2); nrows = size(x, dim=1); ncols = size(x, dim=2)
    end select

    if ( present(header) ) header_present = len(header) /= 0
    if ( header_present ) nrows = nrows + 1

    allocate( cells(nrows,ncols), stat=stat, errmsg=errmsg )

    if ( stat /= 0 ) then
      stat = ALLOC_ERR; return
    end if

    if ( header_present ) then
      select rank(x)
        rank(1)
          cells(1,1)%buf = trim(header(1)); cells(1,1)%n = len(cells(1,1)%buf, kind=i64)
        rank(2)
          if ( size(header) == 1 ) then
            do j = 1, ncols
              cells(1,j)%buf = trim(header(1))//str(j); cells(1,j)%n = len(cells(1,j)%buf, kind=i64)
            end do
          else
            do j = 1, ncols
              cells(1,j)%buf = trim(header(j)); cells(1,j)%n = len(cells(1,j)%buf, kind=i64)
            end do
          end if
      end select
    end if

    numerical_data => cells
    if ( header_present ) numerical_data => cells(2:,:)

    select rank(x)
      rank(1)
        call cast_column(x, numerical_data(:,1), locale, fmt, decimals)
      rank(2)
        do j = 1, ncols
          call cast_column(x(:,j), numerical_data(:,j), locale, fmt, decimals)
        end do
    end select

    call text_file%write_file(cells, file, NL, delim, .false., stat, errmsg, "text")
  end procedure to_text_r32


  module procedure to_text_i64
    type(String)                      :: text_file
    type(String), allocatable, target :: cells(:,:)
    type(String), pointer             :: numerical_data(:,:)

    integer :: nrows, ncols, j
    logical :: header_present

    j=0; header_present=.false.

    select rank(x)
      rank(1); nrows = size(x); ncols = 1
      rank(2); nrows = size(x, dim=1); ncols = size(x, dim=2)
    end select

    if ( present(header) ) header_present = len(header) /= 0
    if ( header_present ) nrows = nrows + 1

    allocate( cells(nrows,ncols), stat=stat, errmsg=errmsg )

    if ( stat /= 0 ) then
      stat = ALLOC_ERR; return
    end if

    if ( header_present ) then
      select rank(x)
        rank(1)
          cells(1,1)%buf = trim(header(1)); cells(1,1)%n = len(cells(1,1)%buf, kind=i64)
        rank(2)
          if ( size(header) == 1 ) then
            do j = 1, ncols
              cells(1,j)%buf = trim(header(1))//str(j); cells(1,j)%n = len(cells(1,j)%buf, kind=i64)
            end do
          else
            do j = 1, ncols
              cells(1,j)%buf = trim(header(j)); cells(1,j)%n = len(cells(1,j)%buf, kind=i64)
            end do
          end if
      end select
    end if

    numerical_data => cells
    if ( header_present ) numerical_data => cells(2:,:)

    select rank(x)
      rank(1); call cast(x, numerical_data(:,1), fmt)
      rank(2); call cast(x, numerical_data, fmt)
    end select

    call text_file%write_file(cells, file, NL, delim, .false., stat, errmsg, "text")
  end procedure to_text_i64

  module procedure to_text_i32
    type(String)                      :: text_file
    type(String), allocatable, target :: cells(:,:)
    type(String), pointer             :: numerical_data(:,:)

    integer :: nrows, ncols, j
    logical :: header_present

    j=0; header_present=.false.

    select rank(x)
      rank(1); nrows = size(x); ncols = 1
      rank(2); nrows = size(x, dim=1); ncols = size(x, dim=2)
    end select

    if ( present(header) ) header_present = len(header) /= 0
    if ( header_present ) nrows = nrows + 1

    allocate( cells(nrows,ncols), stat=stat, errmsg=errmsg )

    if ( stat /= 0 ) then
      stat = ALLOC_ERR; return
    end if

    if ( header_present ) then
      select rank(x)
        rank(1)
          cells(1,1)%buf = trim(header(1)); cells(1,1)%n = len(cells(1,1)%buf, kind=i64)
        rank(2)
          if ( size(header) == 1 ) then
            do j = 1, ncols
              cells(1,j)%buf = trim(header(1))//str(j); cells(1,j)%n = len(cells(1,j)%buf, kind=i64)
            end do
          else
            do j = 1, ncols
              cells(1,j)%buf = trim(header(j)); cells(1,j)%n = len(cells(1,j)%buf, kind=i64)
            end do
          end if
      end select
    end if

    numerical_data => cells
    if ( header_present ) numerical_data => cells(2:,:)

    select rank(x)
      rank(1); call cast(x, numerical_data(:,1), fmt)
      rank(2); call cast(x, numerical_data, fmt)
    end select

    call text_file%write_file(cells, file, NL, delim, .false., stat, errmsg, "text")
  end procedure to_text_i32

  module procedure to_text_i16
    type(String)                      :: text_file
    type(String), allocatable, target :: cells(:,:)
    type(String), pointer             :: numerical_data(:,:)

    integer :: nrows, ncols, j
    logical :: header_present

    j=0; header_present=.false.

    select rank(x)
      rank(1); nrows = size(x); ncols = 1
      rank(2); nrows = size(x, dim=1); ncols = size(x, dim=2)
    end select

    if ( present(header) ) header_present = len(header) /= 0
    if ( header_present ) nrows = nrows + 1

    allocate( cells(nrows,ncols), stat=stat, errmsg=errmsg )

    if ( stat /= 0 ) then
      stat = ALLOC_ERR; return
    end if

    if ( header_present ) then
      select rank(x)
        rank(1)
          cells(1,1)%buf = trim(header(1)); cells(1,1)%n = len(cells(1,1)%buf, kind=i64)
        rank(2)
          if ( size(header) == 1 ) then
            do j = 1, ncols
              cells(1,j)%buf = trim(header(1))//str(j); cells(1,j)%n = len(cells(1,j)%buf, kind=i64)
            end do
          else
            do j = 1, ncols
              cells(1,j)%buf = trim(header(j)); cells(1,j)%n = len(cells(1,j)%buf, kind=i64)
            end do
          end if
      end select
    end if

    numerical_data => cells
    if ( header_present ) numerical_data => cells(2:,:)

    select rank(x)
      rank(1); call cast(x, numerical_data(:,1), fmt)
      rank(2); call cast(x, numerical_data, fmt)
    end select

    call text_file%write_file(cells, file, NL, delim, .false., stat, errmsg, "text")
  end procedure to_text_i16

  module procedure to_text_i8
    type(String)                      :: text_file
    type(String), allocatable, target :: cells(:,:)
    type(String), pointer             :: numerical_data(:,:)

    integer :: nrows, ncols, j
    logical :: header_present

    j=0; header_present=.false.

    select rank(x)
      rank(1); nrows = size(x); ncols = 1
      rank(2); nrows = size(x, dim=1); ncols = size(x, dim=2)
    end select

    if ( present(header) ) header_present = len(header) /= 0
    if ( header_present ) nrows = nrows + 1

    allocate( cells(nrows,ncols), stat=stat, errmsg=errmsg )

    if ( stat /= 0 ) then
      stat = ALLOC_ERR; return
    end if

    if ( header_present ) then
      select rank(x)
        rank(1)
          cells(1,1)%buf = trim(header(1)); cells(1,1)%n = len(cells(1,1)%buf, kind=i64)
        rank(2)
          if ( size(header) == 1 ) then
            do j = 1, ncols
              cells(1,j)%buf = trim(header(1))//str(j); cells(1,j)%n = len(cells(1,j)%buf, kind=i64)
            end do
          else
            do j = 1, ncols
              cells(1,j)%buf = trim(header(j)); cells(1,j)%n = len(cells(1,j)%buf, kind=i64)
            end do
          end if
      end select
    end if

    numerical_data => cells
    if ( header_present ) numerical_data => cells(2:,:)

    select rank(x)
      rank(1); call cast(x, numerical_data(:,1), fmt)
      rank(2); call cast(x, numerical_data, fmt)
    end select

    call text_file%write_file(cells, file, NL, delim, .false., stat, errmsg, "text")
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

end submodule io_text
