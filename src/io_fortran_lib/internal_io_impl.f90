! Generated from fypp/io_fortran_lib/internal_io_impl.fypp by fypp/generate.sh. Edit that file, not this one.
#include "iofl_config.inc"
submodule (io_fortran_lib) io_internal
  !---------------------------------------------------------------------------------------------------------------------
  !! This submodule provides module procedure implementations for the **public interfaces** `String`, `str`, and
  !! `cast`.
  !---------------------------------------------------------------------------------------------------------------------
  use, intrinsic :: ieee_arithmetic, only: ieee_is_nan, ieee_is_finite, ieee_is_negative, ieee_value, ieee_quiet_nan, &
                                           ieee_positive_inf, ieee_negative_inf
  implicit none (type, external)

  integer, parameter :: MAX_F_DECIMALS = 200 ! Most decimals to request from an `f` edit descriptor

  integer(i64) :: ten_i                                              ! Only the variable of the implied loop below
  integer(i64), parameter :: TENS(0:18) = [(10_i64**ten_i, ten_i = 0_i64, 18_i64)]

  integer, parameter :: READ_DONE = 0, READ_LATER = 1, READ_ALONE = 2 ! What quick_real did with a number

  interface real_text
#ifdef IOFL_HAS_R128
    module procedure real_text_r128
#endif
    module procedure real_text_r64, real_text_r32
  end interface real_text

  interface complex_text
#ifdef IOFL_HAS_R128
    module procedure complex_text_c128
#endif
    module procedure complex_text_c64, complex_text_c32
  end interface complex_text

  interface overflowed
#ifdef IOFL_HAS_R128
    module procedure overflowed_r128
#endif
    module procedure overflowed_r64, overflowed_r32
  end interface overflowed

  interface quick_real
#ifdef IOFL_HAS_R128
    module procedure quick_real_r128
#endif
    module procedure quick_real_r64, quick_real_r32
  end interface quick_real

  ! Definitions and interfaces ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  character(len=1), parameter :: DIGITS_A(0:15) = ["0","1","2","3","4","5","6","7","8","9","a","b","c","d","e","f"]

  contains ! Procedure bodies for module subprograms <><><><><><><><><><><><><><><><><><><><><><><><><><><><><><><><><><

  ! String ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#ifdef IOFL_HAS_R128
  module procedure new_string_from_c128
    new%buf = complex_text(x, decimal_of(locale), real_fmt_of(fmt), decimals, im)
    new%n = len(new%buf, kind=i64)
  end procedure new_string_from_c128
#endif

  module procedure new_string_from_c64
    new%buf = complex_text(x, decimal_of(locale), real_fmt_of(fmt), decimals, im)
    new%n = len(new%buf, kind=i64)
  end procedure new_string_from_c64

  module procedure new_string_from_c32
    new%buf = complex_text(x, decimal_of(locale), real_fmt_of(fmt), decimals, im)
    new%n = len(new%buf, kind=i64)
  end procedure new_string_from_c32


#ifdef IOFL_HAS_R128
  module procedure new_string_from_r128
    new%buf = real_text(x, decimal_of(locale), real_fmt_of(fmt), decimals)
    new%n = len(new%buf, kind=i64)
  end procedure new_string_from_r128
#endif

  module procedure new_string_from_r64
    new%buf = real_text(x, decimal_of(locale), real_fmt_of(fmt), decimals)
    new%n = len(new%buf, kind=i64)
  end procedure new_string_from_r64

  module procedure new_string_from_r32
    new%buf = real_text(x, decimal_of(locale), real_fmt_of(fmt), decimals)
    new%n = len(new%buf, kind=i64)
  end procedure new_string_from_r32


  module procedure new_string_from_i64
    new%buf = int_text(int(x, kind=i64), int(bit_size(x)), int_fmt_of(fmt))
    new%n = len(new%buf, kind=i64)
  end procedure new_string_from_i64

  module procedure new_string_from_i32
    new%buf = int_text(int(x, kind=i64), int(bit_size(x)), int_fmt_of(fmt))
    new%n = len(new%buf, kind=i64)
  end procedure new_string_from_i32

  module procedure new_string_from_i16
    new%buf = int_text(int(x, kind=i64), int(bit_size(x)), int_fmt_of(fmt))
    new%n = len(new%buf, kind=i64)
  end procedure new_string_from_i16

  module procedure new_string_from_i8
    new%buf = int_text(int(x, kind=i64), int(bit_size(x)), int_fmt_of(fmt))
    new%n = len(new%buf, kind=i64)
  end procedure new_string_from_i8


  module procedure new_string_from_string
    if ( x%len64() < 1_i64 ) then
      new%buf = EMPTY_STR; new%n = len(new%buf, kind=i64)
    else
      new%buf = x%buf(:x%n); new%n = len(new%buf, kind=i64)
    end if
  end procedure new_string_from_string
  module procedure new_string_from_char
    new%buf = x; new%n = len(new%buf, kind=i64)
  end procedure new_string_from_char
  module procedure new_string_from_empty
    new%buf = EMPTY_STR; new%n = len(new%buf, kind=i64)
  end procedure new_string_from_empty

  ! str ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#ifdef IOFL_HAS_R128
  module procedure str_from_c128
    x_str = complex_text(x, decimal_of(locale), real_fmt_of(fmt), decimals, im)
  end procedure str_from_c128
#endif

  module procedure str_from_c64
    x_str = complex_text(x, decimal_of(locale), real_fmt_of(fmt), decimals, im)
  end procedure str_from_c64

  module procedure str_from_c32
    x_str = complex_text(x, decimal_of(locale), real_fmt_of(fmt), decimals, im)
  end procedure str_from_c32


#ifdef IOFL_HAS_R128
  module procedure str_from_r128
    x_str = real_text(x, decimal_of(locale), real_fmt_of(fmt), decimals)
  end procedure str_from_r128
#endif

  module procedure str_from_r64
    x_str = real_text(x, decimal_of(locale), real_fmt_of(fmt), decimals)
  end procedure str_from_r64

  module procedure str_from_r32
    x_str = real_text(x, decimal_of(locale), real_fmt_of(fmt), decimals)
  end procedure str_from_r32


  module procedure str_from_i64
    x_str = int_text(int(x, kind=i64), int(bit_size(x)), int_fmt_of(fmt))
  end procedure str_from_i64

  module procedure str_from_i32
    x_str = int_text(int(x, kind=i64), int(bit_size(x)), int_fmt_of(fmt))
  end procedure str_from_i32

  module procedure str_from_i16
    x_str = int_text(int(x, kind=i64), int(bit_size(x)), int_fmt_of(fmt))
  end procedure str_from_i16

  module procedure str_from_i8
    x_str = int_text(int(x, kind=i64), int(bit_size(x)), int_fmt_of(fmt))
  end procedure str_from_i8


  module procedure str_from_string
    if ( x%len64() < 1_i64 ) then
      x_str = EMPTY_STR
    else
      x_str = x%buf(:x%n)
    end if
  end procedure str_from_string
  module procedure str_from_char
    x_str = x
  end procedure str_from_char
  module procedure str_from_empty
    x_str = EMPTY_STR
  end procedure str_from_empty

  ! cast ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#ifdef IOFL_HAS_R128
  module procedure cast_c128_to_string
    into%buf = complex_text(x, decimal_of(locale), real_fmt_of(fmt), decimals, im)
    into%n = len(into%buf, kind=i64)
  end procedure cast_c128_to_string
#endif

  module procedure cast_c64_to_string
    into%buf = complex_text(x, decimal_of(locale), real_fmt_of(fmt), decimals, im)
    into%n = len(into%buf, kind=i64)
  end procedure cast_c64_to_string

  module procedure cast_c32_to_string
    into%buf = complex_text(x, decimal_of(locale), real_fmt_of(fmt), decimals, im)
    into%n = len(into%buf, kind=i64)
  end procedure cast_c32_to_string


#ifdef IOFL_HAS_R128
  module procedure cast_r128_to_string
    into%buf = real_text(x, decimal_of(locale), real_fmt_of(fmt), decimals)
    into%n = len(into%buf, kind=i64)
  end procedure cast_r128_to_string
#endif

  module procedure cast_r64_to_string
    into%buf = real_text(x, decimal_of(locale), real_fmt_of(fmt), decimals)
    into%n = len(into%buf, kind=i64)
  end procedure cast_r64_to_string

  module procedure cast_r32_to_string
    into%buf = real_text(x, decimal_of(locale), real_fmt_of(fmt), decimals)
    into%n = len(into%buf, kind=i64)
  end procedure cast_r32_to_string


  module procedure cast_i64_to_string
    into%buf = int_text(int(x, kind=i64), int(bit_size(x)), int_fmt_of(fmt))
    into%n = len(into%buf, kind=i64)
  end procedure cast_i64_to_string

  module procedure cast_i32_to_string
    into%buf = int_text(int(x, kind=i64), int(bit_size(x)), int_fmt_of(fmt))
    into%n = len(into%buf, kind=i64)
  end procedure cast_i32_to_string

  module procedure cast_i16_to_string
    into%buf = int_text(int(x, kind=i64), int(bit_size(x)), int_fmt_of(fmt))
    into%n = len(into%buf, kind=i64)
  end procedure cast_i16_to_string

  module procedure cast_i8_to_string
    into%buf = int_text(int(x, kind=i64), int(bit_size(x)), int_fmt_of(fmt))
    into%n = len(into%buf, kind=i64)
  end procedure cast_i8_to_string


#ifdef IOFL_HAS_R128
  module procedure cast_c128_to_char
    into = complex_text(x, decimal_of(locale), real_fmt_of(fmt), decimals, im)
  end procedure cast_c128_to_char
#endif

  module procedure cast_c64_to_char
    into = complex_text(x, decimal_of(locale), real_fmt_of(fmt), decimals, im)
  end procedure cast_c64_to_char

  module procedure cast_c32_to_char
    into = complex_text(x, decimal_of(locale), real_fmt_of(fmt), decimals, im)
  end procedure cast_c32_to_char


#ifdef IOFL_HAS_R128
  module procedure cast_r128_to_char
    into = real_text(x, decimal_of(locale), real_fmt_of(fmt), decimals)
  end procedure cast_r128_to_char
#endif

  module procedure cast_r64_to_char
    into = real_text(x, decimal_of(locale), real_fmt_of(fmt), decimals)
  end procedure cast_r64_to_char

  module procedure cast_r32_to_char
    into = real_text(x, decimal_of(locale), real_fmt_of(fmt), decimals)
  end procedure cast_r32_to_char


  module procedure cast_i64_to_char
    into = int_text(int(x, kind=i64), int(bit_size(x)), int_fmt_of(fmt))
  end procedure cast_i64_to_char

  module procedure cast_i32_to_char
    into = int_text(int(x, kind=i64), int(bit_size(x)), int_fmt_of(fmt))
  end procedure cast_i32_to_char

  module procedure cast_i16_to_char
    into = int_text(int(x, kind=i64), int(bit_size(x)), int_fmt_of(fmt))
  end procedure cast_i16_to_char

  module procedure cast_i8_to_char
    into = int_text(int(x, kind=i64), int(bit_size(x)), int_fmt_of(fmt))
  end procedure cast_i8_to_char


#ifdef IOFL_HAS_R128
  module procedure cast_string_to_c128
    if ( allocated(substring%buf) ) then
      call cast_char_to_c128(substring%buf(:substring%n), into, locale, fmt, im, stat)
    else
      into = (0e0_r128,0e0_r128)
      call report_cast(READ_ERR, EMPTY_STR, stat)
    end if
  end procedure cast_string_to_c128
#endif

  module procedure cast_string_to_c64
    if ( allocated(substring%buf) ) then
      call cast_char_to_c64(substring%buf(:substring%n), into, locale, fmt, im, stat)
    else
      into = (0e0_r64,0e0_r64)
      call report_cast(READ_ERR, EMPTY_STR, stat)
    end if
  end procedure cast_string_to_c64

  module procedure cast_string_to_c32
    if ( allocated(substring%buf) ) then
      call cast_char_to_c32(substring%buf(:substring%n), into, locale, fmt, im, stat)
    else
      into = (0e0_r32,0e0_r32)
      call report_cast(READ_ERR, EMPTY_STR, stat)
    end if
  end procedure cast_string_to_c32


#ifdef IOFL_HAS_R128
  module procedure cast_string_to_r128
    if ( allocated(substring%buf) ) then
      call cast_char_to_r128(substring%buf(:substring%n), into, locale, fmt, stat)
    else
      into = 0e0_r128
      call report_cast(READ_ERR, EMPTY_STR, stat)
    end if
  end procedure cast_string_to_r128
#endif

  module procedure cast_string_to_r64
    if ( allocated(substring%buf) ) then
      call cast_char_to_r64(substring%buf(:substring%n), into, locale, fmt, stat)
    else
      into = 0e0_r64
      call report_cast(READ_ERR, EMPTY_STR, stat)
    end if
  end procedure cast_string_to_r64

  module procedure cast_string_to_r32
    if ( allocated(substring%buf) ) then
      call cast_char_to_r32(substring%buf(:substring%n), into, locale, fmt, stat)
    else
      into = 0e0_r32
      call report_cast(READ_ERR, EMPTY_STR, stat)
    end if
  end procedure cast_string_to_r32


  module procedure cast_string_to_i64
    if ( allocated(substring%buf) ) then
      call cast_char_to_i64(substring%buf(:substring%n), into, fmt, stat)
    else
      into = 0_i64
      call report_cast(READ_ERR, EMPTY_STR, stat)
    end if
  end procedure cast_string_to_i64

  module procedure cast_string_to_i32
    if ( allocated(substring%buf) ) then
      call cast_char_to_i32(substring%buf(:substring%n), into, fmt, stat)
    else
      into = 0_i32
      call report_cast(READ_ERR, EMPTY_STR, stat)
    end if
  end procedure cast_string_to_i32

  module procedure cast_string_to_i16
    if ( allocated(substring%buf) ) then
      call cast_char_to_i16(substring%buf(:substring%n), into, fmt, stat)
    else
      into = 0_i16
      call report_cast(READ_ERR, EMPTY_STR, stat)
    end if
  end procedure cast_string_to_i16

  module procedure cast_string_to_i8
    if ( allocated(substring%buf) ) then
      call cast_char_to_i8(substring%buf(:substring%n), into, fmt, stat)
    else
      into = 0_i8
      call report_cast(READ_ERR, EMPTY_STR, stat)
    end if
  end procedure cast_string_to_i8


#ifdef IOFL_HAS_R128
  module procedure cast_char_to_c128
    character(len=1) :: fmt_
    character(len=5) :: decimal
    integer          :: status

    into = (0e0_r128,0e0_r128)

    call cast_args(REAL_FMTS, "e", fmt, locale, fmt_, decimal, status)
    if ( status == 0 ) call parse_complex_c128(substring, decimal, fmt_, im, into, status)

    call report_cast(status, substring, stat)
  end procedure cast_char_to_c128
#endif

  module procedure cast_char_to_c64
    character(len=1) :: fmt_
    character(len=5) :: decimal
    integer          :: status

    into = (0e0_r64,0e0_r64)

    call cast_args(REAL_FMTS, "e", fmt, locale, fmt_, decimal, status)
    if ( status == 0 ) call parse_complex_c64(substring, decimal, fmt_, im, into, status)

    call report_cast(status, substring, stat)
  end procedure cast_char_to_c64

  module procedure cast_char_to_c32
    character(len=1) :: fmt_
    character(len=5) :: decimal
    integer          :: status

    into = (0e0_r32,0e0_r32)

    call cast_args(REAL_FMTS, "e", fmt, locale, fmt_, decimal, status)
    if ( status == 0 ) call parse_complex_c32(substring, decimal, fmt_, im, into, status)

    call report_cast(status, substring, stat)
  end procedure cast_char_to_c32


#ifdef IOFL_HAS_R128
  module procedure cast_char_to_r128
    character(len=1) :: fmt_
    character(len=5) :: decimal
    integer          :: status

    into = 0e0_r128

    call cast_args(REAL_FMTS, "e", fmt, locale, fmt_, decimal, status)
    if ( status == 0 ) call parse_real_r128(substring, decimal, fmt_, into, status)

    call report_cast(status, substring, stat)
  end procedure cast_char_to_r128
#endif

  module procedure cast_char_to_r64
    character(len=1) :: fmt_
    character(len=5) :: decimal
    integer          :: status

    into = 0e0_r64

    call cast_args(REAL_FMTS, "e", fmt, locale, fmt_, decimal, status)
    if ( status == 0 ) call parse_real_r64(substring, decimal, fmt_, into, status)

    call report_cast(status, substring, stat)
  end procedure cast_char_to_r64

  module procedure cast_char_to_r32
    character(len=1) :: fmt_
    character(len=5) :: decimal
    integer          :: status

    into = 0e0_r32

    call cast_args(REAL_FMTS, "e", fmt, locale, fmt_, decimal, status)
    if ( status == 0 ) call parse_real_r32(substring, decimal, fmt_, into, status)

    call report_cast(status, substring, stat)
  end procedure cast_char_to_r32


  module procedure cast_char_to_i64
    character(len=1) :: fmt_
    character(len=5) :: decimal
    integer          :: status

    into = 0_i64

    call cast_args(INT_FMTS, "i", fmt=fmt, fmt_=fmt_, decimal=decimal, status=status)
    if ( status == 0 ) call parse_int_i64(substring, fmt_, into, status)

    call report_cast(status, substring, stat)
  end procedure cast_char_to_i64

  module procedure cast_char_to_i32
    character(len=1) :: fmt_
    character(len=5) :: decimal
    integer          :: status

    into = 0_i32

    call cast_args(INT_FMTS, "i", fmt=fmt, fmt_=fmt_, decimal=decimal, status=status)
    if ( status == 0 ) call parse_int_i32(substring, fmt_, into, status)

    call report_cast(status, substring, stat)
  end procedure cast_char_to_i32

  module procedure cast_char_to_i16
    character(len=1) :: fmt_
    character(len=5) :: decimal
    integer          :: status

    into = 0_i16

    call cast_args(INT_FMTS, "i", fmt=fmt, fmt_=fmt_, decimal=decimal, status=status)
    if ( status == 0 ) call parse_int_i16(substring, fmt_, into, status)

    call report_cast(status, substring, stat)
  end procedure cast_char_to_i16

  module procedure cast_char_to_i8
    character(len=1) :: fmt_
    character(len=5) :: decimal
    integer          :: status

    into = 0_i8

    call cast_args(INT_FMTS, "i", fmt=fmt, fmt_=fmt_, decimal=decimal, status=status)
    if ( status == 0 ) call parse_int_i8(substring, fmt_, into, status)

    call report_cast(status, substring, stat)
  end procedure cast_char_to_i8


  ! format_numbers ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  ! Where one product or quotient leaves no doubt about the digits of a number, they are written without the compiler's
  ! runtime library. The other numbers are formatted with one `write`, because each internal `write` costs more than the
  ! number it writes. What is left, such as very large numbers in `fmt="f"`, is formatted alone, as `str` does.
#ifdef IOFL_HAS_R128
  module procedure format_numbers_r128
    integer, parameter :: E_DECIMALS = 35, E_DIGITS = 4, F_DIGITS = 36

    character(len=TEXT_WIDTH*MOST_TEXTS) :: fields
    character(len=:), allocatable        :: alone, zero
    character(len=F_DIGITS)              :: first_digits
    character(len=32)                    :: edit
    character(len=5)                     :: decimal
    character(len=1)                     :: mark
    real(r128)                            :: later(MOST_TEXTS), below
    integer                              :: which(MOST_TEXTS)
    integer                              :: d, w, i, j, n, power, first
    logical                              :: scientific, fixed

    decimal = decimal_of(locale)
    mark    = POINT
    if ( decimal == "COMMA" ) mark = COMMA

    if ( fmt == "z" ) then
      do i = 1, size(x)
        alone = real_text(x(i), decimal, fmt, decimals)
        texts(i) = alone; lengths(i) = len(alone)
      end do

      return
    end if

    ! With `fmt="f"`, every number has F_DIGITS significant digits unless `decimals` gives it fewer. A number below
    ! `below` has room for all of the `decimals`.
    scientific = (fmt == "e")
    fixed      = (.not. scientific) .and. present(decimals)
    below      = 0e0_r128

    if ( scientific ) then
      d = E_DECIMALS
      if ( present(decimals) ) d = max(min(decimals, E_DECIMALS), 0)
    else if ( fixed ) then
      d = max(min(decimals, F_DIGITS + 10), 0)
      if ( d == max(decimals, 0) ) below = 10e0_r128**(F_DIGITS - 1 - d)
    else
      d = F_DIGITS - 1
    end if

    if ( fixed ) then
      w    = max(F_DIGITS - 1 - d, 1) + d + 4
      edit = "(*"//trim(f_edit(w, d))//")"
    else
      w    = d + E_DIGITS + 8
      edit = "(*"//trim(e_edit(w, d, E_DIGITS))//")"
    end if

    zero = real_text(0e0_r128, decimal, fmt, decimals)
    n    = 0

    do i = 1, size(x)
      lengths(i) = 0

      if ( x(i) == 0e0_r128 ) then
        if ( .not. ieee_is_negative(x(i)) ) then
          texts(i) = zero; lengths(i) = len(zero)
        end if

        cycle
      end if

      if ( .not. ieee_is_finite(x(i)) ) cycle
      if ( fixed .and. (.not. (abs(x(i)) < below)) ) cycle

      n = n + 1; later(n) = x(i); which(n) = i
    end do

    ! Internal writes in this file are to substrings. Fortran 2023 reallocates an internal file that is a whole
    ! allocatable variable to the length written, and ifx 2026.3 corrupts the heap when it does (#107).
    if ( n > 0 ) write(unit=fields(:n*w), fmt=edit, decimal=decimal) later(:n)

    do j = 1, n
      i = which(j)

      associate ( field => fields((j-1)*w+1:j*w) )
        first = 1

        do while ( iachar(field(first:first)) == iachar(SPACE) )
          first = first + 1
        end do

        if ( scientific .or. fixed ) then
          lengths(i) = w - first + 1
          texts(i)(:lengths(i)) = field(first:)
          if ( scientific ) texts(i)(lengths(i)-E_DIGITS-1:lengths(i)-E_DIGITS-1) = "e"
        else
          if ( later(j) < 0e0_r128 ) first = first + 1
          first_digits(1:1) = field(first:first)
          first_digits(2:)  = field(first+2:first+F_DIGITS)

          power = 0
          do first = w - E_DIGITS + 1, w
            power = 10*power + iachar(field(first:first)) - iachar("0")
          end do
          if ( field(w-E_DIGITS:w-E_DIGITS) == "-" ) power = -power

          call move_mark(first_digits, power, later(j) < 0e0_r128, mark, texts(i), lengths(i))
        end if
      end associate
    end do

    do i = 1, size(x)                                                          ! The numbers that are formatted alone
      if ( lengths(i) > 0 ) cycle

      alone = real_text(x(i), decimal, fmt, decimals)

      if ( len(alone) <= TEXT_WIDTH ) then
        texts(i) = alone; lengths(i) = len(alone)
      end if
    end do
  end procedure format_numbers_r128
#endif

  module procedure format_numbers_r64
    integer, parameter :: E_DECIMALS = 17, E_DIGITS = 3, F_DIGITS = 18

    character(len=TEXT_WIDTH*MOST_TEXTS) :: fields
    character(len=:), allocatable        :: alone, zero
    character(len=F_DIGITS)              :: first_digits
    character(len=32)                    :: edit
    character(len=5)                     :: decimal
    character(len=1)                     :: mark
    real(r64)                            :: later(MOST_TEXTS), below
    integer                              :: which(MOST_TEXTS)
    integer                              :: d, w, i, j, n, power, first
    integer(i64)                         :: digits
    logical                              :: certain
    logical                              :: scientific, fixed

    decimal = decimal_of(locale)
    mark    = POINT
    if ( decimal == "COMMA" ) mark = COMMA

    if ( fmt == "z" ) then
      do i = 1, size(x)
        call int_field(int(transfer(x(i), 0_i64), i64), int(bit_size(0_i64)), "z", &
                       texts(i), lengths(i))
      end do

      return
    end if

    ! With `fmt="f"`, every number has F_DIGITS significant digits unless `decimals` gives it fewer. A number below
    ! `below` has room for all of the `decimals`.
    scientific = (fmt == "e")
    fixed      = (.not. scientific) .and. present(decimals)
    below      = 0e0_r64

    if ( scientific ) then
      d = E_DECIMALS
      if ( present(decimals) ) d = max(min(decimals, E_DECIMALS), 0)
    else if ( fixed ) then
      d = max(min(decimals, F_DIGITS + 10), 0)
      if ( d == max(decimals, 0) ) below = 10e0_r64**(F_DIGITS - 1 - d)
    else
      d = F_DIGITS - 1
    end if

    if ( fixed ) then
      w    = max(F_DIGITS - 1 - d, 1) + d + 4
      edit = "(*"//trim(f_edit(w, d))//")"
    else
      w    = d + E_DIGITS + 8
      edit = "(*"//trim(e_edit(w, d, E_DIGITS))//")"
    end if

    zero = real_text(0e0_r64, decimal, fmt, decimals)
    n    = 0

    do i = 1, size(x)
      lengths(i) = 0

      if ( x(i) == 0e0_r64 ) then
        if ( .not. ieee_is_negative(x(i)) ) then
          texts(i) = zero; lengths(i) = len(zero)
        end if

        cycle
      end if

      if ( .not. ieee_is_finite(x(i)) ) cycle
      if ( fixed .and. (.not. (abs(x(i)) < below)) ) cycle

      if ( fixed ) then
        call scaled_digits(real(abs(x(i)), r64), d, digits, certain)
        if ( (digits == 0_i64) .and. (x(i) < 0e0_r64) ) certain = .false.             ! Compilers differ on "-0.00"

        if ( certain ) then
          call place_mark(digits, d, x(i) < 0e0_r64, mark, texts(i), lengths(i)); cycle
        end if
      else
        call first_digits_of(real(abs(x(i)), r64), d + 1, digits, power, certain)

        if ( certain ) then
          if ( scientific ) then
            call e_field(digits, d, power, E_DIGITS, x(i) < 0e0_r64, mark, texts(i), lengths(i))
          else
            call put_digits(digits, first_digits)
            call move_mark(first_digits, power, x(i) < 0e0_r64, mark, texts(i), lengths(i))
          end if

          cycle
        end if
      end if

      n = n + 1; later(n) = x(i); which(n) = i
    end do

    ! Internal writes in this file are to substrings. Fortran 2023 reallocates an internal file that is a whole
    ! allocatable variable to the length written, and ifx 2026.3 corrupts the heap when it does (#107).
    if ( n > 0 ) write(unit=fields(:n*w), fmt=edit, decimal=decimal) later(:n)

    do j = 1, n
      i = which(j)

      associate ( field => fields((j-1)*w+1:j*w) )
        first = 1

        do while ( iachar(field(first:first)) == iachar(SPACE) )
          first = first + 1
        end do

        if ( scientific .or. fixed ) then
          lengths(i) = w - first + 1
          texts(i)(:lengths(i)) = field(first:)
          if ( scientific ) texts(i)(lengths(i)-E_DIGITS-1:lengths(i)-E_DIGITS-1) = "e"
        else
          if ( later(j) < 0e0_r64 ) first = first + 1
          first_digits(1:1) = field(first:first)
          first_digits(2:)  = field(first+2:first+F_DIGITS)

          power = 0
          do first = w - E_DIGITS + 1, w
            power = 10*power + iachar(field(first:first)) - iachar("0")
          end do
          if ( field(w-E_DIGITS:w-E_DIGITS) == "-" ) power = -power

          call move_mark(first_digits, power, later(j) < 0e0_r64, mark, texts(i), lengths(i))
        end if
      end associate
    end do

    do i = 1, size(x)                                                          ! The numbers that are formatted alone
      if ( lengths(i) > 0 ) cycle

      alone = real_text(x(i), decimal, fmt, decimals)

      if ( len(alone) <= TEXT_WIDTH ) then
        texts(i) = alone; lengths(i) = len(alone)
      end if
    end do
  end procedure format_numbers_r64

  module procedure format_numbers_r32
    integer, parameter :: E_DECIMALS = 8, E_DIGITS = 2, F_DIGITS = 9

    character(len=TEXT_WIDTH*MOST_TEXTS) :: fields
    character(len=:), allocatable        :: alone, zero
    character(len=F_DIGITS)              :: first_digits
    character(len=32)                    :: edit
    character(len=5)                     :: decimal
    character(len=1)                     :: mark
    real(r32)                            :: later(MOST_TEXTS), below
    integer                              :: which(MOST_TEXTS)
    integer                              :: d, w, i, j, n, power, first
    integer(i64)                         :: digits
    logical                              :: certain
    logical                              :: scientific, fixed

    decimal = decimal_of(locale)
    mark    = POINT
    if ( decimal == "COMMA" ) mark = COMMA

    if ( fmt == "z" ) then
      do i = 1, size(x)
        call int_field(int(transfer(x(i), 0_i32), i64), int(bit_size(0_i32)), "z", &
                       texts(i), lengths(i))
      end do

      return
    end if

    ! With `fmt="f"`, every number has F_DIGITS significant digits unless `decimals` gives it fewer. A number below
    ! `below` has room for all of the `decimals`.
    scientific = (fmt == "e")
    fixed      = (.not. scientific) .and. present(decimals)
    below      = 0e0_r32

    if ( scientific ) then
      d = E_DECIMALS
      if ( present(decimals) ) d = max(min(decimals, E_DECIMALS), 0)
    else if ( fixed ) then
      d = max(min(decimals, F_DIGITS + 10), 0)
      if ( d == max(decimals, 0) ) below = 10e0_r32**(F_DIGITS - 1 - d)
    else
      d = F_DIGITS - 1
    end if

    if ( fixed ) then
      w    = max(F_DIGITS - 1 - d, 1) + d + 4
      edit = "(*"//trim(f_edit(w, d))//")"
    else
      w    = d + E_DIGITS + 8
      edit = "(*"//trim(e_edit(w, d, E_DIGITS))//")"
    end if

    zero = real_text(0e0_r32, decimal, fmt, decimals)
    n    = 0

    do i = 1, size(x)
      lengths(i) = 0

      if ( x(i) == 0e0_r32 ) then
        if ( .not. ieee_is_negative(x(i)) ) then
          texts(i) = zero; lengths(i) = len(zero)
        end if

        cycle
      end if

      if ( .not. ieee_is_finite(x(i)) ) cycle
      if ( fixed .and. (.not. (abs(x(i)) < below)) ) cycle

      if ( fixed ) then
        call scaled_digits(real(abs(x(i)), r64), d, digits, certain)
        if ( (digits == 0_i64) .and. (x(i) < 0e0_r32) ) certain = .false.             ! Compilers differ on "-0.00"

        if ( certain ) then
          call place_mark(digits, d, x(i) < 0e0_r32, mark, texts(i), lengths(i)); cycle
        end if
      else
        call first_digits_of(real(abs(x(i)), r64), d + 1, digits, power, certain)

        if ( certain ) then
          if ( scientific ) then
            call e_field(digits, d, power, E_DIGITS, x(i) < 0e0_r32, mark, texts(i), lengths(i))
          else
            call put_digits(digits, first_digits)
            call move_mark(first_digits, power, x(i) < 0e0_r32, mark, texts(i), lengths(i))
          end if

          cycle
        end if
      end if

      n = n + 1; later(n) = x(i); which(n) = i
    end do

    ! Internal writes in this file are to substrings. Fortran 2023 reallocates an internal file that is a whole
    ! allocatable variable to the length written, and ifx 2026.3 corrupts the heap when it does (#107).
    if ( n > 0 ) write(unit=fields(:n*w), fmt=edit, decimal=decimal) later(:n)

    do j = 1, n
      i = which(j)

      associate ( field => fields((j-1)*w+1:j*w) )
        first = 1

        do while ( iachar(field(first:first)) == iachar(SPACE) )
          first = first + 1
        end do

        if ( scientific .or. fixed ) then
          lengths(i) = w - first + 1
          texts(i)(:lengths(i)) = field(first:)
          if ( scientific ) texts(i)(lengths(i)-E_DIGITS-1:lengths(i)-E_DIGITS-1) = "e"
        else
          if ( later(j) < 0e0_r32 ) first = first + 1
          first_digits(1:1) = field(first:first)
          first_digits(2:)  = field(first+2:first+F_DIGITS)

          power = 0
          do first = w - E_DIGITS + 1, w
            power = 10*power + iachar(field(first:first)) - iachar("0")
          end do
          if ( field(w-E_DIGITS:w-E_DIGITS) == "-" ) power = -power

          call move_mark(first_digits, power, later(j) < 0e0_r32, mark, texts(i), lengths(i))
        end if
      end associate
    end do

    do i = 1, size(x)                                                          ! The numbers that are formatted alone
      if ( lengths(i) > 0 ) cycle

      alone = real_text(x(i), decimal, fmt, decimals)

      if ( len(alone) <= TEXT_WIDTH ) then
        texts(i) = alone; lengths(i) = len(alone)
      end if
    end do
  end procedure format_numbers_r32

  module procedure format_numbers_i64
    integer :: i

    do i = 1, size(x)
      call int_field(x(i), bits, fmt, texts(i), lengths(i))
    end do
  end procedure format_numbers_i64

  ! read_numbers ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  ! Most short decimals are read without the compiler's runtime library. The other decimals of a chunk of cells are
  ! read with one `read` from fields of equal width, because each internal `read` costs more than the number it reads.
  ! What is left, such as a blank cell or one that isn't a number, is read alone, as `cast` reads it.
#ifdef IOFL_HAS_R128
  module procedure read_numbers_c128
    integer, parameter :: CHUNK = 256, WIDTH = 48

    character(len=WIDTH*CHUNK) :: fields
    character(len=1)           :: fmt_, mark
    character(len=5)           :: decimal
    real(r128)                  :: numbers(CHUNK)
    integer                    :: rows(CHUNK), cols(CHUNK)
    logical                    :: imaginary(CHUNK)
    real(r128)                  :: re_part, im_part
    integer                    :: re_l, re_r, im_l, im_r, im_done
    integer                    :: status, row, col, i, j, n, done
    integer(i64)               :: k, l, r
    logical                    :: all_read

    bad = 0; n = 0
    k = int(skip, i64)*int(ncols, i64)

    call cast_args(REAL_FMTS, "e", fmt, locale, fmt_, decimal, status)

    mark = POINT
    if ( decimal == "COMMA" ) mark = COMMA

    do row = 1, nrows
      do col = 1, ncols
        k = k + 1_i64
        l = cells%first(k); r = cells%final(k)
        done = READ_ALONE

        if ( (l > 0_i64) .and. (fmt_ /= "z") ) then
          call split_complex(text(l:r), decimal, fmt_, im, re_l, re_r, im_l, im_r, status)

          if ( status == 0 ) then
            call quick_real(text(l+re_l-1:l+re_r-1), mark, fields(n*WIDTH+1:(n+1)*WIDTH), re_part, done)

            if ( done == READ_LATER ) then
              n = n + 1; rows(n) = row; cols(n) = col; imaginary(n) = .false.
            end if

            if ( done /= READ_ALONE ) then
              call quick_real(text(l+im_l-1:l+im_r-1), mark, fields(n*WIDTH+1:(n+1)*WIDTH), im_part, im_done)

              if ( im_done == READ_LATER ) then
                n = n + 1; rows(n) = row; cols(n) = col; imaginary(n) = .true.
              else if ( im_done == READ_ALONE ) then
                if ( done == READ_LATER ) n = n - 1
                done = READ_ALONE
              end if
            end if

            if ( done /= READ_ALONE ) into(row,col) = cmplx(re_part, im_part, kind=r128)
          end if
        end if

        if ( done == READ_ALONE ) then
          call read_alone_c128(text, cells, row + skip, col, decimal, fmt_, im, into(row,col), bad)
        end if

        if ( n == 0 ) cycle
        if ( (n < CHUNK-1) .and. ((row < nrows) .or. (col < ncols)) ) cycle

        read(unit=fields(:n*WIDTH), fmt="(*(f48.0))", iostat=status) numbers(:n)

        all_read = (status == 0)
        if ( all_read ) all_read = all(ieee_is_finite(numbers(:n)))

        do i = 1, n
          j = cols(i)

          if ( .not. all_read ) then   ! One of them is too large for the kind
            call read_alone_c128(text, cells, rows(i) + skip, j, decimal, fmt_, im, into(rows(i),j), bad)
          else if ( imaginary(i) ) then
            into(rows(i),j) = cmplx(real(into(rows(i),j), kind=r128), numbers(i), kind=r128)
          else
            into(rows(i),j) = cmplx(numbers(i), aimag(into(rows(i),j)), kind=r128)
          end if
        end do

        n = 0
      end do
    end do
  end procedure read_numbers_c128
#endif

  module procedure read_numbers_c64
    integer, parameter :: CHUNK = 256, WIDTH = 32

    character(len=WIDTH*CHUNK) :: fields
    character(len=1)           :: fmt_, mark
    character(len=5)           :: decimal
    real(r64)                  :: numbers(CHUNK)
    integer                    :: rows(CHUNK), cols(CHUNK)
    logical                    :: imaginary(CHUNK)
    real(r64)                  :: re_part, im_part
    integer                    :: re_l, re_r, im_l, im_r, im_done
    integer                    :: status, row, col, i, j, n, done
    integer(i64)               :: k, l, r
    logical                    :: all_read

    bad = 0; n = 0
    k = int(skip, i64)*int(ncols, i64)

    call cast_args(REAL_FMTS, "e", fmt, locale, fmt_, decimal, status)

    mark = POINT
    if ( decimal == "COMMA" ) mark = COMMA

    do row = 1, nrows
      do col = 1, ncols
        k = k + 1_i64
        l = cells%first(k); r = cells%final(k)
        done = READ_ALONE

        if ( (l > 0_i64) .and. (fmt_ /= "z") ) then
          call split_complex(text(l:r), decimal, fmt_, im, re_l, re_r, im_l, im_r, status)

          if ( status == 0 ) then
            call quick_real(text(l+re_l-1:l+re_r-1), mark, fields(n*WIDTH+1:(n+1)*WIDTH), re_part, done)

            if ( done == READ_LATER ) then
              n = n + 1; rows(n) = row; cols(n) = col; imaginary(n) = .false.
            end if

            if ( done /= READ_ALONE ) then
              call quick_real(text(l+im_l-1:l+im_r-1), mark, fields(n*WIDTH+1:(n+1)*WIDTH), im_part, im_done)

              if ( im_done == READ_LATER ) then
                n = n + 1; rows(n) = row; cols(n) = col; imaginary(n) = .true.
              else if ( im_done == READ_ALONE ) then
                if ( done == READ_LATER ) n = n - 1
                done = READ_ALONE
              end if
            end if

            if ( done /= READ_ALONE ) into(row,col) = cmplx(re_part, im_part, kind=r64)
          end if
        end if

        if ( done == READ_ALONE ) then
          call read_alone_c64(text, cells, row + skip, col, decimal, fmt_, im, into(row,col), bad)
        end if

        if ( n == 0 ) cycle
        if ( (n < CHUNK-1) .and. ((row < nrows) .or. (col < ncols)) ) cycle

        read(unit=fields(:n*WIDTH), fmt="(*(f32.0))", iostat=status) numbers(:n)

        all_read = (status == 0)
        if ( all_read ) all_read = all(ieee_is_finite(numbers(:n)))

        do i = 1, n
          j = cols(i)

          if ( .not. all_read ) then   ! One of them is too large for the kind
            call read_alone_c64(text, cells, rows(i) + skip, j, decimal, fmt_, im, into(rows(i),j), bad)
          else if ( imaginary(i) ) then
            into(rows(i),j) = cmplx(real(into(rows(i),j), kind=r64), numbers(i), kind=r64)
          else
            into(rows(i),j) = cmplx(numbers(i), aimag(into(rows(i),j)), kind=r64)
          end if
        end do

        n = 0
      end do
    end do
  end procedure read_numbers_c64

  module procedure read_numbers_c32
    integer, parameter :: CHUNK = 256, WIDTH = 32

    character(len=WIDTH*CHUNK) :: fields
    character(len=1)           :: fmt_, mark
    character(len=5)           :: decimal
    real(r32)                  :: numbers(CHUNK)
    integer                    :: rows(CHUNK), cols(CHUNK)
    logical                    :: imaginary(CHUNK)
    real(r32)                  :: re_part, im_part
    integer                    :: re_l, re_r, im_l, im_r, im_done
    integer                    :: status, row, col, i, j, n, done
    integer(i64)               :: k, l, r
    logical                    :: all_read

    bad = 0; n = 0
    k = int(skip, i64)*int(ncols, i64)

    call cast_args(REAL_FMTS, "e", fmt, locale, fmt_, decimal, status)

    mark = POINT
    if ( decimal == "COMMA" ) mark = COMMA

    do row = 1, nrows
      do col = 1, ncols
        k = k + 1_i64
        l = cells%first(k); r = cells%final(k)
        done = READ_ALONE

        if ( (l > 0_i64) .and. (fmt_ /= "z") ) then
          call split_complex(text(l:r), decimal, fmt_, im, re_l, re_r, im_l, im_r, status)

          if ( status == 0 ) then
            call quick_real(text(l+re_l-1:l+re_r-1), mark, fields(n*WIDTH+1:(n+1)*WIDTH), re_part, done)

            if ( done == READ_LATER ) then
              n = n + 1; rows(n) = row; cols(n) = col; imaginary(n) = .false.
            end if

            if ( done /= READ_ALONE ) then
              call quick_real(text(l+im_l-1:l+im_r-1), mark, fields(n*WIDTH+1:(n+1)*WIDTH), im_part, im_done)

              if ( im_done == READ_LATER ) then
                n = n + 1; rows(n) = row; cols(n) = col; imaginary(n) = .true.
              else if ( im_done == READ_ALONE ) then
                if ( done == READ_LATER ) n = n - 1
                done = READ_ALONE
              end if
            end if

            if ( done /= READ_ALONE ) into(row,col) = cmplx(re_part, im_part, kind=r32)
          end if
        end if

        if ( done == READ_ALONE ) then
          call read_alone_c32(text, cells, row + skip, col, decimal, fmt_, im, into(row,col), bad)
        end if

        if ( n == 0 ) cycle
        if ( (n < CHUNK-1) .and. ((row < nrows) .or. (col < ncols)) ) cycle

        read(unit=fields(:n*WIDTH), fmt="(*(f32.0))", iostat=status) numbers(:n)

        all_read = (status == 0)
        if ( all_read ) all_read = all(ieee_is_finite(numbers(:n)))

        do i = 1, n
          j = cols(i)

          if ( .not. all_read ) then   ! One of them is too large for the kind
            call read_alone_c32(text, cells, rows(i) + skip, j, decimal, fmt_, im, into(rows(i),j), bad)
          else if ( imaginary(i) ) then
            into(rows(i),j) = cmplx(real(into(rows(i),j), kind=r32), numbers(i), kind=r32)
          else
            into(rows(i),j) = cmplx(numbers(i), aimag(into(rows(i),j)), kind=r32)
          end if
        end do

        n = 0
      end do
    end do
  end procedure read_numbers_c32

#ifdef IOFL_HAS_R128
  module procedure read_numbers_r128
    integer, parameter :: CHUNK = 256, WIDTH = 48

    character(len=WIDTH*CHUNK) :: fields
    character(len=1)           :: fmt_, mark
    character(len=5)           :: decimal
    real(r128)                  :: numbers(CHUNK)
    integer                    :: rows(CHUNK), cols(CHUNK)
    integer                    :: status, row, col, i, j, n, done
    integer(i64)               :: k, l, r
    logical                    :: all_read

    bad = 0; n = 0
    k = int(skip, i64)*int(ncols, i64)

    call cast_args(REAL_FMTS, "e", fmt, locale, fmt_, decimal, status)

    mark = POINT
    if ( decimal == "COMMA" ) mark = COMMA

    do row = 1, nrows
      do col = 1, ncols
        k = k + 1_i64
        l = cells%first(k); r = cells%final(k)
        done = READ_ALONE

        if ( (l > 0_i64) .and. (fmt_ /= "z") ) then
          call quick_real(text(l:r), mark, fields(n*WIDTH+1:(n+1)*WIDTH), into(row,col), done)

          if ( done == READ_LATER ) then
            n = n + 1; rows(n) = row; cols(n) = col
          end if
        end if

        if ( done == READ_ALONE ) then
          call read_alone_r128(text, cells, row + skip, col, decimal, fmt_, into(row,col), bad)
        end if

        if ( n == 0 ) cycle
        if ( (n < CHUNK) .and. ((row < nrows) .or. (col < ncols)) ) cycle

        read(unit=fields(:n*WIDTH), fmt="(*(f48.0))", iostat=status) numbers(:n)

        all_read = (status == 0)
        if ( all_read ) all_read = all(ieee_is_finite(numbers(:n)))

        do i = 1, n
          j = cols(i)

          if ( .not. all_read ) then   ! One of them is too large for the kind
            call read_alone_r128(text, cells, rows(i) + skip, j, decimal, fmt_, into(rows(i),j), bad)
          else
            into(rows(i),j) = numbers(i)
          end if
        end do

        n = 0
      end do
    end do
  end procedure read_numbers_r128
#endif

  module procedure read_numbers_r64
    integer, parameter :: CHUNK = 256, WIDTH = 32

    character(len=WIDTH*CHUNK) :: fields
    character(len=1)           :: fmt_, mark
    character(len=5)           :: decimal
    real(r64)                  :: numbers(CHUNK)
    integer                    :: rows(CHUNK), cols(CHUNK)
    integer                    :: status, row, col, i, j, n, done
    integer(i64)               :: k, l, r
    logical                    :: all_read

    bad = 0; n = 0
    k = int(skip, i64)*int(ncols, i64)

    call cast_args(REAL_FMTS, "e", fmt, locale, fmt_, decimal, status)

    mark = POINT
    if ( decimal == "COMMA" ) mark = COMMA

    do row = 1, nrows
      do col = 1, ncols
        k = k + 1_i64
        l = cells%first(k); r = cells%final(k)
        done = READ_ALONE

        if ( (l > 0_i64) .and. (fmt_ /= "z") ) then
          call quick_real(text(l:r), mark, fields(n*WIDTH+1:(n+1)*WIDTH), into(row,col), done)

          if ( done == READ_LATER ) then
            n = n + 1; rows(n) = row; cols(n) = col
          end if
        end if

        if ( done == READ_ALONE ) then
          call read_alone_r64(text, cells, row + skip, col, decimal, fmt_, into(row,col), bad)
        end if

        if ( n == 0 ) cycle
        if ( (n < CHUNK) .and. ((row < nrows) .or. (col < ncols)) ) cycle

        read(unit=fields(:n*WIDTH), fmt="(*(f32.0))", iostat=status) numbers(:n)

        all_read = (status == 0)
        if ( all_read ) all_read = all(ieee_is_finite(numbers(:n)))

        do i = 1, n
          j = cols(i)

          if ( .not. all_read ) then   ! One of them is too large for the kind
            call read_alone_r64(text, cells, rows(i) + skip, j, decimal, fmt_, into(rows(i),j), bad)
          else
            into(rows(i),j) = numbers(i)
          end if
        end do

        n = 0
      end do
    end do
  end procedure read_numbers_r64

  module procedure read_numbers_r32
    integer, parameter :: CHUNK = 256, WIDTH = 32

    character(len=WIDTH*CHUNK) :: fields
    character(len=1)           :: fmt_, mark
    character(len=5)           :: decimal
    real(r32)                  :: numbers(CHUNK)
    integer                    :: rows(CHUNK), cols(CHUNK)
    integer                    :: status, row, col, i, j, n, done
    integer(i64)               :: k, l, r
    logical                    :: all_read

    bad = 0; n = 0
    k = int(skip, i64)*int(ncols, i64)

    call cast_args(REAL_FMTS, "e", fmt, locale, fmt_, decimal, status)

    mark = POINT
    if ( decimal == "COMMA" ) mark = COMMA

    do row = 1, nrows
      do col = 1, ncols
        k = k + 1_i64
        l = cells%first(k); r = cells%final(k)
        done = READ_ALONE

        if ( (l > 0_i64) .and. (fmt_ /= "z") ) then
          call quick_real(text(l:r), mark, fields(n*WIDTH+1:(n+1)*WIDTH), into(row,col), done)

          if ( done == READ_LATER ) then
            n = n + 1; rows(n) = row; cols(n) = col
          end if
        end if

        if ( done == READ_ALONE ) then
          call read_alone_r32(text, cells, row + skip, col, decimal, fmt_, into(row,col), bad)
        end if

        if ( n == 0 ) cycle
        if ( (n < CHUNK) .and. ((row < nrows) .or. (col < ncols)) ) cycle

        read(unit=fields(:n*WIDTH), fmt="(*(f32.0))", iostat=status) numbers(:n)

        all_read = (status == 0)
        if ( all_read ) all_read = all(ieee_is_finite(numbers(:n)))

        do i = 1, n
          j = cols(i)

          if ( .not. all_read ) then   ! One of them is too large for the kind
            call read_alone_r32(text, cells, rows(i) + skip, j, decimal, fmt_, into(rows(i),j), bad)
          else
            into(rows(i),j) = numbers(i)
          end if
        end do

        n = 0
      end do
    end do
  end procedure read_numbers_r32


  module procedure read_numbers_i64
    type(String) :: cell
    integer      :: status, row, col
    integer(i64) :: k

    bad = 0
    k = int(skip, i64)*int(ncols, i64)

    do row = 1, nrows
      do col = 1, ncols
        k = k + 1_i64

        if ( cells%first(k) > 0_i64 ) then
          call parse_int_i64(text(cells%first(k):cells%final(k)), fmt, into(row,col), status)
        else
          call get_cell(text, cells, row + skip, col, cell)
          call parse_int_i64(cell%buf(:cell%n), fmt, into(row,col), status)
        end if

        if ( status /= 0 ) call note_bad(row + skip, col, bad)
      end do
    end do
  end procedure read_numbers_i64

  module procedure read_numbers_i32
    type(String) :: cell
    integer      :: status, row, col
    integer(i64) :: k

    bad = 0
    k = int(skip, i64)*int(ncols, i64)

    do row = 1, nrows
      do col = 1, ncols
        k = k + 1_i64

        if ( cells%first(k) > 0_i64 ) then
          call parse_int_i32(text(cells%first(k):cells%final(k)), fmt, into(row,col), status)
        else
          call get_cell(text, cells, row + skip, col, cell)
          call parse_int_i32(cell%buf(:cell%n), fmt, into(row,col), status)
        end if

        if ( status /= 0 ) call note_bad(row + skip, col, bad)
      end do
    end do
  end procedure read_numbers_i32

  module procedure read_numbers_i16
    type(String) :: cell
    integer      :: status, row, col
    integer(i64) :: k

    bad = 0
    k = int(skip, i64)*int(ncols, i64)

    do row = 1, nrows
      do col = 1, ncols
        k = k + 1_i64

        if ( cells%first(k) > 0_i64 ) then
          call parse_int_i16(text(cells%first(k):cells%final(k)), fmt, into(row,col), status)
        else
          call get_cell(text, cells, row + skip, col, cell)
          call parse_int_i16(cell%buf(:cell%n), fmt, into(row,col), status)
        end if

        if ( status /= 0 ) call note_bad(row + skip, col, bad)
      end do
    end do
  end procedure read_numbers_i16

  module procedure read_numbers_i8
    type(String) :: cell
    integer      :: status, row, col
    integer(i64) :: k

    bad = 0
    k = int(skip, i64)*int(ncols, i64)

    do row = 1, nrows
      do col = 1, ncols
        k = k + 1_i64

        if ( cells%first(k) > 0_i64 ) then
          call parse_int_i8(text(cells%first(k):cells%final(k)), fmt, into(row,col), status)
        else
          call get_cell(text, cells, row + skip, col, cell)
          call parse_int_i8(cell%buf(:cell%n), fmt, into(row,col), status)
        end if

        if ( status /= 0 ) call note_bad(row + skip, col, bad)
      end do
    end do
  end procedure read_numbers_i8

  pure function int_fmt_of(fmt) result(fmt_)
    character(len=*), intent(in), optional :: fmt
    character(len=1)                       :: fmt_

    fmt_ = "i"
    if ( .not. present(fmt) ) return

    if ( .not. any(INT_FMTS == fmt) ) error stop 'Invalid fmt "'//fmt//'": must be one of the INT_FMTS.'
    fmt_ = fmt
  end function int_fmt_of

  pure function int_text(x, bits, fmt) result(text)
    integer(i64),     intent(in)  :: x
    integer,          intent(in)  :: bits
    character(len=*), intent(in)  :: fmt
    character(len=:), allocatable :: text

    character(len=20) :: buffer
    integer           :: first

    call int_digits(x, bits, fmt, buffer, first)
    text = buffer(first:)
  end function int_text

  pure subroutine int_digits(x, bits, fmt, buffer, first)
    !-------------------------------------------------------------------------------------------------------------------
    !! Gives the text of an integer of `bits` bits as `buffer(first:)`. A negative number in `fmt="z"` is its full bit
    !! pattern, and digits are found from a negative number in `fmt="i"`, since the most negative integer has no
    !! positive counterpart.
    !-------------------------------------------------------------------------------------------------------------------
    integer(i64),      intent(in)    :: x
    integer,           intent(in)    :: bits
    character(len=*),  intent(in)    :: fmt
    character(len=20), intent(inout) :: buffer
    integer,           intent(out)   :: first

    integer(i64) :: num, next
    integer      :: i, digit, width

    i = len(buffer)

    if ( fmt == "i" ) then
      num = x
      if ( x > 0_i64 ) num = -x

      do
        next = num/10_i64
        buffer(i:i) = achar(iachar("0") + int(10_i64*next - num))
        num = next
        if ( num == 0_i64 ) exit
        i = i - 1
      end do

      if ( x < 0_i64 ) then
        i = i - 1; buffer(i:i) = "-"
      end if
    else
      width = bits/4
      num   = x
      if ( bits < 64 ) num = ibits(x, 0, bits)

      do digit = 0, width - 1
        if ( (x >= 0_i64) .and. (digit > 0) .and. (ishft(num, -4*digit) == 0_i64) ) exit
        buffer(i-digit:i-digit) = DIGITS_A(ibits(num, 4*digit, 4))
      end do

      i = i - digit + 1
      i = i - 2; buffer(i:i+1) = "0x"
    end if

    first = i
  end subroutine int_digits

  pure function decimal_of(locale) result(decimal)
    character(len=*), intent(in), optional :: locale
    character(len=5)                       :: decimal

    decimal = "POINT"
    if ( .not. present(locale) ) return

    if ( locale == "EU" ) then
      decimal = "COMMA"
    else if ( locale /= "US" ) then
      error stop 'Invalid locale "'//locale//'": must be one of the LOCALES.'
    end if
  end function decimal_of

  pure function real_fmt_of(fmt) result(fmt_)
    character(len=*), intent(in), optional :: fmt
    character(len=1)                       :: fmt_

    fmt_ = "e"
    if ( .not. present(fmt) ) return

    if ( .not. any(REAL_FMTS == fmt) ) error stop 'Invalid fmt "'//fmt//'": must be one of the REAL_FMTS.'
    fmt_ = fmt
  end function real_fmt_of

  pure function zero_text(decimal, fmt, e_digits) result(text)
    character(len=*), intent(in)  :: decimal, fmt
    integer,          intent(in)  :: e_digits
    character(len=:), allocatable :: text

    character(len=1) :: mark

    mark = POINT
    if ( decimal == "COMMA" ) mark = COMMA

    text = "0"//mark//"0"
    if ( fmt == "e" ) text = text//"e+"//repeat("0", e_digits)
  end function zero_text

  pure function e_edit(width, d, e_digits) result(edit)
    !-------------------------------------------------------------------------------------------------------------------
    !! Returns the format `(esW.DeE)`. The edit descriptors are joined from digits, not written by an internal `write`,
    !! which would cost as much as writing the number itself.
    !-------------------------------------------------------------------------------------------------------------------
    integer, intent(in) :: width, d, e_digits
    character(len=32)   :: edit

    edit = "(es"//digits(width)//"."//digits(d)//"e"//digits(e_digits)//")"
  end function e_edit

  pure function f_edit(width, d) result(edit)
    integer, intent(in) :: width, d
    character(len=32)   :: edit

    edit = "(f"//digits(width)//"."//digits(d)//")"
  end function f_edit

  pure function e_field_text(field) result(text)
    !-------------------------------------------------------------------------------------------------------------------
    !! Returns a nonzero finite number written right-justified by an `es` edit descriptor, as the library writes it:
    !! without the leading blanks, and with a lowercase exponent letter.
    !-------------------------------------------------------------------------------------------------------------------
    character(len=*), intent(in)  :: field
    character(len=:), allocatable :: text

    integer :: i

    text = field(verify(field, SPACE):)
    i = index(text, "E"); text(i:i) = "e"
  end function e_field_text

  pure subroutine int_field(x, bits, fmt, text, length)
    integer(i64),     intent(in)    :: x
    integer,          intent(in)    :: bits
    character(len=*), intent(in)    :: fmt
    character(len=*), intent(inout) :: text
    integer,          intent(out)   :: length

    character(len=20) :: buffer
    integer           :: first

    call int_digits(x, bits, fmt, buffer, first)
    length = len(buffer) - first + 1
    text(:length) = buffer(first:)
  end subroutine int_field

  pure subroutine scaled_digits(x, power, digits, certain)
    !-------------------------------------------------------------------------------------------------------------------
    !! Rounds `x*10**power` to an integer, for a positive `x`. A power of ten up to 10**22 is exact, so the product is
    !! off by at most half a unit in its last place, and the integer is `certain` unless a tie is that close.
    !-------------------------------------------------------------------------------------------------------------------
    real(r64),    intent(in)  :: x
    integer,      intent(in)  :: power
    integer(i64), intent(out) :: digits
    logical,      intent(out) :: certain

    integer              :: i
    real(r64), parameter :: POWERS(0:22) = [(10e0_r64**i, i = 0, 22)]
    real(r64)            :: scaled, rest

    digits = 0_i64; certain = .false.
    if ( abs(power) > 22 ) return

    if ( power < 0 ) then
      scaled = x/POWERS(-power)
    else
      scaled = x*POWERS(power)
    end if

    if ( .not. (scaled < 1e15_r64) ) return

    digits  = int(scaled, i64)
    rest    = scaled - real(digits, r64)
    certain = abs(rest - 0.5_r64) > scaled*epsilon(scaled)
    if ( rest > 0.5_r64 ) digits = digits + 1_i64
  end subroutine scaled_digits

  pure subroutine first_digits_of(x, count, digits, power, certain)
    !-------------------------------------------------------------------------------------------------------------------
    !! Finds the first `count` significant digits of a positive `x`, rounded, and the `power` of ten of the first one.
    !-------------------------------------------------------------------------------------------------------------------
    real(r64),    intent(in)  :: x
    integer,      intent(in)  :: count
    integer(i64), intent(out) :: digits
    integer,      intent(out) :: power
    logical,      intent(out) :: certain

    logical :: untried

    digits = 0_i64; power = 0; certain = .false.
    if ( count > 15 ) return

    ! The binary exponent times log10(2), rounded down, is the power or one less
    power = int(shifta(1292913986_i64*(ibits(transfer(x, 0_i64), 52, 11) - 1023_i64), 32))
    call scaled_digits(x, count - 1 - power, digits, certain)

    if ( (.not. certain) .and. (digits /= 0_i64) ) return      ! Near a tie, which the next power would round once more

    untried = (digits == 0_i64)                                ! The power of ten or the product was out of range

    if ( untried .or. (digits >= TENS(count)) ) then
      power = power + 1
      call scaled_digits(x, count - 1 - power, digits, certain)
    end if

    certain = certain .and. (digits >= TENS(count-1)) .and. (digits < TENS(count))
    if ( untried .and. (digits == TENS(count-1)) ) certain = .false.             ! Maybe rounded up from one power less
  end subroutine first_digits_of

  pure subroutine put_digits(digits, text)
    !-------------------------------------------------------------------------------------------------------------------
    !! Fills `text` with the last digits of `digits`, with zeros before them if there aren't enough.
    !-------------------------------------------------------------------------------------------------------------------
    integer(i64),     intent(in)    :: digits
    character(len=*), intent(inout) :: text

    integer(i64) :: rest, next
    integer      :: i

    rest = digits

    do i = len(text), 1, -1
      next = rest/10_i64
      text(i:i) = achar(iachar("0") + int(rest - 10_i64*next))
      rest = next
    end do
  end subroutine put_digits

  pure subroutine e_field(digits, d, power, e_digits, negative, mark, text, length)
    !-------------------------------------------------------------------------------------------------------------------
    !! Gives the text of a number in `fmt="e"` from its `d + 1` significant digits and its power of ten.
    !-------------------------------------------------------------------------------------------------------------------
    integer(i64),     intent(in)    :: digits
    integer,          intent(in)    :: d, power, e_digits
    logical,          intent(in)    :: negative
    character(len=1), intent(in)    :: mark
    character(len=*), intent(inout) :: text
    integer,          intent(out)   :: length

    integer :: s

    s = 0

    if ( negative ) then
      s = 1; text(1:1) = "-"
    end if

    call put_digits(digits, text(s+2:s+d+2))
    text(s+1:s+1) = text(s+2:s+2); text(s+2:s+2) = mark

    length = s + d + 4 + e_digits
    text(s+d+3:s+d+4) = "e+"
    if ( power < 0 ) text(s+d+4:s+d+4) = "-"
    call put_digits(int(abs(power), i64), text(s+d+5:length))
  end subroutine e_field

  pure subroutine place_mark(digits, d, negative, mark, text, length)
    !-------------------------------------------------------------------------------------------------------------------
    !! Gives the text of `digits` with the last `d` of them after the decimal mark, and at least one before it.
    !-------------------------------------------------------------------------------------------------------------------
    integer(i64),     intent(in)    :: digits
    integer,          intent(in)    :: d
    logical,          intent(in)    :: negative
    character(len=1), intent(in)    :: mark
    character(len=*), intent(inout) :: text
    integer,          intent(out)   :: length

    integer :: s, before

    s = 0

    if ( negative ) then
      s = 1; text(1:1) = "-"
    end if

    before = 1

    do while ( before + d <= 15 )
      if ( digits < TENS(before+d) ) exit
      before = before + 1
    end do

    length = s + before + 1 + d
    call put_digits(digits, text(s+2:length))                                ! The whole number one place to the right
    text(s+1:s+before) = text(s+2:s+before+1); text(s+before+1:s+before+1) = mark
  end subroutine place_mark

  pure subroutine move_mark(digits, power, negative, mark, text, length)
    !-------------------------------------------------------------------------------------------------------------------
    !! Gives the text in `fmt="f"` of a number from all of its significant digits and the power of ten of the first one.
    !! `length` is zero if it doesn't fit, or has more digits before the mark than there are. It's also zero if the
    !! number is so close to a power of ten that `real_text`, which rounds a logarithm, may count its digits otherwise.
    !-------------------------------------------------------------------------------------------------------------------
    character(len=*), intent(in)    :: digits
    integer,          intent(in)    :: power
    logical,          intent(in)    :: negative
    character(len=1), intent(in)    :: mark
    character(len=*), intent(inout) :: text
    integer,          intent(out)   :: length

    integer :: s, n, near, i

    length = 0; n = len(digits)

    near = 12
    if ( n < 12 ) near = 4

    if ( digits(1:1) == "9" ) then
      if ( verify(digits(2:near), "9") == 0 ) return
    else if ( digits(1:1) == "1" ) then
      if ( verify(digits(2:near), "0") == 0 ) return
    end if

    s = 0
    if ( negative ) s = 1

    if ( power >= 0 ) then
      if ( power > n - 1 ) return

      length = s + n + 1
      if ( length > len(text) ) then
        length = 0; return
      end if

      text(s+1:s+power+1)        = digits(:power+1)
      text(s+power+2:s+power+2)  = mark
      text(s+power+3:length)     = digits(power+2:)
    else
      length = s + 1 - power + n
      if ( length > len(text) ) then
        length = 0; return
      end if

      do i = s + 1, s + 1 - power
        text(i:i) = "0"
      end do

      text(s+2:s+2)          = mark
      text(s+2-power:length) = digits
    end if

    if ( negative ) text(1:1) = "-"
  end subroutine move_mark

  pure function digits(n) result(text)
    integer, intent(in)           :: n
    character(len=:), allocatable :: text

    text = int_text(int(n, kind=i64), 64, "i")
  end function digits

  pure function small_f_text(e_text, d) result(text)
    !-------------------------------------------------------------------------------------------------------------------
    !! Returns `e_text`, a number in `es` form with a negative exponent, in `f` form with `d` decimals. Very small
    !! numbers go through this because ifx writes only zeros past about 255 decimals with an `f` edit descriptor.
    !-------------------------------------------------------------------------------------------------------------------
    character(len=*), intent(in)  :: e_text
    integer,          intent(in)  :: d
    character(len=:), allocatable :: text

    integer :: first, i_e, power, target_len

    first = 1
    if ( e_text(1:1) == "-" ) first = 2

    i_e = index(e_text, "E")
    read(unit=e_text(i_e+1:), fmt=*) power

    text = e_text(:first-1)//"0"//e_text(first+1:first+1)//repeat("0", -power-1)// &
           e_text(first:first)//e_text(first+2:i_e-1)

    target_len = first + 1 + d

    if ( len(text) < target_len ) then
      text = text//repeat("0", target_len-len(text))
    else
      text = text(:target_len)
    end if
  end function small_f_text

  pure function join_complex(re, im_part, negative, decimal, fmt, im) result(text)
    character(len=*), intent(in)           :: re, im_part, decimal, fmt
    logical,          intent(in)           :: negative
    character(len=*), intent(in), optional :: im
    character(len=:), allocatable          :: text

    character(len=:), allocatable :: im_

    im_ = EMPTY_STR
    if ( present(im) ) im_ = im

    if ( im_ == EMPTY_STR ) then
      if ( decimal == "POINT" ) then
        text = "("//re//COMMA//im_part//")"
      else
        text = "("//re//SEMICOLON//im_part//")"
      end if
    else if ( negative .and. (fmt /= "z") ) then
      text = re//im_part//im_
    else
      text = re//"+"//im_part//im_
    end if
  end function join_complex

#ifdef IOFL_HAS_R128
  pure function real_text_r128(x, decimal, fmt, decimals) result(text)
    real(r128),        intent(in)           :: x
    character(len=*), intent(in)           :: decimal, fmt
    integer,          intent(in), optional :: decimals
    character(len=:), allocatable          :: text

    integer,          parameter :: E_DECIMALS = 35, E_DIGITS = 4, F_DIGITS = 36
    character(len=*), parameter :: E_FMT = "(es47.35e4)"

    character(len=64) :: field                                         ! Wider than any `es` text, at most 47 characters
    integer           :: d, e, i, n

    if ( fmt == "z" ) then
      if ( (x == 0e0_r128) .and. (.not. ieee_is_negative(x)) ) then
        text = "0x0"; return
      end if

      allocate( character(len=34) :: text )
      text(1:2) = "0x"
      write(unit=text(3:), fmt="(z32.32)") x

      do i = 3, 34
        if ( (text(i:i) >= "A") .and. (text(i:i) <= "F") ) text(i:i) = achar(iachar(text(i:i)) + 32)
      end do

      return
    end if

    if ( ieee_is_nan(x) ) then
      text = "NaN"; return
    else if ( .not. ieee_is_finite(x) ) then
      text = "Inf"
      if ( x < 0e0_r128 ) text = "-Inf"
      return
    end if

    if ( x == 0e0_r128 ) then
      text = zero_text(decimal, fmt, E_DIGITS)
      if ( ieee_is_negative(x) ) text = "-"//text
      return
    end if

    if ( fmt == "e" ) then
      d = E_DECIMALS
      if ( present(decimals) ) d = max(min(decimals, E_DECIMALS), 0)

      n = d + E_DIGITS + 8

      if ( d == E_DECIMALS ) then                            ! A constant format, which compilers can parse in advance
        write(unit=field(:n), fmt=E_FMT, decimal=decimal) x
      else
        write(unit=field(:n), fmt=e_edit(n, d, E_DIGITS), decimal=decimal) x
      end if

      text = e_field_text(field(:n))
    else
      if ( abs(x) >= 1e0_r128 ) then
        e = 1 + floor(log10(abs(x)))
      else
        e = int(log10(abs(x)))
      end if

      d = max(F_DIGITS - e, 0)
      if ( present(decimals) ) d = max(min(decimals, d), 0)

      if ( d > MAX_F_DECIMALS ) then
        n = max(d + floor(log10(abs(x))) + 1, 1)

        allocate( character(len=n+E_DIGITS+8) :: text )
        write(unit=text(:), fmt=e_edit(len(text), n-1, E_DIGITS), decimal=decimal) x
        text = small_f_text(trim(adjustl(text)), d); return
      end if

      allocate( character(len=max(e,1)+d+4) :: text )
      write(unit=text(:), fmt=f_edit(len(text), d), decimal=decimal) x
      text = trim(adjustl(text))
    end if
  end function real_text_r128
#endif

  pure function real_text_r64(x, decimal, fmt, decimals) result(text)
    real(r64),        intent(in)           :: x
    character(len=*), intent(in)           :: decimal, fmt
    integer,          intent(in), optional :: decimals
    character(len=:), allocatable          :: text

    integer,          parameter :: E_DECIMALS = 17, E_DIGITS = 3, F_DIGITS = 18
    character(len=*), parameter :: E_FMT = "(es28.17e3)"

    character(len=64) :: field                                         ! Wider than any `es` text, at most 47 characters
    integer           :: d, e, i, n

    if ( fmt == "z" ) then
      call cast(transfer(source=x, mold=1_i64), into=text, fmt="z"); return
    end if

    if ( ieee_is_nan(x) ) then
      text = "NaN"; return
    else if ( .not. ieee_is_finite(x) ) then
      text = "Inf"
      if ( x < 0e0_r64 ) text = "-Inf"
      return
    end if

    if ( x == 0e0_r64 ) then
      text = zero_text(decimal, fmt, E_DIGITS)
      if ( ieee_is_negative(x) ) text = "-"//text
      return
    end if

    if ( fmt == "e" ) then
      d = E_DECIMALS
      if ( present(decimals) ) d = max(min(decimals, E_DECIMALS), 0)

      n = d + E_DIGITS + 8

      if ( d == E_DECIMALS ) then                            ! A constant format, which compilers can parse in advance
        write(unit=field(:n), fmt=E_FMT, decimal=decimal) x
      else
        write(unit=field(:n), fmt=e_edit(n, d, E_DIGITS), decimal=decimal) x
      end if

      text = e_field_text(field(:n))
    else
      if ( abs(x) >= 1e0_r64 ) then
        e = 1 + floor(log10(abs(x)))
      else
        e = int(log10(abs(x)))
      end if

      d = max(F_DIGITS - e, 0)
      if ( present(decimals) ) d = max(min(decimals, d), 0)

      if ( d > MAX_F_DECIMALS ) then
        n = max(d + floor(log10(abs(x))) + 1, 1)

        allocate( character(len=n+E_DIGITS+8) :: text )
        write(unit=text(:), fmt=e_edit(len(text), n-1, E_DIGITS), decimal=decimal) x
        text = small_f_text(trim(adjustl(text)), d); return
      end if

      allocate( character(len=max(e,1)+d+4) :: text )
      write(unit=text(:), fmt=f_edit(len(text), d), decimal=decimal) x
      text = trim(adjustl(text))
    end if
  end function real_text_r64

  pure function real_text_r32(x, decimal, fmt, decimals) result(text)
    real(r32),        intent(in)           :: x
    character(len=*), intent(in)           :: decimal, fmt
    integer,          intent(in), optional :: decimals
    character(len=:), allocatable          :: text

    integer,          parameter :: E_DECIMALS = 8, E_DIGITS = 2, F_DIGITS = 9
    character(len=*), parameter :: E_FMT = "(es18.8e2)"

    character(len=64) :: field                                         ! Wider than any `es` text, at most 47 characters
    integer           :: d, e, i, n

    if ( fmt == "z" ) then
      call cast(transfer(source=x, mold=1_i32), into=text, fmt="z"); return
    end if

    if ( ieee_is_nan(x) ) then
      text = "NaN"; return
    else if ( .not. ieee_is_finite(x) ) then
      text = "Inf"
      if ( x < 0e0_r32 ) text = "-Inf"
      return
    end if

    if ( x == 0e0_r32 ) then
      text = zero_text(decimal, fmt, E_DIGITS)
      if ( ieee_is_negative(x) ) text = "-"//text
      return
    end if

    if ( fmt == "e" ) then
      d = E_DECIMALS
      if ( present(decimals) ) d = max(min(decimals, E_DECIMALS), 0)

      n = d + E_DIGITS + 8

      if ( d == E_DECIMALS ) then                            ! A constant format, which compilers can parse in advance
        write(unit=field(:n), fmt=E_FMT, decimal=decimal) x
      else
        write(unit=field(:n), fmt=e_edit(n, d, E_DIGITS), decimal=decimal) x
      end if

      text = e_field_text(field(:n))
    else
      if ( abs(x) >= 1e0_r32 ) then
        e = 1 + floor(log10(abs(x)))
      else
        e = int(log10(abs(x)))
      end if

      d = max(F_DIGITS - e, 0)
      if ( present(decimals) ) d = max(min(decimals, d), 0)

      if ( d > MAX_F_DECIMALS ) then
        n = max(d + floor(log10(abs(x))) + 1, 1)

        allocate( character(len=n+E_DIGITS+8) :: text )
        write(unit=text(:), fmt=e_edit(len(text), n-1, E_DIGITS), decimal=decimal) x
        text = small_f_text(trim(adjustl(text)), d); return
      end if

      allocate( character(len=max(e,1)+d+4) :: text )
      write(unit=text(:), fmt=f_edit(len(text), d), decimal=decimal) x
      text = trim(adjustl(text))
    end if
  end function real_text_r32

#ifdef IOFL_HAS_R128
  pure function complex_text_c128(x, decimal, fmt, decimals, im) result(text)
    complex(r128),     intent(in)           :: x
    character(len=*), intent(in)           :: decimal, fmt
    integer,          intent(in), optional :: decimals
    character(len=*), intent(in), optional :: im
    character(len=:), allocatable          :: text

    text = join_complex( real_text_r128(x%re, decimal, fmt, decimals), &
                         real_text_r128(x%im, decimal, fmt, decimals), &
                         ieee_is_negative(x%im), decimal, fmt, im )
  end function complex_text_c128
#endif

  pure function complex_text_c64(x, decimal, fmt, decimals, im) result(text)
    complex(r64),     intent(in)           :: x
    character(len=*), intent(in)           :: decimal, fmt
    integer,          intent(in), optional :: decimals
    character(len=*), intent(in), optional :: im
    character(len=:), allocatable          :: text

    text = join_complex( real_text_r64(x%re, decimal, fmt, decimals), &
                         real_text_r64(x%im, decimal, fmt, decimals), &
                         ieee_is_negative(x%im), decimal, fmt, im )
  end function complex_text_c64

  pure function complex_text_c32(x, decimal, fmt, decimals, im) result(text)
    complex(r32),     intent(in)           :: x
    character(len=*), intent(in)           :: decimal, fmt
    integer,          intent(in), optional :: decimals
    character(len=*), intent(in), optional :: im
    character(len=:), allocatable          :: text

    text = join_complex( real_text_r32(x%re, decimal, fmt, decimals), &
                         real_text_r32(x%im, decimal, fmt, decimals), &
                         ieee_is_negative(x%im), decimal, fmt, im )
  end function complex_text_c32


  ! Number parsing, shared by `cast` for `character` and `String` ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
  pure subroutine cast_args(fmts, default_fmt, fmt, locale, fmt_, decimal, status)
    character(len=*), intent(in)           :: fmts(:), default_fmt
    character(len=*), intent(in), optional :: fmt, locale
    character(len=1), intent(out)          :: fmt_
    character(len=5), intent(out)          :: decimal
    integer,          intent(out)          :: status

    status = 0; fmt_ = default_fmt; decimal = "POINT"

    if ( present(fmt) ) then
      if ( any(fmts == fmt) ) then
        fmt_ = fmt
      else
        status = ARG_ERR
      end if
    end if

    if ( present(locale) ) then
      if ( locale == "EU" ) then
        decimal = "COMMA"
      else if ( locale /= "US" ) then
        status = ARG_ERR
      end if
    end if
  end subroutine cast_args

  pure subroutine report_cast(status, text, stat)
    integer,          intent(in)            :: status
    character(len=*), intent(in)            :: text
    integer,          intent(out), optional :: stat

    if ( present(stat) ) then
      stat = status
    else if ( status == ARG_ERR ) then
      error stop "Invalid fmt or locale in cast."
    else if ( status /= 0 ) then
      error stop 'Invalid number in cast: "'//text(:min(len(text),64))//'"'
    end if
  end subroutine report_cast

  pure subroutine trimmed_bounds(text, l, r)
    character(len=*), intent(in)  :: text
    integer,          intent(out) :: l, r

    l = 1; r = len(text)

    do while ( l <= r )
      if ( .not. is_space(text(l:l)) ) exit
      l = l + 1
    end do

    do while ( r >= l )
      if ( .not. is_space(text(r:r)) ) exit
      r = r - 1
    end do
  end subroutine trimmed_bounds

  ! The character tests below compare character codes: ifx calls its runtime library for every comparison of characters,
  ! even of length 1, which made them most of the cost of `cast` from text (#92).
  elemental function is_space(c) result(blank)
    character(len=1), intent(in) :: c
    logical                      :: blank

    integer, parameter :: SPACE_CODE = iachar(SPACE), TAB_CODE = iachar(TAB), CR_CODE = iachar(CR), &
                          LF_CODE = iachar(LF)
    integer            :: code

    code  = iachar(c)
    blank = (code == SPACE_CODE) .or. (code == TAB_CODE) .or. (code == CR_CODE) .or. (code == LF_CODE)
  end function is_space

  elemental function digit_value(c, base) result(digit)
    character(len=1), intent(in) :: c
    integer,          intent(in) :: base
    integer                      :: digit

    integer, parameter :: ZERO = iachar("0"), LOWER_A = iachar("a"), UPPER_A = iachar("A")
    integer            :: code

    code  = iachar(c)
    digit = -1

    if ( (code >= ZERO) .and. (code <= ZERO+9) ) then
      digit = code - ZERO
    else if ( base == 16 ) then
      if ( (code >= LOWER_A) .and. (code <= LOWER_A+5) ) then
        digit = code - LOWER_A + 10
      else if ( (code >= UPPER_A) .and. (code <= UPPER_A+5) ) then
        digit = code - UPPER_A + 10
      end if
    end if
  end function digit_value

  pure subroutine hex_bounds(text, max_digits, l, r, status)
    !-------------------------------------------------------------------------------------------------------------------
    !! Finds the hexadecimal digits in `text`, after any "0x". Leading zeros do not count toward `max_digits`.
    !-------------------------------------------------------------------------------------------------------------------
    character(len=*), intent(in)  :: text
    integer,          intent(in)  :: max_digits
    integer,          intent(out) :: l, r, status

    integer :: i, significant

    status = READ_ERR
    call trimmed_bounds(text, l, r)

    if ( r - l >= 1 ) then
      if ( (text(l:l) == "0") .and. ((text(l+1:l+1) == "x") .or. (text(l+1:l+1) == "X")) ) l = l + 2
    end if

    if ( l > r ) return

    significant = 0

    do i = l, r
      if ( digit_value(text(i:i), 16) < 0 ) return
      if ( (significant > 0) .or. (text(i:i) /= "0") ) significant = significant + 1
    end do

    if ( significant <= max_digits ) status = 0
  end subroutine hex_bounds

  pure subroutine parse_integer(text, fmt, bits, value, status)
    !-------------------------------------------------------------------------------------------------------------------
    !! Parses an integer that fits in `bits` bits. Decimal digits accumulate as a negative number, since the most
    !! negative integer has no positive counterpart. Hexadecimal digits are the bit pattern, so "0xff" is -1 for 8 bits.
    !-------------------------------------------------------------------------------------------------------------------
    character(len=*), intent(in)  :: text, fmt
    integer,          intent(in)  :: bits
    integer(i64),     intent(out) :: value
    integer,          intent(out) :: status

    integer(i64), parameter :: ROOM = -(10_i64**17)           ! Another digit fits in 64 bits after a value above this
    integer(i64), parameter :: LOWEST = -huge(1_i64) - 1_i64

    integer(i64) :: smallest
    integer      :: i, l, r, digit
    logical      :: negative

    value = 0_i64

    if ( fmt == "z" ) then
      call hex_bounds(text, bits/4, l, r, status)
      if ( status /= 0 ) return

      do i = l, r
        value = ior(ishft(value, 4), int(digit_value(text(i:i), 16), i64))
      end do

      if ( bits < 64 ) then
        if ( btest(value, bits-1) ) value = ior(value, ishft(-1_i64, bits))
      end if

      return
    end if

    status = READ_ERR
    call trimmed_bounds(text, l, r)
    if ( l > r ) return

    negative = (text(l:l) == "-")
    if ( negative .or. (text(l:l) == "+") ) l = l + 1
    if ( l > r ) return

    smallest = ishft(-1_i64, bits-1)

    do i = l, r
      digit = digit_value(text(i:i), 10)

      if ( digit < 0 ) then
        value = 0_i64; return
      end if

      if ( value <= ROOM ) then
        if ( value < (LOWEST + digit)/10_i64 ) then
          value = 0_i64; return
        end if
      end if

      value = 10_i64*value - digit
    end do

    if ( value < smallest ) then
      value = 0_i64; return
    end if

    if ( .not. negative ) then
      if ( value == smallest ) then
        value = 0_i64; return
      end if

      value = -value
    end if

    status = 0
  end subroutine parse_integer

  pure function lowercase(text) result(lower)
    character(len=*), intent(in) :: text
    character(len=len(text))     :: lower

    integer :: i

    do i = 1, len(text)
      lower(i:i) = text(i:i)
      if ( (text(i:i) >= "A") .and. (text(i:i) <= "Z") ) lower(i:i) = achar(iachar(text(i:i)) + 32)
    end do
  end function lowercase

  pure function is_real_text(text, decimal) result(valid)
    !-------------------------------------------------------------------------------------------------------------------
    !! Checks for an optional sign, then NaN, Inf, Infinity, or digits with an optional decimal mark and exponent. This
    !! comes before list-directed input, which would otherwise accept forms such as "2*3.5", "1 2", "7,junk" and "/".
    !-------------------------------------------------------------------------------------------------------------------
    character(len=*), intent(in) :: text, decimal
    logical                      :: valid

    character(len=1) :: mark
    integer          :: i, n, digits

    valid = .false.; n = len(text); i = 1
    if ( n < 1 ) return

    mark = POINT
    if ( decimal == "COMMA" ) mark = COMMA

    if ( (text(1:1) == "+") .or. (text(1:1) == "-") ) i = 2
    if ( i > n ) return

    if ( index("nNiI", text(i:i)) > 0 ) then
      valid = (lowercase(text(i:)) == "nan") .or. (lowercase(text(i:)) == "inf") .or. &
              (lowercase(text(i:)) == "infinity")
      return
    end if

    digits = 0

    do while ( i <= n )
      if ( digit_value(text(i:i), 10) < 0 ) exit
      digits = digits + 1; i = i + 1
    end do

    if ( i <= n ) then
      if ( text(i:i) == mark ) then
        i = i + 1

        do while ( i <= n )
          if ( digit_value(text(i:i), 10) < 0 ) exit
          digits = digits + 1; i = i + 1
        end do
      end if
    end if

    if ( digits == 0 ) return

    if ( i > n ) then
      valid = .true.; return
    end if

    if ( index("eEdDqQ", text(i:i)) == 0 ) return
    i = i + 1
    if ( i > n ) return

    if ( (text(i:i) == "+") .or. (text(i:i) == "-") ) i = i + 1
    if ( i > n ) return

    do while ( i <= n )
      if ( digit_value(text(i:i), 10) < 0 ) return
      i = i + 1
    end do

    valid = .true.
  end function is_real_text

  pure subroutine scan_decimal(text, mark, l, r, mark_at, digits, power, negative, valid, exact)
    !-------------------------------------------------------------------------------------------------------------------
    !! Finds whether `text` is a decimal number between any blanks: an optional sign, digits with an optional decimal
    !! `mark`, and an optional exponent after "e" or "d". The number is `text(l:r)`, with its mark at `mark_at` if it
    !! has one. If it is `exact`, which takes at most 18 digits before any trailing zeros, its size is
    !! `digits*10**power`.
    !-------------------------------------------------------------------------------------------------------------------
    character(len=*), intent(in)  :: text
    character(len=1), intent(in)  :: mark
    integer,          intent(out) :: l, r, mark_at, power
    integer(i64),     intent(out) :: digits
    logical,          intent(out) :: negative, valid, exact

    integer(i64), parameter :: ROOM = 10_i64**17                         ! Another digit fits after a value below this
    integer,      parameter :: MINUS = iachar("-"), PLUS = iachar("+")

    integer :: i, code, digit, digit_count, exponent
    logical :: exponent_negative

    valid = .false.; exact = .true.; negative = .false.
    digits = 0_i64; power = 0; mark_at = 0; digit_count = 0

    call trimmed_bounds(text, l, r)
    if ( l > r ) return

    i = l; code = iachar(text(i:i))

    if ( (code == MINUS) .or. (code == PLUS) ) then
      negative = (code == MINUS); i = i + 1
    end if

    do while ( i <= r )
      digit = digit_value(text(i:i), 10)

      if ( digit < 0 ) then
        if ( (mark_at > 0) .or. (iachar(text(i:i)) /= iachar(mark)) ) exit
        mark_at = i; i = i + 1; cycle
      end if

      if ( digits < ROOM ) then
        digits = 10_i64*digits + digit
        if ( mark_at > 0 ) power = power - 1
      else if ( digit /= 0 ) then
        exact = .false.
      else if ( mark_at == 0 ) then
        power = power + 1
      end if

      digit_count = digit_count + 1; i = i + 1
    end do

    if ( digit_count == 0 ) return

    if ( i > r ) then
      valid = .true.; return
    end if

    select case ( iachar(text(i:i)) )
      case ( iachar("e"), iachar("E"), iachar("d"), iachar("D") ); i = i + 1
      case default; return
    end select

    if ( i > r ) return

    exponent = 0; exponent_negative = .false.; code = iachar(text(i:i))

    if ( (code == MINUS) .or. (code == PLUS) ) then
      exponent_negative = (code == MINUS); i = i + 1
      if ( i > r ) return
    end if

    do while ( i <= r )
      digit = digit_value(text(i:i), 10)
      if ( digit < 0 ) return
      if ( exponent < 100000 ) exponent = 10*exponent + digit
      i = i + 1
    end do

    if ( exponent_negative ) exponent = -exponent
    power = power + exponent
    valid = .true.
  end subroutine scan_decimal

  pure subroutine note_bad(row, col, bad)
    !-------------------------------------------------------------------------------------------------------------------
    !! Keeps in `bad` the location that comes first in array element order.
    !-------------------------------------------------------------------------------------------------------------------
    integer, intent(in)    :: row, col
    integer, intent(inout) :: bad(2)

    if ( bad(2) /= 0 ) then
      if ( col > bad(2) ) return
      if ( (col == bad(2)) .and. (row >= bad(1)) ) return
    end if

    bad = [row, col]
  end subroutine note_bad

  pure subroutine split_complex(text, decimal, fmt, im, re_l, re_r, im_l, im_r, status)
    !-------------------------------------------------------------------------------------------------------------------
    !! Finds the real and imaginary parts of `text`, either "(re,im)" or "(re;im)" by locale, or "re+imj" with `im` as
    !! the imaginary unit. Only the bounds of the parts are checked here, as they are parsed as real numbers afterward.
    !-------------------------------------------------------------------------------------------------------------------
    character(len=*), intent(in)           :: text, decimal, fmt
    character(len=*), intent(in), optional :: im
    integer,          intent(out)          :: re_l, re_r, im_l, im_r, status

    character(len=1) :: separator
    integer          :: i, l, r, im_len

    re_l = 1; re_r = 0; im_l = 1; im_r = 0
    status = READ_ERR

    call trimmed_bounds(text, l, r)
    if ( l > r ) return

    im_len = 0
    if ( present(im) ) im_len = len(im)

    if ( im_len == 0 ) then
      if ( (r - l < 2) .or. (text(l:l) /= "(") .or. (text(r:r) /= ")") ) return

      separator = COMMA
      if ( decimal == "COMMA" ) separator = SEMICOLON

      i = index(text(l+1:r-1), separator)
      if ( i == 0 ) return

      i = l + i
      re_l = l + 1; re_r = i - 1; im_l = i + 1; im_r = r - 1
      status = 0; return
    end if

    if ( r - l + 1 <= im_len ) return
    if ( text(r-im_len+1:r) /= im ) return

    r = r - im_len

    do i = l + 1, r
      if ( (text(i:i) /= "+") .and. ((fmt == "z") .or. (text(i:i) /= "-")) ) cycle
      if ( (fmt /= "z") .and. (index("eEdDqQ", text(i-1:i-1)) /= 0) ) cycle

      re_l = l; re_r = i - 1; im_r = r

      im_l = i
      if ( (fmt == "z") .or. (text(i:i) == "+") ) im_l = i + 1

      status = 0; return
    end do
  end subroutine split_complex

  pure subroutine parse_int_i64(text, fmt, value, status)
    character(len=*), intent(in)  :: text, fmt
    integer(i64),   intent(out) :: value
    integer,          intent(out) :: status

    integer(i64) :: number

    call parse_integer(text, fmt, int(bit_size(value)), number, status)
    value = int(number, i64)
  end subroutine parse_int_i64

  pure subroutine parse_int_i32(text, fmt, value, status)
    character(len=*), intent(in)  :: text, fmt
    integer(i32),   intent(out) :: value
    integer,          intent(out) :: status

    integer(i64) :: number

    call parse_integer(text, fmt, int(bit_size(value)), number, status)
    value = int(number, i32)
  end subroutine parse_int_i32

  pure subroutine parse_int_i16(text, fmt, value, status)
    character(len=*), intent(in)  :: text, fmt
    integer(i16),   intent(out) :: value
    integer,          intent(out) :: status

    integer(i64) :: number

    call parse_integer(text, fmt, int(bit_size(value)), number, status)
    value = int(number, i16)
  end subroutine parse_int_i16

  pure subroutine parse_int_i8(text, fmt, value, status)
    character(len=*), intent(in)  :: text, fmt
    integer(i8),   intent(out) :: value
    integer,          intent(out) :: status

    integer(i64) :: number

    call parse_integer(text, fmt, int(bit_size(value)), number, status)
    value = int(number, i8)
  end subroutine parse_int_i8


#ifdef IOFL_HAS_R128
  pure subroutine parse_real_r128(text, decimal, fmt, value, status)
    character(len=*), intent(in)  :: text, decimal, fmt
    real(r128),        intent(out) :: value
    integer,          intent(out) :: status

    character(len=48) :: field
    character(len=1)  :: mark
    integer           :: l, r, done

    value = 0e0_r128

    if ( fmt == "z" ) then
      call hex_bounds(text, 32, l, r, status)
      if ( status /= 0 ) return

      read(unit=text(l:r), fmt="(z100)", iostat=status) value

      if ( status /= 0 ) then
        value = 0e0_r128; status = READ_ERR
      end if

      return
    end if

    mark = POINT
    if ( decimal == "COMMA" ) mark = COMMA

    call quick_real(text, mark, field, value, done)

    if ( done == READ_DONE ) then
      status = 0; return
    end if

    if ( done == READ_LATER ) then
      read(unit=field, fmt="(f48.0)", iostat=status) value

      if ( status == 0 ) then
        if ( ieee_is_finite(value) ) return
      end if
    end if

    ! Whatever is left, such as an exponent of several digits, which gfortran accepts only in list-directed input
    call trimmed_bounds(text, l, r)

    if ( .not. is_real_text(text(l:r), decimal) ) then
      value = 0e0_r128; status = READ_ERR; return
    end if

    read(unit=text(l:r), fmt=*, decimal=decimal, iostat=status) value

    if ( status == 0 ) then
      if ( overflowed(value, text(l:r)) ) status = READ_ERR
    end if

    if ( status /= 0 ) then
      value = 0e0_r128; status = READ_ERR
    end if
  end subroutine parse_real_r128
#endif

  pure subroutine parse_real_r64(text, decimal, fmt, value, status)
    character(len=*), intent(in)  :: text, decimal, fmt
    real(r64),        intent(out) :: value
    integer,          intent(out) :: status

    integer(i64)      :: number
    character(len=32) :: field
    character(len=1)  :: mark
    integer           :: l, r, done

    value = 0e0_r64

    if ( fmt == "z" ) then
      call parse_int_i64(text, "z", number, status)
      if ( status == 0 ) value = transfer(source=number, mold=value)

      return
    end if

    mark = POINT
    if ( decimal == "COMMA" ) mark = COMMA

    call quick_real(text, mark, field, value, done)

    if ( done == READ_DONE ) then
      status = 0; return
    end if

    if ( done == READ_LATER ) then
      read(unit=field, fmt="(f32.0)", iostat=status) value

      if ( status == 0 ) then
        if ( ieee_is_finite(value) ) return
      end if
    end if

    ! Whatever is left, such as an exponent of several digits, which gfortran accepts only in list-directed input
    call trimmed_bounds(text, l, r)

    if ( .not. is_real_text(text(l:r), decimal) ) then
      value = 0e0_r64; status = READ_ERR; return
    end if

    read(unit=text(l:r), fmt=*, decimal=decimal, iostat=status) value

    if ( status == 0 ) then
      if ( overflowed(value, text(l:r)) ) status = READ_ERR
    end if

    if ( status /= 0 ) then
      value = 0e0_r64; status = READ_ERR
    end if
  end subroutine parse_real_r64

  pure subroutine parse_real_r32(text, decimal, fmt, value, status)
    character(len=*), intent(in)  :: text, decimal, fmt
    real(r32),        intent(out) :: value
    integer,          intent(out) :: status

    integer(i32)      :: number
    character(len=32) :: field
    character(len=1)  :: mark
    integer           :: l, r, done

    value = 0e0_r32

    if ( fmt == "z" ) then
      call parse_int_i32(text, "z", number, status)
      if ( status == 0 ) value = transfer(source=number, mold=value)

      return
    end if

    mark = POINT
    if ( decimal == "COMMA" ) mark = COMMA

    call quick_real(text, mark, field, value, done)

    if ( done == READ_DONE ) then
      status = 0; return
    end if

    if ( done == READ_LATER ) then
      read(unit=field, fmt="(f32.0)", iostat=status) value

      if ( status == 0 ) then
        if ( ieee_is_finite(value) ) return
      end if
    end if

    ! Whatever is left, such as an exponent of several digits, which gfortran accepts only in list-directed input
    call trimmed_bounds(text, l, r)

    if ( .not. is_real_text(text(l:r), decimal) ) then
      value = 0e0_r32; status = READ_ERR; return
    end if

    read(unit=text(l:r), fmt=*, decimal=decimal, iostat=status) value

    if ( status == 0 ) then
      if ( overflowed(value, text(l:r)) ) status = READ_ERR
    end if

    if ( status /= 0 ) then
      value = 0e0_r32; status = READ_ERR
    end if
  end subroutine parse_real_r32

#ifdef IOFL_HAS_R128
  pure function overflowed_r128(value, text) result(overflow)
    !-------------------------------------------------------------------------------------------------------------------
    !! Finds whether `text`, which `is_real_text` accepts and which was read as `value`, is a finite number too large
    !! for the kind. The standard leaves this to the compiler: gfortran reads infinity, and ifx and flang give an error.
    !! Only "Inf" and "Infinity" have an "i" in their first two characters, after an optional sign.
    !-------------------------------------------------------------------------------------------------------------------
    real(r128),        intent(in) :: value
    character(len=*), intent(in) :: text
    logical                      :: overflow

    overflow = .false.
    if ( ieee_is_finite(value) ) return
    if ( ieee_is_nan(value) ) return

    overflow = scan(text(:min(len(text), 2)), "iI") == 0
  end function overflowed_r128
#endif

  pure function overflowed_r64(value, text) result(overflow)
    !-------------------------------------------------------------------------------------------------------------------
    !! Finds whether `text`, which `is_real_text` accepts and which was read as `value`, is a finite number too large
    !! for the kind. The standard leaves this to the compiler: gfortran reads infinity, and ifx and flang give an error.
    !! Only "Inf" and "Infinity" have an "i" in their first two characters, after an optional sign.
    !-------------------------------------------------------------------------------------------------------------------
    real(r64),        intent(in) :: value
    character(len=*), intent(in) :: text
    logical                      :: overflow

    overflow = .false.
    if ( ieee_is_finite(value) ) return
    if ( ieee_is_nan(value) ) return

    overflow = scan(text(:min(len(text), 2)), "iI") == 0
  end function overflowed_r64

  pure function overflowed_r32(value, text) result(overflow)
    !-------------------------------------------------------------------------------------------------------------------
    !! Finds whether `text`, which `is_real_text` accepts and which was read as `value`, is a finite number too large
    !! for the kind. The standard leaves this to the compiler: gfortran reads infinity, and ifx and flang give an error.
    !! Only "Inf" and "Infinity" have an "i" in their first two characters, after an optional sign.
    !-------------------------------------------------------------------------------------------------------------------
    real(r32),        intent(in) :: value
    character(len=*), intent(in) :: text
    logical                      :: overflow

    overflow = .false.
    if ( ieee_is_finite(value) ) return
    if ( ieee_is_nan(value) ) return

    overflow = scan(text(:min(len(text), 2)), "iI") == 0
  end function overflowed_r32

#ifdef IOFL_HAS_R128
  pure subroutine parse_complex_c128(text, decimal, fmt, im, value, status)
    character(len=*), intent(in)           :: text, decimal, fmt
    character(len=*), intent(in), optional :: im
    complex(r128),     intent(out)          :: value
    integer,          intent(out)          :: status

    real(r128) :: re_part, im_part
    integer   :: re_l, re_r, im_l, im_r

    value = (0e0_r128,0e0_r128)

    call split_complex(text, decimal, fmt, im, re_l, re_r, im_l, im_r, status)
    if ( status /= 0 ) return

    call parse_real_r128(text(re_l:re_r), decimal, fmt, re_part, status)
    if ( status /= 0 ) return

    call parse_real_r128(text(im_l:im_r), decimal, fmt, im_part, status)
    if ( status == 0 ) value = cmplx(re_part, im_part, kind=r128)
  end subroutine parse_complex_c128
#endif

  pure subroutine parse_complex_c64(text, decimal, fmt, im, value, status)
    character(len=*), intent(in)           :: text, decimal, fmt
    character(len=*), intent(in), optional :: im
    complex(r64),     intent(out)          :: value
    integer,          intent(out)          :: status

    real(r64) :: re_part, im_part
    integer   :: re_l, re_r, im_l, im_r

    value = (0e0_r64,0e0_r64)

    call split_complex(text, decimal, fmt, im, re_l, re_r, im_l, im_r, status)
    if ( status /= 0 ) return

    call parse_real_r64(text(re_l:re_r), decimal, fmt, re_part, status)
    if ( status /= 0 ) return

    call parse_real_r64(text(im_l:im_r), decimal, fmt, im_part, status)
    if ( status == 0 ) value = cmplx(re_part, im_part, kind=r64)
  end subroutine parse_complex_c64

  pure subroutine parse_complex_c32(text, decimal, fmt, im, value, status)
    character(len=*), intent(in)           :: text, decimal, fmt
    character(len=*), intent(in), optional :: im
    complex(r32),     intent(out)          :: value
    integer,          intent(out)          :: status

    real(r32) :: re_part, im_part
    integer   :: re_l, re_r, im_l, im_r

    value = (0e0_r32,0e0_r32)

    call split_complex(text, decimal, fmt, im, re_l, re_r, im_l, im_r, status)
    if ( status /= 0 ) return

    call parse_real_r32(text(re_l:re_r), decimal, fmt, re_part, status)
    if ( status /= 0 ) return

    call parse_real_r32(text(im_l:im_r), decimal, fmt, im_part, status)
    if ( status == 0 ) value = cmplx(re_part, im_part, kind=r32)
  end subroutine parse_complex_c32


#ifdef IOFL_HAS_R128
  pure subroutine quick_real_r128(text, mark, field, value, done)
    !-------------------------------------------------------------------------------------------------------------------
    !! Reads `text` if that takes no more than one rounding. Digits and a power of ten that are both exact in a real
    !! kind give the correctly rounded value with one multiplication or division (Clinger, 1990). Another decimal
    !! number that fits is copied to `field`, with a point as its decimal mark, to be read later. Anything else has to
    !! be read alone.
    !-------------------------------------------------------------------------------------------------------------------
    character(len=*), intent(in)    :: text
    character(len=1), intent(in)    :: mark
    character(len=*), intent(inout) :: field
    real(r128),        intent(out)   :: value
    integer,          intent(out)   :: done

    integer                 :: i
    integer(i64), parameter :: MOST_DIGITS = 2_i64**53
    real(r128),    parameter :: POWERS(0:22) = [(10e0_r128**i, i = 0, 22)]

    real(r128)    :: number
    integer(i64) :: digits
    integer      :: l, r, mark_at, power
    logical      :: negative, valid, exact

    value = 0e0_r128; done = READ_ALONE

    call scan_decimal(text, mark, l, r, mark_at, digits, power, negative, valid, exact)

    if ( .not. valid ) then
      if ( (r - l) > 8 ) return

      select case ( lowercase(text(l:r)) )
        case ( "nan" );                              value = ieee_value(value, ieee_quiet_nan)
        case ( "inf", "+inf", "infinity", "+infinity" ); value = ieee_value(value, ieee_positive_inf)
        case ( "-inf", "-infinity" );                value = ieee_value(value, ieee_negative_inf)
        case default; return
      end select

      done = READ_DONE; return
    end if

    if ( exact ) then
      do while ( digits > MOST_DIGITS )
        if ( mod(digits, 10_i64) /= 0_i64 ) exit
        digits = digits/10_i64; power = power + 1
      end do

      if ( (digits == 0_i64) .or. (power == 0) ) then
        value = real(digits, r128); done = READ_DONE
        if ( negative ) value = -value
        return
      end if

      if ( (digits <= MOST_DIGITS) .and. (abs(power) <= 22) ) then
        number = real(digits, r128)

        if ( power < 0 ) then
          number = number/POWERS(-power)
        else
          number = number*POWERS(power)
        end if

        value = number; done = READ_DONE
        if ( negative ) value = -value
        return
      end if
    end if

    if ( r - l + 1 > len(field) ) return

    field = text(l:r)
    if ( mark_at > 0 ) field(mark_at-l+1:mark_at-l+1) = POINT
    done = READ_LATER
  end subroutine quick_real_r128
#endif

  pure subroutine quick_real_r64(text, mark, field, value, done)
    !-------------------------------------------------------------------------------------------------------------------
    !! Reads `text` if that takes no more than one rounding. Digits and a power of ten that are both exact in a real
    !! kind give the correctly rounded value with one multiplication or division (Clinger, 1990). Another decimal
    !! number that fits is copied to `field`, with a point as its decimal mark, to be read later. Anything else has to
    !! be read alone.
    !-------------------------------------------------------------------------------------------------------------------
    character(len=*), intent(in)    :: text
    character(len=1), intent(in)    :: mark
    character(len=*), intent(inout) :: field
    real(r64),        intent(out)   :: value
    integer,          intent(out)   :: done

    integer                 :: i
    integer(i64), parameter :: MOST_DIGITS = 2_i64**53
    real(r64),    parameter :: POWERS(0:22) = [(10e0_r64**i, i = 0, 22)]

    real(r64)    :: number
    integer(i64) :: digits
    integer      :: l, r, mark_at, power
    logical      :: negative, valid, exact

    value = 0e0_r64; done = READ_ALONE

    call scan_decimal(text, mark, l, r, mark_at, digits, power, negative, valid, exact)

    if ( .not. valid ) then
      if ( (r - l) > 8 ) return

      select case ( lowercase(text(l:r)) )
        case ( "nan" );                              value = ieee_value(value, ieee_quiet_nan)
        case ( "inf", "+inf", "infinity", "+infinity" ); value = ieee_value(value, ieee_positive_inf)
        case ( "-inf", "-infinity" );                value = ieee_value(value, ieee_negative_inf)
        case default; return
      end select

      done = READ_DONE; return
    end if

    if ( exact ) then
      do while ( digits > MOST_DIGITS )
        if ( mod(digits, 10_i64) /= 0_i64 ) exit
        digits = digits/10_i64; power = power + 1
      end do

      if ( (digits == 0_i64) .or. (power == 0) ) then
        value = real(digits, r64); done = READ_DONE
        if ( negative ) value = -value
        return
      end if

      if ( (digits <= MOST_DIGITS) .and. (abs(power) <= 22) ) then
        number = real(digits, r64)

        if ( power < 0 ) then
          number = number/POWERS(-power)
        else
          number = number*POWERS(power)
        end if

        value = number; done = READ_DONE
        if ( negative ) value = -value
        return
      end if
    end if

    if ( r - l + 1 > len(field) ) return

    field = text(l:r)
    if ( mark_at > 0 ) field(mark_at-l+1:mark_at-l+1) = POINT
    done = READ_LATER
  end subroutine quick_real_r64

  pure subroutine quick_real_r32(text, mark, field, value, done)
    !-------------------------------------------------------------------------------------------------------------------
    !! Reads `text` if that takes no more than one rounding. Digits and a power of ten that are both exact in a real
    !! kind give the correctly rounded value with one multiplication or division (Clinger, 1990). Another decimal
    !! number that fits is copied to `field`, with a point as its decimal mark, to be read later. Anything else has to
    !! be read alone.
    !-------------------------------------------------------------------------------------------------------------------
    character(len=*), intent(in)    :: text
    character(len=1), intent(in)    :: mark
    character(len=*), intent(inout) :: field
    real(r32),        intent(out)   :: value
    integer,          intent(out)   :: done

    integer                 :: i
    integer(i64), parameter :: MOST_DIGITS = 2_i64**53
    real(r64),    parameter :: POWERS(0:22) = [(10e0_r64**i, i = 0, 22)]
    integer(i64), parameter :: LOST_BITS = 2_i64**29 - 1_i64, TIE = 2_i64**28

    real(r64)    :: number
    integer(i64) :: digits
    integer      :: l, r, mark_at, power
    logical      :: negative, valid, exact

    value = 0e0_r32; done = READ_ALONE

    call scan_decimal(text, mark, l, r, mark_at, digits, power, negative, valid, exact)

    if ( .not. valid ) then
      if ( (r - l) > 8 ) return

      select case ( lowercase(text(l:r)) )
        case ( "nan" );                              value = ieee_value(value, ieee_quiet_nan)
        case ( "inf", "+inf", "infinity", "+infinity" ); value = ieee_value(value, ieee_positive_inf)
        case ( "-inf", "-infinity" );                value = ieee_value(value, ieee_negative_inf)
        case default; return
      end select

      done = READ_DONE; return
    end if

    if ( exact ) then
      do while ( digits > MOST_DIGITS )
        if ( mod(digits, 10_i64) /= 0_i64 ) exit
        digits = digits/10_i64; power = power + 1
      end do

      if ( (digits == 0_i64) .or. (power == 0) ) then
        value = real(digits, r32); done = READ_DONE
        if ( negative ) value = -value
        return
      end if

      if ( (digits <= MOST_DIGITS) .and. (abs(power) <= 22) ) then
        number = real(digits, r64)

        if ( power < 0 ) then
          number = number/POWERS(-power)
        else
          number = number*POWERS(power)
        end if


        ! Rounding again, to real32, is right unless the first rounding gave a number halfway between two of them. It's
        ! right even then if there was nothing to round: a product below 2**53, or a quotient that multiplies back to
        ! `digits`, which is exact for 25 bits times a power of ten up to 10**12.
        exact = (iand(transfer(number, 0_i64), LOST_BITS) /= TIE)

        if ( .not. exact ) then
          if ( power > 0 ) then
            exact = (number <= real(MOST_DIGITS, r64))
          else if ( power >= -12 ) then
            exact = (number*POWERS(-power) == real(digits, r64))
          end if
        end if

        if ( exact ) then
          value = real(number, r32); done = READ_DONE
          if ( negative ) value = -value
          return
        end if
      end if
    end if

    if ( r - l + 1 > len(field) ) return

    field = text(l:r)
    if ( mark_at > 0 ) field(mark_at-l+1:mark_at-l+1) = POINT
    done = READ_LATER
  end subroutine quick_real_r32

#ifdef IOFL_HAS_R128
  pure subroutine read_alone_c128(text, cells, row, col, decimal, fmt, im, value, bad)
    !-------------------------------------------------------------------------------------------------------------------
    !! Reads one cell as `cast` does, except that a blank cell is NaN. If it isn't a number, `bad` takes note of it.
    !-------------------------------------------------------------------------------------------------------------------
    character(len=*), intent(in)    :: text
    type(cell_table), intent(in)    :: cells
    integer,          intent(in)    :: row, col
    character(len=*), intent(in)    :: decimal, fmt, im
    complex(r128),     intent(out)   :: value
    integer,          intent(inout) :: bad(2)

    type(String) :: cell
    integer      :: l, r, status

    call get_cell(text, cells, row, col, cell)
    call trimmed_bounds(cell%buf(:cell%n), l, r)

    if ( l > r ) then
      value = cmplx(ieee_value(0e0_r128, ieee_quiet_nan), ieee_value(0e0_r128, ieee_quiet_nan), kind=r128)
      return
    end if

    call parse_complex_c128(cell%buf(:cell%n), decimal, fmt, im, value, status)
    if ( status /= 0 ) call note_bad(row, col, bad)
  end subroutine read_alone_c128
#endif

  pure subroutine read_alone_c64(text, cells, row, col, decimal, fmt, im, value, bad)
    !-------------------------------------------------------------------------------------------------------------------
    !! Reads one cell as `cast` does, except that a blank cell is NaN. If it isn't a number, `bad` takes note of it.
    !-------------------------------------------------------------------------------------------------------------------
    character(len=*), intent(in)    :: text
    type(cell_table), intent(in)    :: cells
    integer,          intent(in)    :: row, col
    character(len=*), intent(in)    :: decimal, fmt, im
    complex(r64),     intent(out)   :: value
    integer,          intent(inout) :: bad(2)

    type(String) :: cell
    integer      :: l, r, status

    call get_cell(text, cells, row, col, cell)
    call trimmed_bounds(cell%buf(:cell%n), l, r)

    if ( l > r ) then
      value = cmplx(ieee_value(0e0_r64, ieee_quiet_nan), ieee_value(0e0_r64, ieee_quiet_nan), kind=r64)
      return
    end if

    call parse_complex_c64(cell%buf(:cell%n), decimal, fmt, im, value, status)
    if ( status /= 0 ) call note_bad(row, col, bad)
  end subroutine read_alone_c64

  pure subroutine read_alone_c32(text, cells, row, col, decimal, fmt, im, value, bad)
    !-------------------------------------------------------------------------------------------------------------------
    !! Reads one cell as `cast` does, except that a blank cell is NaN. If it isn't a number, `bad` takes note of it.
    !-------------------------------------------------------------------------------------------------------------------
    character(len=*), intent(in)    :: text
    type(cell_table), intent(in)    :: cells
    integer,          intent(in)    :: row, col
    character(len=*), intent(in)    :: decimal, fmt, im
    complex(r32),     intent(out)   :: value
    integer,          intent(inout) :: bad(2)

    type(String) :: cell
    integer      :: l, r, status

    call get_cell(text, cells, row, col, cell)
    call trimmed_bounds(cell%buf(:cell%n), l, r)

    if ( l > r ) then
      value = cmplx(ieee_value(0e0_r32, ieee_quiet_nan), ieee_value(0e0_r32, ieee_quiet_nan), kind=r32)
      return
    end if

    call parse_complex_c32(cell%buf(:cell%n), decimal, fmt, im, value, status)
    if ( status /= 0 ) call note_bad(row, col, bad)
  end subroutine read_alone_c32

#ifdef IOFL_HAS_R128
  pure subroutine read_alone_r128(text, cells, row, col, decimal, fmt, value, bad)
    !-------------------------------------------------------------------------------------------------------------------
    !! Reads one cell as `cast` does, except that a blank cell is NaN. If it isn't a number, `bad` takes note of it.
    !-------------------------------------------------------------------------------------------------------------------
    character(len=*), intent(in)    :: text
    type(cell_table), intent(in)    :: cells
    integer,          intent(in)    :: row, col
    character(len=*), intent(in)    :: decimal, fmt
    real(r128),        intent(out)   :: value
    integer,          intent(inout) :: bad(2)

    type(String) :: cell
    integer      :: l, r, status

    call get_cell(text, cells, row, col, cell)
    call trimmed_bounds(cell%buf(:cell%n), l, r)

    if ( l > r ) then
      value = ieee_value(0e0_r128, ieee_quiet_nan)
      return
    end if

    call parse_real_r128(cell%buf(:cell%n), decimal, fmt, value, status)
    if ( status /= 0 ) call note_bad(row, col, bad)
  end subroutine read_alone_r128
#endif

  pure subroutine read_alone_r64(text, cells, row, col, decimal, fmt, value, bad)
    !-------------------------------------------------------------------------------------------------------------------
    !! Reads one cell as `cast` does, except that a blank cell is NaN. If it isn't a number, `bad` takes note of it.
    !-------------------------------------------------------------------------------------------------------------------
    character(len=*), intent(in)    :: text
    type(cell_table), intent(in)    :: cells
    integer,          intent(in)    :: row, col
    character(len=*), intent(in)    :: decimal, fmt
    real(r64),        intent(out)   :: value
    integer,          intent(inout) :: bad(2)

    type(String) :: cell
    integer      :: l, r, status

    call get_cell(text, cells, row, col, cell)
    call trimmed_bounds(cell%buf(:cell%n), l, r)

    if ( l > r ) then
      value = ieee_value(0e0_r64, ieee_quiet_nan)
      return
    end if

    call parse_real_r64(cell%buf(:cell%n), decimal, fmt, value, status)
    if ( status /= 0 ) call note_bad(row, col, bad)
  end subroutine read_alone_r64

  pure subroutine read_alone_r32(text, cells, row, col, decimal, fmt, value, bad)
    !-------------------------------------------------------------------------------------------------------------------
    !! Reads one cell as `cast` does, except that a blank cell is NaN. If it isn't a number, `bad` takes note of it.
    !-------------------------------------------------------------------------------------------------------------------
    character(len=*), intent(in)    :: text
    type(cell_table), intent(in)    :: cells
    integer,          intent(in)    :: row, col
    character(len=*), intent(in)    :: decimal, fmt
    real(r32),        intent(out)   :: value
    integer,          intent(inout) :: bad(2)

    type(String) :: cell
    integer      :: l, r, status

    call get_cell(text, cells, row, col, cell)
    call trimmed_bounds(cell%buf(:cell%n), l, r)

    if ( l > r ) then
      value = ieee_value(0e0_r32, ieee_quiet_nan)
      return
    end if

    call parse_real_r32(cell%buf(:cell%n), decimal, fmt, value, status)
    if ( status /= 0 ) call note_bad(row, col, bad)
  end subroutine read_alone_r32

end submodule io_internal
