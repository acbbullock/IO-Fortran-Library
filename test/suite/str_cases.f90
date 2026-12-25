module str_cases
  !---------------------------------------------------------------------------------------------------------------------
  !! `str` and `String`: number formatting, special and extreme values, rounding, and locales.
  !---------------------------------------------------------------------------------------------------------------------
  use, intrinsic :: iso_fortran_env, only: real32, real64
  use, intrinsic :: ieee_arithmetic, only: ieee_value, ieee_quiet_nan, ieee_positive_inf, ieee_is_negative
  use io_fortran_lib, only: cast, str, operator(==), operator(+), operator(<), operator(>)
  use test_support, only: test_suite, STOPS, check, expect_equal
  implicit none (type, external)
  private

  public :: register_str

contains

  subroutine register_str(suite)
    type(test_suite), intent(inout) :: suite

    call suite%group("str")
    call suite%add("str_invalid_fmt", str_invalid_fmt, expect=STOPS)
    call suite%add("str_invalid_locale", str_invalid_locale, expect=STOPS)
    call suite%add("eu_zero_str_real", eu_zero_str_real)
    call suite%add("eu_zero_str_complex", eu_zero_str_complex)
    call suite%add("nan_str", nan_str)
    call suite%add("nan_str_fmt_f", nan_str_fmt_f)
    call suite%add("inf_str_decimals", inf_str_decimals)
    call suite%add("inf_str_fmt_f", inf_str_fmt_f)
    call suite%add("huge_str_fmt_f", huge_str_fmt_f)
    call suite%add("large_str_fmt_f", large_str_fmt_f)
    call suite%add("negative_zero_hex", negative_zero_hex)
    call suite%add("tiny_str_fmt_f", tiny_str_fmt_f)
    call suite%add("decimals_round_fmt_e", decimals_round_fmt_e)
    call suite%add("decimals_round_fmt_f", decimals_round_fmt_f)
    call suite%add("digits_same_for_negative", digits_same_for_negative)
    call suite%add("complex_zero_part_fmt_f", complex_zero_part_fmt_f)
    call suite%add("str_exact_digits", str_exact_digits)
    call suite%add("str_matches_write", str_matches_write)
  end subroutine register_str

  subroutine str_invalid_fmt()
    write(*,"(a)") str(1.5, fmt="q")
  end subroutine str_invalid_fmt

  subroutine str_invalid_locale()
    write(*,"(a)") str(1.5, locale="JP")
  end subroutine str_invalid_locale

  subroutine eu_zero_str_real()
    call check(index(str(0.0, locale="EU"), ".") == 0, "A comma locale should not write a period.")
    call check(index(str(0.0_real64, fmt="f", locale="EU"), ".") == 0, "A comma locale should not write a period.")
  end subroutine eu_zero_str_real

  subroutine eu_zero_str_complex()
    call check(index(str((0.0,1.0), locale="EU"), ".") == 0, "A comma locale should not write a period.")
  end subroutine eu_zero_str_complex

  subroutine nan_str()
    real(real64) :: x

    x = ieee_value(x, ieee_quiet_nan)
    call check(trim(adjustl(str(x))) == "NaN", "NaN should be written as NaN.")
  end subroutine nan_str

  subroutine nan_str_fmt_f()
    real(real64) :: x

    x = ieee_value(x, ieee_quiet_nan)
    call check(trim(adjustl(str(x, fmt="f"))) == "NaN", "NaN should be written as NaN.")
  end subroutine nan_str_fmt_f

  subroutine inf_str_decimals()
    real(real64) :: x

    x = ieee_value(x, ieee_positive_inf)
    call check(index(str(x, decimals=3), "Inf") > 0, "Infinity should be written as such.")
  end subroutine inf_str_decimals

  subroutine inf_str_fmt_f()
    real(real64) :: x

    x = ieee_value(x, ieee_positive_inf)
    call check(index(str(x, fmt="f"), "Inf") > 0, "Infinity should be written as such.")
  end subroutine inf_str_fmt_f

  subroutine huge_str_fmt_f()
    real(real64) :: y

    call read_back(str(huge(1.0_real64), fmt="f"), y)
    call check(abs(y/huge(1.0_real64) - 1.0_real64) < 1e-10_real64, "The value should be written in full.")
  end subroutine huge_str_fmt_f

  subroutine large_str_fmt_f()
    real(real64) :: y

    call read_back(str(1e120_real64, fmt="f"), y)
    call check(abs(y/1e120_real64 - 1.0_real64) < 1e-10_real64, "The value should be written in full.")
  end subroutine large_str_fmt_f

  subroutine negative_zero_hex()
    real(real64) :: y

    call cast(str(-0.0_real64, fmt="z"), into=y, fmt="z")
    call check(ieee_is_negative(y), "The sign of zero should survive a hexadecimal round trip.")
  end subroutine negative_zero_hex

  subroutine tiny_str_fmt_f()
    real(real64) :: y

    call read_back(str(1e-300_real64, fmt="f"), y)
    call check(abs(y/1e-300_real64 - 1.0_real64) < 1e-10_real64, "The value should be written in full.")
    call read_back(str(-1e-300_real64, fmt="f"), y)
    call check(abs(y/1e-300_real64 + 1.0_real64) < 1e-10_real64, "The sign should be kept.")
    call check(index(str(1e-300_real64, fmt="f", locale="EU"), ",") == 2, "A comma locale should write a comma.")
    call check(len(str(1e-300_real64, fmt="f", decimals=250)) == 252, "Decimals should set the length.")
  end subroutine tiny_str_fmt_f

  subroutine decimals_round_fmt_e()
    call expect_equal(str(1.999_real64, fmt="e", decimals=2), "2.00e+000", "Decimals should round.")
    call expect_equal(str(9.999_real64, fmt="e", decimals=2), "1.00e+001", "Rounding should carry into the exponent.")
    call expect_equal(str(1.994_real64, fmt="e", decimals=2), "1.99e+000", "Decimals should round down when closer.")
  end subroutine decimals_round_fmt_e

  subroutine decimals_round_fmt_f()
    call expect_equal(str(0.999_real64, fmt="f", decimals=2), "1.00", "Decimals should round.")
    call expect_equal(str(999.999_real64, fmt="f", decimals=2), "1000.00", "Rounding should add a digit.")
    call expect_equal(str(-0.999_real64, fmt="f", decimals=2), "-1.00", "Rounding should keep the sign.")
    call expect_equal(str(0.994_real64, fmt="f", decimals=2), "0.99", "Decimals should round down when closer.")
  end subroutine decimals_round_fmt_f

  subroutine digits_same_for_negative()
    call check(str(-5.0_real64, fmt="f") == "-"//str(5.0_real64, fmt="f"), "The sign should not change the digits.")
  end subroutine digits_same_for_negative

  subroutine complex_zero_part_fmt_f()
    call check(str((1.0_real64,0.0_real64), fmt="f") == "("//str(1.0_real64, fmt="f")//",0.0)", "Zero imag part.")
    call check(str((0.0_real64,1.0_real64), fmt="f") == "(0.0,"//str(1.0_real64, fmt="f")//")", "Zero real part.")
  end subroutine complex_zero_part_fmt_f

  subroutine str_exact_digits()
    !! Numbers whose digits are known: at the ends of the range, at powers of ten, and rounded up to one.
    call expect_equal(str(2.2250738585072014e-308_real64), "2.22507385850720138e-308", "The smallest normal number.")
    call expect_equal(str(1.7976931348623157e308_real64), "1.79769313486231571e+308", "The largest number.")
    call expect_equal(str(0.1_real64), "1.00000000000000006e-001", "0.1.")
    call expect_equal(str(-1.0_real64/3.0_real64), "-3.33333333333333315e-001", "-1/3.")
    call expect_equal(str(1.0e23_real64), "9.99999999999999916e+022", "1e23, which is below 10**23.")
    call expect_equal(str(9.999_real64, decimals=2), "1.00e+001", "Rounded up to a power of ten.")
    call expect_equal(str(9.999_real64, fmt="f", decimals=2), "10.00", 'Rounded up with fmt="f".')
    call expect_equal(str(0.004_real64, fmt="f", decimals=2), "0.00", "Rounded down to zero.")
    call expect_equal(str(7.0e-23_real64, decimals=0), "7.e-023", "One digit.")
    call expect_equal(str(1000.0_real64, fmt="f"), "1000.00000000000000", 'A power of ten with fmt="f".')
    call expect_equal(str(123456789012345680.0_real64, fmt="f"), "123456789012345680.", "No decimals left.")
    call expect_equal(str(0.1_real32), "1.00000001e-01", "0.1 in real32.")
    call expect_equal(str(3.4028235e38_real32), "3.40282347e+38", "The largest real32 number.")
  end subroutine str_exact_digits

  subroutine str_matches_write()
    !! The library finds the digits of `real32` and `real64` numbers itself, with a table of powers of ten. They must be
    !! the ones that the compiler writes, for every exponent.
    real(real64) :: x
    real(real32) :: y
    integer      :: e, i

    do e = minexponent(x) - 1, maxexponent(x) - 1
      do i = 0, 2
        x = scale(1.0_real64 + i*0.31830988618379067_real64, e)

        if ( str(x) /= written(x, "(es28.17e3)") ) then
          call check(.false., "str gave "//str(x)//", and write gave "//written(x, "(es28.17e3)")); return
        end if

        if ( str(x, decimals=6) /= written(x, "(es28.6e3)") ) then
          call check(.false., "str gave "//str(x, decimals=6)//", and write gave "//written(x, "(es28.6e3)")); return
        end if
      end do
    end do

    do e = minexponent(y) - 1, maxexponent(y) - 1
      do i = 0, 2
        y = scale(1.0_real32 + i*0.318309886_real32, e)
        call expect_equal(str(y), written(real(y, kind=real64), "(es28.8e2)"), "real32")
      end do
    end do
  end subroutine str_matches_write

  function written(x, fmt) result(text)
    real(real64),     intent(in)  :: x
    character(len=*), intent(in)  :: fmt
    character(len=:), allocatable :: text

    character(len=28) :: field
    integer           :: i

    write(unit=field, fmt=fmt) x
    i = index(field, "E")
    field(i:i) = "e"
    text = trim(adjustl(field))
  end function written

  subroutine read_back(text, value)
    character(len=*), intent(in)  :: text
    real(real64),     intent(out) :: value

    integer :: status

    read(text, *, iostat=status) value
    call expect_equal(status, 0, "The text should be a number: "//text)
  end subroutine read_back
end module str_cases
