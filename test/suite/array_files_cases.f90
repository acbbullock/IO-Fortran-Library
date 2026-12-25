module array_files_cases
  !---------------------------------------------------------------------------------------------------------------------
  !! `to_file` and `from_file` with text files: errors, empty cells, quoting, and round trips.
  !---------------------------------------------------------------------------------------------------------------------
  use, intrinsic :: iso_fortran_env, only: int8, int16, int32, int64, real32, real64, compiler_version
  use, intrinsic :: ieee_arithmetic, only: ieee_value, ieee_quiet_nan, ieee_is_nan, ieee_positive_inf, ieee_negative_inf
  use io_fortran_lib, only: String, str, cast, to_file, from_file, IOFL_LF, IOFL_CR, IOFL_TAB, IOFL_ARG_ERR, &
                            IOFL_READ_ERR, operator(==), operator(/=), operator(>)
  use test_support, only: test_suite, STOPS, check, expect_equal, scratch, write_raw, read_raw
  implicit none (type, external)
  private

  public :: register_array_files

contains

  subroutine register_array_files(suite)
    type(test_suite), intent(inout) :: suite

    call suite%group("array_files")
    call suite%add("from_file_missing", from_file_missing, expect=STOPS)
    call suite%add("from_file_bad_number_stat", from_file_bad_number_stat)
    call suite%add("from_file_bad_number", from_file_bad_number, expect=STOPS)
    call suite%add("from_file_bad_number_location", from_file_bad_number_location)
    call suite%add("from_file_overflow_location", from_file_overflow_location)
    call suite%add("from_file_many_cells_match_cast", from_file_many_cells_match_cast)
    call suite%add("from_file_many_cells_eu", from_file_many_cells_eu)
    call suite%add("from_file_many_complex_cells", from_file_many_complex_cells)
    call suite%add("from_file_exact_values", from_file_exact_values)
    call suite%add("from_file_integer_limits", from_file_integer_limits)
    call suite%add("from_file_quotes_inside_numbers", from_file_quotes_inside_numbers)
    call suite%add("from_file_bad_cell_int", from_file_bad_cell_int)
    call suite%add("from_file_quoted_numbers", from_file_quoted_numbers)
    call suite%add("from_file_crlf", from_file_crlf)
    call suite%add("from_file_no_final_newline", from_file_no_final_newline)
    call suite%add("from_file_empty_cell", from_file_empty_cell)
    call suite%add("from_file_empty_cell_header", from_file_empty_cell_header)
    call suite%add("from_file_empty_cell_hex", from_file_empty_cell_hex)
    call suite%add("from_file_empty_cell_complex", from_file_empty_cell_complex)
    call suite%add("from_file_empty_cell_integer", from_file_empty_cell_integer)
    call suite%add("from_file_pairs_no_final_newline", from_file_pairs_no_final_newline)
    call suite%add("from_file_pairs_crlf", from_file_pairs_crlf)
    call suite%add("from_file_pairs_wider_row", from_file_pairs_wider_row)
    call suite%add("from_file_pairs_not_closed", from_file_pairs_not_closed)
    call suite%add("from_file_pairs_header_quoted", from_file_pairs_header_quoted)
    call suite%add("from_file_uneven_rows", from_file_uneven_rows)
    call suite%add("to_file_complex_round_trip", to_file_complex_round_trip)
    call suite%add("eu_zero_file_round_trip", eu_zero_file_round_trip)
    call suite%add("us_zero_file_round_trip", us_zero_file_round_trip)
    call suite%add("nan_file_round_trip", nan_file_round_trip)
    call suite%add("tsv_real_round_trip", tsv_real_round_trip)
    call suite%add("tsv_integer_round_trip", tsv_integer_round_trip)
    call suite%add("tsv_eu_locale", tsv_eu_locale)
    call suite%add("tsv_explicit_delim", tsv_explicit_delim)
    call suite%add("tsv_upper_case_extension", tsv_upper_case_extension)
    call suite%add("column_names_real", column_names_real)
    call suite%add("column_names_quoted", column_names_quoted)
    call suite%add("column_names_rank1", column_names_rank1)
    call suite%add("column_names_integer", column_names_integer)
    call suite%add("column_names_complex", column_names_complex)
    call suite%add("column_names_tsv", column_names_tsv)
    call suite%add("to_file_many_long_headers", to_file_many_long_headers)
    call suite%add("column_names_header_true", column_names_header_true)
    call suite%add("column_names_header_false_stat", column_names_header_false_stat)
    call suite%add("column_names_npy_stat", column_names_npy_stat)
    call suite%add("logical_csv_round_trip", logical_csv_round_trip)
    call suite%add("logical_bit_format", logical_bit_format)
    call suite%add("logical_list_directed_forms", logical_list_directed_forms)
    call suite%add("logical_invalid_value_stat", logical_invalid_value_stat)
    call suite%add("logical_bit_rejects_tf_stat", logical_bit_rejects_tf_stat)
    call suite%add("logical_invalid_fmt_stat", logical_invalid_fmt_stat)
    call suite%add("logical_dat_stat", logical_dat_stat)
    call suite%add("string_csv_round_trip", string_csv_round_trip)
    call suite%add("string_rank1_round_trip", string_rank1_round_trip)
    call suite%add("chars_to_file", chars_to_file)
    call suite%add("string_npy_stat", string_npy_stat)
    call suite%add("to_file_matches_cast", to_file_matches_cast)
    call suite%add("to_file_matches_cast_rank1", to_file_matches_cast_rank1)
    call suite%add("to_file_matches_cast_complex", to_file_matches_cast_complex)
    call suite%add("to_file_matches_cast_other_formats", to_file_matches_cast_other_formats)
    call suite%add("to_file_matches_cast_edges", to_file_matches_cast_edges)
    call suite%add("to_file_matches_cast_integers", to_file_matches_cast_integers)
    call suite%add("to_file_quotes_numbers", to_file_quotes_numbers)
    call suite%add("to_file_empty_arrays", to_file_empty_arrays)
    call suite%add("to_file_larger_than_a_block", to_file_larger_than_a_block)
  end subroutine register_array_files

  subroutine from_file_missing()
    character(len=:), allocatable :: file
    real(real64), allocatable     :: v(:)

    file = scratch()

    call from_file(file//"_missing.csv", into=v)
  end subroutine from_file_missing

  subroutine from_file_bad_number_stat()
    character(len=:), allocatable :: file
    character(len=512)            :: msg
    integer                       :: st
    real(real64), allocatable     :: v(:)

    file = scratch(); st = 0; msg = ""

    call write_raw(file//".csv", "1.0"//IOFL_LF//"oops"//IOFL_LF)
    call from_file(file//".csv", into=v, stat=st, errmsg=msg)
    call check(st /= 0, "A bad number should be reported through stat.")
  end subroutine from_file_bad_number_stat

  subroutine from_file_bad_number()
    character(len=:), allocatable :: file
    real(real64), allocatable     :: v(:)

    file = scratch()

    call write_raw(file//".csv", "1.0"//IOFL_LF//"oops"//IOFL_LF)
    call from_file(file//".csv", into=v)
  end subroutine from_file_bad_number

  subroutine from_file_bad_number_location()
    character(len=:), allocatable :: file
    character(len=512)            :: msg
    integer                       :: st
    real(real64), allocatable     :: m2(:,:)

    file = scratch(); st = 0; msg = ""

    call write_raw(file//".csv", "1,2"//IOFL_LF//"3,oops"//IOFL_LF)
    call from_file(file//".csv", into=m2, stat=st, errmsg=msg)
    call check(st /= 0, "A bad number should be reported through stat.")
    call check(index(msg, "oops") > 0, "The message should name the text.")
    call check(index(msg, "row 2, column 2") > 0, "The message should name the location.")
  end subroutine from_file_bad_number_location

  subroutine from_file_overflow_location()
    !! A number too large for the kind is an error with its location on every compiler (#101), but "Inf" is a value.
    character(len=:), allocatable :: file
    character(len=512)            :: msg
    integer                       :: st
    real(real64), allocatable     :: m2(:,:)
    real(real32), allocatable     :: s2(:,:)

    file = scratch(); st = 0; msg = ""

    call write_raw(file//".csv", "1,Inf"//IOFL_LF//"-1e39,4"//IOFL_LF)

    call from_file(file//".csv", into=m2, stat=st, errmsg=msg)
    call check(st == 0, "Every number is in range for real64: "//trim(msg))
    call check((m2(1,2) > huge(m2)) .and. (m2(2,1) < -9e38_real64), "The values should be read.")

    call from_file(file//".csv", into=s2, stat=st, errmsg=msg)
    call check(st /= 0, "A number too large for real32 should be reported through stat.")
    call check(index(msg, "-1e39") > 0, "The message should name the text: "//trim(msg))
    call check(index(msg, "row 2, column 1") > 0, "The message should name the location: "//trim(msg))
  end subroutine from_file_overflow_location

  subroutine from_file_many_cells_match_cast()
    !! `from_file` reads many cells in one statement. Each cell should still read as `cast` reads it alone,
    !! across chunks, with blanks, padding, every accepted form, a number too large for the kind, and a bad cell.
    integer, parameter            :: NROWS = 700
    character(len=:), allocatable :: file, content
    character(len=512)            :: msg
    type(String)                  :: texts(NROWS,2)
    real(real64), allocatable     :: m2(:,:)
    real(real32), allocatable     :: s2(:,:)
    real(real64)                  :: expected
    real(real32)                  :: expected32
    integer                       :: st, row, col, cast_st, bad_row, bad_col

    do row = 1, NROWS
      texts(row,1) = String(str(row)//".25")
      texts(row,2) = String("-"//str(row)//"e-3")
    end do

    texts(3,2) = String("  2.5 "); texts(4,2) = String("+.5");      texts(5,2)   = String("1d3")
    texts(6,2) = String("-Inf");   texts(7,2) = String("nan");      texts(8,2)   = String("Infinity")
    texts(9,2) = String("");       texts(10,2) = String(" ");       texts(300,2) = String("1e999")
    texts(301,1) = String("7.");   texts(302,1) = String("-0.0");   texts(520,2) = String("1.2.3")

    content = "a,b"//IOFL_LF
    do row = 1, NROWS
      content = content//texts(row,1)%as_str()//","//texts(row,2)%as_str()//IOFL_LF
    end do

    file = scratch(); st = 0; msg = ""
    call write_raw(file//".csv", content)

    call from_file(file//".csv", into=m2, header=.true., stat=st, errmsg=msg)
    call check(all(shape(m2) == [NROWS,2]), "Every row should be read.")

    bad_row = 0; bad_col = 0

    do col = 1, 2
      do row = 1, NROWS
        if ( verify(texts(row,col)%as_str(), " ") == 0 ) then
          call check(ieee_is_nan(m2(row,col)), "A blank cell should read as NaN.")
          cycle
        end if

        call cast(texts(row,col), into=expected, stat=cast_st)

        if ( cast_st /= 0 ) then
          if ( bad_row == 0 ) then
            bad_row = row; bad_col = col
          end if
          cycle
        end if

        if ( ieee_is_nan(expected) ) then
          call check(ieee_is_nan(m2(row,col)), "NaN should read as cast reads it.")
        else
          call check(m2(row,col) == expected, "Row "//str(row)//", column "//str(col)//" should read as cast.")
        end if
      end do
    end do

    call check(st /= 0, "The bad cell should be reported through stat.")

    call check(index(msg, "row "//str(bad_row+1)//", column "//str(bad_col)) > 0, &
               "The message should name the first bad cell, counting the header: "//trim(msg))

    call from_file(file//".csv", into=s2, header=.true., stat=st, errmsg=msg)

    do row = 1, NROWS
      call cast(texts(row,1), into=expected32, stat=cast_st)
      call check(s2(row,1) == expected32, "A real32 cell should read as cast reads it.")
    end do
  end subroutine from_file_many_cells_match_cast

  subroutine from_file_many_cells_eu()
    !! In the EU locale, cells read together are separated by semicolons, since the comma is the decimal mark.
    integer, parameter            :: NROWS = 600
    character(len=:), allocatable :: file, content
    real(real64), allocatable     :: m2(:,:)
    integer                       :: st, row

    content = ""
    do row = 1, NROWS
      content = content//str(row)//",5;-"//str(row)//",25"//IOFL_LF
    end do

    file = scratch(); st = 0
    call write_raw(file//".csv", content)

    call from_file(file//".csv", into=m2, locale="EU", stat=st)
    call expect_equal(st, 0, "EU numbers should read without error.")
    call check(all(m2(:,1) == [(row + 0.5_real64, row = 1, NROWS)]), "The first column should be read.")
    call check(all(m2(:,2) == [(-row - 0.25_real64, row = 1, NROWS)]), "The second column should be read.")
  end subroutine from_file_many_cells_eu

  subroutine from_file_many_complex_cells()
    !! The parts of a complex number can be read in different ways: at once, together with other cells, or alone. Each
    !! cell should still get both of its own parts, across chunks, and be zero if either part can't be read.
    integer, parameter                      :: NROWS = 700
    character(len=*), parameter             :: SHORT = ".5", LONG = ".12345678901234567890"
    character(len=:), allocatable           :: file, content, re, im
    character(len=512)                      :: msg
    complex(real64), allocatable            :: pairs(:), sums(:)
    complex(real64)                         :: expected(NROWS)
    real(real64)                            :: parts(2)
    integer                                 :: st, row

    content = ""

    do row = 1, NROWS
      re = str(row)//SHORT; im = str(row+1)//SHORT
      if ( mod(row, 2) == 0 ) re = str(row)//LONG
      if ( mod(row, 3) == 0 ) im = str(row+1)//LONG

      parts = [real(row, real64), real(row + 1, real64)] + 0.5_real64
      if ( mod(row, 2) == 0 ) parts(1) = parts(1) - 0.5_real64 + 0.12345678901234567890_real64
      if ( mod(row, 3) == 0 ) parts(2) = parts(2) - 0.5_real64 + 0.12345678901234567890_real64

      if ( row == 300 ) im = "1e999"
      if ( row == 400 ) re = "-1e999"
      if ( (row == 300) .or. (row == 400) ) parts = 0.0_real64

      expected(row) = cmplx(parts(1), parts(2), kind=real64)
      content = content//re//"+"//im//"j"//IOFL_LF
    end do

    file = scratch(); st = 0; msg = ""
    call write_raw(file//".csv", content)
    call from_file(file//".csv", into=sums, im="j", stat=st, errmsg=msg)

    call check(st /= 0, "The number too large for its kind should be reported.")
    call check(index(msg, "row 300, column 1") > 0, "The message should name the first bad cell: "//trim(msg))
    call check(size(sums) == NROWS, "Every row should be read.")
    call check(all(abs(sums - expected) <= 1.0e-12_real64), "Each cell should get its own parts.")

    call write_raw(file//"_pairs.csv", "(1.5,2.25)"//IOFL_LF//"( .5 , -3 ) "//IOFL_LF//"(nan,1)"//IOFL_LF// &
                                       IOFL_LF//"(1e2,-inf)"//IOFL_LF)
    call from_file(file//"_pairs.csv", into=pairs, stat=st)

    call expect_equal(st, 0, "Pairs should read without error.")
    call check(pairs(1) == (1.5_real64,2.25_real64), "A pair should be read.")
    call check(pairs(2) == (0.5_real64,-3.0_real64), "Blanks around the parts should not matter.")
    call check(ieee_is_nan(real(pairs(3))) .and. (aimag(pairs(3)) == 1.0_real64), "A part can be NaN.")
    call check(ieee_is_nan(real(pairs(4))) .and. ieee_is_nan(aimag(pairs(4))), "Both parts of a blank cell are NaN.")
    call check((real(pairs(5)) == 100.0_real64) .and. (aimag(pairs(5)) < -huge(1.0_real64)), "A part can be infinite.")
  end subroutine from_file_many_complex_cells

  subroutine from_file_exact_values()
    !! The library reads most decimals itself, and every number should be the one nearest to the text, as the compiler's
    !! own constants are. A number halfway between two goes to the even one.
    character(len=60), parameter :: TEXTS(*) = [character(len=60) :: "0.1", "-12.34", "+.5", "7.", "1e22", "1E+23", &
      "2.5d-3", "123456789.987654321", "0.30000000000000004", "1.50000000000000000e+000", "000000000000000000012.5", &
      "9007199254740991", "9007199254740993", "-9007199254740995", "123456789012345678", "12345678901234567890", &
      "9007199254740993.00000000", "1.7976931348623157e308", "2.2250738585072014e-308", "0e999", &
      "0.0000000000000000000001", "0.1000000000000000055511151231257827021181583404541015625", &
      "100000000000000000000000000000000", "16777217"]
    real(real64), parameter :: VALUES(*) = [0.1_real64, -12.34_real64, 0.5_real64, 7.0_real64, 1e22_real64, &
      1e23_real64, 2.5e-3_real64, 123456789.987654321_real64, 0.30000000000000004_real64, 1.5_real64, 12.5_real64, &
      9007199254740991.0_real64, 9007199254740992.0_real64, -9007199254740996.0_real64, 123456789012345678.0_real64, &
      12345678901234567890.0_real64, 9007199254740992.0_real64, 1.7976931348623157e308_real64, &
      2.2250738585072014e-308_real64, 0.0_real64, 1e-22_real64, 0.1_real64, 1e32_real64, 16777217.0_real64]

    ! Rounding to real64 first would give 1 for the last one: it's just above the point halfway to the next real32
    character(len=20), parameter :: TEXTS32(*) = [character(len=20) :: "0.1", "3.4028235e38", "16777217", &
      "16777219", "-12.34", "1.17549435e-38", "0.333333343", "8388608.5", "-8388609.50", "2101800000.00000", &
      "21018e5", "1.00000005960464478"]
    real(real32), parameter      :: VALUES32(*) = [0.1_real32, 3.4028235e38_real32, 16777216.0_real32, &
      16777220.0_real32, -12.34_real32, 1.17549435e-38_real32, 0.333333343_real32, 8388608.0_real32, &
      -8388610.0_real32, 2101799936.0_real32, 2101799936.0_real32, 1.00000012_real32]

    character(len=:), allocatable :: file, content
    real(real64), allocatable     :: x(:)
    real(real32), allocatable     :: x32(:)
    real(real64)                  :: value
    real(real32)                  :: value32
    integer                       :: i

    file = scratch()

    content = ""
    do i = 1, size(TEXTS)
      content = content//trim(TEXTS(i))//IOFL_LF
    end do
    call write_raw(file//".csv", content)
    call from_file(file//".csv", into=x)

    do i = 1, size(TEXTS)
      call cast(trim(TEXTS(i)), into=value)
      call check(x(i) == VALUES(i), "from_file should read the nearest real64 to "//trim(TEXTS(i))//".")
      call check(value == VALUES(i), "cast should read the nearest real64 to "//trim(TEXTS(i))//".")
    end do

    content = ""
    do i = 1, size(TEXTS32)
      content = content//trim(TEXTS32(i))//IOFL_LF
    end do
    call write_raw(file//"_32.csv", content)
    call from_file(file//"_32.csv", into=x32)

    do i = 1, size(TEXTS32)
      if ( (i == size(TEXTS32)) .and. (index(compiler_version(), "Intel") > 0) ) exit   ! ifx reads it as 1 itself
      call cast(trim(TEXTS32(i)), into=value32)
      call check(x32(i) == VALUES32(i), "from_file should read the nearest real32 to "//trim(TEXTS32(i))//".")
      call check(value32 == VALUES32(i), "cast should read the nearest real32 to "//trim(TEXTS32(i))//".")
    end do
  end subroutine from_file_exact_values

  subroutine from_file_integer_limits()
    !! Every integer of a kind can be read, with any number of leading zeros, and the next one can't.
    character(len=:), allocatable :: file
    character(len=512)            :: msg
    integer(int64), allocatable   :: k64(:)
    integer(int8),  allocatable   :: k8(:,:)
    integer                       :: st

    file = scratch(); st = 0; msg = ""

    call write_raw(file//".csv", "9223372036854775807"//IOFL_LF//"-9223372036854775808"//IOFL_LF// &
                                 "+000000000000000000000042"//IOFL_LF//" -7 "//IOFL_LF)
    call from_file(file//".csv", into=k64, stat=st)
    call expect_equal(st, 0, "The limits of int64 should read without error.")
    call check(all(k64 == [huge(1_int64), -huge(1_int64) - 1_int64, 42_int64, -7_int64]), &
               "The limits of int64, and integers with zeros or blanks around them, should be read.")

    call write_raw(file//".csv", "1"//IOFL_LF//"9223372036854775808"//IOFL_LF)
    call from_file(file//".csv", into=k64, stat=st, errmsg=msg)
    call check(st /= 0, "An integer too large for int64 should be an error.")
    call check(index(msg, '"9223372036854775808" at row 2') > 0, "The message should name the cell: "//trim(msg))

    call write_raw(file//".csv", "127,-128"//IOFL_LF//"0,-129"//IOFL_LF//"128,1"//IOFL_LF)
    call from_file(file//".csv", into=k8, stat=st, errmsg=msg)
    call check(st /= 0, "An integer too large for int8 should be an error.")
    call check(index(msg, '"128" at row 3, column 1') > 0, "The first column's bad cell comes first: "//trim(msg))
    call check(all(k8(1,:) == [127_int8, -127_int8 - 1_int8]), "The limits of int8 should be read.")
  end subroutine from_file_integer_limits

  subroutine from_file_quotes_inside_numbers()
    !! A quoted cell can go on after its closing quote, or have quotes in it, so its text isn't a slice of the file.
    character(len=:), allocatable :: file
    character(len=512)            :: msg
    type(String), allocatable     :: names(:)
    real(real64), allocatable     :: x(:,:)
    integer                       :: st

    file = scratch(); st = 0; msg = ""

    call write_raw(file//".csv", '"a ""b""","c"d'//IOFL_CR//IOFL_LF//'"1"5,"2.5" '//IOFL_CR//IOFL_LF// &
                                 '"",""  '//IOFL_CR//IOFL_LF)
    call from_file(file//".csv", into=x, column_names=names, stat=st)
    call expect_equal(st, 0, "The numbers should read without error.")
    call expect_equal(names(1)%as_str(), 'a "b"', "Two quotes in a quoted name stand for one.")
    call expect_equal(names(2)%as_str(), "cd", "Text after the closing quote is part of the name.")
    call check(all(x(1,:) == [15.0_real64, 2.5_real64]), "Text after the closing quote is part of the number.")
    call check(all(ieee_is_nan(x(2,:))), "An empty quoted cell should read as NaN.")

    call write_raw(file//".csv", '1,"2""5"'//IOFL_LF)
    call from_file(file//".csv", into=x, stat=st, errmsg=msg)
    call check(st /= 0, "A quote in a number should be an error.")
    call check(index(msg, 'Invalid number "2"5" at row 1, column 2') > 0, &
               "The message should have the cell's text: "//trim(msg))
  end subroutine from_file_quotes_inside_numbers

  subroutine from_file_bad_cell_int()
    character(len=:), allocatable :: file
    character(len=512)            :: msg
    integer                       :: st
    integer, allocatable          :: vi(:)

    file = scratch(); st = 0; msg = ""

    call write_raw(file//".csv", "1"//IOFL_LF//"2.5"//IOFL_LF)
    call from_file(file//".csv", into=vi, stat=st, errmsg=msg)
    call check(st /= 0, "A bad integer should be reported through stat.")
  end subroutine from_file_bad_cell_int

  subroutine from_file_quoted_numbers()
    character(len=:), allocatable :: file
    character(len=512)            :: msg
    integer                       :: st
    real(real64), allocatable     :: m2(:,:)

    file = scratch(); st = 0; msg = ""

    call write_raw(file//".csv", '"1.5","2.5"'//IOFL_LF)
    call from_file(file//".csv", into=m2, stat=st, errmsg=msg)
    call expect_equal(st, 0, "Quoted numbers should be read.")
    call check(all(m2 == reshape([1.5_real64,2.5_real64], [1,2])), "The values should be right.")
  end subroutine from_file_quoted_numbers

  subroutine from_file_crlf()
    character(len=:), allocatable :: file
    character(len=512)            :: msg
    integer                       :: st
    real(real64), allocatable     :: m2(:,:)

    file = scratch(); st = 0; msg = ""

    call write_raw(file//".csv", "1.5,2.5"//IOFL_CR//IOFL_LF//"3.5,4.5"//IOFL_CR//IOFL_LF)
    call from_file(file//".csv", into=m2, stat=st, errmsg=msg)
    call expect_equal(st, 0, "CRLF should be read.")
    call check(m2(2,2) == 4.5_real64, "The values should be right.")
  end subroutine from_file_crlf

  subroutine from_file_no_final_newline()
    character(len=:), allocatable :: file
    character(len=512)            :: msg
    integer                       :: st
    integer, allocatable          :: vi(:)

    file = scratch(); st = 0; msg = ""

    call write_raw(file//".csv", "1"//IOFL_LF//"2"//IOFL_LF//"3")
    call from_file(file//".csv", into=vi, stat=st, errmsg=msg)
    call check((st == 0) .and. (size(vi) == 3), "The last row should be read.")
    call expect_equal(vi(3), 3, "The value should be right.")
  end subroutine from_file_no_final_newline

  subroutine from_file_empty_cell()
    character(len=:), allocatable :: file
    character(len=512)            :: msg
    integer                       :: st
    real(real64), allocatable     :: m2(:,:)

    file = scratch(); st = 0; msg = ""

    call write_raw(file//".csv", "1,2"//IOFL_LF//"3,"//IOFL_LF//", "//IOFL_LF)
    call from_file(file//".csv", into=m2, stat=st, errmsg=msg)
    call expect_equal(st, 0, "An empty cell should not be an error.")
    call check(m2(1,2) == 2.0_real64, "Other cells should be read.")
    call check(ieee_is_nan(m2(2,2)), "An empty cell should read as NaN.")
    call check(ieee_is_nan(m2(3,1)) .and. ieee_is_nan(m2(3,2)), "A blank cell should read as NaN.")
  end subroutine from_file_empty_cell

  subroutine from_file_empty_cell_header()
    character(len=:), allocatable :: file
    character(len=512)            :: msg
    integer                       :: st
    real(real64), allocatable     :: m2(:,:)

    file = scratch(); st = 0; msg = ""

    call write_raw(file//".csv", "a,b"//IOFL_LF//"1,"//IOFL_LF)
    call from_file(file//".csv", into=m2, header=.true., stat=st, errmsg=msg)
    call expect_equal(st, 0, "An empty cell should not be an error.")
    call check(all(shape(m2) == [1,2]), "The header should not count as data.")
    call check((m2(1,1) == 1.0_real64) .and. ieee_is_nan(m2(1,2)), "The NaN should land in the right cell.")
  end subroutine from_file_empty_cell_header

  subroutine from_file_empty_cell_hex()
    character(len=:), allocatable :: file
    character(len=512)            :: msg
    integer                       :: st
    real(real64), allocatable     :: m2(:,:)

    file = scratch(); st = 0; msg = ""

    call write_raw(file//".csv", "0x3ff8000000000000,"//IOFL_LF)
    call from_file(file//".csv", into=m2, fmt="z", stat=st, errmsg=msg)
    call expect_equal(st, 0, "An empty cell should not be an error.")
    call check((m2(1,1) == 1.5_real64) .and. ieee_is_nan(m2(1,2)), "It should read as NaN.")
  end subroutine from_file_empty_cell_hex

  subroutine from_file_empty_cell_complex()
    character(len=:), allocatable :: file
    character(len=512)            :: msg
    integer                       :: st
    complex(real32), allocatable  :: mz(:,:)

    file = scratch(); st = 0; msg = ""

    call write_raw(file//".csv", "(1.5,2.5),"//IOFL_LF)
    call from_file(file//".csv", into=mz, stat=st, errmsg=msg)
    call expect_equal(st, 0, "An empty cell should not be an error.")
    call check(mz(1,1) == (1.5,2.5), "The ordered pair should be read.")
    call check(ieee_is_nan(mz(1,2)%re) .and. ieee_is_nan(mz(1,2)%im), "Both parts should be NaN.")
  end subroutine from_file_empty_cell_complex

  subroutine from_file_empty_cell_integer()
    character(len=:), allocatable :: file
    character(len=512)            :: msg
    integer                       :: st
    integer, allocatable          :: vi(:)

    file = scratch(); st = 0; msg = ""

    call write_raw(file//".csv", "1"//IOFL_LF//IOFL_LF//"3"//IOFL_LF)
    call from_file(file//".csv", into=vi, stat=st, errmsg=msg)
    call check(st /= 0, "An integer has no NaN, so an empty cell is an error.")
    call check(index(msg, "row 2, column 1") > 0, "The message should name the location.")
  end subroutine from_file_empty_cell_integer

  subroutine from_file_pairs_no_final_newline()
    character(len=:), allocatable :: file
    character(len=512)            :: msg
    integer                       :: st
    complex(real32), allocatable  :: mz(:,:)

    file = scratch(); st = 0; msg = ""

    call write_raw(file//".csv", "(1.5,2.5),(3.5,4.5)"//IOFL_LF//"(5.5,6.5),(7.5,8.5)")
    call from_file(file//".csv", into=mz, stat=st, errmsg=msg)
    call check((st == 0) .and. all(shape(mz) == [2,2]), "The last row should be read.")
    call check(mz(2,2) == (7.5,8.5), "The value should be right.")
  end subroutine from_file_pairs_no_final_newline

  subroutine from_file_pairs_crlf()
    character(len=:), allocatable :: file
    character(len=512)            :: msg
    integer                       :: st
    complex(real32), allocatable  :: mz(:,:)

    file = scratch(); st = 0; msg = ""

    call write_raw(file//".csv", "(1.5,2.5),(3.5,4.5)"//IOFL_CR//IOFL_LF)
    call from_file(file//".csv", into=mz, stat=st, errmsg=msg)
    call check((st == 0) .and. all(shape(mz) == [1,2]), "CRLF should be read.")
    call check(mz(1,2) == (3.5,4.5), "The value should be right.")
  end subroutine from_file_pairs_crlf

  subroutine from_file_pairs_wider_row()
    character(len=:), allocatable :: file
    character(len=512)            :: msg
    integer                       :: st
    complex(real32), allocatable  :: mz(:,:)

    file = scratch(); st = 0; msg = ""

    call write_raw(file//".csv", "(1,2)"//IOFL_LF//"(3,4),(5,6)"//IOFL_LF)
    call from_file(file//".csv", into=mz, stat=st, errmsg=msg)
    call check(st /= 0, "A wider row should be reported through stat.")
  end subroutine from_file_pairs_wider_row

  subroutine from_file_pairs_not_closed()
    character(len=:), allocatable :: file
    character(len=512)            :: msg
    integer                       :: st
    complex(real32), allocatable  :: mz(:,:)

    file = scratch(); st = 0; msg = ""

    call write_raw(file//".csv", "(1,2"//IOFL_LF)
    call from_file(file//".csv", into=mz, stat=st, errmsg=msg)
    call check(st /= 0, "A bad ordered pair should be reported through stat.")
  end subroutine from_file_pairs_not_closed

  subroutine to_file_many_long_headers()
    !! 24 MB of numbered column names, more than the stack holds, so to_file must not keep stack memory for each one, as
    !! it did for logical and character arrays with flang (#113).
    integer, parameter :: columns = 12000, width = 2000

    character(len=:), allocatable :: file
    character(len=width)          :: header(1)
    logical, allocatable          :: x(:,:), y(:,:)
    type(String), allocatable     :: names(:)
    integer                       :: j, wrong

    file   = scratch()//".csv"
    header = repeat("h", width)
    allocate( x(1,columns), source=.true. )

    call to_file(x, file=file, header=header)
    call from_file(file, into=y, column_names=names)
    call check(all(shape(y) == [1,columns]), "Every column should be read back.")

    wrong = 0
    do j = 1, columns
      if ( (names(j)%len() /= width+len(str(j))) .or. (.not. names(j)%ends_with("h"//str(j))) ) wrong = wrong + 1
    end do
    call expect_equal(wrong, 0, "Every column should have its number after its name.")
  end subroutine to_file_many_long_headers

  subroutine from_file_pairs_header_quoted()
    character(len=:), allocatable :: file
    character(len=512)            :: msg
    integer                       :: st
    complex(real32), allocatable  :: mz(:,:)

    file = scratch(); st = 0; msg = ""

    call to_file(reshape([(1.5,2.5),(3.5,4.5)], [1,2]), file=file//".csv", header=["a,b","c d"], stat=st, &
                 errmsg=msg)
    call expect_equal(st, 0, "The write should succeed.")
    call from_file(file//".csv", into=mz, header=.true., stat=st, errmsg=msg)
    call check((st == 0) .and. all(shape(mz) == [1,2]), "A quoted header should not shift the columns.")
    call check(mz(1,2) == (3.5,4.5), "The value should be right.")
  end subroutine from_file_pairs_header_quoted

  subroutine from_file_uneven_rows()
    character(len=:), allocatable :: file
    character(len=512)            :: msg
    integer                       :: st
    real(real64), allocatable     :: m2(:,:)

    file = scratch(); st = 0; msg = ""

    call write_raw(file//".csv", "1,2"//IOFL_LF//"3"//IOFL_LF)
    call from_file(file//".csv", into=m2, stat=st, errmsg=msg)
    call expect_equal(st, 0, "A missing cell is an empty cell.")
    call check((m2(2,1) == 3.0_real64) .and. ieee_is_nan(m2(2,2)), "It should read as NaN.")
  end subroutine from_file_uneven_rows

  subroutine to_file_complex_round_trip()
    character(len=:), allocatable :: file
    type(String)                  :: s
    character(len=512)            :: msg
    integer                       :: st
    complex(real32)               :: zv(2)
    complex(real32), allocatable  :: zw(:)

    file = scratch(); st = 0; msg = ""

    zv = [(1.5,-2.5),(0.0,1.0)]
    call to_file(zv, file=file//".csv", stat=st, errmsg=msg)
    call expect_equal(st, 0, "The write should succeed.")
    call s%read_file(file//".csv")
    call check(s%as_str() == str(zv(1))//IOFL_LF//str(zv(2))//IOFL_LF, "Ordered pairs should not be quoted in a file.")
    call from_file(file//".csv", into=zw, stat=st, errmsg=msg)
    call expect_equal(st, 0, "The read should succeed.")
    call check(all(zw == zv), "The default complex form should survive a round trip.")
  end subroutine to_file_complex_round_trip

  subroutine eu_zero_file_round_trip()
    character(len=:), allocatable :: file
    character(len=512)            :: msg
    integer                       :: st
    real(real32), allocatable     :: v32(:)

    file = scratch(); st = 0; msg = ""

    call to_file([1.5,0.0,2.5], file=file//".csv", locale="EU", stat=st, errmsg=msg)
    call expect_equal(st, 0, "The write should succeed.")
    call from_file(file//".csv", into=v32, locale="EU", stat=st, errmsg=msg)
    call expect_equal(st, 0, "The read should succeed.")
    call check(all(v32 == [1.5,0.0,2.5]), "The data should survive a round trip.")
  end subroutine eu_zero_file_round_trip

  subroutine us_zero_file_round_trip()
    character(len=:), allocatable :: file
    character(len=512)            :: msg
    integer                       :: st
    real(real32), allocatable     :: v32(:)

    file = scratch(); st = 0; msg = ""

    call to_file([1.5,0.0,2.5], file=file//".csv", locale="US", stat=st, errmsg=msg)
    call expect_equal(st, 0, "The write should succeed.")
    call from_file(file//".csv", into=v32, locale="US", stat=st, errmsg=msg)
    call expect_equal(st, 0, "The read should succeed.")
    call check(all(v32 == [1.5,0.0,2.5]), "The data should survive a round trip.")
  end subroutine us_zero_file_round_trip

  subroutine nan_file_round_trip()
    character(len=:), allocatable :: file
    character(len=512)            :: msg
    integer                       :: st
    real(real64)                  :: x
    real(real64), allocatable     :: v(:)

    file = scratch(); st = 0; msg = ""

    x = ieee_value(x, ieee_quiet_nan)
    call to_file([1.0_real64,x], file=file//".csv", stat=st, errmsg=msg)
    call expect_equal(st, 0, "The write should succeed.")
    call from_file(file//".csv", into=v, stat=st, errmsg=msg)
    call expect_equal(st, 0, "The read should succeed.")
    call check((v(1) == 1.0_real64) .and. ieee_is_nan(v(2)), "NaN should survive a round trip.")
  end subroutine nan_file_round_trip
  subroutine tsv_real_round_trip()
    !! A .tsv file is tab-separated without `delim`, and reads back with the same default (#70).
    real(real64)              :: x(2,2) = reshape([1.5_real64, -2.0_real64, 3.25_real64, 0.5_real64], [2,2])
    real(real64), allocatable :: y(:,:)
    character(len=:), allocatable :: file, text

    file = scratch()//".tsv"
    call to_file(x, file=file, header=["x"], fmt="f", decimals=2)
    text = read_raw(file)
    call check(text(1:6) == "x1"//IOFL_TAB//"x2"//IOFL_LF, "The header of a .tsv file should be tab-separated.")
    call check(index(text, ",") == 0, "A .tsv file should have no commas.")

    call from_file(file, into=y, header=.true., fmt="f")
    call expect_equal(y(:,1), x(:,1), "column 1 of the .tsv round trip")
    call expect_equal(y(:,2), x(:,2), "column 2 of the .tsv round trip")
  end subroutine tsv_real_round_trip

  subroutine tsv_integer_round_trip()
    integer              :: x(2,3) = reshape([1, 2, 3, 4, 5, 6], [2,3])
    integer, allocatable :: y(:,:)
    character(len=:), allocatable :: file

    file = scratch()//".tsv"
    call to_file(x, file=file)
    call check(read_raw(file) == "1"//IOFL_TAB//"3"//IOFL_TAB//"5"//IOFL_LF// &
                                 "2"//IOFL_TAB//"4"//IOFL_TAB//"6"//IOFL_LF, &
               "Integers in a .tsv file should be tab-separated.")
    call from_file(file, into=y)
    call check(all(y == x), "Integers should read back from a .tsv file.")
  end subroutine tsv_integer_round_trip

  subroutine tsv_eu_locale()
    !! The tab also suits the EU locale, whose decimal mark is a comma.
    real(real64)              :: x(1,2) = reshape([1.5_real64, -2.25_real64], [1,2])
    real(real64), allocatable :: y(:,:)
    character(len=:), allocatable :: file

    file = scratch()//".tsv"
    call to_file(x, file=file, locale="EU", fmt="f", decimals=2)
    call check(read_raw(file) == "1,50"//IOFL_TAB//"-2,25"//IOFL_LF, &
               "EU numbers in a .tsv file should keep their decimal comma, separated by a tab.")
    call from_file(file, into=y, locale="EU", fmt="f")
    call expect_equal(y(1,:), x(1,:), "the EU .tsv round trip")
  end subroutine tsv_eu_locale

  subroutine tsv_explicit_delim()
    !! An explicit `delim` still wins over the .tsv default.
    integer :: x(1,2) = reshape([7, 8], [1,2])
    character(len=:), allocatable :: file

    file = scratch()//".tsv"
    call to_file(x, file=file, delim=";")
    call check(read_raw(file) == "7;8"//IOFL_LF, "delim should override the tab of a .tsv file.")
  end subroutine tsv_explicit_delim

  subroutine tsv_upper_case_extension()
    integer :: x(1,2) = reshape([7, 8], [1,2])
    character(len=:), allocatable :: file

    file = scratch()//".TSV"
    call to_file(x, file=file)
    call check(read_raw(file) == "7"//IOFL_TAB//"8"//IOFL_LF, "A .TSV file should be tab-separated too.")
  end subroutine tsv_upper_case_extension
  subroutine column_names_real()
    !! column_names returns the header row and implies header=.true. (#71).
    real(real64)              :: x(2,3) = reshape([1.0_real64, 2.0_real64, 3.0_real64, 4.0_real64, 5.0_real64, &
                                                   6.0_real64], [2,3])
    real(real64), allocatable :: y(:,:)
    type(String), allocatable :: names(:)
    character(len=:), allocatable :: file

    file = scratch()//".csv"
    call to_file(x, file=file, header=["time ", "speed", "angle"])
    call from_file(file, into=y, column_names=names)
    call expect_equal(size(names), 3, "one name per column")
    call check(names(1) == "time" .and. names(2) == "speed" .and. names(3) == "angle", "the names in the header")
    call expect_equal(size(y, dim=1), 2, "The header row should not be read as data.")
    call check(all(y == x), "The data should read back below the header.")
  end subroutine column_names_real

  subroutine column_names_quoted()
    !! A quoted header cell is unquoted, as read_file does, and may contain the delimiter.
    real(real64), allocatable :: y(:,:)
    type(String), allocatable :: names(:)

    call write_raw(scratch()//".csv", '"x, in m",y'//IOFL_LF//"1.0,2.0"//IOFL_LF)
    call from_file(scratch()//".csv", into=y, fmt="f", column_names=names)
    call expect_equal(size(names), 2, "The delimiter inside quotes does not split the name.")
    call expect_equal(names(1), "x, in m", "the quoted name, without its quotes")
    call expect_equal(names(2), "y", "the second name")
  end subroutine column_names_quoted

  subroutine column_names_rank1()
    real(real32)              :: x(3) = [1.5, 2.5, 3.5]
    real(real32), allocatable :: y(:)
    type(String), allocatable :: names(:)
    character(len=:), allocatable :: file

    file = scratch()//".csv"
    call to_file(x, file=file, header=["v"])
    call from_file(file, into=y, column_names=names)
    call expect_equal(size(names), 1, "A one-column file has one name.")
    call expect_equal(names(1), "v", "the name")
    call check(all(y == x), "the data")
  end subroutine column_names_rank1

  subroutine column_names_integer()
    integer(int64)              :: x(1,2) = reshape([7_int64, -8_int64], [1,2])
    integer(int64), allocatable :: y(:,:)
    type(String), allocatable   :: names(:)
    character(len=:), allocatable :: file

    file = scratch()//".csv"
    call to_file(x, file=file, header=["n"])
    call from_file(file, into=y, column_names=names)
    call check(size(names) == 2 .and. names(1) == "n1" .and. names(2) == "n2", "integer data: the names")
    call check(all(y == x), "integer data: the values")
  end subroutine column_names_integer

  subroutine column_names_complex()
    complex(real64)              :: x(2) = [(1.0_real64, -1.0_real64), (0.5_real64, 2.0_real64)]
    complex(real64), allocatable :: y(:)
    type(String), allocatable    :: names(:)
    character(len=:), allocatable :: file

    file = scratch()//".csv"
    call to_file(x, file=file, header=["z"])
    call from_file(file, into=y, column_names=names)
    call check(size(names) == 1 .and. names(1) == "z", "complex data: the name")
    call check(all(y == x), "complex data: the values")
  end subroutine column_names_complex

  subroutine column_names_tsv()
    integer, allocatable      :: y(:,:)
    type(String), allocatable :: names(:)

    call write_raw(scratch()//".tsv", "a,b"//IOFL_TAB//"c"//IOFL_LF//"1"//IOFL_TAB//"2"//IOFL_LF)
    call from_file(scratch()//".tsv", into=y, column_names=names)
    call check(size(names) == 2 .and. names(1) == "a,b" .and. names(2) == "c", "the names in a .tsv header")
    call check(all(y(1,:) == [1, 2]), "the data in a .tsv file")
  end subroutine column_names_tsv

  subroutine column_names_header_true()
    !! Giving header=.true. as well is allowed, and changes nothing.
    integer, allocatable      :: y(:)
    type(String), allocatable :: names(:)

    call write_raw(scratch()//".csv", "count"//IOFL_LF//"3"//IOFL_LF//"4"//IOFL_LF)
    call from_file(scratch()//".csv", into=y, header=.true., column_names=names)
    call check(size(names) == 1 .and. names(1) == "count", "the name, with header=.true.")
    call check(all(y == [3, 4]), "the data, with header=.true.")
  end subroutine column_names_header_true

  subroutine column_names_header_false_stat()
    !! column_names with header=.false. contradicts itself.
    integer, allocatable      :: y(:)
    type(String), allocatable :: names(:)
    integer                   :: st
    character(len=256)        :: msg

    call write_raw(scratch()//".csv", "count"//IOFL_LF//"3"//IOFL_LF)
    call from_file(scratch()//".csv", into=y, header=.false., column_names=names, stat=st, errmsg=msg)
    call expect_equal(st, IOFL_ARG_ERR, "column_names with header=.false. should be an argument error.")
    call check(index(msg, "column_names") > 0, "The message should name column_names.")
  end subroutine column_names_header_false_stat

  subroutine column_names_npy_stat()
    !! A .npy file has no header row to return.
    real(real64), allocatable :: y(:)
    type(String), allocatable :: names(:)
    integer                   :: st
    character(len=256)        :: msg

    call to_file([1.0_real64, 2.0_real64], file=scratch()//".npy")
    call from_file(scratch()//".npy", into=y, column_names=names, stat=st, errmsg=msg)
    call expect_equal(st, IOFL_ARG_ERR, "column_names for a .npy file should be an argument error.")
  end subroutine column_names_npy_stat
  subroutine logical_csv_round_trip()
    !! Logical data is written as T and F, which list-directed input reads, and reads back (#73).
    logical              :: x(2,3) = reshape([.true., .false., .false., .true., .true., .true.], [2,3])
    logical, allocatable :: y(:,:)
    type(String), allocatable :: names(:)
    character(len=:), allocatable :: file

    file = scratch()//".csv"
    call to_file(x, file=file, header=["flag"])
    call check(read_raw(file) == "flag1,flag2,flag3"//IOFL_LF//"T,F,T"//IOFL_LF//"F,T,T"//IOFL_LF, &
               "Logical data should be written as T and F.")
    call from_file(file, into=y, column_names=names)
    call check(all(y .eqv. x), "The logical values should read back.")
    call check(size(names) == 3 .and. names(2) == "flag2", "the column names of logical data")
  end subroutine logical_csv_round_trip

  subroutine logical_bit_format()
    logical              :: x(3) = [.true., .false., .true.]
    logical, allocatable :: y(:)
    character(len=:), allocatable :: file

    file = scratch()//".csv"
    call to_file(x, file=file, fmt="bit")
    call check(read_raw(file) == "1"//IOFL_LF//"0"//IOFL_LF//"1"//IOFL_LF, 'fmt="bit" should write 1 and 0.')
    call from_file(file, into=y, fmt="bit")
    call check(all(y .eqv. x), 'fmt="bit" should read 1 and 0.')
  end subroutine logical_bit_format

  subroutine logical_list_directed_forms()
    !! Any form list-directed input accepts: the first letter after blanks and an optional period.
    logical, allocatable :: y(:,:)

    call write_raw(scratch()//".csv", ".true.,F,t,.F., TRUE ,false"//IOFL_LF)
    call from_file(scratch()//".csv", into=y)
    call check(all(y(1,:) .eqv. [.true., .false., .true., .false., .true., .false.]), &
               "T, F, .true., .F., TRUE and false should all read.")
  end subroutine logical_list_directed_forms

  subroutine logical_invalid_value_stat()
    logical, allocatable :: y(:,:)
    integer              :: st
    character(len=256)   :: msg

    call write_raw(scratch()//".csv", "a,b"//IOFL_LF//"T,maybe"//IOFL_LF)
    call from_file(scratch()//".csv", into=y, header=.true., stat=st, errmsg=msg)
    call expect_equal(st, IOFL_READ_ERR, "An invalid logical value should be a read error.")
    call check(index(msg, '"maybe" at row 2, column 2') > 0, "The message should give the value and its place.")
  end subroutine logical_invalid_value_stat

  subroutine logical_bit_rejects_tf_stat()
    logical, allocatable :: y(:)
    integer              :: st

    call write_raw(scratch()//".csv", "T"//IOFL_LF)
    call from_file(scratch()//".csv", into=y, fmt="bit", stat=st)
    call expect_equal(st, IOFL_READ_ERR, 'fmt="bit" should not accept T.')
  end subroutine logical_bit_rejects_tf_stat

  subroutine logical_invalid_fmt_stat()
    integer :: st

    call to_file([.true.], file=scratch()//".csv", fmt="l", stat=st)
    call expect_equal(st, IOFL_ARG_ERR, "fmt must be tf or bit for logical data.")
  end subroutine logical_invalid_fmt_stat

  subroutine logical_dat_stat()
    !! Compilers store logical values differently, so raw binary files are refused; .npy files are portable.
    logical, allocatable :: y(:)
    integer              :: st

    call to_file([.true., .false.], file=scratch()//".dat", stat=st)
    call expect_equal(st, IOFL_ARG_ERR, "Writing logical data to a .dat file should be an argument error.")
    call write_raw(scratch()//"_in.dat", "x")
    call from_file(scratch()//"_in.dat", into=y, stat=st)
    call expect_equal(st, IOFL_ARG_ERR, "Reading logical data from a .dat file should be an argument error.")
  end subroutine logical_dat_stat

  subroutine string_csv_round_trip()
    !! String data is written as cells, quoted when needed, and reads back into String (#73).
    type(String)              :: x(2,2)
    type(String), allocatable :: y(:,:)
    character(len=:), allocatable :: file

    x(1,1) = String("plain"); x(2,1) = String("a, b")
    x(1,2) = String("");      x(2,2) = String('say "hi"')
    file = scratch()//".csv"
    call to_file(x, file=file, header=["name ", "quote"])
    call check(read_raw(file) == "name,quote"//IOFL_LF//"plain,"//IOFL_LF//'"a, b","say ""hi"""'//IOFL_LF, &
               "String cells should be quoted when they contain the delimiter or a quote.")
    call from_file(file, into=y, header=.true.)
    call check(size(y, dim=1) == 2 .and. size(y, dim=2) == 2, "the shape of the String data")
    call check(all(y == x), "String data should read back exactly, including the empty cell.")
  end subroutine string_csv_round_trip

  subroutine string_rank1_round_trip()
    type(String)              :: x(3)
    type(String), allocatable :: y(:)

    x = [String("one"), String("two"), String("three")]
    call to_file(x, file=scratch()//".txt")
    call from_file(scratch()//".txt", into=y)
    call check(size(y) == 3 .and. all(y == x), "A rank-1 String array should read back.")
  end subroutine string_rank1_round_trip

  subroutine chars_to_file()
    !! Character arrays are written with their trailing blanks removed, and read back as String.
    character(len=6)          :: x(2) = ["ab    ", "c,d   "]
    type(String), allocatable :: y(:)

    call to_file(x, file=scratch()//".csv")
    call check(read_raw(scratch()//".csv") == "ab"//IOFL_LF//'"c,d"'//IOFL_LF, &
               "character data should be written without trailing blanks, and quoted when needed")
    call from_file(scratch()//".csv", into=y)
    call check(y(1) == "ab" .and. y(2) == "c,d", "character data should read back as String")
  end subroutine chars_to_file

  subroutine string_npy_stat()
    type(String)              :: x(1)
    type(String), allocatable :: y(:)
    integer                   :: st

    x(1) = String("a")
    call to_file(x, file=scratch()//".npy", stat=st)
    call expect_equal(st, IOFL_ARG_ERR, "String data cannot be written to a .npy file.")
    call to_file([1.0_real64], file=scratch()//"_numbers.npy")
    call from_file(scratch()//"_numbers.npy", into=y, stat=st)
    call expect_equal(st, IOFL_ARG_ERR, "A .npy file cannot be read into String data.")
  end subroutine string_npy_stat

  subroutine to_file_matches_cast()
    !! `to_file` formats numbers in chunks (#91, #115). The text must match `cast` of each number, across chunk
    !! boundaries, with special values, in both locales, and with any `decimals`.
    real(real64), allocatable :: x(:,:)
    integer                   :: i, j

    allocate( x(2100,3) )
    call random_number(x)

    do j = 1, size(x, dim=2)
      do i = 1, size(x, dim=1)
        x(i,j) = (x(i,j) - 0.5_real64)*10.0_real64**(mod(7*i + 13*j, 601) - 300)
      end do
    end do

    x(1,1) = ieee_value(x(1,1), ieee_quiet_nan)
    x(2,1) = ieee_value(x(2,1), ieee_positive_inf)
    x(3,1) = ieee_value(x(3,1), ieee_negative_inf)
    x(4,1) = 0.0_real64
    x(5,1) = -0.0_real64
    x(6,1) = tiny(1.0_real64)
    x(7,1) = -huge(1.0_real64)
    x(8,1) = tiny(1.0_real64)/2.0_real64**40                                                         ! Subnormal
    x(1024,2) = 0.0_real64
    x(1025,2) = ieee_value(x(1,1), ieee_quiet_nan)
    x(2048,3) = -0.0_real64
    x(2049,3) = 1.0_real64

    call expect_text_of_cast(x, "US")
    call expect_text_of_cast(x, "EU")
    call expect_text_of_cast(x, "US", 0)
    call expect_text_of_cast(x, "EU", 5)
    call expect_text_of_cast(x, "US", 40)
    call expect_text_of_cast(x, "US", -3)
  end subroutine to_file_matches_cast

  subroutine to_file_matches_cast_rank1()
    !! The same for a rank-1 `real32` array with a header, which `to_file` writes as one column.
    real(real32), allocatable     :: x(:)
    character(len=:), allocatable :: file, expected, cell
    integer                       :: i

    allocate( x(1500) )
    call random_number(x)
    x = (x - 0.5)*1.0e6
    x(1) = 0.0; x(2) = -0.0; x(1024) = ieee_value(x(1), ieee_negative_inf)

    file = scratch()//".csv"
    call to_file(x, file=file, header=["s"], decimals=4)

    expected = "s"//IOFL_LF
    do i = 1, size(x)
      call cast(x(i), into=cell, fmt="e", decimals=4)
      expected = expected//cell//IOFL_LF
    end do

    call check(read_raw(file) == expected, "A rank-1 file should hold the text of cast for each number.")
  end subroutine to_file_matches_cast_rank1

  subroutine to_file_matches_cast_complex()
    !! The same for complex numbers, whose parts `to_file` formats in chunks too, in both forms of `im`.
    complex(real64), allocatable  :: z(:,:)
    real(real64),    allocatable  :: re(:,:), im(:,:)
    character(len=:), allocatable :: file, text, expected, cell
    integer                       :: i, j, k, m
    character(len=2)              :: locales(2) = ["US", "EU"]
    character(len=1)              :: ims(2) = [" ", "j"]

    allocate( re(1100,2), im(1100,2) )
    call random_number(re); call random_number(im)
    re = (re - 0.5_real64)*1.0e8_real64; im = (im - 0.5_real64)*1.0e-8_real64
    z = cmplx(re, im, kind=real64)

    z(1,1) = cmplx(ieee_value(1.0_real64, ieee_quiet_nan), -0.0_real64, kind=real64)
    z(2,1) = cmplx(0.0_real64, ieee_value(1.0_real64, ieee_negative_inf), kind=real64)
    z(1025,2) = cmplx(-0.0_real64, 0.0_real64, kind=real64)

    do k = 1, size(locales)
      do m = 1, size(ims)
        file = scratch()//".csv"
        call to_file(z, file=file, locale=locales(k), im=trim(ims(m)), decimals=6)
        text = read_raw(file)

        expected = ""
        do i = 1, size(z, dim=1)
          do j = 1, size(z, dim=2)
            call cast(z(i,j), into=cell, locale=locales(k), fmt="e", decimals=6, im=trim(ims(m)))
            expected = expected//cell
            if ( j < size(z, dim=2) ) expected = expected//merge(",", ";", locales(k) == "US")
          end do
          expected = expected//IOFL_LF
        end do

        call check(text == expected, "A complex file should hold the text of cast for each number, locale "// &
                                     locales(k)//", im "//trim(ims(m))//".")
      end do
    end do
  end subroutine to_file_matches_cast_complex

  subroutine to_file_matches_cast_other_formats()
    !! The same with `fmt="f"`, whose numbers have different lengths, and with `fmt="z"`.
    real(real64), allocatable :: x(:,:)
    integer                   :: i, j, d

    allocate( x(700,3) )
    call random_number(x)

    do j = 1, size(x, dim=2)
      do i = 1, size(x, dim=1)
        x(i,j) = (x(i,j) - 0.5_real64)*10.0_real64**(mod(7*i + 13*j, 31) - 12)
        if ( mod(i, 50) == 0 ) x(i,j) = x(i,j)*10.0_real64**(mod(i, 500) - 250)
      end do
    end do

    x(1,1) = ieee_value(x(1,1), ieee_quiet_nan)
    x(2,1) = ieee_value(x(2,1), ieee_negative_inf)
    x(3,1) = 0.0_real64
    x(4,1) = -0.0_real64
    x(5,1) = -1.0e-9_real64                                                                 ! "-0.00", or "0.00"
    x(6,1) = huge(1.0_real64)
    x(7,1) = -tiny(1.0_real64)

    call expect_text_of_cast(x, "US", fmt="f")
    call expect_text_of_cast(x, "EU", fmt="f")

    do d = -1, 30, 3
      call expect_text_of_cast(x, "US", d, "f")
    end do

    call expect_text_of_cast(x, "EU", 2, "f")
    call expect_text_of_cast(x, "US", fmt="z")
  end subroutine to_file_matches_cast_other_formats

  subroutine to_file_matches_cast_edges()
    !! Numbers at powers of ten, next to them, and halfway between two decimals, whose digits are easy to get wrong.
    real(real64) :: x(41,6)
    integer      :: i, d

    do i = 1, size(x, dim=1)
      x(i,1) = 10.0_real64**(i - 26)
      x(i,2) = nearest(x(i,1), -1.0_real64)
      x(i,3) = nearest(x(i,1), 1.0_real64)
      x(i,4) = 7.0_real64*x(i,1)                                           ! 7.e-23 must not be rounded up to 1.e-22
      x(i,5) = (2*i + 1)/8.0_real64                                        ! Halfway for 0 to 2 decimals
      x(i,6) = nearest(1000*i + 0.5_real64, -1.0_real64)
    end do

    call expect_text_of_cast(x, "US", fmt="f")

    do d = 0, 16, 2
      call expect_text_of_cast(x, "US", d, "e")
      call expect_text_of_cast(x, "US", d + 1, "e")
      call expect_text_of_cast(x, "US", d, "f")
    end do
  end subroutine to_file_matches_cast_edges

  subroutine to_file_matches_cast_integers()
    !! Every kind of integer in both formats, with the largest and the most negative ones.
    integer(int64) :: x(4,3)
    integer        :: k
    character(len=1) :: fmts(2) = ["i", "z"]

    x = reshape([0_int64, -1_int64, 1_int64, 10_int64, -10_int64, 99_int64, huge(0_int64), -huge(0_int64), &
                 -huge(0_int64) - 1_int64, 100_int64, -128_int64, 127_int64], [4,3])

    do k = 1, size(fmts)
      call expect_integers(fmts(k))
    end do

  contains

    subroutine expect_integers(fmt)
      character(len=*), intent(in) :: fmt

      type(String)                  :: cells(4,3)
      character(len=:), allocatable :: file, expected
      integer(int32)                :: x32(4,3)
      integer(int16)                :: x16(4,3)
      integer(int8)                 :: x8(4,3)
      integer                       :: i, j

      file = scratch()//".csv"

      call to_file(x, file=file, header=["n"], fmt=fmt)
      call cast(x, into=cells, fmt=fmt)
      expected = "n1,n2,n3"//IOFL_LF//text_of(cells)
      call check(read_raw(file) == expected, "int64 with fmt "//fmt//".")

      do j = 1, 3
        do i = 1, 4
          x32(i,j) = int(max(min(x(i,j), int(huge(0_int32), int64)), -int(huge(0_int32), int64) - 1), int32)
          x16(i,j) = int(max(min(x(i,j), int(huge(0_int16), int64)), -int(huge(0_int16), int64) - 1), int16)
          x8(i,j)  = int(max(min(x(i,j), int(huge(0_int8), int64)), -int(huge(0_int8), int64) - 1), int8)
        end do
      end do

      call to_file(x32, file=file, fmt=fmt)
      call cast(x32, into=cells, fmt=fmt)
      call check(read_raw(file) == text_of(cells), "int32 with fmt "//fmt//".")

      call to_file(x16, file=file, fmt=fmt)
      call cast(x16, into=cells, fmt=fmt)
      call check(read_raw(file) == text_of(cells), "int16 with fmt "//fmt//".")

      call to_file(x8, file=file, fmt=fmt)
      call cast(x8, into=cells, fmt=fmt)
      call check(read_raw(file) == text_of(cells), "int8 with fmt "//fmt//".")
    end subroutine expect_integers

    function text_of(cells) result(text)
      type(String), intent(in)      :: cells(:,:)
      character(len=:), allocatable :: text

      integer :: i, j

      text = ""

      do i = 1, size(cells, dim=1)
        do j = 1, size(cells, dim=2)
          text = text//cells(i,j)%as_str()
          if ( j < size(cells, dim=2) ) text = text//","
        end do

        text = text//IOFL_LF
      end do
    end function text_of
  end subroutine to_file_matches_cast_integers

  subroutine to_file_quotes_numbers()
    !! A number or header with a character of the delimiter in it is quoted, and a pair in parentheses never is.
    character(len=:), allocatable :: file
    complex(real64)               :: z(1,2)

    file = scratch()//".csv"

    call to_file(reshape([1.5_real64, 20.0_real64], [1,2]), file=file, header=["a.b","c d"], delim=".", &
                 fmt="f", decimals=1)
    call check(read_raw(file) == '"a.b".c d'//IOFL_LF//'"1.5"."20.0"'//IOFL_LF, "Delimiter in every number.")

    call to_file(reshape([12, 34, 51], [1,3]), file=file, delim="1")
    call check(read_raw(file) == '"12"1341"51"'//IOFL_LF, "Delimiter in some integers.")

    call to_file(reshape([12, 34], [1,2]), file=file, header=['q"', "r "], delim="")
    call check(read_raw(file) == '"q"""r'//IOFL_LF//"1234"//IOFL_LF, "Empty delimiter.")

    z(1,1) = (1.0_real64,2.0_real64); z(1,2) = (3.0_real64,-4.0_real64)

    call to_file(z, file=file, header=["(a,b)","c,d  "], fmt="f", decimals=1)
    call check(read_raw(file) == '(a,b),"c,d"'//IOFL_LF//"(1.0,2.0),(3.0,-4.0)"//IOFL_LF, "Pairs.")

    call to_file(z, file=file, delim="+", fmt="f", decimals=1, im="j")
    call check(read_raw(file) == '"1.0+2.0j"+3.0-4.0j'//IOFL_LF, "Delimiter in a sum.")

    call to_file(z, file=file, fmt="f", decimals=1, im=",")
    call check(read_raw(file) == '"1.0+2.0,","3.0-4.0,"'//IOFL_LF, "Delimiter as the imaginary unit.")
  end subroutine to_file_quotes_numbers

  subroutine to_file_empty_arrays()
    !! Arrays without rows leave only the header, and arrays without columns leave an empty file with any delimiter.
    character(len=:), allocatable :: file
    real(real64)                  :: x(3,2)
    character(len=512)            :: msg
    integer                       :: st

    file = scratch()//".csv"; x = 1.0_real64

    call to_file(x(1:0,:), file=file, header=["a","b"], stat=st, errmsg=msg)
    call expect_equal(st, 0, "No rows.")
    call check(read_raw(file) == "a,b"//IOFL_LF, "No rows should leave the header.")

    call to_file(x(1:0,1), file=file, header=[" "], stat=st, errmsg=msg)
    call expect_equal(st, 0, "No rows and a blank header.")
    call check(read_raw(file) == '""'//IOFL_LF, "A blank header should be quoted, as an empty line would be skipped.")

    call to_file(x(:,1:0), file=file, delim="; ", stat=st, errmsg=msg)
    call expect_equal(st, 0, "No columns: "//trim(msg))
    call expect_equal(len(read_raw(file)), 0, "No columns should leave an empty file.")
  end subroutine to_file_empty_arrays

  subroutine to_file_larger_than_a_block()
    !! `to_file` writes a file in blocks of about a million characters. This one has three, and a header longer than
    !! the block that a small file gets.
    integer, allocatable          :: x(:,:), y(:,:)
    character(len=:), allocatable :: file, long
    integer                       :: i

    file = scratch()//".csv"
    x = reshape([(i*7919 - 1000000000, i = 1, 240000)], [40000,6])

    call to_file(x, file=file)
    call from_file(file, into=y)
    call check(all(shape(y) == shape(x)), "The shape should survive.")
    if ( all(shape(y) == shape(x)) ) call check(all(y == x), "The numbers should survive.")
    call check(len(read_raw(file)) > 2*2**20, "The file should have three blocks.")

    long = repeat("name", 500)
    call to_file([5], file=file, header=[long])
    call check(read_raw(file) == long//IOFL_LF//"5"//IOFL_LF, "A long header should be written whole.")
  end subroutine to_file_larger_than_a_block

  subroutine expect_text_of_cast(x, locale, decimals, fmt)
    real(real64),     intent(in)           :: x(:,:)
    character(len=*), intent(in)           :: locale
    integer,          intent(in), optional :: decimals
    character(len=*), intent(in), optional :: fmt

    character(len=:), allocatable :: file, text, expected, cell, delim, fmt_
    integer                       :: i, j, pos

    fmt_ = "e"
    if ( present(fmt) ) fmt_ = fmt

    file  = scratch()//".csv"
    delim = ","
    if ( locale == "EU" ) delim = ";"

    call to_file(x, file=file, locale=locale, fmt=fmt_, decimals=decimals)
    text = read_raw(file)

    allocate( character(len=len(text)) :: expected )
    pos = 0

    do i = 1, size(x, dim=1)
      do j = 1, size(x, dim=2)
        call cast(x(i,j), into=cell, locale=locale, fmt=fmt_, decimals=decimals)
        if ( j < size(x, dim=2) ) cell = cell//delim
        if ( j == size(x, dim=2) ) cell = cell//IOFL_LF

        if ( pos + len(cell) > len(expected) ) then
          call check(.false., "The file is shorter than the text of cast, fmt "//fmt_//", locale "//locale//"."); return
        end if

        expected(pos+1:pos+len(cell)) = cell
        pos = pos + len(cell)
      end do
    end do

    call expect_equal(pos, len(text), "the length of the file, fmt "//fmt_//", locale "//locale)
    call check(text == expected, "The file should hold the text of cast for each number, fmt "//fmt_//", locale "// &
                                 locale//".")
  end subroutine expect_text_of_cast
end module array_files_cases
