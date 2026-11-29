!> Core types, records, constants, and submodule interfaces for Fortran_UnitTest v2.0.
module unittest_types
  use iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, &
                             r4 => real32, r8 => real64, &
#ifdef FORTRAN_UNITTEST_HAS_REAL128
                             r16 => real128, &
#endif
                             output_unit
  use string, only: string_t
  implicit none
  private

  public :: unittest_t
  public :: test_proc_i
  public :: string_t
  public :: VERBOSITY_QUIET
  public :: VERBOSITY_NORMAL
  public :: VERBOSITY_VERBOSE

  !> Output verbosity levels
  integer, parameter :: VERBOSITY_QUIET   = 0
  integer, parameter :: VERBOSITY_NORMAL  = 1
  integer, parameter :: VERBOSITY_VERBOSE = 2

  !> Internal case status codes
  integer, parameter :: CASE_RUNNING = 0
  integer, parameter :: CASE_PASSED  = 1
  integer, parameter :: CASE_FAILED  = 2
  integer, parameter :: CASE_SKIPPED = 3

  !> Single recorded assertion outcome (decoupled from formatting)
  type :: assertion_record_t
    integer        :: id           = 0
    logical        :: passed       = .false.
    logical        :: is_unary     = .false.
    type(string_t) :: actual_str
    type(string_t) :: expected_str
    type(string_t) :: op_str
    type(string_t) :: detail
    type(string_t) :: message
    type(string_t) :: file_name
    integer        :: line_number  = -1
  end type assertion_record_t

  !> Recorded execution result of a single test case
  type :: case_record_t
    type(string_t)                         :: name
    integer                                :: status            = CASE_RUNNING
    type(string_t)                         :: skip_reason
    real(r8)                               :: elapsed_ms        = 0.0_r8
    integer(i8)                            :: start_tick        = 0_i8
    integer                                :: passed_assertions = 0
    integer                                :: failed_assertions = 0
    integer                                :: n_assertions      = 0
    type(assertion_record_t), allocatable  :: assertions(:)
  end type case_record_t

  !> Registered callback entry
  type :: case_entry_t
    type(string_t)                          :: name
    procedure(test_proc_i), pointer, nopass :: proc => null()
  end type case_entry_t

  !> Unified test suite runner and assertion context.
  !>
  !> Supports both callback registration (`add_case` + `set_up`/`tear_down` + `run`)
  !> and imperative block style (`start_case` ... `end_case` + `summary`).
  type :: unittest_t
    private
    type(string_t)                         :: name
    integer                                :: suite_number       = 0
    integer                                :: out_unit           = output_unit
    integer                                :: verbosity          = VERBOSITY_NORMAL
    logical                                :: use_color          = .true.
    type(string_t)                         :: filter_pattern
    type(string_t)                         :: junit_file
    logical                                :: initialized        = .false.
    logical                                :: header_printed     = .false.
    logical                                :: summary_printed    = .false.
    logical                                :: in_case            = .false.
    integer(i8)                            :: suite_start_tick   = 0_i8
    real(r8)                               :: total_elapsed_ms   = 0.0_r8

    ! Fixtures & registered cases (callback mode)
    procedure(test_proc_i), pointer, nopass :: setup_proc        => null()
    procedure(test_proc_i), pointer, nopass :: teardown_proc     => null()
    integer                                :: n_registered       = 0
    type(case_entry_t), allocatable        :: registered_cases(:)

    ! Executed case records & aggregate counters
    integer                                :: n_cases            = 0
    type(case_record_t), allocatable       :: cases(:)
    integer                                :: n_cases_passed     = 0
    integer                                :: n_cases_failed     = 0
    integer                                :: n_cases_skipped    = 0
    integer                                :: n_assert_passed    = 0
    integer                                :: n_assert_failed    = 0
  contains
    private

    !--- Lifecycle & configuration ---
    procedure, public, pass(self)  :: init              => unittest_init
    procedure, public, pass(self)  :: parse_args        => unittest_parse_args
    procedure, public, pass(self)  :: set_up            => unittest_set_up
    procedure, public, pass(self)  :: tear_down         => unittest_tear_down
    procedure, public, pass(self)  :: add_case          => unittest_add_case
    procedure, public, pass(self)  :: run               => unittest_run
    procedure, public, pass(self)  :: start_case        => unittest_start_case
    procedure, public, pass(self)  :: end_case          => unittest_end_case
    procedure, public, pass(self)  :: summary           => unittest_summary
    procedure, public, pass(self)  :: write_junit_xml   => unittest_write_junit_xml

    !--- Flow control & status queries ---
    procedure, public, pass(self)  :: fail              => unittest_fail
    procedure, public, pass(self)  :: skip              => unittest_skip
    procedure, public, pass(self)  :: passed            => unittest_passed
    procedure, public, pass(self)  :: case_failed       => unittest_case_failed
    procedure, public, pass(self)  :: is_skipped        => unittest_is_skipped
    procedure, public, pass(self)  :: total_cases       => unittest_total_cases
    procedure, public, pass(self)  :: passed_cases      => unittest_passed_cases
    procedure, public, pass(self)  :: failed_cases      => unittest_failed_cases
    procedure, public, pass(self)  :: skipped_cases     => unittest_skipped_cases
    procedure, public, pass(self)  :: total_assertions  => unittest_total_assertions
    procedure, public, pass(self)  :: passed_assertions => unittest_passed_assertions
    procedure, public, pass(self)  :: failed_assertions => unittest_failed_assertions
    procedure, public, pass(self)  :: exit_code         => unittest_exit_code

    !--- Boolean assertions ---
    procedure, public, pass(self)  :: assert_true       => unittest_assert_true
    procedure, public, pass(self)  :: assert_false      => unittest_assert_false

    !--- Exact equality assertions (discrete types: scalar + 1D/2D/3D arrays) ---
    generic, public                :: assert_equal => assert_equal_i1, assert_equal_i2,       &
                                                      assert_equal_i4, assert_equal_i8,       &
                                                      assert_equal_log,                       &
                                                      assert_equal_char,                      &
                                                      assert_equal_str,                       &
                                                      assert_equal_str_char,                  &
                                                      assert_equal_char_str,                  &
                                                      assert_eq_i4_1d, assert_eq_i4_2d, assert_eq_i4_3d,   &
                                                      assert_eq_i8_1d, assert_eq_i8_2d, assert_eq_i8_3d,   &
                                                      assert_eq_log_1d, assert_eq_log_2d, assert_eq_log_3d,&
                                                      assert_eq_str_1d, assert_eq_str_2d
    procedure, private, pass(self) :: assert_equal_i1
    procedure, private, pass(self) :: assert_equal_i2
    procedure, private, pass(self) :: assert_equal_i4
    procedure, private, pass(self) :: assert_equal_i8
    procedure, private, pass(self) :: assert_equal_log
    procedure, private, pass(self) :: assert_equal_char
    procedure, private, pass(self) :: assert_equal_str
    procedure, private, pass(self) :: assert_equal_str_char
    procedure, private, pass(self) :: assert_equal_char_str
    procedure, private, pass(self) :: assert_eq_i4_1d, assert_eq_i4_2d, assert_eq_i4_3d
    procedure, private, pass(self) :: assert_eq_i8_1d, assert_eq_i8_2d, assert_eq_i8_3d
    procedure, private, pass(self) :: assert_eq_log_1d, assert_eq_log_2d, assert_eq_log_3d
    procedure, private, pass(self) :: assert_eq_str_1d, assert_eq_str_2d

    !--- Exact inequality assertions ---
    generic, public                :: assert_not_equal => assert_ne_i1, assert_ne_i2, &
                                                          assert_ne_i4, assert_ne_i8, &
                                                          assert_ne_log,              &
                                                          assert_ne_char,             &
                                                          assert_ne_str,              &
                                                          assert_ne_str_char,         &
                                                          assert_ne_char_str
    procedure, private, pass(self) :: assert_ne_i1
    procedure, private, pass(self) :: assert_ne_i2
    procedure, private, pass(self) :: assert_ne_i4
    procedure, private, pass(self) :: assert_ne_i8
    procedure, private, pass(self) :: assert_ne_log
    procedure, private, pass(self) :: assert_ne_char
    procedure, private, pass(self) :: assert_ne_str
    procedure, private, pass(self) :: assert_ne_str_char
    procedure, private, pass(self) :: assert_ne_char_str

    !--- Floating-point & complex approximate assertions (scalar + 1D/2D/3D arrays) ---
    generic, public                :: assert_near => assert_near_r4, assert_near_r8,                  &
                                                     assert_near_c4, assert_near_c8,                  &
                                                     assert_near_r4_1d, assert_near_r4_2d, assert_near_r4_3d, &
                                                     assert_near_r8_1d, assert_near_r8_2d, assert_near_r8_3d, &
                                                     assert_near_c4_1d, assert_near_c4_2d,            &
#ifdef FORTRAN_UNITTEST_HAS_REAL128
                                                     assert_near_r16, assert_near_c16,                &
                                                     assert_near_r16_1d, assert_near_r16_2d,          &
#endif
                                                     assert_near_c8_1d, assert_near_c8_2d
    procedure, private, pass(self) :: assert_near_r4
    procedure, private, pass(self) :: assert_near_r8
    procedure, private, pass(self) :: assert_near_c4
    procedure, private, pass(self) :: assert_near_c8
    procedure, private, pass(self) :: assert_near_r4_1d, assert_near_r4_2d, assert_near_r4_3d
    procedure, private, pass(self) :: assert_near_r8_1d, assert_near_r8_2d, assert_near_r8_3d
    procedure, private, pass(self) :: assert_near_c4_1d, assert_near_c4_2d
    procedure, private, pass(self) :: assert_near_c8_1d, assert_near_c8_2d
#ifdef FORTRAN_UNITTEST_HAS_REAL128
    procedure, private, pass(self) :: assert_near_r16
    procedure, private, pass(self) :: assert_near_c16
    procedure, private, pass(self) :: assert_near_r16_1d, assert_near_r16_2d
#endif

    generic, public                :: assert_is_nan    => assert_is_nan_r4, &
#ifdef FORTRAN_UNITTEST_HAS_REAL128
                                                          assert_is_nan_r16, &
#endif
                                                          assert_is_nan_r8
    procedure, private, pass(self) :: assert_is_nan_r4
    procedure, private, pass(self) :: assert_is_nan_r8
#ifdef FORTRAN_UNITTEST_HAS_REAL128
    procedure, private, pass(self) :: assert_is_nan_r16
#endif

    generic, public                :: assert_is_finite => assert_is_finite_r4, &
#ifdef FORTRAN_UNITTEST_HAS_REAL128
                                                          assert_is_finite_r16, &
#endif
                                                          assert_is_finite_r8
    procedure, private, pass(self) :: assert_is_finite_r4
    procedure, private, pass(self) :: assert_is_finite_r8
#ifdef FORTRAN_UNITTEST_HAS_REAL128
    procedure, private, pass(self) :: assert_is_finite_r16
#endif

    !--- Relational assertions ---
    generic, public                :: assert_greater => assert_gt_i1, assert_gt_i2, assert_gt_i4, assert_gt_i8, &
#ifdef FORTRAN_UNITTEST_HAS_REAL128
                                                        assert_gt_r16, &
#endif
                                                        assert_gt_r4, assert_gt_r8
    procedure, private, pass(self) :: assert_gt_i1, assert_gt_i2, assert_gt_i4, assert_gt_i8
    procedure, private, pass(self) :: assert_gt_r4, assert_gt_r8
#ifdef FORTRAN_UNITTEST_HAS_REAL128
    procedure, private, pass(self) :: assert_gt_r16
#endif

    generic, public                :: assert_greater_equal => assert_ge_i1, assert_ge_i2, assert_ge_i4, assert_ge_i8, &
#ifdef FORTRAN_UNITTEST_HAS_REAL128
                                                              assert_ge_r16, &
#endif
                                                              assert_ge_r4, assert_ge_r8
    procedure, private, pass(self) :: assert_ge_i1, assert_ge_i2, assert_ge_i4, assert_ge_i8
    procedure, private, pass(self) :: assert_ge_r4, assert_ge_r8
#ifdef FORTRAN_UNITTEST_HAS_REAL128
    procedure, private, pass(self) :: assert_ge_r16
#endif

    generic, public                :: assert_less => assert_lt_i1, assert_lt_i2, assert_lt_i4, assert_lt_i8, &
#ifdef FORTRAN_UNITTEST_HAS_REAL128
                                                     assert_lt_r16, &
#endif
                                                     assert_lt_r4, assert_lt_r8
    procedure, private, pass(self) :: assert_lt_i1, assert_lt_i2, assert_lt_i4, assert_lt_i8
    procedure, private, pass(self) :: assert_lt_r4, assert_lt_r8
#ifdef FORTRAN_UNITTEST_HAS_REAL128
    procedure, private, pass(self) :: assert_lt_r16
#endif

    generic, public                :: assert_less_equal => assert_le_i1, assert_le_i2, assert_le_i4, assert_le_i8, &
#ifdef FORTRAN_UNITTEST_HAS_REAL128
                                                           assert_le_r16, &
#endif
                                                           assert_le_r4, assert_le_r8
    procedure, private, pass(self) :: assert_le_i1, assert_le_i2, assert_le_i4, assert_le_i8
    procedure, private, pass(self) :: assert_le_r4, assert_le_r8
#ifdef FORTRAN_UNITTEST_HAS_REAL128
    procedure, private, pass(self) :: assert_le_r16
#endif

    !--- String-specific assertions ---
    generic, public                :: assert_contains    => assert_contains_cc, assert_contains_sc, &
                                                            assert_contains_cs, assert_contains_ss
    procedure, private, pass(self) :: assert_contains_cc, assert_contains_sc, assert_contains_cs, assert_contains_ss

    generic, public                :: assert_starts_with => assert_starts_cc, assert_starts_sc, &
                                                            assert_starts_cs, assert_starts_ss
    procedure, private, pass(self) :: assert_starts_cc, assert_starts_sc, assert_starts_cs, assert_starts_ss

    generic, public                :: assert_ends_with   => assert_ends_cc, assert_ends_sc, &
                                                            assert_ends_cs, assert_ends_ss
    procedure, private, pass(self) :: assert_ends_cc, assert_ends_sc, assert_ends_cs, assert_ends_ss

    generic, public                :: assert_empty       => assert_empty_char, assert_empty_str
    procedure, private, pass(self) :: assert_empty_char, assert_empty_str
  end type unittest_t

  !> Callback interface for registered test cases and set_up/tear_down fixtures
  abstract interface
    subroutine test_proc_i(t)
      import unittest_t
      implicit none
      class(unittest_t), intent(inout) :: t
    end subroutine test_proc_i
  end interface

  !===========================================================================
  ! Submodule procedure interfaces
  !===========================================================================

  !--- Submodule: unittest_lifecycle ---
  interface
    module subroutine unittest_init(self, name, unit, verbosity, color, filter, junit_file, parse_cli)
      class(unittest_t), intent(inout)       :: self
      character(len=*), intent(in), optional :: name
      integer, intent(in), optional          :: unit
      integer, intent(in), optional          :: verbosity
      logical, intent(in), optional          :: color
      character(len=*), intent(in), optional :: filter
      character(len=*), intent(in), optional :: junit_file
      logical, intent(in), optional          :: parse_cli
    end subroutine unittest_init

    module subroutine unittest_set_up(self, proc)
      class(unittest_t), intent(inout) :: self
      procedure(test_proc_i)           :: proc
    end subroutine unittest_set_up

    module subroutine unittest_tear_down(self, proc)
      class(unittest_t), intent(inout) :: self
      procedure(test_proc_i)           :: proc
    end subroutine unittest_tear_down

    module subroutine unittest_add_case(self, name, proc)
      class(unittest_t), intent(inout) :: self
      character(len=*), intent(in)     :: name
      procedure(test_proc_i)           :: proc
    end subroutine unittest_add_case

    module subroutine unittest_run(self, stop_on_fail)
      class(unittest_t), intent(inout) :: self
      logical, intent(in), optional    :: stop_on_fail
    end subroutine unittest_run

    module subroutine unittest_start_case(self, case_name)
      class(unittest_t), intent(inout)       :: self
      character(len=*), intent(in), optional :: case_name
    end subroutine unittest_start_case

    module subroutine unittest_end_case(self)
      class(unittest_t), intent(inout) :: self
    end subroutine unittest_end_case

    module subroutine unittest_summary(self, stop_on_fail)
      class(unittest_t), intent(inout) :: self
      logical, intent(in), optional    :: stop_on_fail
    end subroutine unittest_summary

    module subroutine unittest_fail(self, message, file, line)
      class(unittest_t), intent(inout)       :: self
      character(len=*), intent(in), optional :: message
      character(len=*), intent(in), optional :: file
      integer, intent(in), optional          :: line
    end subroutine unittest_fail

    module subroutine unittest_skip(self, reason)
      class(unittest_t), intent(inout)       :: self
      character(len=*), intent(in), optional :: reason
    end subroutine unittest_skip

    module pure function unittest_passed(self) result(ok)
      class(unittest_t), intent(in) :: self
      logical                       :: ok
    end function unittest_passed

    module pure function unittest_case_failed(self) result(failed)
      class(unittest_t), intent(in) :: self
      logical                       :: failed
    end function unittest_case_failed

    module pure function unittest_is_skipped(self) result(skipped)
      class(unittest_t), intent(in) :: self
      logical                       :: skipped
    end function unittest_is_skipped

    module pure function unittest_total_cases(self) result(n)
      class(unittest_t), intent(in) :: self
      integer                       :: n
    end function unittest_total_cases

    module pure function unittest_passed_cases(self) result(n)
      class(unittest_t), intent(in) :: self
      integer                       :: n
    end function unittest_passed_cases

    module pure function unittest_failed_cases(self) result(n)
      class(unittest_t), intent(in) :: self
      integer                       :: n
    end function unittest_failed_cases

    module pure function unittest_skipped_cases(self) result(n)
      class(unittest_t), intent(in) :: self
      integer                       :: n
    end function unittest_skipped_cases

    module pure function unittest_total_assertions(self) result(n)
      class(unittest_t), intent(in) :: self
      integer                       :: n
    end function unittest_total_assertions

    module pure function unittest_passed_assertions(self) result(n)
      class(unittest_t), intent(in) :: self
      integer                       :: n
    end function unittest_passed_assertions

    module pure function unittest_failed_assertions(self) result(n)
      class(unittest_t), intent(in) :: self
      integer                       :: n
    end function unittest_failed_assertions

    module pure function unittest_exit_code(self) result(code)
      class(unittest_t), intent(in) :: self
      integer                       :: code
    end function unittest_exit_code

    ! Internal shared helper: record an assertion into the active case
    module subroutine record_assertion(self, passed, is_unary, actual_str, op_str, expected_str, &
                                       detail, message, file, line)
      class(unittest_t), intent(inout)       :: self
      logical, intent(in)                    :: passed
      logical, intent(in)                    :: is_unary
      type(string_t), intent(in)             :: actual_str
      type(string_t), intent(in)             :: op_str
      type(string_t), intent(in)             :: expected_str
      character(len=*), intent(in), optional :: detail
      character(len=*), intent(in), optional :: message
      character(len=*), intent(in), optional :: file
      integer, intent(in), optional          :: line
    end subroutine record_assertion
  end interface

  !--- Submodule: unittest_assert_scalar ---
  interface
    module subroutine unittest_assert_true(self, condition, message, file, line)
      class(unittest_t), intent(inout)       :: self
      logical, intent(in)                    :: condition
      character(len=*), intent(in), optional :: message
      character(len=*), intent(in), optional :: file
      integer, intent(in), optional          :: line
    end subroutine unittest_assert_true

    module subroutine unittest_assert_false(self, condition, message, file, line)
      class(unittest_t), intent(inout)       :: self
      logical, intent(in)                    :: condition
      character(len=*), intent(in), optional :: message
      character(len=*), intent(in), optional :: file
      integer, intent(in), optional          :: line
    end subroutine unittest_assert_false

    module subroutine assert_equal_i1(self, actual, expected, message, file, line)
      class(unittest_t), intent(inout)       :: self
      integer(i1), intent(in)                :: actual, expected
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_equal_i1

    module subroutine assert_equal_i2(self, actual, expected, message, file, line)
      class(unittest_t), intent(inout)       :: self
      integer(i2), intent(in)                :: actual, expected
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_equal_i2

    module subroutine assert_equal_i4(self, actual, expected, message, file, line)
      class(unittest_t), intent(inout)       :: self
      integer(i4), intent(in)                :: actual, expected
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_equal_i4

    module subroutine assert_equal_i8(self, actual, expected, message, file, line)
      class(unittest_t), intent(inout)       :: self
      integer(i8), intent(in)                :: actual, expected
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_equal_i8

    module subroutine assert_equal_log(self, actual, expected, message, file, line)
      class(unittest_t), intent(inout)       :: self
      logical, intent(in)                    :: actual, expected
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_equal_log

    module subroutine assert_equal_char(self, actual, expected, message, file, line)
      class(unittest_t), intent(inout)       :: self
      character(len=*), intent(in)           :: actual, expected
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_equal_char

    module subroutine assert_equal_str(self, actual, expected, message, file, line)
      class(unittest_t), intent(inout)       :: self
      type(string_t), intent(in)             :: actual, expected
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_equal_str

    module subroutine assert_equal_str_char(self, actual, expected, message, file, line)
      class(unittest_t), intent(inout)       :: self
      type(string_t), intent(in)             :: actual
      character(len=*), intent(in)           :: expected
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_equal_str_char

    module subroutine assert_equal_char_str(self, actual, expected, message, file, line)
      class(unittest_t), intent(inout)       :: self
      character(len=*), intent(in)           :: actual
      type(string_t), intent(in)             :: expected
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_equal_char_str

    module subroutine assert_ne_i1(self, actual, expected, message, file, line)
      class(unittest_t), intent(inout)       :: self
      integer(i1), intent(in)                :: actual, expected
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_ne_i1

    module subroutine assert_ne_i2(self, actual, expected, message, file, line)
      class(unittest_t), intent(inout)       :: self
      integer(i2), intent(in)                :: actual, expected
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_ne_i2

    module subroutine assert_ne_i4(self, actual, expected, message, file, line)
      class(unittest_t), intent(inout)       :: self
      integer(i4), intent(in)                :: actual, expected
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_ne_i4

    module subroutine assert_ne_i8(self, actual, expected, message, file, line)
      class(unittest_t), intent(inout)       :: self
      integer(i8), intent(in)                :: actual, expected
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_ne_i8

    module subroutine assert_ne_log(self, actual, expected, message, file, line)
      class(unittest_t), intent(inout)       :: self
      logical, intent(in)                    :: actual, expected
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_ne_log

    module subroutine assert_ne_char(self, actual, expected, message, file, line)
      class(unittest_t), intent(inout)       :: self
      character(len=*), intent(in)           :: actual, expected
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_ne_char

    module subroutine assert_ne_str(self, actual, expected, message, file, line)
      class(unittest_t), intent(inout)       :: self
      type(string_t), intent(in)             :: actual, expected
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_ne_str

    module subroutine assert_ne_str_char(self, actual, expected, message, file, line)
      class(unittest_t), intent(inout)       :: self
      type(string_t), intent(in)             :: actual
      character(len=*), intent(in)           :: expected
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_ne_str_char

    module subroutine assert_ne_char_str(self, actual, expected, message, file, line)
      class(unittest_t), intent(inout)       :: self
      character(len=*), intent(in)           :: actual
      type(string_t), intent(in)             :: expected
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_ne_char_str
  end interface

  !--- Submodule: unittest_report ---
  interface
    module subroutine report_suite_header(self)
      class(unittest_t), intent(inout) :: self
    end subroutine report_suite_header

    module subroutine report_case_header(self, idx)
      class(unittest_t), intent(in) :: self
      integer, intent(in)           :: idx
    end subroutine report_case_header

    module subroutine report_assertion(self, rec)
      class(unittest_t), intent(in)      :: self
      type(assertion_record_t), intent(in) :: rec
    end subroutine report_assertion

    module subroutine report_case_footer(self, idx)
      class(unittest_t), intent(in) :: self
      integer, intent(in)           :: idx
    end subroutine report_case_footer

    module subroutine report_suite_summary(self)
      class(unittest_t), intent(in) :: self
    end subroutine report_suite_summary

    module subroutine unittest_write_junit_xml(self, filename, iostat)
      class(unittest_t), intent(in)  :: self
      character(len=*), intent(in)   :: filename
      integer, intent(out), optional :: iostat
    end subroutine unittest_write_junit_xml
  end interface

  !--- Submodule: unittest_assert_near ---
  interface
    module subroutine assert_near_r4(self, actual, expected, atol, rtol, message, file, line)
      class(unittest_t), intent(inout)       :: self
      real(r4), intent(in)                   :: actual, expected
      real(r4), intent(in), optional         :: atol, rtol
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_near_r4

    module subroutine assert_near_r8(self, actual, expected, atol, rtol, message, file, line)
      class(unittest_t), intent(inout)       :: self
      real(r8), intent(in)                   :: actual, expected
      real(r8), intent(in), optional         :: atol, rtol
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_near_r8

#ifdef FORTRAN_UNITTEST_HAS_REAL128
    module subroutine assert_near_r16(self, actual, expected, atol, rtol, message, file, line)
      class(unittest_t), intent(inout)       :: self
      real(r16), intent(in)                  :: actual, expected
      real(r16), intent(in), optional        :: atol, rtol
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_near_r16
#endif

    module subroutine assert_near_c4(self, actual, expected, atol, rtol, message, file, line)
      class(unittest_t), intent(inout)       :: self
      complex(r4), intent(in)                :: actual, expected
      real(r4), intent(in), optional         :: atol, rtol
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_near_c4

    module subroutine assert_near_c8(self, actual, expected, atol, rtol, message, file, line)
      class(unittest_t), intent(inout)       :: self
      complex(r8), intent(in)                :: actual, expected
      real(r8), intent(in), optional         :: atol, rtol
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_near_c8

#ifdef FORTRAN_UNITTEST_HAS_REAL128
    module subroutine assert_near_c16(self, actual, expected, atol, rtol, message, file, line)
      class(unittest_t), intent(inout)       :: self
      complex(r16), intent(in)               :: actual, expected
      real(r16), intent(in), optional        :: atol, rtol
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_near_c16
#endif

    module subroutine assert_is_nan_r4(self, actual, message, file, line)
      class(unittest_t), intent(inout)       :: self
      real(r4), intent(in)                   :: actual
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_is_nan_r4

    module subroutine assert_is_nan_r8(self, actual, message, file, line)
      class(unittest_t), intent(inout)       :: self
      real(r8), intent(in)                   :: actual
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_is_nan_r8

#ifdef FORTRAN_UNITTEST_HAS_REAL128
    module subroutine assert_is_nan_r16(self, actual, message, file, line)
      class(unittest_t), intent(inout)       :: self
      real(r16), intent(in)                  :: actual
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_is_nan_r16
#endif

    module subroutine assert_is_finite_r4(self, actual, message, file, line)
      class(unittest_t), intent(inout)       :: self
      real(r4), intent(in)                   :: actual
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_is_finite_r4

    module subroutine assert_is_finite_r8(self, actual, message, file, line)
      class(unittest_t), intent(inout)       :: self
      real(r8), intent(in)                   :: actual
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_is_finite_r8

#ifdef FORTRAN_UNITTEST_HAS_REAL128
    module subroutine assert_is_finite_r16(self, actual, message, file, line)
      class(unittest_t), intent(inout)       :: self
      real(r16), intent(in)                  :: actual
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_is_finite_r16
#endif
  end interface

  !--- Submodule: unittest_assert_relational ---
  interface
    module subroutine assert_gt_i1(self, actual, expected, message, file, line)
      class(unittest_t), intent(inout)       :: self
      integer(i1), intent(in)                :: actual, expected
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_gt_i1
    module subroutine assert_gt_i2(self, actual, expected, message, file, line)
      class(unittest_t), intent(inout)       :: self
      integer(i2), intent(in)                :: actual, expected
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_gt_i2
    module subroutine assert_gt_i4(self, actual, expected, message, file, line)
      class(unittest_t), intent(inout)       :: self
      integer(i4), intent(in)                :: actual, expected
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_gt_i4
    module subroutine assert_gt_i8(self, actual, expected, message, file, line)
      class(unittest_t), intent(inout)       :: self
      integer(i8), intent(in)                :: actual, expected
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_gt_i8
    module subroutine assert_gt_r4(self, actual, expected, message, file, line)
      class(unittest_t), intent(inout)       :: self
      real(r4), intent(in)                   :: actual, expected
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_gt_r4
    module subroutine assert_gt_r8(self, actual, expected, message, file, line)
      class(unittest_t), intent(inout)       :: self
      real(r8), intent(in)                   :: actual, expected
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_gt_r8
#ifdef FORTRAN_UNITTEST_HAS_REAL128
    module subroutine assert_gt_r16(self, actual, expected, message, file, line)
      class(unittest_t), intent(inout)       :: self
      real(r16), intent(in)                  :: actual, expected
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_gt_r16
#endif

    module subroutine assert_ge_i1(self, actual, expected, message, file, line)
      class(unittest_t), intent(inout)       :: self
      integer(i1), intent(in)                :: actual, expected
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_ge_i1
    module subroutine assert_ge_i2(self, actual, expected, message, file, line)
      class(unittest_t), intent(inout)       :: self
      integer(i2), intent(in)                :: actual, expected
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_ge_i2
    module subroutine assert_ge_i4(self, actual, expected, message, file, line)
      class(unittest_t), intent(inout)       :: self
      integer(i4), intent(in)                :: actual, expected
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_ge_i4
    module subroutine assert_ge_i8(self, actual, expected, message, file, line)
      class(unittest_t), intent(inout)       :: self
      integer(i8), intent(in)                :: actual, expected
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_ge_i8
    module subroutine assert_ge_r4(self, actual, expected, message, file, line)
      class(unittest_t), intent(inout)       :: self
      real(r4), intent(in)                   :: actual, expected
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_ge_r4
    module subroutine assert_ge_r8(self, actual, expected, message, file, line)
      class(unittest_t), intent(inout)       :: self
      real(r8), intent(in)                   :: actual, expected
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_ge_r8
#ifdef FORTRAN_UNITTEST_HAS_REAL128
    module subroutine assert_ge_r16(self, actual, expected, message, file, line)
      class(unittest_t), intent(inout)       :: self
      real(r16), intent(in)                  :: actual, expected
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_ge_r16
#endif

    module subroutine assert_lt_i1(self, actual, expected, message, file, line)
      class(unittest_t), intent(inout)       :: self
      integer(i1), intent(in)                :: actual, expected
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_lt_i1
    module subroutine assert_lt_i2(self, actual, expected, message, file, line)
      class(unittest_t), intent(inout)       :: self
      integer(i2), intent(in)                :: actual, expected
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_lt_i2
    module subroutine assert_lt_i4(self, actual, expected, message, file, line)
      class(unittest_t), intent(inout)       :: self
      integer(i4), intent(in)                :: actual, expected
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_lt_i4
    module subroutine assert_lt_i8(self, actual, expected, message, file, line)
      class(unittest_t), intent(inout)       :: self
      integer(i8), intent(in)                :: actual, expected
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_lt_i8
    module subroutine assert_lt_r4(self, actual, expected, message, file, line)
      class(unittest_t), intent(inout)       :: self
      real(r4), intent(in)                   :: actual, expected
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_lt_r4
    module subroutine assert_lt_r8(self, actual, expected, message, file, line)
      class(unittest_t), intent(inout)       :: self
      real(r8), intent(in)                   :: actual, expected
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_lt_r8
#ifdef FORTRAN_UNITTEST_HAS_REAL128
    module subroutine assert_lt_r16(self, actual, expected, message, file, line)
      class(unittest_t), intent(inout)       :: self
      real(r16), intent(in)                  :: actual, expected
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_lt_r16
#endif

    module subroutine assert_le_i1(self, actual, expected, message, file, line)
      class(unittest_t), intent(inout)       :: self
      integer(i1), intent(in)                :: actual, expected
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_le_i1
    module subroutine assert_le_i2(self, actual, expected, message, file, line)
      class(unittest_t), intent(inout)       :: self
      integer(i2), intent(in)                :: actual, expected
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_le_i2
    module subroutine assert_le_i4(self, actual, expected, message, file, line)
      class(unittest_t), intent(inout)       :: self
      integer(i4), intent(in)                :: actual, expected
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_le_i4
    module subroutine assert_le_i8(self, actual, expected, message, file, line)
      class(unittest_t), intent(inout)       :: self
      integer(i8), intent(in)                :: actual, expected
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_le_i8
    module subroutine assert_le_r4(self, actual, expected, message, file, line)
      class(unittest_t), intent(inout)       :: self
      real(r4), intent(in)                   :: actual, expected
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_le_r4
    module subroutine assert_le_r8(self, actual, expected, message, file, line)
      class(unittest_t), intent(inout)       :: self
      real(r8), intent(in)                   :: actual, expected
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_le_r8
#ifdef FORTRAN_UNITTEST_HAS_REAL128
    module subroutine assert_le_r16(self, actual, expected, message, file, line)
      class(unittest_t), intent(inout)       :: self
      real(r16), intent(in)                  :: actual, expected
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_le_r16
#endif
  end interface

  !--- Submodule: unittest_assert_string ---
  interface
    module subroutine assert_contains_cc(self, actual, substring, message, file, line)
      class(unittest_t), intent(inout)       :: self
      character(len=*), intent(in)           :: actual, substring
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_contains_cc
    module subroutine assert_contains_sc(self, actual, substring, message, file, line)
      class(unittest_t), intent(inout)       :: self
      type(string_t), intent(in)             :: actual
      character(len=*), intent(in)           :: substring
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_contains_sc
    module subroutine assert_contains_cs(self, actual, substring, message, file, line)
      class(unittest_t), intent(inout)       :: self
      character(len=*), intent(in)           :: actual
      type(string_t), intent(in)             :: substring
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_contains_cs
    module subroutine assert_contains_ss(self, actual, substring, message, file, line)
      class(unittest_t), intent(inout)       :: self
      type(string_t), intent(in)             :: actual, substring
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_contains_ss

    module subroutine assert_starts_cc(self, actual, prefix, message, file, line)
      class(unittest_t), intent(inout)       :: self
      character(len=*), intent(in)           :: actual, prefix
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_starts_cc
    module subroutine assert_starts_sc(self, actual, prefix, message, file, line)
      class(unittest_t), intent(inout)       :: self
      type(string_t), intent(in)             :: actual
      character(len=*), intent(in)           :: prefix
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_starts_sc
    module subroutine assert_starts_cs(self, actual, prefix, message, file, line)
      class(unittest_t), intent(inout)       :: self
      character(len=*), intent(in)           :: actual
      type(string_t), intent(in)             :: prefix
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_starts_cs
    module subroutine assert_starts_ss(self, actual, prefix, message, file, line)
      class(unittest_t), intent(inout)       :: self
      type(string_t), intent(in)             :: actual, prefix
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_starts_ss

    module subroutine assert_ends_cc(self, actual, suffix, message, file, line)
      class(unittest_t), intent(inout)       :: self
      character(len=*), intent(in)           :: actual, suffix
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_ends_cc
    module subroutine assert_ends_sc(self, actual, suffix, message, file, line)
      class(unittest_t), intent(inout)       :: self
      type(string_t), intent(in)             :: actual
      character(len=*), intent(in)           :: suffix
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_ends_sc
    module subroutine assert_ends_cs(self, actual, suffix, message, file, line)
      class(unittest_t), intent(inout)       :: self
      character(len=*), intent(in)           :: actual
      type(string_t), intent(in)             :: suffix
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_ends_cs
    module subroutine assert_ends_ss(self, actual, suffix, message, file, line)
      class(unittest_t), intent(inout)       :: self
      type(string_t), intent(in)             :: actual, suffix
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_ends_ss

    module subroutine assert_empty_char(self, actual, message, file, line)
      class(unittest_t), intent(inout)       :: self
      character(len=*), intent(in)           :: actual
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_empty_char
    module subroutine assert_empty_str(self, actual, message, file, line)
      class(unittest_t), intent(inout)       :: self
      type(string_t), intent(in)             :: actual
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_empty_str
  end interface

  !--- Submodule: unittest_assert_array ---
  interface
    module subroutine assert_eq_i4_1d(self, actual, expected, message, file, line)
      class(unittest_t), intent(inout)       :: self
      integer(i4), intent(in)                :: actual(:), expected(:)
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_eq_i4_1d
    module subroutine assert_eq_i4_2d(self, actual, expected, message, file, line)
      class(unittest_t), intent(inout)       :: self
      integer(i4), intent(in)                :: actual(:,:), expected(:,:)
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_eq_i4_2d
    module subroutine assert_eq_i4_3d(self, actual, expected, message, file, line)
      class(unittest_t), intent(inout)       :: self
      integer(i4), intent(in)                :: actual(:,:,:), expected(:,:,:)
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_eq_i4_3d

    module subroutine assert_eq_i8_1d(self, actual, expected, message, file, line)
      class(unittest_t), intent(inout)       :: self
      integer(i8), intent(in)                :: actual(:), expected(:)
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_eq_i8_1d
    module subroutine assert_eq_i8_2d(self, actual, expected, message, file, line)
      class(unittest_t), intent(inout)       :: self
      integer(i8), intent(in)                :: actual(:,:), expected(:,:)
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_eq_i8_2d
    module subroutine assert_eq_i8_3d(self, actual, expected, message, file, line)
      class(unittest_t), intent(inout)       :: self
      integer(i8), intent(in)                :: actual(:,:,:), expected(:,:,:)
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_eq_i8_3d

    module subroutine assert_eq_log_1d(self, actual, expected, message, file, line)
      class(unittest_t), intent(inout)       :: self
      logical, intent(in)                    :: actual(:), expected(:)
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_eq_log_1d
    module subroutine assert_eq_log_2d(self, actual, expected, message, file, line)
      class(unittest_t), intent(inout)       :: self
      logical, intent(in)                    :: actual(:,:), expected(:,:)
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_eq_log_2d
    module subroutine assert_eq_log_3d(self, actual, expected, message, file, line)
      class(unittest_t), intent(inout)       :: self
      logical, intent(in)                    :: actual(:,:,:), expected(:,:,:)
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_eq_log_3d

    module subroutine assert_eq_str_1d(self, actual, expected, message, file, line)
      class(unittest_t), intent(inout)       :: self
      type(string_t), intent(in)             :: actual(:), expected(:)
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_eq_str_1d
    module subroutine assert_eq_str_2d(self, actual, expected, message, file, line)
      class(unittest_t), intent(inout)       :: self
      type(string_t), intent(in)             :: actual(:,:), expected(:,:)
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_eq_str_2d

    module subroutine assert_near_r4_1d(self, actual, expected, atol, rtol, message, file, line)
      class(unittest_t), intent(inout)       :: self
      real(r4), intent(in)                   :: actual(:), expected(:)
      real(r4), intent(in), optional         :: atol, rtol
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_near_r4_1d
    module subroutine assert_near_r4_2d(self, actual, expected, atol, rtol, message, file, line)
      class(unittest_t), intent(inout)       :: self
      real(r4), intent(in)                   :: actual(:,:), expected(:,:)
      real(r4), intent(in), optional         :: atol, rtol
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_near_r4_2d
    module subroutine assert_near_r4_3d(self, actual, expected, atol, rtol, message, file, line)
      class(unittest_t), intent(inout)       :: self
      real(r4), intent(in)                   :: actual(:,:,:), expected(:,:,:)
      real(r4), intent(in), optional         :: atol, rtol
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_near_r4_3d

    module subroutine assert_near_r8_1d(self, actual, expected, atol, rtol, message, file, line)
      class(unittest_t), intent(inout)       :: self
      real(r8), intent(in)                   :: actual(:), expected(:)
      real(r8), intent(in), optional         :: atol, rtol
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_near_r8_1d
    module subroutine assert_near_r8_2d(self, actual, expected, atol, rtol, message, file, line)
      class(unittest_t), intent(inout)       :: self
      real(r8), intent(in)                   :: actual(:,:), expected(:,:)
      real(r8), intent(in), optional         :: atol, rtol
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_near_r8_2d
    module subroutine assert_near_r8_3d(self, actual, expected, atol, rtol, message, file, line)
      class(unittest_t), intent(inout)       :: self
      real(r8), intent(in)                   :: actual(:,:,:), expected(:,:,:)
      real(r8), intent(in), optional         :: atol, rtol
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_near_r8_3d

#ifdef FORTRAN_UNITTEST_HAS_REAL128
    module subroutine assert_near_r16_1d(self, actual, expected, atol, rtol, message, file, line)
      class(unittest_t), intent(inout)       :: self
      real(r16), intent(in)                  :: actual(:), expected(:)
      real(r16), intent(in), optional        :: atol, rtol
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_near_r16_1d
    module subroutine assert_near_r16_2d(self, actual, expected, atol, rtol, message, file, line)
      class(unittest_t), intent(inout)       :: self
      real(r16), intent(in)                  :: actual(:,:), expected(:,:)
      real(r16), intent(in), optional        :: atol, rtol
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_near_r16_2d
#endif

    module subroutine assert_near_c4_1d(self, actual, expected, atol, rtol, message, file, line)
      class(unittest_t), intent(inout)       :: self
      complex(r4), intent(in)                :: actual(:), expected(:)
      real(r4), intent(in), optional         :: atol, rtol
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_near_c4_1d
    module subroutine assert_near_c4_2d(self, actual, expected, atol, rtol, message, file, line)
      class(unittest_t), intent(inout)       :: self
      complex(r4), intent(in)                :: actual(:,:), expected(:,:)
      real(r4), intent(in), optional         :: atol, rtol
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_near_c4_2d

    module subroutine assert_near_c8_1d(self, actual, expected, atol, rtol, message, file, line)
      class(unittest_t), intent(inout)       :: self
      complex(r8), intent(in)                :: actual(:), expected(:)
      real(r8), intent(in), optional         :: atol, rtol
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_near_c8_1d
    module subroutine assert_near_c8_2d(self, actual, expected, atol, rtol, message, file, line)
      class(unittest_t), intent(inout)       :: self
      complex(r8), intent(in)                :: actual(:,:), expected(:,:)
      real(r8), intent(in), optional         :: atol, rtol
      character(len=*), intent(in), optional :: message, file
      integer, intent(in), optional          :: line
    end subroutine assert_near_c8_2d
  end interface

  !--- Submodule: unittest_cli ---
  interface
    module subroutine unittest_parse_args(self)
      class(unittest_t), intent(inout) :: self
    end subroutine unittest_parse_args
  end interface

end module unittest_types
