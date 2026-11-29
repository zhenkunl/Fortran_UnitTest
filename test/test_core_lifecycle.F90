program test_core_lifecycle
  use iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64
  use string, only: string_t
  use unittest, only: unittest_t, VERBOSITY_QUIET, VERBOSITY_VERBOSE
  implicit none

  type(unittest_t) :: suite, inner, verifier
  integer          :: setup_calls, teardown_calls, u, ios
  character(len=256) :: line_buf
  logical          :: found_empty_eq_msg, found_bool_msg

  setup_calls = 0
  teardown_calls = 0

  call verifier%init('SelfVerify_CoreLifecycle', verbosity=VERBOSITY_VERBOSE, color=.false.)

  !--- 1. Callback mode with fixtures, filter, skip, and fail ---
  open(newunit=u, status='scratch', form='formatted', action='readwrite')
  call suite%init('CallbackSuite', unit=u, verbosity=VERBOSITY_VERBOSE, color=.false.)
  call suite%set_up(on_setup)
  call suite%tear_down(on_teardown)
  call suite%add_case('pass_scalars', case_pass_scalars)
  call suite%add_case('fail_and_edge', case_fail_and_edge)
  call suite%add_case('skip_me', case_skip_me)
  call suite%run(stop_on_fail=.false.)

  call verifier%start_case('callback_mode_and_fixtures')
  call verifier%assert_equal(setup_calls, 3, message='set_up called once per case', file=__FILE__, line=__LINE__)
  call verifier%assert_equal(teardown_calls, 3, message='tear_down called once per case', file=__FILE__, line=__LINE__)
  call verifier%assert_equal(suite%total_cases(), 3, file=__FILE__, line=__LINE__)
  call verifier%assert_equal(suite%passed_cases(), 1, file=__FILE__, line=__LINE__)
  call verifier%assert_equal(suite%failed_cases(), 1, file=__FILE__, line=__LINE__)
  call verifier%assert_equal(suite%skipped_cases(), 1, file=__FILE__, line=__LINE__)
  call verifier%assert_false(suite%passed(), file=__FILE__, line=__LINE__)
  call verifier%assert_equal(suite%exit_code(), 1, file=__FILE__, line=__LINE__)

  ! Verify failure formatting fixes: empty string actual & boolean expected/actual order
  rewind(u)
  found_empty_eq_msg = .false.
  found_bool_msg = .false.
  do
    read(u, '(a)', iostat=ios) line_buf
    if (ios /= 0) exit
    if (index(line_buf, 'actual ("") == expected ("abc")') > 0) found_empty_eq_msg = .true.
    if (index(line_buf, 'expected True, got False') > 0) found_bool_msg = .true.
  end do
  close(u)
  call verifier%assert_true(found_empty_eq_msg, message='empty string actual formats as binary eq', &
                            file=__FILE__, line=__LINE__)
  call verifier%assert_true(found_bool_msg, message='assert_true(.false.) reports expected True, got False', &
                            file=__FILE__, line=__LINE__)
  call verifier%end_case()

  !--- 2. Filter pattern ---
  open(newunit=u, status='scratch', form='formatted', action='readwrite')
  call suite%init('FilteredSuite', unit=u, verbosity=VERBOSITY_QUIET, color=.false., filter='pass_')
  call suite%add_case('pass_scalars', case_pass_scalars)
  call suite%add_case('fail_and_edge', case_fail_and_edge)
  call suite%run(stop_on_fail=.false.)
  close(u)

  call verifier%start_case('filter_pattern')
  call verifier%assert_equal(suite%total_cases(), 1, file=__FILE__, line=__LINE__)
  call verifier%assert_equal(suite%passed_cases(), 1, file=__FILE__, line=__LINE__)
  call verifier%assert_true(suite%passed(), file=__FILE__, line=__LINE__)
  call verifier%assert_equal(suite%exit_code(), 0, file=__FILE__, line=__LINE__)
  call verifier%end_case()

  !--- 3. Imperative mode & state machine safety (unclosed case + direct assert without start_case) ---
  open(newunit=u, status='scratch', form='formatted', action='readwrite')
  call inner%init('ImperativeSuite', unit=u, verbosity=VERBOSITY_QUIET, color=.false.)
  ! Direct assert without calling start_case() must auto-open case1 safely
  call inner%assert_true(.true.)
  ! Starting another case without end_case() must auto-close case1
  call inner%start_case('explicit_case')
  call inner%assert_equal(10_i8, 10_i8)
  call inner%assert_not_equal('abc', 'abc ')
  ! Calling summary() without end_case() must auto-close explicit_case
  call inner%summary(stop_on_fail=.false.)
  close(u)

  call verifier%start_case('imperative_state_machine')
  call verifier%assert_equal(inner%total_cases(), 2, file=__FILE__, line=__LINE__)
  call verifier%assert_equal(inner%passed_cases(), 2, file=__FILE__, line=__LINE__)
  call verifier%assert_equal(inner%total_assertions(), 3, file=__FILE__, line=__LINE__)
  call verifier%assert_true(inner%passed(), file=__FILE__, line=__LINE__)
  call verifier%end_case()

  call verifier%summary(stop_on_fail=.true.)

contains

  subroutine on_setup(t)
    class(unittest_t), intent(inout) :: t
    associate(unused => t); end associate
    setup_calls = setup_calls + 1
  end subroutine on_setup

  subroutine on_teardown(t)
    class(unittest_t), intent(inout) :: t
    associate(unused => t); end associate
    teardown_calls = teardown_calls + 1
  end subroutine on_teardown

  subroutine case_pass_scalars(t)
    class(unittest_t), intent(inout) :: t
    type(string_t)                   :: s

    s = 'hello'
    call t%assert_true(2 > 1, file=__FILE__, line=__LINE__)
    call t%assert_false(1 > 2, file=__FILE__, line=__LINE__)
    call t%assert_equal(5_i1, 5_i1, file=__FILE__, line=__LINE__)
    call t%assert_equal(500_i2, 500_i2, file=__FILE__, line=__LINE__)
    call t%assert_equal(42_i4, 42_i4, file=__FILE__, line=__LINE__)
    call t%assert_equal(9000000000_i8, 9000000000_i8, file=__FILE__, line=__LINE__)
    call t%assert_equal(.true., .true., file=__FILE__, line=__LINE__)
    call t%assert_equal('abc', 'abc', file=__FILE__, line=__LINE__)
    call t%assert_equal(s, string_t('hello'), file=__FILE__, line=__LINE__)
    call t%assert_equal(s, 'hello', file=__FILE__, line=__LINE__)
    call t%assert_equal('hello', s, file=__FILE__, line=__LINE__)
    call t%assert_not_equal(1_i4, 2_i4, file=__FILE__, line=__LINE__)
    call t%assert_not_equal(s, 'hello ', file=__FILE__, line=__LINE__)
  end subroutine case_pass_scalars

  subroutine case_fail_and_edge(t)
    class(unittest_t), intent(inout) :: t

    call t%assert_true(.false., message='deliberate bool fail', file=__FILE__, line=__LINE__)
    call t%assert_equal('', 'abc', message='empty actual vs non-empty expected', file=__FILE__, line=__LINE__)
    call t%fail('manual failure', file=__FILE__, line=__LINE__)
  end subroutine case_fail_and_edge

  subroutine case_skip_me(t)
    class(unittest_t), intent(inout) :: t

    call t%skip('not implemented on this platform')
    ! Assertions after skip must be ignored
    call t%assert_true(.false.)
  end subroutine case_skip_me

end program test_core_lifecycle
