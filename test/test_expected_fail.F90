!> Deliberately failing test registered with CTest WILL_FAIL TRUE to verify
!> that failing assertions cause a non-zero process exit code.
program test_expected_fail
  use unittest, only: unittest_t, VERBOSITY_QUIET
  implicit none

  type(unittest_t) :: t

  call t%init('ExpectedFailSuite', verbosity=VERBOSITY_QUIET, color=.false.)
  call t%start_case('deliberate_failure')
  call t%assert_equal(1, 2, file=__FILE__, line=__LINE__)
  call t%end_case()
  call t%summary(stop_on_fail=.true.)
end program test_expected_fail
