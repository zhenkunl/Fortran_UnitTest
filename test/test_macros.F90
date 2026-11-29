#include "unittest_macros.inc"

program test_macros
  use iso_fortran_env, only: r8 => real64
  use unittest, only: unittest_t, VERBOSITY_QUIET
  implicit none

  type(unittest_t) :: verifier, suite
  integer          :: u
  logical          :: reached_after_expect, reached_after_assert

  reached_after_expect = .false.
  reached_after_assert = .false.

  open(newunit=u, status='scratch', form='formatted', action='readwrite')
  call suite%init('MacroSuite', unit=u, verbosity=VERBOSITY_QUIET, color=.false.)
  call suite%add_case('expect_continues', case_expect_continues)
  call suite%add_case('assert_returns_early', case_assert_returns_early)
  call suite%add_case('all_macros_pass', case_all_macros_pass)
  call suite%run(stop_on_fail=.false.)
  close(u)

  call verifier%init('SelfVerify_Macros', color=.false.)
  call verifier%start_case('macro_flow_control')
  EXPECT_TRUE(verifier, reached_after_expect)
  EXPECT_FALSE(verifier, reached_after_assert)
  EXPECT_EQ(verifier, suite%total_cases(), 3)
  EXPECT_EQ(verifier, suite%passed_cases(), 1)
  EXPECT_EQ(verifier, suite%failed_cases(), 2)
  call verifier%end_case()

  call verifier%summary(stop_on_fail=.true.)

contains

  subroutine case_expect_continues(t)
    class(unittest_t), intent(inout) :: t
    EXPECT_EQ(t, 1, 2)
    reached_after_expect = .true.
    EXPECT_TRUE(t, .true.)
  end subroutine case_expect_continues

  subroutine case_assert_returns_early(t)
    class(unittest_t), intent(inout) :: t
    ASSERT_EQ(t, 1, 2)
    reached_after_assert = .true.
  end subroutine case_assert_returns_early

  subroutine case_all_macros_pass(t)
    class(unittest_t), intent(inout) :: t
    ASSERT_TRUE(t, 2 > 1)
    ASSERT_FALSE(t, 1 > 2)
    ASSERT_EQ(t, 10, 10)
    ASSERT_NE(t, 10, 20)
    ASSERT_NEAR(t, 0.1_r8 + 0.2_r8, 0.3_r8)
    ASSERT_NEAR_TOL(t, 10.0_r8, 10.05_r8, 0.0_r8, 1.0e-2_r8)
    ASSERT_GT(t, 5, 3)
    ASSERT_GE(t, 5, 5)
    ASSERT_LT(t, 2, 4)
    ASSERT_LE(t, 2, 2)
    ASSERT_CONTAINS(t, 'hello world', 'world')
    ASSERT_STARTS_WITH(t, 'hello world', 'hello')
    ASSERT_ENDS_WITH(t, 'hello world', 'world')
    ASSERT_EMPTY(t, '')
    ASSERT_FINITE(t, 1.0_r8)
  end subroutine case_all_macros_pass

end program test_macros
