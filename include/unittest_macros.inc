! Optional preprocessor macros for Fortran_UnitTest v2.0
!
! Include in preprocessed Fortran (.F90) files with:
!   #include "unittest_macros.inc"
!
! - EXPECT_* macros record assertion failures and continue running the case.
! - ASSERT_* macros record assertion failures and immediately `return` from
!   the current test case subroutine.

#ifndef FORTRAN_UNITTEST_MACROS_INC
#define FORTRAN_UNITTEST_MACROS_INC

!--- Non-fatal EXPECT_* macros ---
#define EXPECT_TRUE(t, cond)                 call t%assert_true(cond, file=__FILE__, line=__LINE__)
#define EXPECT_FALSE(t, cond)                call t%assert_false(cond, file=__FILE__, line=__LINE__)
#define EXPECT_EQ(t, actual, expected)       call t%assert_equal(actual, expected, file=__FILE__, line=__LINE__)
#define EXPECT_NE(t, actual, expected)       call t%assert_not_equal(actual, expected, file=__FILE__, line=__LINE__)
#define EXPECT_NEAR(t, actual, expected)     call t%assert_near(actual, expected, file=__FILE__, line=__LINE__)
#define EXPECT_NEAR_TOL(t, a, e, at, rt)     call t%assert_near(a, e, atol=at, rtol=rt, file=__FILE__, line=__LINE__)
#define EXPECT_NAN(t, actual)                call t%assert_is_nan(actual, file=__FILE__, line=__LINE__)
#define EXPECT_FINITE(t, actual)             call t%assert_is_finite(actual, file=__FILE__, line=__LINE__)
#define EXPECT_GT(t, actual, expected)       call t%assert_greater(actual, expected, file=__FILE__, line=__LINE__)
#define EXPECT_GE(t, actual, expected)       call t%assert_greater_equal(actual, expected, file=__FILE__, line=__LINE__)
#define EXPECT_LT(t, actual, expected)       call t%assert_less(actual, expected, file=__FILE__, line=__LINE__)
#define EXPECT_LE(t, actual, expected)       call t%assert_less_equal(actual, expected, file=__FILE__, line=__LINE__)
#define EXPECT_CONTAINS(t, actual, sub)      call t%assert_contains(actual, sub, file=__FILE__, line=__LINE__)
#define EXPECT_STARTS_WITH(t, actual, pre)   call t%assert_starts_with(actual, pre, file=__FILE__, line=__LINE__)
#define EXPECT_ENDS_WITH(t, actual, suf)     call t%assert_ends_with(actual, suf, file=__FILE__, line=__LINE__)
#define EXPECT_EMPTY(t, actual)              call t%assert_empty(actual, file=__FILE__, line=__LINE__)

!--- Fatal ASSERT_* macros (early return on failure inside test case subroutine) ---
#define ASSERT_TRUE(t, cond)                 call t%assert_true(cond, file=__FILE__, line=__LINE__); if (t%case_failed()) return
#define ASSERT_FALSE(t, cond)                call t%assert_false(cond, file=__FILE__, line=__LINE__); if (t%case_failed()) return
#define ASSERT_EQ(t, actual, expected)       call t%assert_equal(actual, expected, file=__FILE__, line=__LINE__); if (t%case_failed()) return
#define ASSERT_NE(t, actual, expected)       call t%assert_not_equal(actual, expected, file=__FILE__, line=__LINE__); if (t%case_failed()) return
#define ASSERT_NEAR(t, actual, expected)     call t%assert_near(actual, expected, file=__FILE__, line=__LINE__); if (t%case_failed()) return
#define ASSERT_NEAR_TOL(t, a, e, at, rt)     call t%assert_near(a, e, atol=at, rtol=rt, file=__FILE__, line=__LINE__); if (t%case_failed()) return
#define ASSERT_NAN(t, actual)                call t%assert_is_nan(actual, file=__FILE__, line=__LINE__); if (t%case_failed()) return
#define ASSERT_FINITE(t, actual)             call t%assert_is_finite(actual, file=__FILE__, line=__LINE__); if (t%case_failed()) return
#define ASSERT_GT(t, actual, expected)       call t%assert_greater(actual, expected, file=__FILE__, line=__LINE__); if (t%case_failed()) return
#define ASSERT_GE(t, actual, expected)       call t%assert_greater_equal(actual, expected, file=__FILE__, line=__LINE__); if (t%case_failed()) return
#define ASSERT_LT(t, actual, expected)       call t%assert_less(actual, expected, file=__FILE__, line=__LINE__); if (t%case_failed()) return
#define ASSERT_LE(t, actual, expected)       call t%assert_less_equal(actual, expected, file=__FILE__, line=__LINE__); if (t%case_failed()) return
#define ASSERT_CONTAINS(t, actual, sub)      call t%assert_contains(actual, sub, file=__FILE__, line=__LINE__); if (t%case_failed()) return
#define ASSERT_STARTS_WITH(t, actual, pre)   call t%assert_starts_with(actual, pre, file=__FILE__, line=__LINE__); if (t%case_failed()) return
#define ASSERT_ENDS_WITH(t, actual, suf)     call t%assert_ends_with(actual, suf, file=__FILE__, line=__LINE__); if (t%case_failed()) return
#define ASSERT_EMPTY(t, actual)              call t%assert_empty(actual, file=__FILE__, line=__LINE__); if (t%case_failed()) return

#endif
