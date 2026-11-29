program test_assertions
  use iso_fortran_env, only: i1 => int8, i2 => int16, i4 => int32, i8 => int64, &
#ifdef FORTRAN_UNITTEST_HAS_REAL128
                             r16 => real128, &
#endif
                             r4 => real32, r8 => real64
  use ieee_arithmetic, only: ieee_value, ieee_quiet_nan, ieee_positive_inf, ieee_negative_inf
  use string, only: string_t
  use unittest, only: unittest_t, VERBOSITY_QUIET
  implicit none

  type(unittest_t) :: t, probe
  integer          :: u
  real(r4)         :: nan4, inf4
  real(r8)         :: nan8, pos_inf8, neg_inf8
#ifdef FORTRAN_UNITTEST_HAS_REAL128
  real(r16)        :: nan16
#endif
  type(string_t)   :: s, uninit

  nan4     = ieee_value(0.0_r4, ieee_quiet_nan)
  inf4     = ieee_value(0.0_r4, ieee_positive_inf)
  nan8     = ieee_value(0.0_r8, ieee_quiet_nan)
  pos_inf8 = ieee_value(0.0_r8, ieee_positive_inf)
  neg_inf8 = ieee_value(0.0_r8, ieee_negative_inf)
#ifdef FORTRAN_UNITTEST_HAS_REAL128
  nan16    = ieee_value(0.0_r16, ieee_quiet_nan)
#endif

  call t%init('SelfVerify_Assertions', color=.false.)

  !--- 1. Floating-point & complex assert_near (passing cases) ---
  call t%start_case('near_passing')
  call t%assert_near(0.1_r4 + 0.2_r4, 0.3_r4, file=__FILE__, line=__LINE__)
  call t%assert_near(0.1_r8 + 0.2_r8, 0.3_r8, file=__FILE__, line=__LINE__)
#ifdef FORTRAN_UNITTEST_HAS_REAL128
  call t%assert_near(1.0_r16 / 3.0_r16 * 3.0_r16, 1.0_r16, file=__FILE__, line=__LINE__)
#endif
  call t%assert_near(100.0_r8, 100.05_r8, rtol=1.0e-3_r8, file=__FILE__, line=__LINE__)
  call t%assert_near(0.0_r8, 1.0e-5_r8, atol=1.0e-4_r8, rtol=0.0_r8, file=__FILE__, line=__LINE__)
  call t%assert_near(pos_inf8, pos_inf8, file=__FILE__, line=__LINE__)
  call t%assert_near((1.0_r4, 2.0_r4), (1.000001_r4, 2.0_r4), file=__FILE__, line=__LINE__)
  call t%assert_near((1.0_r8, -2.0_r8), cmplx(1.0_r8 + 1.0e-13_r8, -2.0_r8, kind=r8), file=__FILE__, line=__LINE__)
#ifdef FORTRAN_UNITTEST_HAS_REAL128
  call t%assert_near((1.0_r16, 2.0_r16), (1.0_r16, 2.0_r16), file=__FILE__, line=__LINE__)
#endif
  call t%assert_is_nan(nan4, file=__FILE__, line=__LINE__)
  call t%assert_is_nan(nan8, file=__FILE__, line=__LINE__)
#ifdef FORTRAN_UNITTEST_HAS_REAL128
  call t%assert_is_nan(nan16, file=__FILE__, line=__LINE__)
#endif
  call t%assert_is_finite(3.14_r4, file=__FILE__, line=__LINE__)
  call t%assert_is_finite(3.14_r8, file=__FILE__, line=__LINE__)
#ifdef FORTRAN_UNITTEST_HAS_REAL128
  call t%assert_is_finite(3.14_r16, file=__FILE__, line=__LINE__)
#endif
  call t%end_case()

  !--- 2. Floating-point failure cases (NaN must ALWAYS fail, +Inf /= -Inf, tight tol) ---
  open(newunit=u, status='scratch', form='formatted', action='readwrite')
  call probe%init('NearFails', unit=u, verbosity=VERBOSITY_QUIET, color=.false.)
  call probe%start_case('expected_failures')
  call probe%assert_near(nan8, nan8)                                  ! fail 1
  call probe%assert_near(nan8, 1.0_r8)                                ! fail 2
  call probe%assert_near(pos_inf8, neg_inf8)                          ! fail 3
  call probe%assert_near(1.0_r8, 1.01_r8, atol=1.0e-6_r8, rtol=0.0_r8)! fail 4
  call probe%assert_near(cmplx(nan4, 0.0_r4, kind=r4), (0.0_r4, 0.0_r4)) ! fail 5
  call probe%assert_is_finite(inf4)                                   ! fail 6
  call probe%assert_is_finite(nan8)                                   ! fail 7
  call probe%assert_is_nan(1.0_r8)                                    ! fail 8
  call probe%summary(stop_on_fail=.false.)
  close(u)

  call t%start_case('near_failure_detection')
  call t%assert_equal(probe%failed_assertions(), 8, file=__FILE__, line=__LINE__)
  call t%assert_equal(probe%passed_assertions(), 0, file=__FILE__, line=__LINE__)
  call t%end_case()

  !--- 3. Relational assertions ---
  call t%start_case('relational')
  call t%assert_greater(5_i1, 3_i1, file=__FILE__, line=__LINE__)
  call t%assert_greater(500_i2, 300_i2, file=__FILE__, line=__LINE__)
  call t%assert_greater(10_i4, -1_i4, file=__FILE__, line=__LINE__)
  call t%assert_greater(100_i8, 99_i8, file=__FILE__, line=__LINE__)
  call t%assert_greater(2.5_r4, 2.4_r4, file=__FILE__, line=__LINE__)
  call t%assert_greater(2.5_r8, 2.4_r8, file=__FILE__, line=__LINE__)
#ifdef FORTRAN_UNITTEST_HAS_REAL128
  call t%assert_greater(2.5_r16, 2.4_r16, file=__FILE__, line=__LINE__)
#endif

  call t%assert_greater_equal(5_i4, 5_i4, file=__FILE__, line=__LINE__)
  call t%assert_greater_equal(5.0_r8, 5.0_r8, file=__FILE__, line=__LINE__)

  call t%assert_less(1_i4, 2_i4, file=__FILE__, line=__LINE__)
  call t%assert_less(-3.5_r8, 0.0_r8, file=__FILE__, line=__LINE__)

  call t%assert_less_equal(2_i8, 2_i8, file=__FILE__, line=__LINE__)
#ifdef FORTRAN_UNITTEST_HAS_REAL128
  call t%assert_less_equal(1.0_r16, 1.0_r16, file=__FILE__, line=__LINE__)
#endif
  call t%end_case()

  !--- 4. String assertions ---
  call t%start_case('string_assertions')
  s = 'Fortran_UnitTest_v2'
  call t%assert_contains('hello world', 'world', file=__FILE__, line=__LINE__)
  call t%assert_contains(s, 'UnitTest', file=__FILE__, line=__LINE__)
  call t%assert_contains('hello world', string_t('lo wo'), file=__FILE__, line=__LINE__)
  call t%assert_contains(s, string_t('v2'), file=__FILE__, line=__LINE__)

  call t%assert_starts_with(s, 'Fortran', file=__FILE__, line=__LINE__)
  call t%assert_starts_with('prefix_val', string_t('prefix'), file=__FILE__, line=__LINE__)
  call t%assert_ends_with(s, '_v2', file=__FILE__, line=__LINE__)
  call t%assert_ends_with('file.F90', string_t('.F90'), file=__FILE__, line=__LINE__)

  call t%assert_empty('', file=__FILE__, line=__LINE__)
  call t%assert_empty(uninit, file=__FILE__, line=__LINE__)
  call t%end_case()

  call t%summary(stop_on_fail=.true.)
end program test_assertions
