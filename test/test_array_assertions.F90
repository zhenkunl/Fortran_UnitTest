program test_array_assertions
  use iso_fortran_env, only: i4 => int32, i8 => int64, &
#ifdef FORTRAN_UNITTEST_HAS_REAL128
                             r16 => real128, &
#endif
                             r4 => real32, r8 => real64
  use ieee_arithmetic, only: ieee_value, ieee_quiet_nan
  use string, only: string_t
  use unittest, only: unittest_t, VERBOSITY_QUIET
  implicit none

  type(unittest_t) :: t, probe
  integer          :: u, ios
  character(len=256) :: line_buf
  logical          :: saw_shape, saw_coord, saw_nan, saw_maxdiff
  integer(i4)      :: m1(2, 3), m2(2, 3), c1(2, 2, 2), c2(2, 2, 2)
  real(r8)         :: rm1(2, 3), rm2(2, 3), r3a(2, 2, 2), r3b(2, 2, 2)
  complex(r8)      :: cm1(2, 2), cm2(2, 2)
  type(string_t)   :: sa(2), sb(2)

  call t%init('SelfVerify_ArrayAssertions', color=.false.)

  !--- 1. Passing 1D / 2D / 3D assertions ---
  call t%start_case('arrays_passing')
  call t%assert_equal([1_i4, 2_i4, 3_i4], [1_i4, 2_i4, 3_i4], file=__FILE__, line=__LINE__)
  call t%assert_equal([10_i8, 20_i8], [10_i8, 20_i8], file=__FILE__, line=__LINE__)
  call t%assert_equal([.true., .false.], [.true., .false.], file=__FILE__, line=__LINE__)

  sa = [string_t('foo'), string_t('bar')]
  sb = [string_t('foo'), string_t('bar')]
  call t%assert_equal(sa, sb, file=__FILE__, line=__LINE__)

  m1 = reshape([1, 2, 3, 4, 5, 6], [2, 3])
  m2 = m1
  call t%assert_equal(m1, m2, file=__FILE__, line=__LINE__)

  c1 = 7
  c2 = 7
  call t%assert_equal(c1, c2, file=__FILE__, line=__LINE__)

  rm1 = reshape([1.0_r8, 2.0_r8, 3.0_r8, 4.0_r8, 5.0_r8, 6.0_r8], [2, 3])
  rm2 = rm1 + 1.0e-13_r8
  call t%assert_near(rm1, rm2, file=__FILE__, line=__LINE__)
  call t%assert_near([1.0_r4, 2.0_r4], [1.000001_r4, 2.0_r4], file=__FILE__, line=__LINE__)
#ifdef FORTRAN_UNITTEST_HAS_REAL128
  call t%assert_near([1.0_r16, 2.0_r16], [1.0_r16, 2.0_r16], file=__FILE__, line=__LINE__)
#endif

  r3a = 1.5_r8; r3b = 1.5_r8 + 1.0e-14_r8
  call t%assert_near(r3a, r3b, file=__FILE__, line=__LINE__)

  cm1 = (1.0_r8, -2.0_r8)
  cm2 = cm1 + (1.0e-13_r8, 0.0_r8)
  call t%assert_near(cm1, cm2, file=__FILE__, line=__LINE__)
  call t%end_case()

  !--- 2. Failing diagnostics: shape mismatch, (i,j,k) coordinate, max_diff, NaN ---
  open(newunit=u, status='scratch', form='formatted', action='readwrite')
  call probe%init('ArrayFails', unit=u, verbosity=VERBOSITY_QUIET, color=.false.)
  call probe%start_case('array_diagnostics')

  ! Shape mismatch
  call probe%assert_equal([1_i4, 2_i4], [1_i4, 2_i4, 3_i4])

  ! 3D coordinate mismatch at (2, 1, 2)
  c2(2, 1, 2) = 99
  call probe%assert_equal(c1, c2)

  ! 2D float max_diff at (1, 3)
  rm2(1, 3) = rm1(1, 3) + 0.5_r8
  call probe%assert_near(rm1, rm2)

  ! NaN inside array
  rm2(1, 3) = ieee_value(0.0_r8, ieee_quiet_nan)
  call probe%assert_near(rm1, rm2)

  call probe%summary(stop_on_fail=.false.)

  rewind(u)
  saw_shape   = .false.
  saw_coord   = .false.
  saw_maxdiff = .false.
  saw_nan     = .false.
  do
    read(u, '(a)', iostat=ios) line_buf
    if (ios /= 0) exit
    if (index(line_buf, 'array shape mismatch') > 0) saw_shape = .true.
    if (index(line_buf, 'first at (2, 1, 2)') > 0)   saw_coord = .true.
    if (index(line_buf, 'max_diff=') > 0)            saw_maxdiff = .true.
    if (index(line_buf, 'NaN detected') > 0)         saw_nan = .true.
  end do
  close(u)

  call t%start_case('array_failure_diagnostics')
  call t%assert_equal(probe%failed_assertions(), 4, file=__FILE__, line=__LINE__)
  call t%assert_true(saw_shape, message='reports shape mismatch', file=__FILE__, line=__LINE__)
  call t%assert_true(saw_coord, message='reports exact 3D coordinate (2, 1, 2)', file=__FILE__, line=__LINE__)
  call t%assert_true(saw_maxdiff, message='reports max_diff', file=__FILE__, line=__LINE__)
  call t%assert_true(saw_nan, message='reports NaN in array', file=__FILE__, line=__LINE__)
  call t%end_case()

  call t%summary(stop_on_fail=.true.)
end program test_array_assertions
