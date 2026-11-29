!> Submodule implementing floating-point and complex approximate assertions
!> (`assert_near`, `assert_is_nan`, `assert_is_finite`) using symmetric tolerance:
!>   `|actual - expected| <= atol + rtol * max(|actual|, |expected|)`
!> with NaN-safe and Inf-aware IEEE 754 semantics.
submodule (unittest_types) unittest_assert_near
  use ieee_arithmetic, only: ieee_is_nan, ieee_is_finite
  use string, only: string_t_ifx_ => string_t
  implicit none

  real(r4), parameter  :: DEFAULT_RTOL_R4  = 1.0e-5_r4
  real(r4), parameter  :: DEFAULT_ATOL_R4  = 1.0e-7_r4
  real(r8), parameter  :: DEFAULT_RTOL_R8  = 1.0e-12_r8
  real(r8), parameter  :: DEFAULT_ATOL_R8  = 1.0e-14_r8
#ifdef FORTRAN_UNITTEST_HAS_REAL128
  real(r16), parameter :: DEFAULT_RTOL_R16 = 1.0e-28_r16
  real(r16), parameter :: DEFAULT_ATOL_R16 = 1.0e-30_r16
#endif

contains

  pure function same_inf_r4(a, b) result(eq)
    real(r4), intent(in) :: a, b
    logical              :: eq
    eq = (.not. ieee_is_finite(a)) .and. (.not. ieee_is_finite(b)) .and. &
         ((a > 0.0_r4) .eqv. (b > 0.0_r4))
  end function same_inf_r4

  pure function same_inf_r8(a, b) result(eq)
    real(r8), intent(in) :: a, b
    logical              :: eq
    eq = (.not. ieee_is_finite(a)) .and. (.not. ieee_is_finite(b)) .and. &
         ((a > 0.0_r8) .eqv. (b > 0.0_r8))
  end function same_inf_r8

#ifdef FORTRAN_UNITTEST_HAS_REAL128
  pure function same_inf_r16(a, b) result(eq)
    real(r16), intent(in) :: a, b
    logical               :: eq
    eq = (.not. ieee_is_finite(a)) .and. (.not. ieee_is_finite(b)) .and. &
         ((a > 0.0_r16) .eqv. (b > 0.0_r16))
  end function same_inf_r16
#endif

  module subroutine assert_near_r4(self, actual, expected, atol, rtol, message, file, line)
    class(unittest_t), intent(inout)       :: self
    real(r4), intent(in)                   :: actual, expected
    real(r4), intent(in), optional         :: atol, rtol
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line
    real(r4)                               :: at, rt, diff, tol
    logical                                :: ok
    type(string_t)                         :: det

    at = DEFAULT_ATOL_R4; if (present(atol)) at = abs(atol)
    rt = DEFAULT_RTOL_R4; if (present(rtol)) rt = abs(rtol)

    if (ieee_is_nan(actual) .or. ieee_is_nan(expected)) then
      ok = .false.
      det = 'NaN detected'
    else if (.not. ieee_is_finite(actual) .or. .not. ieee_is_finite(expected)) then
      ok = same_inf_r4(actual, expected)
      det = 'non-finite value'
    else
      diff = abs(actual - expected)
      tol  = at + rt * max(abs(actual), abs(expected))
      ok   = (diff <= tol)
      det  = 'diff=' // string_t(diff) // ', tol=' // string_t(tol)
    end if

    call record_assertion(self, passed=ok, is_unary=.false.,            &
                          actual_str=string_t(actual),                  &
                          op_str=string_t('~='),                        &
                          expected_str=string_t(expected),              &
                          detail=det%char(), message=message, file=file, line=line)
  end subroutine assert_near_r4

  module subroutine assert_near_r8(self, actual, expected, atol, rtol, message, file, line)
    class(unittest_t), intent(inout)       :: self
    real(r8), intent(in)                   :: actual, expected
    real(r8), intent(in), optional         :: atol, rtol
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line
    real(r8)                               :: at, rt, diff, tol
    logical                                :: ok
    type(string_t)                         :: det

    at = DEFAULT_ATOL_R8; if (present(atol)) at = abs(atol)
    rt = DEFAULT_RTOL_R8; if (present(rtol)) rt = abs(rtol)

    if (ieee_is_nan(actual) .or. ieee_is_nan(expected)) then
      ok = .false.
      det = 'NaN detected'
    else if (.not. ieee_is_finite(actual) .or. .not. ieee_is_finite(expected)) then
      ok = same_inf_r8(actual, expected)
      det = 'non-finite value'
    else
      diff = abs(actual - expected)
      tol  = at + rt * max(abs(actual), abs(expected))
      ok   = (diff <= tol)
      det  = 'diff=' // string_t(diff) // ', tol=' // string_t(tol)
    end if

    call record_assertion(self, passed=ok, is_unary=.false.,            &
                          actual_str=string_t(actual),                  &
                          op_str=string_t('~='),                        &
                          expected_str=string_t(expected),              &
                          detail=det%char(), message=message, file=file, line=line)
  end subroutine assert_near_r8

#ifdef FORTRAN_UNITTEST_HAS_REAL128
  module subroutine assert_near_r16(self, actual, expected, atol, rtol, message, file, line)
    class(unittest_t), intent(inout)       :: self
    real(r16), intent(in)                  :: actual, expected
    real(r16), intent(in), optional        :: atol, rtol
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line
    real(r16)                              :: at, rt, diff, tol
    logical                                :: ok
    type(string_t)                         :: det

    at = DEFAULT_ATOL_R16; if (present(atol)) at = abs(atol)
    rt = DEFAULT_RTOL_R16; if (present(rtol)) rt = abs(rtol)

    if (ieee_is_nan(actual) .or. ieee_is_nan(expected)) then
      ok = .false.
      det = 'NaN detected'
    else if (.not. ieee_is_finite(actual) .or. .not. ieee_is_finite(expected)) then
      ok = same_inf_r16(actual, expected)
      det = 'non-finite value'
    else
      diff = abs(actual - expected)
      tol  = at + rt * max(abs(actual), abs(expected))
      ok   = (diff <= tol)
      det  = 'diff=' // string_t(diff) // ', tol=' // string_t(tol)
    end if

    call record_assertion(self, passed=ok, is_unary=.false.,            &
                          actual_str=string_t(actual),                  &
                          op_str=string_t('~='),                        &
                          expected_str=string_t(expected),              &
                          detail=det%char(), message=message, file=file, line=line)
  end subroutine assert_near_r16
#endif

  module subroutine assert_near_c4(self, actual, expected, atol, rtol, message, file, line)
    class(unittest_t), intent(inout)       :: self
    complex(r4), intent(in)                :: actual, expected
    real(r4), intent(in), optional         :: atol, rtol
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line
    real(r4)                               :: at, rt, diff, tol, ar, ai, br, bi
    logical                                :: ok, re_ok, im_ok
    type(string_t)                         :: det

    at = DEFAULT_ATOL_R4; if (present(atol)) at = abs(atol)
    rt = DEFAULT_RTOL_R4; if (present(rtol)) rt = abs(rtol)
    ar = real(actual, r4);   ai = aimag(actual)
    br = real(expected, r4); bi = aimag(expected)

    if (ieee_is_nan(ar) .or. ieee_is_nan(ai) .or. ieee_is_nan(br) .or. ieee_is_nan(bi)) then
      ok = .false.
      det = 'NaN detected'
    else if (.not. (ieee_is_finite(ar) .and. ieee_is_finite(ai) .and. &
                    ieee_is_finite(br) .and. ieee_is_finite(bi))) then
      re_ok = same_inf_r4(ar, br) .or. (ieee_is_finite(ar) .and. ieee_is_finite(br) .and. &
              abs(ar - br) <= at + rt * max(abs(ar), abs(br)))
      im_ok = same_inf_r4(ai, bi) .or. (ieee_is_finite(ai) .and. ieee_is_finite(bi) .and. &
              abs(ai - bi) <= at + rt * max(abs(ai), abs(bi)))
      ok = re_ok .and. im_ok
      det = 'non-finite complex value'
    else
      diff = abs(actual - expected)
      tol  = at + rt * max(abs(actual), abs(expected))
      ok   = (diff <= tol)
      det  = 'diff=' // string_t(diff) // ', tol=' // string_t(tol)
    end if

    call record_assertion(self, passed=ok, is_unary=.false.,            &
                          actual_str=string_t(actual),                  &
                          op_str=string_t('~='),                        &
                          expected_str=string_t(expected),              &
                          detail=det%char(), message=message, file=file, line=line)
  end subroutine assert_near_c4

  module subroutine assert_near_c8(self, actual, expected, atol, rtol, message, file, line)
    class(unittest_t), intent(inout)       :: self
    complex(r8), intent(in)                :: actual, expected
    real(r8), intent(in), optional         :: atol, rtol
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line
    real(r8)                               :: at, rt, diff, tol, ar, ai, br, bi
    logical                                :: ok, re_ok, im_ok
    type(string_t)                         :: det

    at = DEFAULT_ATOL_R8; if (present(atol)) at = abs(atol)
    rt = DEFAULT_RTOL_R8; if (present(rtol)) rt = abs(rtol)
    ar = real(actual, r8);   ai = aimag(actual)
    br = real(expected, r8); bi = aimag(expected)

    if (ieee_is_nan(ar) .or. ieee_is_nan(ai) .or. ieee_is_nan(br) .or. ieee_is_nan(bi)) then
      ok = .false.
      det = 'NaN detected'
    else if (.not. (ieee_is_finite(ar) .and. ieee_is_finite(ai) .and. &
                    ieee_is_finite(br) .and. ieee_is_finite(bi))) then
      re_ok = same_inf_r8(ar, br) .or. (ieee_is_finite(ar) .and. ieee_is_finite(br) .and. &
              abs(ar - br) <= at + rt * max(abs(ar), abs(br)))
      im_ok = same_inf_r8(ai, bi) .or. (ieee_is_finite(ai) .and. ieee_is_finite(bi) .and. &
              abs(ai - bi) <= at + rt * max(abs(ai), abs(bi)))
      ok = re_ok .and. im_ok
      det = 'non-finite complex value'
    else
      diff = abs(actual - expected)
      tol  = at + rt * max(abs(actual), abs(expected))
      ok   = (diff <= tol)
      det  = 'diff=' // string_t(diff) // ', tol=' // string_t(tol)
    end if

    call record_assertion(self, passed=ok, is_unary=.false.,            &
                          actual_str=string_t(actual),                  &
                          op_str=string_t('~='),                        &
                          expected_str=string_t(expected),              &
                          detail=det%char(), message=message, file=file, line=line)
  end subroutine assert_near_c8

#ifdef FORTRAN_UNITTEST_HAS_REAL128
  module subroutine assert_near_c16(self, actual, expected, atol, rtol, message, file, line)
    class(unittest_t), intent(inout)       :: self
    complex(r16), intent(in)               :: actual, expected
    real(r16), intent(in), optional        :: atol, rtol
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line
    real(r16)                              :: at, rt, diff, tol, ar, ai, br, bi
    logical                                :: ok, re_ok, im_ok
    type(string_t)                         :: det

    at = DEFAULT_ATOL_R16; if (present(atol)) at = abs(atol)
    rt = DEFAULT_RTOL_R16; if (present(rtol)) rt = abs(rtol)
    ar = real(actual, r16);   ai = aimag(actual)
    br = real(expected, r16); bi = aimag(expected)

    if (ieee_is_nan(ar) .or. ieee_is_nan(ai) .or. ieee_is_nan(br) .or. ieee_is_nan(bi)) then
      ok = .false.
      det = 'NaN detected'
    else if (.not. (ieee_is_finite(ar) .and. ieee_is_finite(ai) .and. &
                    ieee_is_finite(br) .and. ieee_is_finite(bi))) then
      re_ok = same_inf_r16(ar, br) .or. (ieee_is_finite(ar) .and. ieee_is_finite(br) .and. &
              abs(ar - br) <= at + rt * max(abs(ar), abs(br)))
      im_ok = same_inf_r16(ai, bi) .or. (ieee_is_finite(ai) .and. ieee_is_finite(bi) .and. &
              abs(ai - bi) <= at + rt * max(abs(ai), abs(bi)))
      ok = re_ok .and. im_ok
      det = 'non-finite complex value'
    else
      diff = abs(actual - expected)
      tol  = at + rt * max(abs(actual), abs(expected))
      ok   = (diff <= tol)
      det  = 'diff=' // string_t(diff) // ', tol=' // string_t(tol)
    end if

    call record_assertion(self, passed=ok, is_unary=.false.,            &
                          actual_str=string_t(actual),                  &
                          op_str=string_t('~='),                        &
                          expected_str=string_t(expected),              &
                          detail=det%char(), message=message, file=file, line=line)
  end subroutine assert_near_c16
#endif

  !--- NaN & Finite checks ---

  module subroutine assert_is_nan_r4(self, actual, message, file, line)
    class(unittest_t), intent(inout)       :: self
    real(r4), intent(in)                   :: actual
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line

    call record_assertion(self, passed=ieee_is_nan(actual), is_unary=.true., &
                          actual_str=string_t(actual), op_str=string_t('is'), &
                          expected_str=string_t('NaN'),                       &
                          message=message, file=file, line=line)
  end subroutine assert_is_nan_r4

  module subroutine assert_is_nan_r8(self, actual, message, file, line)
    class(unittest_t), intent(inout)       :: self
    real(r8), intent(in)                   :: actual
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line

    call record_assertion(self, passed=ieee_is_nan(actual), is_unary=.true., &
                          actual_str=string_t(actual), op_str=string_t('is'), &
                          expected_str=string_t('NaN'),                       &
                          message=message, file=file, line=line)
  end subroutine assert_is_nan_r8

#ifdef FORTRAN_UNITTEST_HAS_REAL128
  module subroutine assert_is_nan_r16(self, actual, message, file, line)
    class(unittest_t), intent(inout)       :: self
    real(r16), intent(in)                  :: actual
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line

    call record_assertion(self, passed=ieee_is_nan(actual), is_unary=.true., &
                          actual_str=string_t(actual), op_str=string_t('is'), &
                          expected_str=string_t('NaN'),                       &
                          message=message, file=file, line=line)
  end subroutine assert_is_nan_r16
#endif

  module subroutine assert_is_finite_r4(self, actual, message, file, line)
    class(unittest_t), intent(inout)       :: self
    real(r4), intent(in)                   :: actual
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line

    call record_assertion(self, passed=ieee_is_finite(actual), is_unary=.true., &
                          actual_str=string_t(actual), op_str=string_t('is'),   &
                          expected_str=string_t('finite'),                      &
                          message=message, file=file, line=line)
  end subroutine assert_is_finite_r4

  module subroutine assert_is_finite_r8(self, actual, message, file, line)
    class(unittest_t), intent(inout)       :: self
    real(r8), intent(in)                   :: actual
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line

    call record_assertion(self, passed=ieee_is_finite(actual), is_unary=.true., &
                          actual_str=string_t(actual), op_str=string_t('is'),   &
                          expected_str=string_t('finite'),                      &
                          message=message, file=file, line=line)
  end subroutine assert_is_finite_r8

#ifdef FORTRAN_UNITTEST_HAS_REAL128
  module subroutine assert_is_finite_r16(self, actual, message, file, line)
    class(unittest_t), intent(inout)       :: self
    real(r16), intent(in)                  :: actual
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line

    call record_assertion(self, passed=ieee_is_finite(actual), is_unary=.true., &
                          actual_str=string_t(actual), op_str=string_t('is'),   &
                          expected_str=string_t('finite'),                      &
                          message=message, file=file, line=line)
  end subroutine assert_is_finite_r16
#endif

end submodule unittest_assert_near
