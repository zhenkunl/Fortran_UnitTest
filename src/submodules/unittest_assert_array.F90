!> Submodule implementing 1D/2D/3D array assertions (`assert_equal` and `assert_near`)
!> with shape mismatch, first mismatched coordinate `(i,j,k)`, mismatch count,
!> and maximum error diagnostics.
submodule (unittest_types) unittest_assert_array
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

  pure function fmt_shape(shp) result(res)
    integer, intent(in) :: shp(:)
    type(string_t)      :: res
    integer             :: i

    res = '('
    do i = 1, size(shp)
      if (i > 1) res = res // ', '
      res = res // string_t(shp(i))
    end do
    res = res // ')'
  end function fmt_shape

  !> Convert 1-based Fortran column-major flat index into `(i)`, `(i, j)`, or `(i, j, k)`.
  pure function fmt_coord(flat_idx, shp) result(res)
    integer, intent(in) :: flat_idx
    integer, intent(in) :: shp(:)
    type(string_t)      :: res
    integer             :: rem, c, d

    rem = flat_idx - 1
    res = '('
    do d = 1, size(shp)
      if (d > 1) res = res // ', '
      c = mod(rem, shp(d)) + 1
      rem = rem / shp(d)
      res = res // string_t(c)
    end do
    res = res // ')'
  end function fmt_coord

  subroutine report_shape_mismatch(self, shp_a, shp_e, op, message, file, line)
    class(unittest_t), intent(inout)       :: self
    integer, intent(in)                    :: shp_a(:), shp_e(:)
    character(len=*), intent(in)           :: op
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line

    call record_assertion(self, passed=.false., is_unary=.false.,            &
                          actual_str='shape ' // fmt_shape(shp_a),           &
                          op_str=string_t(op),                               &
                          expected_str='shape ' // fmt_shape(shp_e),         &
                          detail='array shape mismatch',                     &
                          message=message, file=file, line=line)
  end subroutine report_shape_mismatch

  !--- Core flat array checkers ---

  subroutine check_eq_i4_flat(self, a, e, shp, message, file, line)
    class(unittest_t), intent(inout)       :: self
    integer(i4), intent(in)                :: a(:), e(:)
    integer, intent(in)                    :: shp(:)
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line
    integer                                :: i, n, first_idx, nmis
    type(string_t)                         :: det, astr, estr

    n = size(a)
    first_idx = 0
    nmis = 0
    do i = 1, n
      if (a(i) /= e(i)) then
        nmis = nmis + 1
        if (first_idx == 0) first_idx = i
      end if
    end do

    if (nmis == 0) then
      call record_assertion(self, .true., .false., 'array' // fmt_shape(shp), string_t('=='), &
                            'array' // fmt_shape(shp), message=message, file=file, line=line)
    else
      astr = 'a' // fmt_coord(first_idx, shp) // '=' // string_t(a(first_idx))
      estr = 'e' // fmt_coord(first_idx, shp) // '=' // string_t(e(first_idx))
      det  = 'mismatches=' // string_t(nmis) // '/' // string_t(n) // &
             ', first at ' // fmt_coord(first_idx, shp)
      call record_assertion(self, .false., .false., astr, string_t('=='), estr, &
                            detail=det%char(), message=message, file=file, line=line)
    end if
  end subroutine check_eq_i4_flat

  subroutine check_eq_i8_flat(self, a, e, shp, message, file, line)
    class(unittest_t), intent(inout)       :: self
    integer(i8), intent(in)                :: a(:), e(:)
    integer, intent(in)                    :: shp(:)
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line
    integer                                :: i, n, first_idx, nmis
    type(string_t)                         :: det, astr, estr

    n = size(a)
    first_idx = 0
    nmis = 0
    do i = 1, n
      if (a(i) /= e(i)) then
        nmis = nmis + 1
        if (first_idx == 0) first_idx = i
      end if
    end do

    if (nmis == 0) then
      call record_assertion(self, .true., .false., 'array' // fmt_shape(shp), string_t('=='), &
                            'array' // fmt_shape(shp), message=message, file=file, line=line)
    else
      astr = 'a' // fmt_coord(first_idx, shp) // '=' // string_t(a(first_idx))
      estr = 'e' // fmt_coord(first_idx, shp) // '=' // string_t(e(first_idx))
      det  = 'mismatches=' // string_t(nmis) // '/' // string_t(n) // &
             ', first at ' // fmt_coord(first_idx, shp)
      call record_assertion(self, .false., .false., astr, string_t('=='), estr, &
                            detail=det%char(), message=message, file=file, line=line)
    end if
  end subroutine check_eq_i8_flat

  subroutine check_eq_log_flat(self, a, e, shp, message, file, line)
    class(unittest_t), intent(inout)       :: self
    logical, intent(in)                    :: a(:), e(:)
    integer, intent(in)                    :: shp(:)
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line
    integer                                :: i, n, first_idx, nmis
    type(string_t)                         :: det, astr, estr

    n = size(a)
    first_idx = 0
    nmis = 0
    do i = 1, n
      if (a(i) .neqv. e(i)) then
        nmis = nmis + 1
        if (first_idx == 0) first_idx = i
      end if
    end do

    if (nmis == 0) then
      call record_assertion(self, .true., .false., 'array' // fmt_shape(shp), string_t('=='), &
                            'array' // fmt_shape(shp), message=message, file=file, line=line)
    else
      astr = 'a' // fmt_coord(first_idx, shp) // '=' // string_t(a(first_idx))
      estr = 'e' // fmt_coord(first_idx, shp) // '=' // string_t(e(first_idx))
      det  = 'mismatches=' // string_t(nmis) // '/' // string_t(n) // &
             ', first at ' // fmt_coord(first_idx, shp)
      call record_assertion(self, .false., .false., astr, string_t('=='), estr, &
                            detail=det%char(), message=message, file=file, line=line)
    end if
  end subroutine check_eq_log_flat

  subroutine check_eq_str_flat(self, a, e, shp, message, file, line)
    class(unittest_t), intent(inout)       :: self
    type(string_t), intent(in)             :: a(:), e(:)
    integer, intent(in)                    :: shp(:)
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line
    integer                                :: i, n, first_idx, nmis
    type(string_t)                         :: det, astr, estr

    n = size(a)
    first_idx = 0
    nmis = 0
    do i = 1, n
      if (a(i) /= e(i)) then
        nmis = nmis + 1
        if (first_idx == 0) first_idx = i
      end if
    end do

    if (nmis == 0) then
      call record_assertion(self, .true., .false., 'array' // fmt_shape(shp), string_t('=='), &
                            'array' // fmt_shape(shp), message=message, file=file, line=line)
    else
      astr = 'a' // fmt_coord(first_idx, shp) // '="' // a(first_idx) // '"'
      estr = 'e' // fmt_coord(first_idx, shp) // '="' // e(first_idx) // '"'
      det  = 'mismatches=' // string_t(nmis) // '/' // string_t(n) // &
             ', first at ' // fmt_coord(first_idx, shp)
      call record_assertion(self, .false., .false., astr, string_t('=='), estr, &
                            detail=det%char(), message=message, file=file, line=line)
    end if
  end subroutine check_eq_str_flat

  subroutine check_near_r4_flat(self, a, e, shp, atol, rtol, message, file, line)
    class(unittest_t), intent(inout)       :: self
    real(r4), intent(in)                   :: a(:), e(:)
    integer, intent(in)                    :: shp(:)
    real(r4), intent(in), optional         :: atol, rtol
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line
    real(r4)                               :: at, rt, diff, tol, max_diff
    integer                                :: i, n, first_idx, nmis
    logical                                :: elem_ok, saw_nan
    type(string_t)                         :: det, astr, estr

    at = DEFAULT_ATOL_R4; if (present(atol)) at = abs(atol)
    rt = DEFAULT_RTOL_R4; if (present(rtol)) rt = abs(rtol)

    n = size(a)
    first_idx = 0
    nmis = 0
    max_diff = 0.0_r4
    saw_nan = .false.

    do i = 1, n
      if (ieee_is_nan(a(i)) .or. ieee_is_nan(e(i))) then
        elem_ok = .false.
        saw_nan = .true.
      else if (.not. ieee_is_finite(a(i)) .or. .not. ieee_is_finite(e(i))) then
        elem_ok = (.not. ieee_is_finite(a(i))) .and. (.not. ieee_is_finite(e(i))) .and. &
                  ((a(i) > 0.0_r4) .eqv. (e(i) > 0.0_r4))
      else
        diff = abs(a(i) - e(i))
        tol  = at + rt * max(abs(a(i)), abs(e(i)))
        elem_ok = (diff <= tol)
        if (diff > max_diff) max_diff = diff
      end if

      if (.not. elem_ok) then
        nmis = nmis + 1
        if (first_idx == 0) first_idx = i
      end if
    end do

    if (nmis == 0) then
      call record_assertion(self, .true., .false., 'array' // fmt_shape(shp), string_t('~='), &
                            'array' // fmt_shape(shp), message=message, file=file, line=line)
    else
      astr = 'a' // fmt_coord(first_idx, shp) // '=' // string_t(a(first_idx))
      estr = 'e' // fmt_coord(first_idx, shp) // '=' // string_t(e(first_idx))
      det  = 'mismatches=' // string_t(nmis) // '/' // string_t(n) // &
             ', first at ' // fmt_coord(first_idx, shp)
      if (saw_nan) then
        det = det // ', NaN detected'
      else
        det = det // ', max_diff=' // string_t(max_diff)
      end if
      call record_assertion(self, .false., .false., astr, string_t('~='), estr, &
                            detail=det%char(), message=message, file=file, line=line)
    end if
  end subroutine check_near_r4_flat

  subroutine check_near_r8_flat(self, a, e, shp, atol, rtol, message, file, line)
    class(unittest_t), intent(inout)       :: self
    real(r8), intent(in)                   :: a(:), e(:)
    integer, intent(in)                    :: shp(:)
    real(r8), intent(in), optional         :: atol, rtol
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line
    real(r8)                               :: at, rt, diff, tol, max_diff
    integer                                :: i, n, first_idx, nmis
    logical                                :: elem_ok, saw_nan
    type(string_t)                         :: det, astr, estr

    at = DEFAULT_ATOL_R8; if (present(atol)) at = abs(atol)
    rt = DEFAULT_RTOL_R8; if (present(rtol)) rt = abs(rtol)

    n = size(a)
    first_idx = 0
    nmis = 0
    max_diff = 0.0_r8
    saw_nan = .false.

    do i = 1, n
      if (ieee_is_nan(a(i)) .or. ieee_is_nan(e(i))) then
        elem_ok = .false.
        saw_nan = .true.
      else if (.not. ieee_is_finite(a(i)) .or. .not. ieee_is_finite(e(i))) then
        elem_ok = (.not. ieee_is_finite(a(i))) .and. (.not. ieee_is_finite(e(i))) .and. &
                  ((a(i) > 0.0_r8) .eqv. (e(i) > 0.0_r8))
      else
        diff = abs(a(i) - e(i))
        tol  = at + rt * max(abs(a(i)), abs(e(i)))
        elem_ok = (diff <= tol)
        if (diff > max_diff) max_diff = diff
      end if

      if (.not. elem_ok) then
        nmis = nmis + 1
        if (first_idx == 0) first_idx = i
      end if
    end do

    if (nmis == 0) then
      call record_assertion(self, .true., .false., 'array' // fmt_shape(shp), string_t('~='), &
                            'array' // fmt_shape(shp), message=message, file=file, line=line)
    else
      astr = 'a' // fmt_coord(first_idx, shp) // '=' // string_t(a(first_idx))
      estr = 'e' // fmt_coord(first_idx, shp) // '=' // string_t(e(first_idx))
      det  = 'mismatches=' // string_t(nmis) // '/' // string_t(n) // &
             ', first at ' // fmt_coord(first_idx, shp)
      if (saw_nan) then
        det = det // ', NaN detected'
      else
        det = det // ', max_diff=' // string_t(max_diff)
      end if
      call record_assertion(self, .false., .false., astr, string_t('~='), estr, &
                            detail=det%char(), message=message, file=file, line=line)
    end if
  end subroutine check_near_r8_flat

#ifdef FORTRAN_UNITTEST_HAS_REAL128
  subroutine check_near_r16_flat(self, a, e, shp, atol, rtol, message, file, line)
    class(unittest_t), intent(inout)       :: self
    real(r16), intent(in)                  :: a(:), e(:)
    integer, intent(in)                    :: shp(:)
    real(r16), intent(in), optional        :: atol, rtol
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line
    real(r16)                              :: at, rt, diff, tol, max_diff
    integer                                :: i, n, first_idx, nmis
    logical                                :: elem_ok, saw_nan
    type(string_t)                         :: det, astr, estr

    at = DEFAULT_ATOL_R16; if (present(atol)) at = abs(atol)
    rt = DEFAULT_RTOL_R16; if (present(rtol)) rt = abs(rtol)

    n = size(a)
    first_idx = 0
    nmis = 0
    max_diff = 0.0_r16
    saw_nan = .false.

    do i = 1, n
      if (ieee_is_nan(a(i)) .or. ieee_is_nan(e(i))) then
        elem_ok = .false.
        saw_nan = .true.
      else if (.not. ieee_is_finite(a(i)) .or. .not. ieee_is_finite(e(i))) then
        elem_ok = (.not. ieee_is_finite(a(i))) .and. (.not. ieee_is_finite(e(i))) .and. &
                  ((a(i) > 0.0_r16) .eqv. (e(i) > 0.0_r16))
      else
        diff = abs(a(i) - e(i))
        tol  = at + rt * max(abs(a(i)), abs(e(i)))
        elem_ok = (diff <= tol)
        if (diff > max_diff) max_diff = diff
      end if

      if (.not. elem_ok) then
        nmis = nmis + 1
        if (first_idx == 0) first_idx = i
      end if
    end do

    if (nmis == 0) then
      call record_assertion(self, .true., .false., 'array' // fmt_shape(shp), string_t('~='), &
                            'array' // fmt_shape(shp), message=message, file=file, line=line)
    else
      astr = 'a' // fmt_coord(first_idx, shp) // '=' // string_t(a(first_idx))
      estr = 'e' // fmt_coord(first_idx, shp) // '=' // string_t(e(first_idx))
      det  = 'mismatches=' // string_t(nmis) // '/' // string_t(n) // &
             ', first at ' // fmt_coord(first_idx, shp)
      if (saw_nan) then
        det = det // ', NaN detected'
      else
        det = det // ', max_diff=' // string_t(max_diff)
      end if
      call record_assertion(self, .false., .false., astr, string_t('~='), estr, &
                            detail=det%char(), message=message, file=file, line=line)
    end if
  end subroutine check_near_r16_flat
#endif

  subroutine check_near_c4_flat(self, a, e, shp, atol, rtol, message, file, line)
    class(unittest_t), intent(inout)       :: self
    complex(r4), intent(in)                :: a(:), e(:)
    integer, intent(in)                    :: shp(:)
    real(r4), intent(in), optional         :: atol, rtol
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line
    real(r4)                               :: at, rt, diff, tol, max_diff, ar, ai, er, ei
    integer                                :: i, n, first_idx, nmis
    logical                                :: elem_ok, saw_nan
    type(string_t)                         :: det, astr, estr

    at = DEFAULT_ATOL_R4; if (present(atol)) at = abs(atol)
    rt = DEFAULT_RTOL_R4; if (present(rtol)) rt = abs(rtol)

    n = size(a)
    first_idx = 0
    nmis = 0
    max_diff = 0.0_r4
    saw_nan = .false.

    do i = 1, n
      ar = real(a(i), r4); ai = aimag(a(i))
      er = real(e(i), r4); ei = aimag(e(i))
      if (ieee_is_nan(ar) .or. ieee_is_nan(ai) .or. ieee_is_nan(er) .or. ieee_is_nan(ei)) then
        elem_ok = .false.
        saw_nan = .true.
      else if (.not. (ieee_is_finite(ar) .and. ieee_is_finite(ai) .and. &
                      ieee_is_finite(er) .and. ieee_is_finite(ei))) then
        elem_ok = .false.
      else
        diff = abs(a(i) - e(i))
        tol  = at + rt * max(abs(a(i)), abs(e(i)))
        elem_ok = (diff <= tol)
        if (diff > max_diff) max_diff = diff
      end if

      if (.not. elem_ok) then
        nmis = nmis + 1
        if (first_idx == 0) first_idx = i
      end if
    end do

    if (nmis == 0) then
      call record_assertion(self, .true., .false., 'array' // fmt_shape(shp), string_t('~='), &
                            'array' // fmt_shape(shp), message=message, file=file, line=line)
    else
      astr = 'a' // fmt_coord(first_idx, shp) // '=' // string_t(a(first_idx))
      estr = 'e' // fmt_coord(first_idx, shp) // '=' // string_t(e(first_idx))
      det  = 'mismatches=' // string_t(nmis) // '/' // string_t(n) // &
             ', first at ' // fmt_coord(first_idx, shp)
      if (saw_nan) then
        det = det // ', NaN detected'
      else
        det = det // ', max_diff=' // string_t(max_diff)
      end if
      call record_assertion(self, .false., .false., astr, string_t('~='), estr, &
                            detail=det%char(), message=message, file=file, line=line)
    end if
  end subroutine check_near_c4_flat

  subroutine check_near_c8_flat(self, a, e, shp, atol, rtol, message, file, line)
    class(unittest_t), intent(inout)       :: self
    complex(r8), intent(in)                :: a(:), e(:)
    integer, intent(in)                    :: shp(:)
    real(r8), intent(in), optional         :: atol, rtol
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line
    real(r8)                               :: at, rt, diff, tol, max_diff, ar, ai, er, ei
    integer                                :: i, n, first_idx, nmis
    logical                                :: elem_ok, saw_nan
    type(string_t)                         :: det, astr, estr

    at = DEFAULT_ATOL_R8; if (present(atol)) at = abs(atol)
    rt = DEFAULT_RTOL_R8; if (present(rtol)) rt = abs(rtol)

    n = size(a)
    first_idx = 0
    nmis = 0
    max_diff = 0.0_r8
    saw_nan = .false.

    do i = 1, n
      ar = real(a(i), r8); ai = aimag(a(i))
      er = real(e(i), r8); ei = aimag(e(i))
      if (ieee_is_nan(ar) .or. ieee_is_nan(ai) .or. ieee_is_nan(er) .or. ieee_is_nan(ei)) then
        elem_ok = .false.
        saw_nan = .true.
      else if (.not. (ieee_is_finite(ar) .and. ieee_is_finite(ai) .and. &
                      ieee_is_finite(er) .and. ieee_is_finite(ei))) then
        elem_ok = .false.
      else
        diff = abs(a(i) - e(i))
        tol  = at + rt * max(abs(a(i)), abs(e(i)))
        elem_ok = (diff <= tol)
        if (diff > max_diff) max_diff = diff
      end if

      if (.not. elem_ok) then
        nmis = nmis + 1
        if (first_idx == 0) first_idx = i
      end if
    end do

    if (nmis == 0) then
      call record_assertion(self, .true., .false., 'array' // fmt_shape(shp), string_t('~='), &
                            'array' // fmt_shape(shp), message=message, file=file, line=line)
    else
      astr = 'a' // fmt_coord(first_idx, shp) // '=' // string_t(a(first_idx))
      estr = 'e' // fmt_coord(first_idx, shp) // '=' // string_t(e(first_idx))
      det  = 'mismatches=' // string_t(nmis) // '/' // string_t(n) // &
             ', first at ' // fmt_coord(first_idx, shp)
      if (saw_nan) then
        det = det // ', NaN detected'
      else
        det = det // ', max_diff=' // string_t(max_diff)
      end if
      call record_assertion(self, .false., .false., astr, string_t('~='), estr, &
                            detail=det%char(), message=message, file=file, line=line)
    end if
  end subroutine check_near_c8_flat

  !--- Public module procedures (1D / 2D / 3D dispatchers) ---

  module subroutine assert_eq_i4_1d(self, actual, expected, message, file, line)
    class(unittest_t), intent(inout)       :: self
    integer(i4), intent(in)                :: actual(:), expected(:)
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line
    if (any(shape(actual) /= shape(expected))) then
      call report_shape_mismatch(self, shape(actual), shape(expected), '==', message, file, line)
      return
    end if
    call check_eq_i4_flat(self, actual, expected, shape(actual), message, file, line)
  end subroutine assert_eq_i4_1d

  module subroutine assert_eq_i4_2d(self, actual, expected, message, file, line)
    class(unittest_t), intent(inout)       :: self
    integer(i4), intent(in)                :: actual(:,:), expected(:,:)
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line
    if (any(shape(actual) /= shape(expected))) then
      call report_shape_mismatch(self, shape(actual), shape(expected), '==', message, file, line)
      return
    end if
    call check_eq_i4_flat(self, reshape(actual, [size(actual)]), reshape(expected, [size(expected)]), &
                          shape(actual), message, file, line)
  end subroutine assert_eq_i4_2d

  module subroutine assert_eq_i4_3d(self, actual, expected, message, file, line)
    class(unittest_t), intent(inout)       :: self
    integer(i4), intent(in)                :: actual(:,:,:), expected(:,:,:)
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line
    if (any(shape(actual) /= shape(expected))) then
      call report_shape_mismatch(self, shape(actual), shape(expected), '==', message, file, line)
      return
    end if
    call check_eq_i4_flat(self, reshape(actual, [size(actual)]), reshape(expected, [size(expected)]), &
                          shape(actual), message, file, line)
  end subroutine assert_eq_i4_3d

  module subroutine assert_eq_i8_1d(self, actual, expected, message, file, line)
    class(unittest_t), intent(inout)       :: self
    integer(i8), intent(in)                :: actual(:), expected(:)
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line
    if (any(shape(actual) /= shape(expected))) then
      call report_shape_mismatch(self, shape(actual), shape(expected), '==', message, file, line)
      return
    end if
    call check_eq_i8_flat(self, actual, expected, shape(actual), message, file, line)
  end subroutine assert_eq_i8_1d

  module subroutine assert_eq_i8_2d(self, actual, expected, message, file, line)
    class(unittest_t), intent(inout)       :: self
    integer(i8), intent(in)                :: actual(:,:), expected(:,:)
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line
    if (any(shape(actual) /= shape(expected))) then
      call report_shape_mismatch(self, shape(actual), shape(expected), '==', message, file, line)
      return
    end if
    call check_eq_i8_flat(self, reshape(actual, [size(actual)]), reshape(expected, [size(expected)]), &
                          shape(actual), message, file, line)
  end subroutine assert_eq_i8_2d

  module subroutine assert_eq_i8_3d(self, actual, expected, message, file, line)
    class(unittest_t), intent(inout)       :: self
    integer(i8), intent(in)                :: actual(:,:,:), expected(:,:,:)
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line
    if (any(shape(actual) /= shape(expected))) then
      call report_shape_mismatch(self, shape(actual), shape(expected), '==', message, file, line)
      return
    end if
    call check_eq_i8_flat(self, reshape(actual, [size(actual)]), reshape(expected, [size(expected)]), &
                          shape(actual), message, file, line)
  end subroutine assert_eq_i8_3d

  module subroutine assert_eq_log_1d(self, actual, expected, message, file, line)
    class(unittest_t), intent(inout)       :: self
    logical, intent(in)                    :: actual(:), expected(:)
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line
    if (any(shape(actual) /= shape(expected))) then
      call report_shape_mismatch(self, shape(actual), shape(expected), '==', message, file, line)
      return
    end if
    call check_eq_log_flat(self, actual, expected, shape(actual), message, file, line)
  end subroutine assert_eq_log_1d

  module subroutine assert_eq_log_2d(self, actual, expected, message, file, line)
    class(unittest_t), intent(inout)       :: self
    logical, intent(in)                    :: actual(:,:), expected(:,:)
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line
    if (any(shape(actual) /= shape(expected))) then
      call report_shape_mismatch(self, shape(actual), shape(expected), '==', message, file, line)
      return
    end if
    call check_eq_log_flat(self, reshape(actual, [size(actual)]), reshape(expected, [size(expected)]), &
                           shape(actual), message, file, line)
  end subroutine assert_eq_log_2d

  module subroutine assert_eq_log_3d(self, actual, expected, message, file, line)
    class(unittest_t), intent(inout)       :: self
    logical, intent(in)                    :: actual(:,:,:), expected(:,:,:)
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line
    if (any(shape(actual) /= shape(expected))) then
      call report_shape_mismatch(self, shape(actual), shape(expected), '==', message, file, line)
      return
    end if
    call check_eq_log_flat(self, reshape(actual, [size(actual)]), reshape(expected, [size(expected)]), &
                           shape(actual), message, file, line)
  end subroutine assert_eq_log_3d

  module subroutine assert_eq_str_1d(self, actual, expected, message, file, line)
    class(unittest_t), intent(inout)       :: self
    type(string_t), intent(in)             :: actual(:), expected(:)
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line
    if (any(shape(actual) /= shape(expected))) then
      call report_shape_mismatch(self, shape(actual), shape(expected), '==', message, file, line)
      return
    end if
    call check_eq_str_flat(self, actual, expected, shape(actual), message, file, line)
  end subroutine assert_eq_str_1d

  module subroutine assert_eq_str_2d(self, actual, expected, message, file, line)
    class(unittest_t), intent(inout)       :: self
    type(string_t), intent(in)             :: actual(:,:), expected(:,:)
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line
    if (any(shape(actual) /= shape(expected))) then
      call report_shape_mismatch(self, shape(actual), shape(expected), '==', message, file, line)
      return
    end if
    call check_eq_str_flat(self, reshape(actual, [size(actual)]), reshape(expected, [size(expected)]), &
                           shape(actual), message, file, line)
  end subroutine assert_eq_str_2d

  module subroutine assert_near_r4_1d(self, actual, expected, atol, rtol, message, file, line)
    class(unittest_t), intent(inout)       :: self
    real(r4), intent(in)                   :: actual(:), expected(:)
    real(r4), intent(in), optional         :: atol, rtol
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line
    if (any(shape(actual) /= shape(expected))) then
      call report_shape_mismatch(self, shape(actual), shape(expected), '~=', message, file, line)
      return
    end if
    call check_near_r4_flat(self, actual, expected, shape(actual), atol, rtol, message, file, line)
  end subroutine assert_near_r4_1d

  module subroutine assert_near_r4_2d(self, actual, expected, atol, rtol, message, file, line)
    class(unittest_t), intent(inout)       :: self
    real(r4), intent(in)                   :: actual(:,:), expected(:,:)
    real(r4), intent(in), optional         :: atol, rtol
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line
    if (any(shape(actual) /= shape(expected))) then
      call report_shape_mismatch(self, shape(actual), shape(expected), '~=', message, file, line)
      return
    end if
    call check_near_r4_flat(self, reshape(actual, [size(actual)]), reshape(expected, [size(expected)]), &
                            shape(actual), atol, rtol, message, file, line)
  end subroutine assert_near_r4_2d

  module subroutine assert_near_r4_3d(self, actual, expected, atol, rtol, message, file, line)
    class(unittest_t), intent(inout)       :: self
    real(r4), intent(in)                   :: actual(:,:,:), expected(:,:,:)
    real(r4), intent(in), optional         :: atol, rtol
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line
    if (any(shape(actual) /= shape(expected))) then
      call report_shape_mismatch(self, shape(actual), shape(expected), '~=', message, file, line)
      return
    end if
    call check_near_r4_flat(self, reshape(actual, [size(actual)]), reshape(expected, [size(expected)]), &
                            shape(actual), atol, rtol, message, file, line)
  end subroutine assert_near_r4_3d

  module subroutine assert_near_r8_1d(self, actual, expected, atol, rtol, message, file, line)
    class(unittest_t), intent(inout)       :: self
    real(r8), intent(in)                   :: actual(:), expected(:)
    real(r8), intent(in), optional         :: atol, rtol
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line
    if (any(shape(actual) /= shape(expected))) then
      call report_shape_mismatch(self, shape(actual), shape(expected), '~=', message, file, line)
      return
    end if
    call check_near_r8_flat(self, actual, expected, shape(actual), atol, rtol, message, file, line)
  end subroutine assert_near_r8_1d

  module subroutine assert_near_r8_2d(self, actual, expected, atol, rtol, message, file, line)
    class(unittest_t), intent(inout)       :: self
    real(r8), intent(in)                   :: actual(:,:), expected(:,:)
    real(r8), intent(in), optional         :: atol, rtol
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line
    if (any(shape(actual) /= shape(expected))) then
      call report_shape_mismatch(self, shape(actual), shape(expected), '~=', message, file, line)
      return
    end if
    call check_near_r8_flat(self, reshape(actual, [size(actual)]), reshape(expected, [size(expected)]), &
                            shape(actual), atol, rtol, message, file, line)
  end subroutine assert_near_r8_2d

  module subroutine assert_near_r8_3d(self, actual, expected, atol, rtol, message, file, line)
    class(unittest_t), intent(inout)       :: self
    real(r8), intent(in)                   :: actual(:,:,:), expected(:,:,:)
    real(r8), intent(in), optional         :: atol, rtol
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line
    if (any(shape(actual) /= shape(expected))) then
      call report_shape_mismatch(self, shape(actual), shape(expected), '~=', message, file, line)
      return
    end if
    call check_near_r8_flat(self, reshape(actual, [size(actual)]), reshape(expected, [size(expected)]), &
                            shape(actual), atol, rtol, message, file, line)
  end subroutine assert_near_r8_3d

#ifdef FORTRAN_UNITTEST_HAS_REAL128
  module subroutine assert_near_r16_1d(self, actual, expected, atol, rtol, message, file, line)
    class(unittest_t), intent(inout)       :: self
    real(r16), intent(in)                  :: actual(:), expected(:)
    real(r16), intent(in), optional        :: atol, rtol
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line
    if (any(shape(actual) /= shape(expected))) then
      call report_shape_mismatch(self, shape(actual), shape(expected), '~=', message, file, line)
      return
    end if
    call check_near_r16_flat(self, actual, expected, shape(actual), atol, rtol, message, file, line)
  end subroutine assert_near_r16_1d

  module subroutine assert_near_r16_2d(self, actual, expected, atol, rtol, message, file, line)
    class(unittest_t), intent(inout)       :: self
    real(r16), intent(in)                  :: actual(:,:), expected(:,:)
    real(r16), intent(in), optional        :: atol, rtol
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line
    if (any(shape(actual) /= shape(expected))) then
      call report_shape_mismatch(self, shape(actual), shape(expected), '~=', message, file, line)
      return
    end if
    call check_near_r16_flat(self, reshape(actual, [size(actual)]), reshape(expected, [size(expected)]), &
                             shape(actual), atol, rtol, message, file, line)
  end subroutine assert_near_r16_2d
#endif

  module subroutine assert_near_c4_1d(self, actual, expected, atol, rtol, message, file, line)
    class(unittest_t), intent(inout)       :: self
    complex(r4), intent(in)                :: actual(:), expected(:)
    real(r4), intent(in), optional         :: atol, rtol
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line
    if (any(shape(actual) /= shape(expected))) then
      call report_shape_mismatch(self, shape(actual), shape(expected), '~=', message, file, line)
      return
    end if
    call check_near_c4_flat(self, actual, expected, shape(actual), atol, rtol, message, file, line)
  end subroutine assert_near_c4_1d

  module subroutine assert_near_c4_2d(self, actual, expected, atol, rtol, message, file, line)
    class(unittest_t), intent(inout)       :: self
    complex(r4), intent(in)                :: actual(:,:), expected(:,:)
    real(r4), intent(in), optional         :: atol, rtol
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line
    if (any(shape(actual) /= shape(expected))) then
      call report_shape_mismatch(self, shape(actual), shape(expected), '~=', message, file, line)
      return
    end if
    call check_near_c4_flat(self, reshape(actual, [size(actual)]), reshape(expected, [size(expected)]), &
                            shape(actual), atol, rtol, message, file, line)
  end subroutine assert_near_c4_2d

  module subroutine assert_near_c8_1d(self, actual, expected, atol, rtol, message, file, line)
    class(unittest_t), intent(inout)       :: self
    complex(r8), intent(in)                :: actual(:), expected(:)
    real(r8), intent(in), optional         :: atol, rtol
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line
    if (any(shape(actual) /= shape(expected))) then
      call report_shape_mismatch(self, shape(actual), shape(expected), '~=', message, file, line)
      return
    end if
    call check_near_c8_flat(self, actual, expected, shape(actual), atol, rtol, message, file, line)
  end subroutine assert_near_c8_1d

  module subroutine assert_near_c8_2d(self, actual, expected, atol, rtol, message, file, line)
    class(unittest_t), intent(inout)       :: self
    complex(r8), intent(in)                :: actual(:,:), expected(:,:)
    real(r8), intent(in), optional         :: atol, rtol
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line
    if (any(shape(actual) /= shape(expected))) then
      call report_shape_mismatch(self, shape(actual), shape(expected), '~=', message, file, line)
      return
    end if
    call check_near_c8_flat(self, reshape(actual, [size(actual)]), reshape(expected, [size(expected)]), &
                            shape(actual), atol, rtol, message, file, line)
  end subroutine assert_near_c8_2d

end submodule unittest_assert_array
