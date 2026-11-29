!> Submodule implementing relational assertions (`>`, `>=`, `<`, `<=`) for
!> `int8..64` and `real32..128`.
submodule (unittest_types) unittest_assert_relational
  use string, only: string_t_ifx_ => string_t
  implicit none

contains

  !--- assert_greater (>) ---

  module subroutine assert_gt_i1(self, actual, expected, message, file, line)
    class(unittest_t), intent(inout)       :: self
    integer(i1), intent(in)                :: actual, expected
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line
    call record_assertion(self, actual > expected, .false., string_t(actual), string_t('>'), &
                          string_t(expected), message=message, file=file, line=line)
  end subroutine assert_gt_i1

  module subroutine assert_gt_i2(self, actual, expected, message, file, line)
    class(unittest_t), intent(inout)       :: self
    integer(i2), intent(in)                :: actual, expected
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line
    call record_assertion(self, actual > expected, .false., string_t(actual), string_t('>'), &
                          string_t(expected), message=message, file=file, line=line)
  end subroutine assert_gt_i2

  module subroutine assert_gt_i4(self, actual, expected, message, file, line)
    class(unittest_t), intent(inout)       :: self
    integer(i4), intent(in)                :: actual, expected
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line
    call record_assertion(self, actual > expected, .false., string_t(actual), string_t('>'), &
                          string_t(expected), message=message, file=file, line=line)
  end subroutine assert_gt_i4

  module subroutine assert_gt_i8(self, actual, expected, message, file, line)
    class(unittest_t), intent(inout)       :: self
    integer(i8), intent(in)                :: actual, expected
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line
    call record_assertion(self, actual > expected, .false., string_t(actual), string_t('>'), &
                          string_t(expected), message=message, file=file, line=line)
  end subroutine assert_gt_i8

  module subroutine assert_gt_r4(self, actual, expected, message, file, line)
    class(unittest_t), intent(inout)       :: self
    real(r4), intent(in)                   :: actual, expected
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line
    call record_assertion(self, actual > expected, .false., string_t(actual), string_t('>'), &
                          string_t(expected), message=message, file=file, line=line)
  end subroutine assert_gt_r4

  module subroutine assert_gt_r8(self, actual, expected, message, file, line)
    class(unittest_t), intent(inout)       :: self
    real(r8), intent(in)                   :: actual, expected
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line
    call record_assertion(self, actual > expected, .false., string_t(actual), string_t('>'), &
                          string_t(expected), message=message, file=file, line=line)
  end subroutine assert_gt_r8

#ifdef FORTRAN_UNITTEST_HAS_REAL128
  module subroutine assert_gt_r16(self, actual, expected, message, file, line)
    class(unittest_t), intent(inout)       :: self
    real(r16), intent(in)                  :: actual, expected
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line
    call record_assertion(self, actual > expected, .false., string_t(actual), string_t('>'), &
                          string_t(expected), message=message, file=file, line=line)
  end subroutine assert_gt_r16
#endif

  !--- assert_greater_equal (>=) ---

  module subroutine assert_ge_i1(self, actual, expected, message, file, line)
    class(unittest_t), intent(inout)       :: self
    integer(i1), intent(in)                :: actual, expected
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line
    call record_assertion(self, actual >= expected, .false., string_t(actual), string_t('>='), &
                          string_t(expected), message=message, file=file, line=line)
  end subroutine assert_ge_i1

  module subroutine assert_ge_i2(self, actual, expected, message, file, line)
    class(unittest_t), intent(inout)       :: self
    integer(i2), intent(in)                :: actual, expected
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line
    call record_assertion(self, actual >= expected, .false., string_t(actual), string_t('>='), &
                          string_t(expected), message=message, file=file, line=line)
  end subroutine assert_ge_i2

  module subroutine assert_ge_i4(self, actual, expected, message, file, line)
    class(unittest_t), intent(inout)       :: self
    integer(i4), intent(in)                :: actual, expected
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line
    call record_assertion(self, actual >= expected, .false., string_t(actual), string_t('>='), &
                          string_t(expected), message=message, file=file, line=line)
  end subroutine assert_ge_i4

  module subroutine assert_ge_i8(self, actual, expected, message, file, line)
    class(unittest_t), intent(inout)       :: self
    integer(i8), intent(in)                :: actual, expected
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line
    call record_assertion(self, actual >= expected, .false., string_t(actual), string_t('>='), &
                          string_t(expected), message=message, file=file, line=line)
  end subroutine assert_ge_i8

  module subroutine assert_ge_r4(self, actual, expected, message, file, line)
    class(unittest_t), intent(inout)       :: self
    real(r4), intent(in)                   :: actual, expected
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line
    call record_assertion(self, actual >= expected, .false., string_t(actual), string_t('>='), &
                          string_t(expected), message=message, file=file, line=line)
  end subroutine assert_ge_r4

  module subroutine assert_ge_r8(self, actual, expected, message, file, line)
    class(unittest_t), intent(inout)       :: self
    real(r8), intent(in)                   :: actual, expected
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line
    call record_assertion(self, actual >= expected, .false., string_t(actual), string_t('>='), &
                          string_t(expected), message=message, file=file, line=line)
  end subroutine assert_ge_r8

#ifdef FORTRAN_UNITTEST_HAS_REAL128
  module subroutine assert_ge_r16(self, actual, expected, message, file, line)
    class(unittest_t), intent(inout)       :: self
    real(r16), intent(in)                  :: actual, expected
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line
    call record_assertion(self, actual >= expected, .false., string_t(actual), string_t('>='), &
                          string_t(expected), message=message, file=file, line=line)
  end subroutine assert_ge_r16
#endif

  !--- assert_less (<) ---

  module subroutine assert_lt_i1(self, actual, expected, message, file, line)
    class(unittest_t), intent(inout)       :: self
    integer(i1), intent(in)                :: actual, expected
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line
    call record_assertion(self, actual < expected, .false., string_t(actual), string_t('<'), &
                          string_t(expected), message=message, file=file, line=line)
  end subroutine assert_lt_i1

  module subroutine assert_lt_i2(self, actual, expected, message, file, line)
    class(unittest_t), intent(inout)       :: self
    integer(i2), intent(in)                :: actual, expected
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line
    call record_assertion(self, actual < expected, .false., string_t(actual), string_t('<'), &
                          string_t(expected), message=message, file=file, line=line)
  end subroutine assert_lt_i2

  module subroutine assert_lt_i4(self, actual, expected, message, file, line)
    class(unittest_t), intent(inout)       :: self
    integer(i4), intent(in)                :: actual, expected
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line
    call record_assertion(self, actual < expected, .false., string_t(actual), string_t('<'), &
                          string_t(expected), message=message, file=file, line=line)
  end subroutine assert_lt_i4

  module subroutine assert_lt_i8(self, actual, expected, message, file, line)
    class(unittest_t), intent(inout)       :: self
    integer(i8), intent(in)                :: actual, expected
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line
    call record_assertion(self, actual < expected, .false., string_t(actual), string_t('<'), &
                          string_t(expected), message=message, file=file, line=line)
  end subroutine assert_lt_i8

  module subroutine assert_lt_r4(self, actual, expected, message, file, line)
    class(unittest_t), intent(inout)       :: self
    real(r4), intent(in)                   :: actual, expected
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line
    call record_assertion(self, actual < expected, .false., string_t(actual), string_t('<'), &
                          string_t(expected), message=message, file=file, line=line)
  end subroutine assert_lt_r4

  module subroutine assert_lt_r8(self, actual, expected, message, file, line)
    class(unittest_t), intent(inout)       :: self
    real(r8), intent(in)                   :: actual, expected
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line
    call record_assertion(self, actual < expected, .false., string_t(actual), string_t('<'), &
                          string_t(expected), message=message, file=file, line=line)
  end subroutine assert_lt_r8

#ifdef FORTRAN_UNITTEST_HAS_REAL128
  module subroutine assert_lt_r16(self, actual, expected, message, file, line)
    class(unittest_t), intent(inout)       :: self
    real(r16), intent(in)                  :: actual, expected
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line
    call record_assertion(self, actual < expected, .false., string_t(actual), string_t('<'), &
                          string_t(expected), message=message, file=file, line=line)
  end subroutine assert_lt_r16
#endif

  !--- assert_less_equal (<=) ---

  module subroutine assert_le_i1(self, actual, expected, message, file, line)
    class(unittest_t), intent(inout)       :: self
    integer(i1), intent(in)                :: actual, expected
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line
    call record_assertion(self, actual <= expected, .false., string_t(actual), string_t('<='), &
                          string_t(expected), message=message, file=file, line=line)
  end subroutine assert_le_i1

  module subroutine assert_le_i2(self, actual, expected, message, file, line)
    class(unittest_t), intent(inout)       :: self
    integer(i2), intent(in)                :: actual, expected
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line
    call record_assertion(self, actual <= expected, .false., string_t(actual), string_t('<='), &
                          string_t(expected), message=message, file=file, line=line)
  end subroutine assert_le_i2

  module subroutine assert_le_i4(self, actual, expected, message, file, line)
    class(unittest_t), intent(inout)       :: self
    integer(i4), intent(in)                :: actual, expected
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line
    call record_assertion(self, actual <= expected, .false., string_t(actual), string_t('<='), &
                          string_t(expected), message=message, file=file, line=line)
  end subroutine assert_le_i4

  module subroutine assert_le_i8(self, actual, expected, message, file, line)
    class(unittest_t), intent(inout)       :: self
    integer(i8), intent(in)                :: actual, expected
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line
    call record_assertion(self, actual <= expected, .false., string_t(actual), string_t('<='), &
                          string_t(expected), message=message, file=file, line=line)
  end subroutine assert_le_i8

  module subroutine assert_le_r4(self, actual, expected, message, file, line)
    class(unittest_t), intent(inout)       :: self
    real(r4), intent(in)                   :: actual, expected
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line
    call record_assertion(self, actual <= expected, .false., string_t(actual), string_t('<='), &
                          string_t(expected), message=message, file=file, line=line)
  end subroutine assert_le_r4

  module subroutine assert_le_r8(self, actual, expected, message, file, line)
    class(unittest_t), intent(inout)       :: self
    real(r8), intent(in)                   :: actual, expected
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line
    call record_assertion(self, actual <= expected, .false., string_t(actual), string_t('<='), &
                          string_t(expected), message=message, file=file, line=line)
  end subroutine assert_le_r8

#ifdef FORTRAN_UNITTEST_HAS_REAL128
  module subroutine assert_le_r16(self, actual, expected, message, file, line)
    class(unittest_t), intent(inout)       :: self
    real(r16), intent(in)                  :: actual, expected
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line
    call record_assertion(self, actual <= expected, .false., string_t(actual), string_t('<='), &
                          string_t(expected), message=message, file=file, line=line)
  end subroutine assert_le_r16
#endif

end submodule unittest_assert_relational
