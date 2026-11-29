!> Submodule implementing boolean and discrete scalar exact equality/inequality
!> assertions (`(actual, expected)` argument order).
submodule (unittest_types) unittest_assert_scalar
  use string, only: string_t_ifx_ => string_t
  implicit none

contains

  pure function quote_str(s) result(res)
    type(string_t), intent(in) :: s
    type(string_t)             :: res

    res = '"' // s // '"'
  end function quote_str

  !--- Boolean assertions ---

  module subroutine unittest_assert_true(self, condition, message, file, line)
    class(unittest_t), intent(inout)       :: self
    logical, intent(in)                    :: condition
    character(len=*), intent(in), optional :: message
    character(len=*), intent(in), optional :: file
    integer, intent(in), optional          :: line

    call record_assertion(self, passed=condition, is_unary=.true.,      &
                          actual_str=string_t(condition),               &
                          op_str=string_t('=='),                        &
                          expected_str=string_t('True'),                &
                          message=message, file=file, line=line)
  end subroutine unittest_assert_true

  module subroutine unittest_assert_false(self, condition, message, file, line)
    class(unittest_t), intent(inout)       :: self
    logical, intent(in)                    :: condition
    character(len=*), intent(in), optional :: message
    character(len=*), intent(in), optional :: file
    integer, intent(in), optional          :: line

    call record_assertion(self, passed=(.not. condition), is_unary=.true., &
                          actual_str=string_t(condition),                  &
                          op_str=string_t('=='),                           &
                          expected_str=string_t('False'),                  &
                          message=message, file=file, line=line)
  end subroutine unittest_assert_false

  !--- Exact equality: assert_equal(actual, expected) ---

  module subroutine assert_equal_i1(self, actual, expected, message, file, line)
    class(unittest_t), intent(inout)       :: self
    integer(i1), intent(in)                :: actual, expected
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line

    call record_assertion(self, passed=(actual == expected), is_unary=.false., &
                          actual_str=string_t(actual), op_str=string_t('=='),  &
                          expected_str=string_t(expected),                     &
                          message=message, file=file, line=line)
  end subroutine assert_equal_i1

  module subroutine assert_equal_i2(self, actual, expected, message, file, line)
    class(unittest_t), intent(inout)       :: self
    integer(i2), intent(in)                :: actual, expected
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line

    call record_assertion(self, passed=(actual == expected), is_unary=.false., &
                          actual_str=string_t(actual), op_str=string_t('=='),  &
                          expected_str=string_t(expected),                     &
                          message=message, file=file, line=line)
  end subroutine assert_equal_i2

  module subroutine assert_equal_i4(self, actual, expected, message, file, line)
    class(unittest_t), intent(inout)       :: self
    integer(i4), intent(in)                :: actual, expected
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line

    call record_assertion(self, passed=(actual == expected), is_unary=.false., &
                          actual_str=string_t(actual), op_str=string_t('=='),  &
                          expected_str=string_t(expected),                     &
                          message=message, file=file, line=line)
  end subroutine assert_equal_i4

  module subroutine assert_equal_i8(self, actual, expected, message, file, line)
    class(unittest_t), intent(inout)       :: self
    integer(i8), intent(in)                :: actual, expected
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line

    call record_assertion(self, passed=(actual == expected), is_unary=.false., &
                          actual_str=string_t(actual), op_str=string_t('=='),  &
                          expected_str=string_t(expected),                     &
                          message=message, file=file, line=line)
  end subroutine assert_equal_i8

  module subroutine assert_equal_log(self, actual, expected, message, file, line)
    class(unittest_t), intent(inout)       :: self
    logical, intent(in)                    :: actual, expected
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line

    call record_assertion(self, passed=(actual .eqv. expected), is_unary=.false., &
                          actual_str=string_t(actual), op_str=string_t('=='),     &
                          expected_str=string_t(expected),                        &
                          message=message, file=file, line=line)
  end subroutine assert_equal_log

  module subroutine assert_equal_char(self, actual, expected, message, file, line)
    class(unittest_t), intent(inout)       :: self
    character(len=*), intent(in)           :: actual, expected
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line
    type(string_t)                         :: sa, se

    sa = actual
    se = expected
    call record_assertion(self, passed=(sa == se), is_unary=.false.,    &
                          actual_str=quote_str(sa), op_str=string_t('=='), &
                          expected_str=quote_str(se),                   &
                          message=message, file=file, line=line)
  end subroutine assert_equal_char

  module subroutine assert_equal_str(self, actual, expected, message, file, line)
    class(unittest_t), intent(inout)       :: self
    type(string_t), intent(in)             :: actual, expected
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line

    call record_assertion(self, passed=(actual == expected), is_unary=.false., &
                          actual_str=quote_str(actual), op_str=string_t('=='), &
                          expected_str=quote_str(expected),                    &
                          message=message, file=file, line=line)
  end subroutine assert_equal_str

  module subroutine assert_equal_str_char(self, actual, expected, message, file, line)
    class(unittest_t), intent(inout)       :: self
    type(string_t), intent(in)             :: actual
    character(len=*), intent(in)           :: expected
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line
    type(string_t)                         :: se

    se = expected
    call record_assertion(self, passed=(actual == se), is_unary=.false.,       &
                          actual_str=quote_str(actual), op_str=string_t('=='), &
                          expected_str=quote_str(se),                          &
                          message=message, file=file, line=line)
  end subroutine assert_equal_str_char

  module subroutine assert_equal_char_str(self, actual, expected, message, file, line)
    class(unittest_t), intent(inout)       :: self
    character(len=*), intent(in)           :: actual
    type(string_t), intent(in)             :: expected
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line
    type(string_t)                         :: sa

    sa = actual
    call record_assertion(self, passed=(sa == expected), is_unary=.false.,       &
                          actual_str=quote_str(sa), op_str=string_t('=='),       &
                          expected_str=quote_str(expected),                      &
                          message=message, file=file, line=line)
  end subroutine assert_equal_char_str

  !--- Exact inequality: assert_not_equal(actual, expected) ---

  module subroutine assert_ne_i1(self, actual, expected, message, file, line)
    class(unittest_t), intent(inout)       :: self
    integer(i1), intent(in)                :: actual, expected
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line

    call record_assertion(self, passed=(actual /= expected), is_unary=.false., &
                          actual_str=string_t(actual), op_str=string_t('/='),  &
                          expected_str=string_t(expected),                     &
                          message=message, file=file, line=line)
  end subroutine assert_ne_i1

  module subroutine assert_ne_i2(self, actual, expected, message, file, line)
    class(unittest_t), intent(inout)       :: self
    integer(i2), intent(in)                :: actual, expected
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line

    call record_assertion(self, passed=(actual /= expected), is_unary=.false., &
                          actual_str=string_t(actual), op_str=string_t('/='),  &
                          expected_str=string_t(expected),                     &
                          message=message, file=file, line=line)
  end subroutine assert_ne_i2

  module subroutine assert_ne_i4(self, actual, expected, message, file, line)
    class(unittest_t), intent(inout)       :: self
    integer(i4), intent(in)                :: actual, expected
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line

    call record_assertion(self, passed=(actual /= expected), is_unary=.false., &
                          actual_str=string_t(actual), op_str=string_t('/='),  &
                          expected_str=string_t(expected),                     &
                          message=message, file=file, line=line)
  end subroutine assert_ne_i4

  module subroutine assert_ne_i8(self, actual, expected, message, file, line)
    class(unittest_t), intent(inout)       :: self
    integer(i8), intent(in)                :: actual, expected
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line

    call record_assertion(self, passed=(actual /= expected), is_unary=.false., &
                          actual_str=string_t(actual), op_str=string_t('/='),  &
                          expected_str=string_t(expected),                     &
                          message=message, file=file, line=line)
  end subroutine assert_ne_i8

  module subroutine assert_ne_log(self, actual, expected, message, file, line)
    class(unittest_t), intent(inout)       :: self
    logical, intent(in)                    :: actual, expected
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line

    call record_assertion(self, passed=(actual .neqv. expected), is_unary=.false., &
                          actual_str=string_t(actual), op_str=string_t('/='),      &
                          expected_str=string_t(expected),                         &
                          message=message, file=file, line=line)
  end subroutine assert_ne_log

  module subroutine assert_ne_char(self, actual, expected, message, file, line)
    class(unittest_t), intent(inout)       :: self
    character(len=*), intent(in)           :: actual, expected
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line
    type(string_t)                         :: sa, se

    sa = actual
    se = expected
    call record_assertion(self, passed=(sa /= se), is_unary=.false.,       &
                          actual_str=quote_str(sa), op_str=string_t('/='), &
                          expected_str=quote_str(se),                      &
                          message=message, file=file, line=line)
  end subroutine assert_ne_char

  module subroutine assert_ne_str(self, actual, expected, message, file, line)
    class(unittest_t), intent(inout)       :: self
    type(string_t), intent(in)             :: actual, expected
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line

    call record_assertion(self, passed=(actual /= expected), is_unary=.false., &
                          actual_str=quote_str(actual), op_str=string_t('/='), &
                          expected_str=quote_str(expected),                    &
                          message=message, file=file, line=line)
  end subroutine assert_ne_str

  module subroutine assert_ne_str_char(self, actual, expected, message, file, line)
    class(unittest_t), intent(inout)       :: self
    type(string_t), intent(in)             :: actual
    character(len=*), intent(in)           :: expected
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line
    type(string_t)                         :: se

    se = expected
    call record_assertion(self, passed=(actual /= se), is_unary=.false.,       &
                          actual_str=quote_str(actual), op_str=string_t('/='), &
                          expected_str=quote_str(se),                          &
                          message=message, file=file, line=line)
  end subroutine assert_ne_str_char

  module subroutine assert_ne_char_str(self, actual, expected, message, file, line)
    class(unittest_t), intent(inout)       :: self
    character(len=*), intent(in)           :: actual
    type(string_t), intent(in)             :: expected
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line
    type(string_t)                         :: sa

    sa = actual
    call record_assertion(self, passed=(sa /= expected), is_unary=.false., &
                          actual_str=quote_str(sa), op_str=string_t('/='), &
                          expected_str=quote_str(expected),                &
                          message=message, file=file, line=line)
  end subroutine assert_ne_char_str

end submodule unittest_assert_scalar
