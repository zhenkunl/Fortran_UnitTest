!> Submodule implementing string-specific assertions:
!> `assert_contains`, `assert_starts_with`, `assert_ends_with`, `assert_empty`.
submodule (unittest_types) unittest_assert_string
  use string, only: string_t_ifx_ => string_t
  implicit none

contains

  pure function q(s) result(res)
    type(string_t), intent(in) :: s
    type(string_t)             :: res
    res = '"' // s // '"'
  end function q

  !--- assert_contains ---

  module subroutine assert_contains_ss(self, actual, substring, message, file, line)
    class(unittest_t), intent(inout)       :: self
    type(string_t), intent(in)             :: actual, substring
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line

    call record_assertion(self, passed=actual%contains(substring), is_unary=.false., &
                          actual_str=q(actual), op_str=string_t('contains'),         &
                          expected_str=q(substring), message=message, file=file, line=line)
  end subroutine assert_contains_ss

  module subroutine assert_contains_cc(self, actual, substring, message, file, line)
    class(unittest_t), intent(inout)       :: self
    character(len=*), intent(in)           :: actual, substring
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line
    call assert_contains_ss(self, string_t(actual), string_t(substring), message, file, line)
  end subroutine assert_contains_cc

  module subroutine assert_contains_sc(self, actual, substring, message, file, line)
    class(unittest_t), intent(inout)       :: self
    type(string_t), intent(in)             :: actual
    character(len=*), intent(in)           :: substring
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line
    call assert_contains_ss(self, actual, string_t(substring), message, file, line)
  end subroutine assert_contains_sc

  module subroutine assert_contains_cs(self, actual, substring, message, file, line)
    class(unittest_t), intent(inout)       :: self
    character(len=*), intent(in)           :: actual
    type(string_t), intent(in)             :: substring
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line
    call assert_contains_ss(self, string_t(actual), substring, message, file, line)
  end subroutine assert_contains_cs

  !--- assert_starts_with ---

  module subroutine assert_starts_ss(self, actual, prefix, message, file, line)
    class(unittest_t), intent(inout)       :: self
    type(string_t), intent(in)             :: actual, prefix
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line

    call record_assertion(self, passed=actual%starts_with(prefix), is_unary=.false., &
                          actual_str=q(actual), op_str=string_t('starts_with'),      &
                          expected_str=q(prefix), message=message, file=file, line=line)
  end subroutine assert_starts_ss

  module subroutine assert_starts_cc(self, actual, prefix, message, file, line)
    class(unittest_t), intent(inout)       :: self
    character(len=*), intent(in)           :: actual, prefix
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line
    call assert_starts_ss(self, string_t(actual), string_t(prefix), message, file, line)
  end subroutine assert_starts_cc

  module subroutine assert_starts_sc(self, actual, prefix, message, file, line)
    class(unittest_t), intent(inout)       :: self
    type(string_t), intent(in)             :: actual
    character(len=*), intent(in)           :: prefix
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line
    call assert_starts_ss(self, actual, string_t(prefix), message, file, line)
  end subroutine assert_starts_sc

  module subroutine assert_starts_cs(self, actual, prefix, message, file, line)
    class(unittest_t), intent(inout)       :: self
    character(len=*), intent(in)           :: actual
    type(string_t), intent(in)             :: prefix
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line
    call assert_starts_ss(self, string_t(actual), prefix, message, file, line)
  end subroutine assert_starts_cs

  !--- assert_ends_with ---

  module subroutine assert_ends_ss(self, actual, suffix, message, file, line)
    class(unittest_t), intent(inout)       :: self
    type(string_t), intent(in)             :: actual, suffix
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line

    call record_assertion(self, passed=actual%ends_with(suffix), is_unary=.false., &
                          actual_str=q(actual), op_str=string_t('ends_with'),      &
                          expected_str=q(suffix), message=message, file=file, line=line)
  end subroutine assert_ends_ss

  module subroutine assert_ends_cc(self, actual, suffix, message, file, line)
    class(unittest_t), intent(inout)       :: self
    character(len=*), intent(in)           :: actual, suffix
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line
    call assert_ends_ss(self, string_t(actual), string_t(suffix), message, file, line)
  end subroutine assert_ends_cc

  module subroutine assert_ends_sc(self, actual, suffix, message, file, line)
    class(unittest_t), intent(inout)       :: self
    type(string_t), intent(in)             :: actual
    character(len=*), intent(in)           :: suffix
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line
    call assert_ends_ss(self, actual, string_t(suffix), message, file, line)
  end subroutine assert_ends_sc

  module subroutine assert_ends_cs(self, actual, suffix, message, file, line)
    class(unittest_t), intent(inout)       :: self
    character(len=*), intent(in)           :: actual
    type(string_t), intent(in)             :: suffix
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line
    call assert_ends_ss(self, string_t(actual), suffix, message, file, line)
  end subroutine assert_ends_cs

  !--- assert_empty ---

  module subroutine assert_empty_str(self, actual, message, file, line)
    class(unittest_t), intent(inout)       :: self
    type(string_t), intent(in)             :: actual
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line

    call record_assertion(self, passed=actual%is_empty(), is_unary=.true., &
                          actual_str=q(actual), op_str=string_t('is'),     &
                          expected_str=string_t('""'), message=message, file=file, line=line)
  end subroutine assert_empty_str

  module subroutine assert_empty_char(self, actual, message, file, line)
    class(unittest_t), intent(inout)       :: self
    character(len=*), intent(in)           :: actual
    character(len=*), intent(in), optional :: message, file
    integer, intent(in), optional          :: line
    call assert_empty_str(self, string_t(actual), message, file, line)
  end subroutine assert_empty_char

end submodule unittest_assert_string
