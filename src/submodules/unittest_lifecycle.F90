!> Submodule implementing suite/case lifecycle, fixtures, timing, status queries,
!> and assertion recording for `unittest_t`.
submodule (unittest_types) unittest_lifecycle
  use string, only: string_t_ifx_ => string_t
  implicit none

contains

  function elapsed_ms_since(start_tick) result(ms)
    integer(i8), intent(in) :: start_tick
    real(r8)                :: ms
    integer(i8)             :: now_tick, rate

    call system_clock(now_tick, rate)
    if (rate > 0_i8) then
      ms = real(now_tick - start_tick, r8) * 1000.0_r8 / real(rate, r8)
    else
      ms = 0.0_r8
    end if
  end function elapsed_ms_since

  subroutine ensure_case_capacity(self, needed)
    class(unittest_t), intent(inout) :: self
    integer, intent(in)              :: needed
    type(case_record_t), allocatable :: tmp(:)
    integer                          :: cur_cap, new_cap

    if (.not. allocated(self%cases)) then
      new_cap = max(8, needed)
      allocate(self%cases(new_cap))
      return
    end if

    cur_cap = size(self%cases)
    if (needed <= cur_cap) return

    new_cap = max(cur_cap * 2, needed)
    allocate(tmp(new_cap))
    tmp(1:self%n_cases) = self%cases(1:self%n_cases)
    call move_alloc(tmp, self%cases)
  end subroutine ensure_case_capacity

  subroutine ensure_registered_capacity(self, needed)
    class(unittest_t), intent(inout) :: self
    integer, intent(in)              :: needed
    type(case_entry_t), allocatable  :: tmp(:)
    integer                          :: cur_cap, new_cap

    if (.not. allocated(self%registered_cases)) then
      new_cap = max(8, needed)
      allocate(self%registered_cases(new_cap))
      return
    end if

    cur_cap = size(self%registered_cases)
    if (needed <= cur_cap) return

    new_cap = max(cur_cap * 2, needed)
    allocate(tmp(new_cap))
    tmp(1:self%n_registered) = self%registered_cases(1:self%n_registered)
    call move_alloc(tmp, self%registered_cases)
  end subroutine ensure_registered_capacity

  subroutine ensure_assertion_capacity(rec, needed)
    type(case_record_t), intent(inout)    :: rec
    integer, intent(in)                   :: needed
    type(assertion_record_t), allocatable :: tmp(:)
    integer                               :: cur_cap, new_cap

    if (.not. allocated(rec%assertions)) then
      new_cap = max(8, needed)
      allocate(rec%assertions(new_cap))
      return
    end if

    cur_cap = size(rec%assertions)
    if (needed <= cur_cap) return

    new_cap = max(cur_cap * 2, needed)
    allocate(tmp(new_cap))
    tmp(1:rec%n_assertions) = rec%assertions(1:rec%n_assertions)
    call move_alloc(tmp, rec%assertions)
  end subroutine ensure_assertion_capacity

  module subroutine unittest_init(self, name, unit, verbosity, color, filter, junit_file, parse_cli)
    class(unittest_t), intent(inout)       :: self
    character(len=*), intent(in), optional :: name
    integer, intent(in), optional          :: unit
    integer, intent(in), optional          :: verbosity
    logical, intent(in), optional          :: color
    character(len=*), intent(in), optional :: filter
    character(len=*), intent(in), optional :: junit_file
    logical, intent(in), optional          :: parse_cli
    integer                                :: env_len, env_stat

    self%suite_number = self%suite_number + 1
    if (present(name)) then
      self%name = name
    else
      self%name = 'suite' // string_t(self%suite_number)
    end if

    if (present(unit)) then
      self%out_unit = unit
    else
      self%out_unit = output_unit
    end if

    if (present(verbosity)) then
      self%verbosity = verbosity
    else
      self%verbosity = VERBOSITY_NORMAL
    end if

    if (present(color)) then
      self%use_color = color
    else
      call get_environment_variable('NO_COLOR', length=env_len, status=env_stat)
      self%use_color = .not. (env_stat == 0 .and. env_len > 0)
    end if

    if (present(filter)) then
      self%filter_pattern = filter
    else
      self%filter_pattern = ''
    end if

    if (present(junit_file)) then
      self%junit_file = junit_file
    else
      self%junit_file = ''
    end if

    self%setup_proc      => null()
    self%teardown_proc   => null()
    self%n_registered    = 0
    if (allocated(self%registered_cases)) deallocate(self%registered_cases)

    self%n_cases         = 0
    if (allocated(self%cases)) deallocate(self%cases)
    self%n_cases_passed  = 0
    self%n_cases_failed  = 0
    self%n_cases_skipped = 0
    self%n_assert_passed = 0
    self%n_assert_failed = 0

    self%in_case          = .false.
    self%header_printed   = .false.
    self%summary_printed  = .false.
    self%total_elapsed_ms = 0.0_r8
    self%initialized      = .true.

    if (present(parse_cli)) then
      if (parse_cli) call self%parse_args()
    end if

    call system_clock(self%suite_start_tick)
  end subroutine unittest_init

  module subroutine unittest_set_up(self, proc)
    class(unittest_t), intent(inout) :: self
    procedure(test_proc_i)           :: proc

    if (.not. self%initialized) call self%init()
    self%setup_proc => proc
  end subroutine unittest_set_up

  module subroutine unittest_tear_down(self, proc)
    class(unittest_t), intent(inout) :: self
    procedure(test_proc_i)           :: proc

    if (.not. self%initialized) call self%init()
    self%teardown_proc => proc
  end subroutine unittest_tear_down

  module subroutine unittest_add_case(self, name, proc)
    class(unittest_t), intent(inout) :: self
    character(len=*), intent(in)     :: name
    procedure(test_proc_i)           :: proc

    if (.not. self%initialized) call self%init()
    call ensure_registered_capacity(self, self%n_registered + 1)
    self%n_registered = self%n_registered + 1
    self%registered_cases(self%n_registered)%name = name
    self%registered_cases(self%n_registered)%proc => proc
  end subroutine unittest_add_case

  module subroutine unittest_run(self, stop_on_fail)
    class(unittest_t), intent(inout) :: self
    logical, intent(in), optional    :: stop_on_fail
    integer                          :: i
    type(string_t)                   :: cname

    if (.not. self%initialized) call self%init()

    do i = 1, self%n_registered
      cname = self%registered_cases(i)%name
      if (self%filter_pattern%len() > 0) then
        if (.not. cname%contains(self%filter_pattern)) cycle
      end if

      call self%start_case(cname%char())
      if (associated(self%setup_proc)) then
        call self%setup_proc(self)
      end if

      if (.not. self%is_skipped()) then
        if (associated(self%registered_cases(i)%proc)) then
          call self%registered_cases(i)%proc(self)
        end if
      end if

      if (associated(self%teardown_proc)) then
        call self%teardown_proc(self)
      end if
      call self%end_case()
    end do

    call self%summary(stop_on_fail=stop_on_fail)
  end subroutine unittest_run

  module subroutine unittest_start_case(self, case_name)
    class(unittest_t), intent(inout)       :: self
    character(len=*), intent(in), optional :: case_name
    integer                                :: idx

    if (.not. self%initialized) call self%init()

    ! Automatically close an unclosed previous case so statistics stay consistent
    if (self%in_case) call self%end_case()

    if (.not. self%header_printed) then
      call report_suite_header(self)
    end if

    call ensure_case_capacity(self, self%n_cases + 1)
    self%n_cases = self%n_cases + 1
    idx = self%n_cases

    if (present(case_name)) then
      self%cases(idx)%name = case_name
    else
      self%cases(idx)%name = 'case' // string_t(idx)
    end if
    self%cases(idx)%status            = CASE_RUNNING
    self%cases(idx)%skip_reason       = ''
    self%cases(idx)%elapsed_ms        = 0.0_r8
    self%cases(idx)%passed_assertions = 0
    self%cases(idx)%failed_assertions = 0
    self%cases(idx)%n_assertions      = 0
    call system_clock(self%cases(idx)%start_tick)

    self%in_case = .true.
    call report_case_header(self, idx)
  end subroutine unittest_start_case

  module subroutine unittest_end_case(self)
    class(unittest_t), intent(inout) :: self
    integer                          :: idx

    if (.not. self%in_case .or. self%n_cases == 0) return

    idx = self%n_cases
    self%cases(idx)%elapsed_ms = elapsed_ms_since(self%cases(idx)%start_tick)

    if (self%cases(idx)%status == CASE_SKIPPED) then
      self%n_cases_skipped = self%n_cases_skipped + 1
    else if (self%cases(idx)%failed_assertions > 0) then
      self%cases(idx)%status = CASE_FAILED
      self%n_cases_failed = self%n_cases_failed + 1
    else
      self%cases(idx)%status = CASE_PASSED
      self%n_cases_passed = self%n_cases_passed + 1
    end if

    self%in_case = .false.
    call report_case_footer(self, idx)
  end subroutine unittest_end_case

  module subroutine unittest_summary(self, stop_on_fail)
    class(unittest_t), intent(inout) :: self
    logical, intent(in), optional    :: stop_on_fail
    logical                          :: do_stop

    if (.not. self%initialized) call self%init()
    if (self%in_case) call self%end_case()
    if (.not. self%header_printed) call report_suite_header(self)

    self%total_elapsed_ms = elapsed_ms_since(self%suite_start_tick)

    if (.not. self%summary_printed) then
      call report_suite_summary(self)
      self%summary_printed = .true.
    end if

    if (self%junit_file%len() > 0) then
      call self%write_junit_xml(self%junit_file%char())
    end if

    do_stop = .true.
    if (present(stop_on_fail)) do_stop = stop_on_fail
    if (do_stop .and. .not. self%passed()) then
      error stop 1
    end if
  end subroutine unittest_summary

  module subroutine unittest_fail(self, message, file, line)
    class(unittest_t), intent(inout)       :: self
    character(len=*), intent(in), optional :: message
    character(len=*), intent(in), optional :: file
    integer, intent(in), optional          :: line

    call record_assertion(self, passed=.false., is_unary=.true., &
                          actual_str=string_t('explicit fail'),  &
                          op_str=string_t('fail'),               &
                          expected_str=string_t(''),             &
                          message=message, file=file, line=line)
  end subroutine unittest_fail

  module subroutine unittest_skip(self, reason)
    class(unittest_t), intent(inout)       :: self
    character(len=*), intent(in), optional :: reason
    integer                                :: idx

    if (.not. self%initialized) call self%init()
    if (.not. self%in_case) call self%start_case()

    idx = self%n_cases
    self%cases(idx)%status = CASE_SKIPPED
    if (present(reason)) then
      self%cases(idx)%skip_reason = reason
    else
      self%cases(idx)%skip_reason = 'skipped'
    end if
  end subroutine unittest_skip

  module subroutine record_assertion(self, passed, is_unary, actual_str, op_str, expected_str, &
                                     detail, message, file, line)
    class(unittest_t), intent(inout)       :: self
    logical, intent(in)                    :: passed
    logical, intent(in)                    :: is_unary
    type(string_t), intent(in)             :: actual_str
    type(string_t), intent(in)             :: op_str
    type(string_t), intent(in)             :: expected_str
    character(len=*), intent(in), optional :: detail
    character(len=*), intent(in), optional :: message
    character(len=*), intent(in), optional :: file
    integer, intent(in), optional          :: line
    integer                                :: cidx, aidx

    if (.not. self%initialized) call self%init()
    if (.not. self%in_case) call self%start_case()

    cidx = self%n_cases
    if (self%cases(cidx)%status == CASE_SKIPPED) return

    call ensure_assertion_capacity(self%cases(cidx), self%cases(cidx)%n_assertions + 1)
    self%cases(cidx)%n_assertions = self%cases(cidx)%n_assertions + 1
    aidx = self%cases(cidx)%n_assertions

    if (passed) then
      self%cases(cidx)%passed_assertions = self%cases(cidx)%passed_assertions + 1
      self%n_assert_passed = self%n_assert_passed + 1
    else
      self%cases(cidx)%failed_assertions = self%cases(cidx)%failed_assertions + 1
      self%n_assert_failed = self%n_assert_failed + 1
    end if

    self%cases(cidx)%assertions(aidx)%id           = aidx
    self%cases(cidx)%assertions(aidx)%passed       = passed
    self%cases(cidx)%assertions(aidx)%is_unary     = is_unary
    self%cases(cidx)%assertions(aidx)%actual_str   = actual_str
    self%cases(cidx)%assertions(aidx)%op_str       = op_str
    self%cases(cidx)%assertions(aidx)%expected_str = expected_str

    if (present(detail)) then
      self%cases(cidx)%assertions(aidx)%detail = detail
    else
      self%cases(cidx)%assertions(aidx)%detail = ''
    end if

    if (present(message)) then
      self%cases(cidx)%assertions(aidx)%message = message
    else
      self%cases(cidx)%assertions(aidx)%message = ''
    end if

    if (present(file)) then
      self%cases(cidx)%assertions(aidx)%file_name = file
    else
      self%cases(cidx)%assertions(aidx)%file_name = ''
    end if

    if (present(line)) then
      self%cases(cidx)%assertions(aidx)%line_number = line
    else
      self%cases(cidx)%assertions(aidx)%line_number = -1
    end if

    call report_assertion(self, self%cases(cidx)%assertions(aidx))
  end subroutine record_assertion

  !--- Pure status queries ---

  module pure function unittest_passed(self) result(ok)
    class(unittest_t), intent(in) :: self
    logical                       :: ok

    ok = (self%n_assert_failed == 0 .and. self%n_cases_failed == 0)
  end function unittest_passed

  module pure function unittest_case_failed(self) result(failed)
    class(unittest_t), intent(in) :: self
    logical                       :: failed

    if (self%n_cases == 0) then
      failed = .false.
    else
      failed = (self%cases(self%n_cases)%failed_assertions > 0)
    end if
  end function unittest_case_failed

  module pure function unittest_is_skipped(self) result(skipped)
    class(unittest_t), intent(in) :: self
    logical                       :: skipped

    if (self%n_cases == 0) then
      skipped = .false.
    else
      skipped = (self%cases(self%n_cases)%status == CASE_SKIPPED)
    end if
  end function unittest_is_skipped

  module pure function unittest_total_cases(self) result(n)
    class(unittest_t), intent(in) :: self
    integer                       :: n

    n = self%n_cases
  end function unittest_total_cases

  module pure function unittest_passed_cases(self) result(n)
    class(unittest_t), intent(in) :: self
    integer                       :: n

    n = self%n_cases_passed
  end function unittest_passed_cases

  module pure function unittest_failed_cases(self) result(n)
    class(unittest_t), intent(in) :: self
    integer                       :: n

    n = self%n_cases_failed
  end function unittest_failed_cases

  module pure function unittest_skipped_cases(self) result(n)
    class(unittest_t), intent(in) :: self
    integer                       :: n

    n = self%n_cases_skipped
  end function unittest_skipped_cases

  module pure function unittest_total_assertions(self) result(n)
    class(unittest_t), intent(in) :: self
    integer                       :: n

    n = self%n_assert_passed + self%n_assert_failed
  end function unittest_total_assertions

  module pure function unittest_passed_assertions(self) result(n)
    class(unittest_t), intent(in) :: self
    integer                       :: n

    n = self%n_assert_passed
  end function unittest_passed_assertions

  module pure function unittest_failed_assertions(self) result(n)
    class(unittest_t), intent(in) :: self
    integer                       :: n

    n = self%n_assert_failed
  end function unittest_failed_assertions

  module pure function unittest_exit_code(self) result(code)
    class(unittest_t), intent(in) :: self
    integer                       :: code

    if (self%passed()) then
      code = 0
    else
      code = 1
    end if
  end function unittest_exit_code

end submodule unittest_lifecycle
