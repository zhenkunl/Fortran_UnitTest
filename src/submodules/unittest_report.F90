!> Submodule implementing ANSI-colored terminal tree reporting and JUnit XML export.
submodule (unittest_types) unittest_report
  use string, only: string_t_ifx_ => string_t
  implicit none

  integer, parameter :: BANNER_WIDTH = 80

contains

  function styled(self, text, fg, style) result(out)
    class(unittest_t), intent(in)          :: self
    character(len=*), intent(in)           :: text
    character(len=*), intent(in), optional :: fg
    character(len=*), intent(in), optional :: style
    type(string_t)                         :: out
    type(string_t)                         :: s

    s = text
    if (self%use_color) then
      out = s%colorize(fg=fg, style=style)
    else
      out = s
    end if
  end function styled

  function xml_escape(s) result(res)
    type(string_t), intent(in) :: s
    type(string_t)             :: res

    res = s
    res = res%replace('&', '&amp;')
    res = res%replace('<', '&lt;')
    res = res%replace('>', '&gt;')
    res = res%replace('"', '&quot;')
    res = res%replace("'", '&apos;')
  end function xml_escape

  function format_failure_reason(rec) result(reason)
    type(assertion_record_t), intent(in) :: rec
    type(string_t)                       :: reason

    if (rec%op_str == 'fail') then
      if (rec%message%len() > 0) then
        reason = rec%message
      else
        reason = 'explicit failure'
      end if
    else if (rec%is_unary) then
      reason = 'expected ' // rec%expected_str // ', got ' // rec%actual_str
    else
      reason = 'expected actual (' // rec%actual_str // ') ' // rec%op_str // &
               ' expected (' // rec%expected_str // ')'
    end if

    if (rec%detail%len() > 0) then
      reason = reason // ' [' // rec%detail // ']'
    end if
  end function format_failure_reason

  module subroutine report_suite_header(self)
    class(unittest_t), intent(inout) :: self
    type(string_t)                   :: title, banner

    self%header_printed = .true.
    if (self%verbosity == VERBOSITY_QUIET) return

    title = ' Report of Suite: ' // self%name // ' '
    banner = title%center(BANNER_WIDTH, '=')
    write(self%out_unit, '(a)') ''
    write(self%out_unit, '(dt)') styled(self, banner%char(), fg='cyan', style='bold')
  end subroutine report_suite_header

  module subroutine report_case_header(self, idx)
    class(unittest_t), intent(in) :: self
    integer, intent(in)           :: idx
    type(string_t)                :: line

    if (self%verbosity < VERBOSITY_VERBOSE) return
    line = ' [RUN ] ' // self%cases(idx)%name
    write(self%out_unit, '(dt)') styled(self, line%char(), fg='blue')
  end subroutine report_case_header

  module subroutine report_assertion(self, rec)
    class(unittest_t), intent(in)        :: self
    type(assertion_record_t), intent(in) :: rec
    type(string_t)                       :: reason, loc, line

    if (rec%passed) then
      if (self%verbosity < VERBOSITY_VERBOSE) return
      line = '   [OK  ] Assertion #' // string_t(rec%id)
      if (rec%message%len() > 0) line = line // ': ' // rec%message
      write(self%out_unit, '(dt)') styled(self, line%char(), fg='green')
      return
    end if

    ! Always report failed assertions (even in QUIET mode)
    reason = format_failure_reason(rec)
    line = '   [FAIL] Assertion #' // string_t(rec%id) // ': ' // reason
    write(self%out_unit, '(dt)') styled(self, line%char(), fg='red', style='bold')

    if (rec%message%len() > 0 .and. rec%op_str /= 'fail') then
      line = '          Message: ' // rec%message
      write(self%out_unit, '(dt)') styled(self, line%char(), fg='yellow')
    end if

    if (rec%file_name%len() > 0) then
      if (rec%line_number > 0) then
        loc = rec%file_name // ':' // string_t(rec%line_number)
      else
        loc = rec%file_name
      end if
      line = '          Location: ' // loc
      write(self%out_unit, '(dt)') styled(self, line%char(), fg='bright_black')
    end if
  end subroutine report_assertion

  function format_decimal(val, fmt) result(res)
    real(r8), intent(in)         :: val
    character(len=*), intent(in) :: fmt
    type(string_t)               :: res

    res = string_t(val, fmt)
    if (res%starts_with('.')) then
      res = '0' // res
    else if (res%starts_with('-.')) then
      res = '-0' // res%slice(2)
    end if
  end function format_decimal

  module subroutine report_case_footer(self, idx)
    class(unittest_t), intent(in) :: self
    integer, intent(in)           :: idx
    type(string_t)                :: tag, line, time_s
    integer                       :: n_tot

    if (self%verbosity == VERBOSITY_QUIET .and. self%cases(idx)%status == CASE_PASSED) return

    n_tot = self%cases(idx)%passed_assertions + self%cases(idx)%failed_assertions
    time_s = format_decimal(self%cases(idx)%elapsed_ms, 'f0.2') // ' ms'

    select case (self%cases(idx)%status)
    case (CASE_PASSED)
      tag = styled(self, '[PASS]', fg='green', style='bold')
      line = ' ' // tag // ' ' // self%cases(idx)%name // ' (' // &
             string_t(self%cases(idx)%passed_assertions) // '/' // string_t(n_tot) // &
             ' assertions, ' // time_s // ')'
    case (CASE_SKIPPED)
      tag = styled(self, '[SKIP]', fg='yellow', style='bold')
      line = ' ' // tag // ' ' // self%cases(idx)%name // ' (' // self%cases(idx)%skip_reason // ')'
    case default
      tag = styled(self, '[FAIL]', fg='red', style='bold')
      line = ' ' // tag // ' ' // self%cases(idx)%name // ' (' // &
             string_t(self%cases(idx)%passed_assertions) // '/' // string_t(n_tot) // &
             ' assertions, ' // time_s // ')'
    end select

    write(self%out_unit, '(dt)') line
  end subroutine report_case_footer

  module subroutine report_suite_summary(self)
    class(unittest_t), intent(in) :: self
    type(string_t)                :: sep, line, status_tag, time_s
    integer                       :: n_assert

    sep = string_t('=')
    sep = sep%repeat(BANNER_WIDTH)
    n_assert = self%n_assert_passed + self%n_assert_failed
    time_s = format_decimal(self%total_elapsed_ms, 'f0.2') // ' ms'

    if (self%passed()) then
      status_tag = styled(self, 'PASSED', fg='green', style='bold')
    else
      status_tag = styled(self, 'FAILED', fg='red', style='bold')
    end if

    write(self%out_unit, '(dt)') styled(self, sep%char(), fg='cyan')
    line = ' Suite ' // self%name // ': ' // status_tag // ' | Cases: ' //          &
           string_t(self%n_cases_passed) // ' passed, ' //                          &
           string_t(self%n_cases_failed) // ' failed, ' //                          &
           string_t(self%n_cases_skipped) // ' skipped (' //                        &
           string_t(self%n_cases) // ' total) | Assertions: ' //                    &
           string_t(self%n_assert_passed) // '/' // string_t(n_assert) //           &
           ' | Time: ' // time_s
    write(self%out_unit, '(dt)') line
    write(self%out_unit, '(dt)') styled(self, sep%char(), fg='cyan')
  end subroutine report_suite_summary

  module subroutine unittest_write_junit_xml(self, filename, iostat)
    class(unittest_t), intent(in)  :: self
    character(len=*), intent(in)   :: filename
    integer, intent(out), optional :: iostat
    integer                        :: u, ios, i, j
    type(string_t)                 :: reason, loc, body, suite_s, case_s

    open(newunit=u, file=filename, status='replace', action='write', iostat=ios)
    if (ios /= 0) then
      if (present(iostat)) iostat = ios
      return
    end if

    write(u, '(a)', iostat=ios) '<?xml version="1.0" encoding="UTF-8"?>'
    suite_s = '<testsuite name="' // xml_escape(self%name) //           &
              '" tests="' // string_t(self%n_cases) //                  &
              '" failures="' // string_t(self%n_cases_failed) //        &
              '" skipped="' // string_t(self%n_cases_skipped) //        &
              '" time="' // format_decimal(self%total_elapsed_ms / 1000.0_r8, 'f0.6') // '">'
    write(u, '(dt)', iostat=ios) suite_s

    do i = 1, self%n_cases
      case_s = '  <testcase classname="' // xml_escape(self%name) //     &
               '" name="' // xml_escape(self%cases(i)%name) //           &
               '" time="' // format_decimal(self%cases(i)%elapsed_ms / 1000.0_r8, 'f0.6') // '"'

      if (self%cases(i)%status == CASE_PASSED) then
        write(u, '(dt)', iostat=ios) case_s // '/>'
      else if (self%cases(i)%status == CASE_SKIPPED) then
        write(u, '(dt)', iostat=ios) case_s // '>'
        write(u, '(dt)', iostat=ios) '    <skipped message="' // xml_escape(self%cases(i)%skip_reason) // '"/>'
        write(u, '(a)', iostat=ios) '  </testcase>'
      else
        write(u, '(dt)', iostat=ios) case_s // '>'
        do j = 1, self%cases(i)%n_assertions
          if (.not. self%cases(i)%assertions(j)%passed) then
            reason = format_failure_reason(self%cases(i)%assertions(j))
            body = reason
            if (self%cases(i)%assertions(j)%message%len() > 0 .and. &
                self%cases(i)%assertions(j)%op_str /= 'fail') then
              body = body // ' | ' // self%cases(i)%assertions(j)%message
            end if
            if (self%cases(i)%assertions(j)%file_name%len() > 0) then
              loc = self%cases(i)%assertions(j)%file_name
              if (self%cases(i)%assertions(j)%line_number > 0) then
                loc = loc // ':' // string_t(self%cases(i)%assertions(j)%line_number)
              end if
              body = body // ' (' // loc // ')'
            end if
            write(u, '(dt)', iostat=ios) '    <failure message="' // xml_escape(reason) // '">' // &
                                         xml_escape(body) // '</failure>'
          end if
        end do
        write(u, '(a)', iostat=ios) '  </testcase>'
      end if
    end do

    write(u, '(a)', iostat=ios) '</testsuite>'
    close(u)

    if (present(iostat)) iostat = ios
  end subroutine unittest_write_junit_xml

end submodule unittest_report
