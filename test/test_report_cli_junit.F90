program test_report_cli_junit
  use unittest, only: unittest_t, VERBOSITY_NORMAL
  implicit none

  type(unittest_t)   :: suite, verifier, cli_suite
  integer            :: u, ios, argc
  character(len=512) :: line_buf
  character(len=1), parameter :: ESC = achar(27)
  logical            :: has_ansi, has_xml_header, has_suite_tag, has_fail_tag, has_skip_tag, has_escaped
  character(len=*), parameter :: JUNIT_PATH = 'test_junit_verify.xml'

  argc = command_argument_count()

  ! If invoked with CLI arguments (CTest test_cli_flags), exercise parse_cli=.true. directly
  if (argc > 0) then
    call cli_suite%init('CLISuite', parse_cli=.true.)
    call cli_suite%add_case('cli_pass_one', case_pass_one)
    call cli_suite%add_case('cli_fail_skipped_by_filter', case_fail_one)
    call cli_suite%run(stop_on_fail=.true.)
    stop 0
  end if

  call verifier%init('SelfVerify_ReportAndJUnit', color=.false.)

  !--- 1. ANSI colored output + JUnit XML generation & XML escaping ---
  open(newunit=u, status='scratch', form='formatted', action='readwrite')
  call suite%init('Suite<"A&B">', unit=u, verbosity=VERBOSITY_NORMAL, color=.true., junit_file=JUNIT_PATH)
  call suite%add_case('case_pass', case_pass_one)
  call suite%add_case('case_fail', case_fail_one)
  call suite%add_case('case_skip', case_skip_one)
  call suite%run(stop_on_fail=.false.)

  ! Check ANSI escape codes were emitted when color=.true.
  rewind(u)
  has_ansi = .false.
  do
    read(u, '(a)', iostat=ios) line_buf
    if (ios /= 0) exit
    if (index(line_buf, ESC // '[') > 0) has_ansi = .true.
  end do
  close(u)

  ! Read back generated JUnit XML and verify structure + entity escaping
  has_xml_header = .false.
  has_suite_tag  = .false.
  has_fail_tag   = .false.
  has_skip_tag   = .false.
  has_escaped    = .false.

  open(newunit=u, file=JUNIT_PATH, status='old', action='read', iostat=ios)
  call verifier%start_case('ansi_and_junit_xml')
  call verifier%assert_true(has_ansi, message='ANSI codes present when color=.true.', file=__FILE__, line=__LINE__)
  call verifier%assert_equal(ios, 0, message='JUnit XML file created', file=__FILE__, line=__LINE__)

  if (ios == 0) then
    do
      read(u, '(a)', iostat=ios) line_buf
      if (ios /= 0) exit
      if (index(line_buf, '<?xml version="1.0"') > 0) has_xml_header = .true.
      if (index(line_buf, '<testsuite ') > 0 .and. index(line_buf, 'tests="3"') > 0 .and. &
          index(line_buf, 'failures="1"') > 0 .and. index(line_buf, 'skipped="1"') > 0) has_suite_tag = .true.
      if (index(line_buf, '<failure ') > 0) has_fail_tag = .true.
      if (index(line_buf, '<skipped ') > 0) has_skip_tag = .true.
      if (index(line_buf, '&lt;&quot;A&amp;B&quot;&gt;') > 0) has_escaped = .true.
    end do
    close(u, status='delete')
  end if

  call verifier%assert_true(has_xml_header, message='XML declaration present', file=__FILE__, line=__LINE__)
  call verifier%assert_true(has_suite_tag, message='testsuite counts accurate', file=__FILE__, line=__LINE__)
  call verifier%assert_true(has_fail_tag, message='failure tag present', file=__FILE__, line=__LINE__)
  call verifier%assert_true(has_skip_tag, message='skipped tag present', file=__FILE__, line=__LINE__)
  call verifier%assert_true(has_escaped, message='XML special chars properly escaped', file=__FILE__, line=__LINE__)
  call verifier%end_case()

  call verifier%summary(stop_on_fail=.true.)

contains

  subroutine case_pass_one(t)
    class(unittest_t), intent(inout) :: t
    call t%assert_equal(2 + 2, 4, file=__FILE__, line=__LINE__)
  end subroutine case_pass_one

  subroutine case_fail_one(t)
    class(unittest_t), intent(inout) :: t
    call t%assert_equal('a<b', 'c&d', message='check <xml> & escaping', file=__FILE__, line=__LINE__)
  end subroutine case_fail_one

  subroutine case_skip_one(t)
    class(unittest_t), intent(inout) :: t
    call t%skip('skipped for junit test')
  end subroutine case_skip_one

end program test_report_cli_junit
