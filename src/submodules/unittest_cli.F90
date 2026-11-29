!> Submodule implementing built-in CLI argument parsing for test executables.
!>
!> Supported flags:
!>   --filter=<pattern>, --filter <pattern>, -f <pattern>
!>   --verbose, -v
!>   --quiet, -q
!>   --no-color, --color
!>   --junit=<file.xml>, --junit <file.xml>
!>   --help, -h
submodule (unittest_types) unittest_cli
  use string, only: string_t_ifx_ => string_t
  implicit none

contains

  function get_arg_str(idx) result(s)
    integer, intent(in)           :: idx
    type(string_t)                :: s
    character(len=:), allocatable :: buf
    integer                       :: arg_len, stat

    call get_command_argument(idx, length=arg_len, status=stat)
    if (stat /= 0 .or. arg_len <= 0) then
      s = ''
      return
    end if
    allocate(character(len=arg_len) :: buf)
    call get_command_argument(idx, value=buf, status=stat)
    if (stat == 0) then
      s = buf
    else
      s = ''
    end if
  end function get_arg_str

  subroutine print_help(self)
    class(unittest_t), intent(in) :: self
    type(string_t)                :: prog

    prog = get_arg_str(0)
    if (prog%is_empty()) prog = 'test_executable'

    write(self%out_unit, '(dt)') 'Usage: ' // prog // ' [OPTIONS]'
    write(self%out_unit, '(a)')  ''
    write(self%out_unit, '(a)')  'Options:'
    write(self%out_unit, '(a)')  '  -f, --filter=<pat>   Only run cases whose name contains <pat>'
    write(self%out_unit, '(a)')  '  -v, --verbose        Print every assertion outcome'
    write(self%out_unit, '(a)')  '  -q, --quiet          Only print failures and suite summary'
    write(self%out_unit, '(a)')  '      --color          Force ANSI colored output'
    write(self%out_unit, '(a)')  '      --no-color       Disable ANSI colored output'
    write(self%out_unit, '(a)')  '      --junit=<file>   Export JUnit XML report to <file>'
    write(self%out_unit, '(a)')  '  -h, --help           Show this help message and exit'
  end subroutine print_help

  module subroutine unittest_parse_args(self)
    class(unittest_t), intent(inout) :: self
    integer                          :: argc, i
    type(string_t)                   :: arg

    argc = command_argument_count()
    i = 1
    do while (i <= argc)
      arg = get_arg_str(i)

      if (arg == '-v' .or. arg == '--verbose') then
        self%verbosity = VERBOSITY_VERBOSE
      else if (arg == '-q' .or. arg == '--quiet') then
        self%verbosity = VERBOSITY_QUIET
      else if (arg == '--no-color') then
        self%use_color = .false.
      else if (arg == '--color') then
        self%use_color = .true.
      else if (arg%starts_with('--filter=')) then
        self%filter_pattern = arg%slice(10)
      else if (arg == '--filter' .or. arg == '-f') then
        if (i + 1 <= argc) then
          i = i + 1
          self%filter_pattern = get_arg_str(i)
        end if
      else if (arg%starts_with('--junit=')) then
        self%junit_file = arg%slice(9)
      else if (arg == '--junit') then
        if (i + 1 <= argc) then
          i = i + 1
          self%junit_file = get_arg_str(i)
        end if
      else if (arg == '-h' .or. arg == '--help') then
        call print_help(self)
        stop 0
      end if

      i = i + 1
    end do
  end subroutine unittest_parse_args

end submodule unittest_cli
