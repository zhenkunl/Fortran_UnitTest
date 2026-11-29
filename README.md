# Fortran_UnitTest

A modern, general-purpose Fortran 2008 unit testing framework (`v2.0`).

## Features

- **Dual test-authoring modes**:
  - **Callback registration mode**: Register test subroutines via `add_case`, configure `set_up` / `tear_down` fixtures, and execute with `run()`.
  - **Imperative block mode**: Lightweight `start_case` ... `end_case` + `summary()` workflow with automatic state-machine safety.
- **Natural `(actual, expected)` assertion order** across the entire API.
- **Comprehensive assertion library**:
  - Boolean & flow control: `assert_true`, `assert_false`, `fail`, `skip`
  - Discrete exact equality/inequality (`int8/16/32/64`, `logical`, `character`, `string_t`)
  - IEEE-safe floating-point & complex approximate matching (`assert_near` for `real32/64/128` & `complex32/64/128` with symmetric tolerance $|a-b| \le \text{atol} + \text{rtol} \cdot \max(|a|, |b|)$ and precision-adaptive defaults; `assert_is_nan`, `assert_is_finite`)
  - Relational assertions (`assert_greater`, `assert_greater_equal`, `assert_less`, `assert_less_equal`)
  - 1D / 2D / 3D array `assert_equal` and `assert_near` with shape mismatch, first mismatched coordinate `(i, j, k)`, mismatch count, and maximum error diagnostics
  - String assertions (`assert_contains`, `assert_starts_with`, `assert_ends_with`, `assert_empty`)
- **Optional preprocessor macros (`unittest_macros.inc`)**: Non-fatal `EXPECT_*` and early-return `ASSERT_*` macros that automatically inject `__FILE__` and `__LINE__`.
- **CI-ready reporting & CLI**:
  - ANSI colored terminal reports (respects `NO_COLOR`), `quiet` / `normal` / `verbose` verbosity levels, per-case & suite timing (ms), custom output `unit`
  - Standard **JUnit XML** report export (`--junit=<file.xml>` or `write_junit_xml`)
  - Built-in CLI argument parser (`--filter`, `--verbose`, `--quiet`, `--color`/`--no-color`, `--junit`, `--help`)
  - Non-zero exit code (`error stop 1`) on failure by default for seamless CTest / GitHub Actions integration

## Building & Testing

Requires CMake >= 3.12 and a Fortran 2008 compiler (`gfortran`, `ifx`, `ifort`, `nvfortran`, or `flang`).

```bash
git clone --recursive https://github.com/zhenkunl/Fortran_UnitTest
cd Fortran_UnitTest

# Build (Debug with full runtime checks) & run CTest
cmake -B build -DCMAKE_BUILD_TYPE=Debug -DBUILD_TESTING=ON
cmake --build build -j
ctest --test-dir build --output-on-failure

# Install
cmake --install build --prefix /usr/local
```

> CMake automatically checks `find_package(fortran_string 2.0)` first and falls back to the bundled `lib/Fortran_String` submodule when not installed externally.

### Using in Your CMake Project

```cmake
find_package(fortran_unittest REQUIRED)
target_link_libraries(my_tests PRIVATE fortran_unittest::fortran_unittest)
```

## Quick Start

### 1. Callback Mode with Fixtures & CLI

```fortran
program test_math
  use iso_fortran_env, only: r8 => real64
  use unittest, only: unittest_t
  implicit none

  type(unittest_t) :: suite

  call suite%init('MathSuite', parse_cli=.true.)
  call suite%set_up(before_each)
  call suite%tear_down(after_each)

  call suite%add_case('scalar_ops', test_scalar)
  call suite%add_case('matrix_ops', test_matrix)

  call suite%run() ! Exits non-zero if any case fails

contains

  subroutine before_each(t)
    class(unittest_t), intent(inout) :: t
    ! Prepare fixture state
  end subroutine before_each

  subroutine after_each(t)
    class(unittest_t), intent(inout) :: t
    ! Release resources
  end subroutine after_each

  subroutine test_scalar(t)
    class(unittest_t), intent(inout) :: t
    call t%assert_equal(1 + 2, 3, file=__FILE__, line=__LINE__)
    call t%assert_near(0.1_r8 + 0.2_r8, 0.3_r8, file=__FILE__, line=__LINE__)
  end subroutine test_scalar

  subroutine test_matrix(t)
    class(unittest_t), intent(inout) :: t
    real(r8) :: a(2, 2), b(2, 2)
    a = reshape([1.0_r8, 2.0_r8, 3.0_r8, 4.0_r8], [2, 2])
    b = a + 1.0e-13_r8
    call t%assert_near(a, b, rtol=1.0e-12_r8, file=__FILE__, line=__LINE__)
  end subroutine test_matrix
end program test_math
```

Run with CLI flags:
```bash
./test_math --filter=matrix --verbose --junit=results.xml
```

### 2. Imperative Block Mode with Optional Macros

```fortran
#include "unittest_macros.inc"
program quick_test
  use iso_fortran_env, only: r8 => real64
  use unittest, only: unittest_t
  implicit none

  type(unittest_t) :: t

  call t%init('QuickSuite')
  call t%start_case('basics')
  EXPECT_EQ(t, 2 + 2, 4)
  EXPECT_NEAR(t, 0.1_r8 + 0.2_r8, 0.3_r8)
  EXPECT_CONTAINS(t, 'Fortran_UnitTest', 'UnitTest')
  call t%end_case()
  call t%summary()
end program quick_test
```

## CLI Options (`parse_cli=.true.` or `call suite%parse_args()`)

| Flag | Description |
| :--- | :--- |
| `-f, --filter=<pat>` | Only run registered cases whose name contains `<pat>` |
| `-v, --verbose` | Print every individual assertion result |
| `-q, --quiet` | Only print failures and final suite summary |
| `--color` / `--no-color` | Force enable or disable ANSI colors (default respects `NO_COLOR`) |
| `--junit=<file>` | Write JUnit XML report to `<file>` |
| `-h, --help` | Print usage help and exit with code 0 |

## API Reference

| Category | Procedures |
| :--- | :--- |
| **Lifecycle** | `init([name], [unit], [verbosity], [color], [filter], [junit_file], [parse_cli])`, `parse_args()`, `set_up(proc)`, `tear_down(proc)`, `add_case(name, proc)`, `run([stop_on_fail])`, `start_case([name])`, `end_case()`, `summary([stop_on_fail])`, `write_junit_xml(file, [iostat])` |
| **Control & Queries** | `fail([message], [file], [line])`, `skip([reason])`, `passed()`, `case_failed()`, `is_skipped()`, `total_cases()`, `passed_cases()`, `failed_cases()`, `skipped_cases()`, `total_assertions()`, `passed_assertions()`, `failed_assertions()`, `exit_code()` |
| **Boolean** | `assert_true(cond)`, `assert_false(cond)` |
| **Exact (Scalar & 1D-3D)** | `assert_equal(actual, expected)`, `assert_not_equal(actual, expected)` |
| **Approximate (Scalar & 1D-3D)** | `assert_near(actual, expected, [atol], [rtol])`, `assert_is_nan(x)`, `assert_is_finite(x)` |
| **Relational** | `assert_greater`, `assert_greater_equal`, `assert_less`, `assert_less_equal` |
| **String** | `assert_contains`, `assert_starts_with`, `assert_ends_with`, `assert_empty` |
| **Macros (`unittest_macros.inc`)** | `EXPECT_*` (non-fatal) & `ASSERT_*` (early `return`): `TRUE`, `FALSE`, `EQ`, `NE`, `NEAR`, `NEAR_TOL`, `NAN`, `FINITE`, `GT`, `GE`, `LT`, `LE`, `CONTAINS`, `STARTS_WITH`, `ENDS_WITH`, `EMPTY` |
