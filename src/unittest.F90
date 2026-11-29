!> Public entry-point module for the Fortran_UnitTest framework (v2.0).
!>
!> Usage:
!>   `use unittest, only: unittest_t, VERBOSITY_QUIET, VERBOSITY_NORMAL, VERBOSITY_VERBOSE`
module unittest
  use unittest_types, only: unittest_t, test_proc_i, &
                            VERBOSITY_QUIET, VERBOSITY_NORMAL, VERBOSITY_VERBOSE
  implicit none
  private

  public :: unittest_t
  public :: test_proc_i
  public :: VERBOSITY_QUIET
  public :: VERBOSITY_NORMAL
  public :: VERBOSITY_VERBOSE
end module unittest