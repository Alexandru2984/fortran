!> Shared numeric kinds and physical constants.
module kinds
  use, intrinsic :: iso_fortran_env, only: real64, real32, int8, int16, int32, int64
  implicit none
  public

  integer, parameter :: dp = real64
  integer, parameter :: sp = real32
  integer, parameter :: i8 = int64

  real(dp), parameter :: PI = 3.14159265358979323846_dp
  real(dp), parameter :: DEG = PI / 180.0_dp
  real(dp), parameter :: DAY = 86400.0_dp
end module kinds
