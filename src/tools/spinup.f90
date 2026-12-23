!> Spins every scenario up from rest and writes the library the server starts from.
program spinup
  use kinds
  use planet
  use scenarios
  implicit none
  type(world), allocatable :: w(:)
  character(256) :: path
  integer :: k
  call get_command_argument(1, path)
  if (path == '') path = 'data/scenarios.bin'
  call planet_init_module()
  allocate (w(N_SCENARIOS))
  !$omp parallel do schedule(dynamic, 1)
  do k = 1, N_SCENARIOS
    call scenario_spinup(w(k), k)
  end do
  call library_save(trim(path), w)
  do k = 1, N_SCENARIOS
    print '(2x,a24,a,f6.1,a,f6.1,a,f6.1,a,f6.1)', w(k)%b%key, ' wind max', maxval(hypot(w(k)%u, w(k)%v)), &
      '  air', minval(w(k)%ta), ' ..', maxval(w(k)%ta), '  height ', maxval(w(k)%z) - minval(w(k)%z)
  end do
end program spinup
