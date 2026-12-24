!> Every mission must be lost by doing nothing and winnable with a known solution.
program test_missions
  use kinds
  use planet
  use scenarios
  use missions
  implicit none
  type :: move
    integer :: mission, hour
    character(8) :: tool
    real(dp) :: lat, lon, radius
  end type move
  type(move), parameter :: PLAY(*) = [ &
    move(1, 0, 'raise', 24.7_dp, -2.9_dp, 806.0_dp), move(1, 67, 'raise', 23.1_dp, 24.8_dp, 1445.0_dp), &
    move(2, 1, 'high', 58.9_dp, -36.3_dp, 1768.0_dp), move(2, 1, 'low', 40.1_dp, -37.0_dp, 1616.0_dp), &
    move(2, 4, 'low', 39.1_dp, -48.0_dp, 1867.0_dp), &
    move(3, 0, 'high', 43.6_dp, -3.2_dp, 1129.0_dp), move(3, 77, 'high', 50.4_dp, -0.8_dp, 1605.0_dp), &
    move(4, 6, 'low', 29.5_dp, 143.4_dp, 1138.0_dp), &
    move(5, 34, 'heat', -28.1_dp, 81.2_dp, 3000.0_dp), move(5, 60, 'heat', 33.6_dp, 181.1_dp, 3000.0_dp), &
    move(5, 83, 'heat', 9.5_dp, 322.3_dp, 3000.0_dp), move(5, 125, 'heat', 14.3_dp, 257.2_dp, 3000.0_dp), &
    move(5, 131, 'volcano', 7.5_dp, 102.6_dp, 3000.0_dp), &
    move(6, 0, 'balloon', 51.2_dp, 101.5_dp, 0.0_dp), move(6, 69, 'jet', 67.0_dp, 170.9_dp, 2000.0_dp), &
    move(6, 96, 'jet', 73.5_dp, 235.9_dp, 2000.0_dp), &
    move(7, 0, 'low', 40.3_dp, 46.6_dp, 831.0_dp), move(7, 0, 'high', 51.4_dp, 26.3_dp, 1066.0_dp), &
    move(7, 29, 'high', 48.4_dp, 7.2_dp, 1469.0_dp), move(7, 32, 'low', 33.4_dp, 45.4_dp, 1259.0_dp)]
  type(attempt) :: a(2, N_MISSIONS)
  integer :: k, failures
  logical :: ok
  character(256) :: library

  call get_command_argument(1, library)
  call planet_init_module()
  call library_load(trim(library), ok); if (.not. ok) error stop 'no scenario library'
  call missions_load('data/missions.bin', ok); if (.not. ok) error stop 'no levels'
  !$omp parallel do schedule(dynamic) num_threads(4)
  do k = 0, 2 * N_MISSIONS - 1
    call run(1 + mod(k, N_MISSIONS), k < N_MISSIONS, a(merge(1, 2, k < N_MISSIONS), 1 + mod(k, N_MISSIONS)))
  end do
  failures = 0
  do k = 1, N_MISSIONS
    associate (m => MISSIONS_LIST(k))
      print '(a,t12,a,f8.2,a,f8.2,1x,a,a,i0,a,i0,a)', m%key, 'untouched', a(2, k)%value, '   played', a(1, k)%value, trim(m%unit), &
        ' in ', a(1, k)%moves, ' moves (par ', m%par, ')'
    end associate
    if (a(2, k)%state /= LOST) call failed('is won by doing nothing')
    if (a(1, k)%state /= WON) call failed('is not won by the known solution')
    if (a(1, k)%moves /= count(PLAY%mission == k) .or. a(1, k)%moves > MISSIONS_LIST(k)%moves) call failed('move count')
  end do
  if (failures > 0) error stop 'missions: failed'
  print '(a)', 'missions: all checks passed'

contains

  subroutine failed(what)
    character(*), intent(in) :: what
    failures = failures + 1
    print '(4a)', 'FAILED: ', trim(MISSIONS_LIST(k)%key), ' ', what
  end subroutine failed

  subroutine run(k, played, a)
    integer, intent(in) :: k
    logical, intent(in) :: played
    type(attempt), intent(out) :: a
    type(world), allocatable :: w
    integer :: p, id
    logical :: ok
    allocate (w)
    call mission_begin(k, w, a)
    do while (a%state == RUNNING)
      do p = 1, merge(size(PLAY), 0, played)
        if (PLAY(p)%mission /= k .or. PLAY(p)%hour /= w%ticks - a%start) cycle
        if (.not. mission_allows(a, w, PLAY(p)%tool, PLAY(p)%radius)) cycle
        if (PLAY(p)%tool == 'balloon') then
          id = planet_release_balloon(w, PLAY(p)%lat, PLAY(p)%lon)
        else
          ok = planet_brush(w, trim(PLAY(p)%tool), PLAY(p)%lat, PLAY(p)%lon, PLAY(p)%radius, 1.0_dp)
        end if
        a%moves = a%moves + 1
        call mission_judge(a, w, .false.)
        if (a%state /= RUNNING) return
      end do
      call planet_tick(w)
      call mission_judge(a, w, .true.)
    end do
  end subroutine run
end program test_missions
