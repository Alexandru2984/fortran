!> Behaviour of the full model: determinism, conservation, robustness against abuse,
!> physical sanity, and the analysis routines.
program test_planet
  use kinds
  use spectral
  use planet
  use scenarios
  use contours
  use analysis
  implicit none
  integer :: failures = 0
  logical :: ok
  character(256) :: path

  call get_command_argument(1, path)
  if (path == '') path = 'data/scenarios.bin'
  call planet_init_module()
  call library_load(trim(path), ok)
  call check('scenario library loads', ok, 0.0_dp)
  if (.not. ok) error stop 1
  !$omp parallel sections
  !$omp section
  call test_determinism()
  call test_cyclones_turn_the_right_way()
  !$omp section
  call test_climate()
  !$omp section
  call test_water()
  call test_warm_water()
  call test_energy()
  call test_abuse()
  !$omp section
  call test_flight()
  call test_contours()
  call test_co2()
  call test_ensemble()
  !$omp end parallel sections
  if (failures > 0) then
    print '(a,i0,a)', 'planet: ', failures, ' check(s) FAILED'
    error stop 1
  end if
  print '(a)', 'planet: all checks passed'

contains

  subroutine check(name, ok, val)
    character(*), intent(in) :: name
    logical, intent(in) :: ok
    real(dp), intent(in) :: val
    !$omp critical
    if (.not. ok) failures = failures + 1
    print '(2x,a,1x,a,t70,es11.3)', merge('ok  ', 'FAIL', ok), name, val
    !$omp end critical
  end subroutine check

  subroutine run(w, n)
    type(world), intent(inout) :: w
    integer, intent(in) :: n
    integer :: k
    do k = 1, n
      call planet_tick(w)
    end do
  end subroutine run

  subroutine test_determinism()
    type(world), allocatable :: a, b
    real(dp) :: d
    allocate (a, b)
    call scenario_start(a, 1, 77_i8); call scenario_start(b, 1, 77_i8)
    call run(a, 48); call run(b, 48)
    d = maxval(abs(a%z - b%z)) + maxval(abs(a%q - b%q))
    call check('same seed, same weather', d == 0.0_dp, d)
    call scenario_start(b, 1, 78_i8); call run(b, 48)
    d = maxval(abs(a%z - b%z))
    call check('another seed, other weather', d > 1.0_dp, d)
  end subroutine test_determinism

  !> A low must turn counter-clockwise in the north and clockwise in the south.
  subroutine test_cyclones_turn_the_right_way()
    type(world), allocatable :: w
    real(dp) :: e, z0
    logical :: ok
    allocate (w)
    call scenario_start(w, scenario_index('rossby'), 1_i8)
    call planet_blank(w, 15.0_dp, 15.0_dp); call planet_refresh(w)
    ok = planet_brush(w, 'low', 40.0_dp, 180.0_dp, 900.0_dp, 0.6_dp)
    e = sample(w%v, 40.0_dp * DEG, 192.0_dp * DEG); z0 = sample(w%z, 40.0_dp * DEG, 180.0_dp * DEG)
    call check('northern low: northward wind on its east side (m/s)', ok .and. e > 5.0_dp, e)
    call check('northern low: height falls in the centre (m)', z0 < -100.0_dp, z0)
    call planet_blank(w, 15.0_dp, 15.0_dp); call planet_refresh(w)
    ok = planet_brush(w, 'low', -40.0_dp, 180.0_dp, 900.0_dp, 0.6_dp)
    e = sample(w%v, -40.0_dp * DEG, 192.0_dp * DEG)
    call check('southern low: southward wind on its east side (m/s)', ok .and. e < -5.0_dp, e)
  end subroutine test_cyclones_turn_the_right_way

  !> Broad features that must hold on January Earth.
  subroutine test_climate()
    type(world), allocatable :: w, last
    real(dp), dimension(NLAT) :: u, t, r, us, ts
    real(dp) :: x, s_in, s_out, olr, siberia, seas
    integer :: k, seed
    us = 0.0_dp; ts = 0.0_dp; siberia = 0.0_dp; seas = 0.0_dp
    ! One planet for ten days is weather. Three planets for ten days are closer to climate.
    !$omp parallel do private(w, u, t, r, k) reduction(+: us, ts, siberia, seas)
    do seed = 5, 7
      allocate (w)
      call scenario_start(w, 1, int(seed, i8))
      do k = 1, 20
        call run(w, 12)
        call zonal_means(w, u, t, r)
        us = us + u / 60; ts = ts + t / 60
        siberia = siberia + sample(w%ts, 62.0_dp * DEG, 115.0_dp * DEG) / 60
        seas = seas + sample(w%ts, 58.0_dp * DEG, 330.0_dp * DEG) / 60
      end do
      if (seed == 5) call move_alloc(w, last)
      if (allocated(w)) deallocate (w)
    end do
    call move_alloc(last, w)
    ! The mean over three runs still scatters by about 1 m/s, and another compiler means other
    ! weather, so the limits sit several times that away from the usual 17 and 9 m/s.
    x = maxval(us(10:26))
    call check('northern westerly jet (m/s)', x > 12.0_dp .and. x < 60.0_dp, x)
    x = maxval(us(40:56))
    call check('southern westerly jet (m/s)', x > 5.0_dp .and. x < 60.0_dp, x)
    x = sum(us(31:34)) / 4
    call check('easterlies on the equator (m/s)', x < 0.0_dp, x)
    x = ts(32) - ts(3)
    call check('equator warmer than the winter pole (K)', x > 20.0_dp, x)
    x = area_mean(w%ta)
    call check('global mean temperature (C)', x > 5.0_dp .and. x < 20.0_dp, x)
    call check('Siberia colder than the North Atlantic in January (K)', seas - siberia > 3.0_dp, seas - siberia)
    x = 24.0_dp * area_mean(w%rain)
    call check('global rain (mm/day)', x > 1.0_dp .and. x < 5.0_dp, x)
    call planet_radiation(w, s_in, s_out, olr)
    x = s_out / s_in
    call check('planetary albedo', x > 0.22_dp .and. x < 0.40_dp, x)
    x = count(w%storms%alive)
    call check('storms on the map', x >= 3, x)
  end subroutine test_climate

  !> Transport and vertical motion move water but must not create it.
  subroutine test_water()
    type(world), allocatable :: w
    real(dp) :: q0, q1
    allocate (w)
    call scenario_start(w, scenario_index('aquaplanet'), 3_i8)
    q0 = area_mean(w%q)
    call run(w, 240)
    q1 = area_mean(w%q)
    call check('moisture stays bounded over 10 days (relative)', abs(q1 / q0 - 1) < 0.25_dp, q1 / q0 - 1)
  end subroutine test_water

  !> Every tool at full strength in awkward places, with every dial at its limit.
  !> Interpolation loses or creates heat; the model has to put it back. The planet may then
  !> only warm by what its radiation budget allows.
  subroutine test_energy()
    type(world), allocatable :: w
    real(dp) :: s_in, s_out, olr, gained, allowed, before
    integer :: k
    allocate (w)
    call scenario_start(w, scenario_index('aquaplanet'), 5_i8)
    before = content(w); allowed = 0.0_dp
    do k = 1, 20 * 24
      call planet_radiation(w, s_in, s_out, olr)
      allowed = allowed + (s_in - s_out - olr) * w%b%tick
      call planet_tick(w)
    end do
    gained = content(w) - before
    call check('heat gained over 20 days matches the radiation (W/m2)', abs(gained - allowed) / (20 * DAY) < 6.0_dp, &
               (gained - allowed) / (20 * DAY))
  end subroutine test_energy

  !> Heat held by air, sea and vapour (J/m2, up to a constant), with the capacities of the model.
  real(dp) function content(w)
    type(world), intent(in) :: w
    content = 1.0e7_dp * area_mean(w%ta) + area_mean((4.0e7_dp * (1.0_dp - w%ice) + 1.2e7_dp * w%ice) * w%ts) &
              + 2.5e3_dp * 3000.0_dp * area_mean(w%q)
  end function content

  !> Tropical cyclones live over warm water and die over land.
  subroutine test_warm_water()
    type(world), allocatable :: w
    real(dp) :: sea, sand
    logical :: ok
    allocate (w)
    call scenario_start(w, scenario_index('typhoon'), 77_i8)
    call run(w, 72)
    sea = spin(w, 25.0_dp, 131.0_dp)
    call scenario_start(w, scenario_index('typhoon'), 77_i8)
    ok = planet_brush(w, 'low', 20.0_dp, 15.0_dp, 600.0_dp, 0.85_dp)
    call run(w, 72)
    sand = spin(w, 20.0_dp, 15.0_dp)
    call check('Pacific cyclone still strong after 3 days (1e-5/s)', sea > 9.0_dp, sea)
    call check('the same over the Sahara has faded (1e-5/s)', ok .and. sand < 0.75_dp * sea, sand)
  end subroutine test_warm_water

  !> Strongest cyclonic vorticity within 1800 km.
  real(dp) function spin(w, la, lo)
    type(world), intent(in) :: w
    real(dp), intent(in) :: la, lo
    real(dp) :: z(NLON, NLAT)
    integer :: i, j
    call synth(w%dyn%vor(:, 2), z)
    spin = 0.0_dp
    do j = 1, NLAT
      do i = 1, NLON
        if (distance_km(w, la * DEG, lo * DEG, lat(j), lon(i)) < 1800.0_dp) spin = max(spin, 1.0e5_dp * z(i, j))
      end do
    end do
  end function spin

  subroutine test_abuse()
    type(world), allocatable :: w
    character(8), parameter :: TOOLS(12) = [character(8) :: 'low', 'high', 'jet', 'heat', 'cold', 'wet', 'dry', &
                                            'raise', 'sink', 'volcano', 'ice', 'nonsense']
    real(dp), parameter :: LATS(5) = [90.0_dp, -90.0_dp, 0.0_dp, 48.0_dp, -61.5_dp]
    integer :: s, k, m
    logical :: ok, healthy
    integer(i8) :: rng
    allocate (w)
    rng = 991_i8
    healthy = .true.
    do s = 1, N_SCENARIOS
      call scenario_start(w, s, 9_i8)
      w%d%rotation = merge(3.0_dp, -2.0_dp, mod(s, 2) == 0); w%d%sun = merge(2.0_dp, 0.0_dp, mod(s, 3) == 0)
      w%d%co2 = 10000.0_dp; w%d%storminess = 3.0_dp; w%d%decl = 90.0_dp
      do m = 1, 6
        do k = 1, 12
          ok = planet_brush(w, trim(TOOLS(k)), LATS(1 + int(5 * rng_uniform(rng))), 360 * rng_uniform(rng), &
                            3000 * rng_uniform(rng), 1.0_dp)
          if (ok .neqv. k < 12) healthy = .false.
        end do
        call run(w, 6)
      end do
      if (.not. (maxval(abs(w%u)) < 2000 .and. maxval(abs(w%z)) < 1.0e5_dp .and. maxval(abs(w%ta)) < 130 &
                 .and. minval(w%q) >= 0 .and. maxval(w%q) < 500 .and. minval(w%ice) >= 0 .and. maxval(w%ice) <= 1)) then
        healthy = .false.
        print *, 'unhealthy: ', w%b%key, maxval(abs(w%u)), maxval(abs(w%z)), maxval(abs(w%ta)), maxval(w%q)
      end if
    end do
    call check('all planets survive every tool at full strength', healthy, 0.0_dp)
  end subroutine test_abuse

  subroutine test_flight()
    type(world), allocatable :: w
    type(flight) :: f, g
    allocate (w)
    call scenario_start(w, 1, 5_i8)
    call plan_flight(w, 51.47_dp, -0.46_dp, 40.64_dp, -73.78_dp, f)
    call plan_flight(w, 40.64_dp, -73.78_dp, 51.47_dp, -0.46_dp, g)
    call check('London - New York great circle (km)', abs(f%distance_km - 5540) < 25, f%distance_km)
    call check('best route is never slower than the great circle (h)', f%best_h <= f%direct_h .and. g%best_h <= g%direct_h, &
               f%direct_h - f%best_h)
    call check('eastbound faster than westbound (h)', g%best_h < f%best_h, f%best_h - g%best_h)
    w%u = 0; w%v = 0
    call plan_flight(w, 51.47_dp, -0.46_dp, 40.64_dp, -73.78_dp, f)
    call check('without wind the great circle wins (h)', abs(f%best_h - f%still_h) < 0.02_dp, f%best_h - f%still_h)
  end subroutine test_flight

  subroutine test_contours()
    type(line_set), allocatable :: l
    real(dp) :: g(NLON, NLAT), err
    integer :: j, k
    allocate (l)
    do j = 1, NLAT
      g(:, j) = mu(j)
    end do
    call trace(g, sin(30.0_dp * DEG), l)
    err = 0.0_dp
    do k = 1, l%npts
      err = max(err, abs(real(l%la(k), dp) - 30.0_dp))
    end do
    call check('contour of sin(lat) = 1/2 is one closed line at 30 N (deg)', &
               l%nlines == 1 .and. l%npts == NLON .and. l%closed(1) .and. err < 0.1_dp, err)
  end subroutine test_contours

  !> The model must warm with more CO2 and lose ice.
  subroutine test_co2()
    type(world), allocatable :: a, b
    real(dp) :: d
    allocate (a, b)
    call scenario_start(a, scenario_index('snowball'), 5_i8); call scenario_start(b, scenario_index('snowball'), 5_i8)
    b%d%co2 = 5000.0_dp
    call run(a, 24 * 12); call run(b, 24 * 12)
    d = area_mean(b%ta) - area_mean(a%ta)
    call check('forty times the CO2 warms the snowball (K in 12 days)', d > 0.5_dp, d)
  end subroutine test_co2

  subroutine test_ensemble()
    type(world), allocatable :: w
    type(forecast_set), allocatable :: f
    real(sp), allocatable :: zs(:, :, :, :)
    real(dp) :: plume(4, PLUME_LEN)
    integer :: k
    allocate (w, f, zs(NLON, NLAT, PLUME_LEN, 3))
    call scenario_start(w, 1, 5_i8)
    do k = 1, 3
      call ensemble_member(w, k, 3, plume, zs(:, :, :, k))
    end do
    call ensemble_finish(w, zs, 3, 3, 5500.0_dp, f)
    call check('ensemble spread grows with lead time (m)', f%growth(13) > 3 * f%growth(1), f%growth(13))
    call run(w, 72)
    call check('the control member is the unperturbed run', maxval(abs(w%z - f%control_z)) < 1.0e-3_dp, &
               maxval(abs(w%z - f%control_z)))
  end subroutine test_ensemble
end program test_planet
