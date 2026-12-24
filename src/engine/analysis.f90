!> Everything that is read off a model state: pressure centres, fronts, spectra, budgets,
!> city reports, wind-aware flight paths and ensemble forecasts. Nothing here is made up:
!> each number is computed from the prognostic fields.
module analysis
  use kinds
  use spectral
  use planet
  use contours
  implicit none
  private

  integer, parameter, public :: MAX_CENTRES = 14, MAX_MEMBERS = 8, PLUME_LEN = 29

  type, public :: centre
    logical :: high = .false.
    real(dp) :: lat = 0, lon = 0, z = 0      !< degrees, metres
  end type centre

  type, public :: report
    real(dp) :: height, air, surface, dew, humidity, wind, from_deg, rain, cloud, ash, ice, elevation, land
  end type report

  type, public :: station
    character(4) :: icao
    character(18) :: name(N_LANGS)
    real(dp) :: lat, lon
  end type station

  type(station), parameter, public :: STATIONS(24) = [ &
    station('LROP', [character(18) :: 'Bucharest', 'București'], 44.57_dp, 26.10_dp), &
    station('EGLL', [character(18) :: 'London', 'Londra'], 51.47_dp, -0.46_dp), &
    station('KJFK', [character(18) :: 'New York', 'New York'], 40.64_dp, -73.78_dp), &
    station('KLAX', [character(18) :: 'Los Angeles', 'Los Angeles'], 33.94_dp, -118.41_dp), &
    station('RJTT', [character(18) :: 'Tokyo', 'Tokio'], 35.55_dp, 139.78_dp), &
    station('YSSY', [character(18) :: 'Sydney', 'Sydney'], -33.95_dp, 151.18_dp), &
    station('SBGR', [character(18) :: 'Sao Paulo', 'Sao Paulo'], -23.43_dp, -46.47_dp), &
    station('FACT', [character(18) :: 'Cape Town', 'Cape Town'], -33.97_dp, 18.60_dp), &
    station('WSSS', [character(18) :: 'Singapore', 'Singapore'], 1.36_dp, 103.99_dp), &
    station('OMDB', [character(18) :: 'Dubai', 'Dubai'], 25.25_dp, 55.36_dp), &
    station('VIDP', [character(18) :: 'Delhi', 'Delhi'], 28.57_dp, 77.10_dp), &
    station('ZBAA', [character(18) :: 'Beijing', 'Beijing'], 40.08_dp, 116.58_dp), &
    station('UUEE', [character(18) :: 'Moscow', 'Moscova'], 55.97_dp, 37.41_dp), &
    station('BIKF', [character(18) :: 'Reykjavik', 'Reykjavik'], 63.99_dp, -22.62_dp), &
    station('PANC', [character(18) :: 'Anchorage', 'Anchorage'], 61.17_dp, -150.00_dp), &
    station('SCEL', [character(18) :: 'Santiago', 'Santiago'], -33.39_dp, -70.79_dp), &
    station('HKJK', [character(18) :: 'Nairobi', 'Nairobi'], -1.32_dp, 36.93_dp), &
    station('LFPG', [character(18) :: 'Paris', 'Paris'], 49.01_dp, 2.55_dp), &
    station('PHNL', [character(18) :: 'Honolulu', 'Honolulu'], 21.32_dp, -157.92_dp), &
    station('NZAA', [character(18) :: 'Auckland', 'Auckland'], -37.01_dp, 174.79_dp), &
    station('KORD', [character(18) :: 'Chicago', 'Chicago'], 41.98_dp, -87.90_dp), &
    station('MMMX', [character(18) :: 'Mexico City', 'Ciudad de México'], 19.44_dp, -99.07_dp), &
    station('UOOO', [character(18) :: 'Norilsk', 'Norilsk'], 69.31_dp, 87.33_dp), &
    station('NZSP', [character(18) :: 'South Pole', 'Polul Sud'], -89.99_dp, 0.00_dp) ]

  integer, parameter, public :: FL_STAGES = 28, FL_SIDE = 14
  type, public :: flight
    integer :: n = FL_STAGES + 1
    real(dp), dimension(FL_STAGES + 1) :: glat, glon, blat, blon      !< great circle, best route
    real(dp) :: distance_km = 0, best_km = 0, direct_h = 0, best_h = 0, still_h = 0
  end type flight

  type, public :: forecast_set
    integer :: members = 0, days = 0, nplume = 0
    real(dp), dimension(NLON, NLAT) :: mean_z = 0, spread_z = 0, control_z = 0, u = 0, v = 0
    real(dp) :: growth(PLUME_LEN) = 0                          !< global rms spread of height, metres
    real(dp) :: plume(4, PLUME_LEN, MAX_MEMBERS) = 0           !< air, height, wind, rain at the pin
    type(line_set) :: strands(MAX_MEMBERS)
    real(dp) :: strand_level = 0
  end type forecast_set

  public :: find_centres, find_fronts, point_report, kinetic_spectrum, zonal_means, energy_budget
  public :: plan_flight, ensemble_member, ensemble_finish, model_name

contains

  !> Name of a tracked storm: people who built numerical weather prediction and Fortran.
  pure function model_name(k) result(s)
    integer, intent(in) :: k
    character(11) :: s
    character(11), parameter :: NAMES(40) = [character(11) :: 'Backus', 'Hopper', 'Charney', 'Bartik', 'Richardson', &
      'Lovelace', 'Rossby', 'Holberton', 'Phillips', 'Sammet', 'Smagorinsky', 'Johnson', 'Bjerknes', 'Allen', &
      'Platzman', 'Haibt', 'Fjortoft', 'Mitchell', 'Neumann', 'Meltzer', 'Haurwitz', 'Snyder', 'Arakawa', 'Spence', &
      'Lorenz', 'Noether', 'Ekman', 'Wilkes', 'Eady', 'Kelley', 'Kasahara', 'Vaughan', 'Robert', 'Wescoff', &
      'Sutcliffe', 'Ziller', 'Eliassen', 'Best', 'Orszag', 'Sayre']
    s = ''
    if (k >= 1 .and. k <= 40) s = NAMES(k)
  end function model_name

  !> Highs and lows of the height field, strongest first.
  subroutine find_centres(w, c, n)
    type(world), intent(in) :: w
    type(centre), intent(out) :: c(MAX_CENTRES)
    integer, intent(out) :: n
    type(centre) :: found(200), t
    real(dp) :: weight(200), zm(NLAT), ring, x
    integer :: i, j, a, b, ii, m, k, half, cnt
    logical :: hi, lo

    m = 0
    do j = 1, NLAT
      zm(j) = sum(w%z(:, j)) / NLON
    end do
    do j = 4, NLAT - 3
      half = max(3, min(12, nint(3.0_dp / coslat(j))))
      do i = 1, NLON
        hi = .true.; lo = .true.; ring = 0.0_dp; cnt = 0
        search: do b = -3, 3
          do a = -half, half
            if (a == 0 .and. b == 0) cycle
            ii = modulo(i + a - 1, NLON) + 1
            if (w%z(ii, j + b) >= w%z(i, j)) hi = .false.
            if (w%z(ii, j + b) <= w%z(i, j)) lo = .false.
            if (.not. (hi .or. lo)) exit search
            if (abs(b) == 3 .or. abs(a) == half) then
              ring = ring + w%z(ii, j + b); cnt = cnt + 1
            end if
          end do
        end do search
        if (.not. (hi .or. lo) .or. m == 200) cycle
        x = abs(ring / max(1, cnt) - w%z(i, j))
        if (x < 25.0_dp) cycle
        m = m + 1
        weight(m) = x
        found(m) = centre(high=hi, lat=lat(j) / DEG, lon=lon(i) / DEG, z=w%z(i, j))
      end do
    end do
    n = min(m, MAX_CENTRES)
    do k = 1, n
      a = k - 1 + maxloc(weight(k:m), 1)
      t = found(k); found(k) = found(a); found(a) = t
      x = weight(k); weight(k) = weight(a); weight(a) = x
      c(k) = found(k)
    end do
  end subroutine find_centres

  !> Fronts from the thermal front parameter of Renard and Clarke (1965): the line where
  !> the temperature gradient is strongest. The wind across it tells cold from warm.
  subroutine find_fronts(w, lines, speed)
    type(world), intent(in) :: w
    type(line_set), intent(inout) :: lines
    real(dp), intent(out) :: speed(MAX_LINES)      !< mean flow towards the warm side (m/s)
    real(dp), dimension(NLON, NLAT) :: t, gx, gy, gm, dx, dy, tfp
    complex(dp) :: c(NSPEC)
    logical :: mask(NLON, NLAT)
    real(dp) :: a, la, lo, crit
    integer :: k, p, n

    lines%nlines = 0; lines%npts = 0
    speed = 0.0_dp
    if (.not. w%b%thermo) return
    a = w%b%radius
    call analyse(w%ta, c)
    do k = 1, NSPEC
      c(k) = c(k) * exp(-(real(nn(k), dp) / 30.0_dp)**4)
    end do
    call synth(c, t)
    call gradient(t, a, gx, gy)
    gm = sqrt(gx * gx + gy * gy)
    call gradient(gm, a, dx, dy)
    tfp = -(dx * gx + dy * gy) / max(1.0e-9_dp, gm)
    call gradient(tfp, a, dx, dy)
    crit = 9.0e-6_dp * 6.37e6_dp / a
    ! Keep the crest of |grad T|, not its troughs, and skip the tropics and the poles.
    mask = gm > crit .and. (dx * gx + dy * gy) > 0.0_dp
    do k = 1, NLAT
      if (abs(lat(k)) < 20.0_dp * DEG .or. abs(lat(k)) > 74.0_dp * DEG) mask(:, k) = .false.
    end do
    call trace(tfp, 0.0_dp, lines, mask, 5)
    do k = 1, lines%nlines
      n = 0
      do p = lines%first(k), lines%first(k + 1) - 1
        la = lines%la(p) * DEG; lo = lines%lo(p) * DEG
        speed(k) = speed(k) + (sample(w%u, la, lo) * sample(gx, la, lo) + sample(w%v, la, lo) * sample(gy, la, lo)) &
                   / max(1.0e-9_dp, sample(gm, la, lo))
        n = n + 1
      end do
      speed(k) = speed(k) / max(1, n)
    end do
  end subroutine find_fronts

  subroutine gradient(f, a, gx, gy)
    real(dp), intent(in) :: f(NLON, NLAT), a
    real(dp), intent(out) :: gx(NLON, NLAT), gy(NLON, NLAT)
    integer :: i, j, jn, js
    do j = 1, NLAT
      jn = max(1, j - 1); js = min(NLAT, j + 1)
      do i = 1, NLON
        gx(i, j) = (f(modulo(i, NLON) + 1, j) - f(modulo(i - 2, NLON) + 1, j)) * NLON / (4.0_dp * PI * a * coslat(j))
        gy(i, j) = (f(i, jn) - f(i, js)) / (a * (lat(jn) - lat(js)))
      end do
    end do
  end subroutine gradient

  pure type(report) function point_report(w, la_deg, lo_deg) result(r)
    type(world), intent(in) :: w
    real(dp), intent(in) :: la_deg, lo_deg
    real(dp) :: la, lo, q, u, v, e, g
    la = la_deg * DEG; lo = lo_deg * DEG
    u = sample(w%u, la, lo); v = sample(w%v, la, lo)
    r%height = w%b%depth + sample(w%z, la, lo)
    r%elevation = sample(w%oro, la, lo)
    r%land = sample(w%land, la, lo)
    r%air = sample(w%ta, la, lo); r%surface = sample(w%ts, la, lo)
    if (w%b%thermo) then
      r%air = r%air - w%b%lapse * max(0.0_dp, r%elevation)
      r%surface = r%surface - w%b%lapse * max(0.0_dp, r%elevation)
    end if
    q = max(1.0e-3_dp, sample(w%q, la, lo))
    r%humidity = min(100.0_dp, 100.0_dp * q / qsat(r%air))
    ! Invert the saturation formula for the dew point.
    e = max(1.0e-3_dp, r%humidity * 0.01_dp * qsat(r%air)) / 3.8_dp
    g = log(e)
    r%dew = min(r%air, 237.3_dp * g / (17.27_dp - g))
    r%wind = hypot(u, v)
    r%from_deg = modulo(atan2(-u, -v) / DEG, 360.0_dp)
    r%rain = max(0.0_dp, sample(w%rain, la, lo)); r%cloud = sample(w%cloud, la, lo)
    r%ash = sample(w%ash, la, lo); r%ice = sample(w%ice, la, lo)
  end function point_report

  !> Kinetic energy per unit mass by total wavenumber, split into rotational and
  !> divergent parts, straight from the spectral coefficients (m2/s2).
  subroutine kinetic_spectrum(w, rot, div)
    type(world), intent(in) :: w
    real(dp), intent(out) :: rot(MT), div(MT)
    integer :: k, n
    real(dp) :: f
    rot = 0.0_dp; div = 0.0_dp
    do k = 1, NSPEC
      n = nn(k)
      if (n == 0) cycle
      f = 0.5_dp * w%b%radius**2 / real(n * (n + 1), dp) * merge(1.0_dp, 2.0_dp, mm(k) == 0)
      rot(n) = rot(n) + f * abs(w%dyn%vor(k, 2))**2
      div(n) = div(n) + f * abs(w%dyn%div(k, 2))**2
    end do
  end subroutine kinetic_spectrum

  subroutine zonal_means(w, u, t, r)
    type(world), intent(in) :: w
    real(dp), intent(out), dimension(NLAT) :: u, t, r
    integer :: j
    do j = 1, NLAT
      u(j) = sum(w%u(:, j)) / NLON
      t(j) = sum(w%ta(:, j)) / NLON
      r(j) = 24.0_dp * sum(w%rain(:, j)) / NLON
    end do
  end subroutine zonal_means

  !> Global means of the radiation terms used by the model (W/m2).
  subroutine energy_budget(w, incoming, reflected, outgoing)
    type(world), intent(in) :: w
    real(dp), intent(out) :: incoming, reflected, outgoing
    call planet_radiation(w, incoming, reflected, outgoing)
  end subroutine energy_budget

  ! ---------------------------------------------------------------- flights

  !> Fastest route through the current wind at a true airspeed of 250 m/s, by dynamic
  !> programming over a corridor of parallel tracks around the great circle.
  subroutine plan_flight(w, la1, lo1, la2, lo2, f)
    type(world), intent(in) :: w
    real(dp), intent(in) :: la1, lo1, la2, lo2       !< degrees
    type(flight), intent(out) :: f
    integer, parameter :: S = FL_STAGES, M = FL_SIDE
    real(dp) :: p(3, -M:M, 0:S), a(3), b(3), n(3), t(3), ang, x, width, cost(-M:M, 0:S), c, best
    integer :: from(-M:M, S), i, k, l, kk

    a = unit(la1, lo1); b = unit(la2, lo2)
    ang = atan2(norm2(cross(a, b)), dot_product(a, b))
    n = cross(a, b)
    if (norm2(n) < 1.0e-6_dp) n = cross(a, [0.0_dp, 0.0_dp, 1.0_dp])
    if (norm2(n) < 1.0e-6_dp) n = [1.0_dp, 0.0_dp, 0.0_dp]
    n = n / norm2(n)
    do i = 0, S
      x = ang * i / S
      t = a * cos(x) + cross(n, a) * sin(x)
      width = 0.55_dp * min(0.6_dp, ang) * sin(PI * i / S)
      do k = -M, M
        p(:, k, i) = t * cos(width * k / M) + n * sin(width * k / M)
      end do
    end do
    cost = huge(1.0_dp); cost(0, 0) = 0.0_dp
    do i = 1, S
      do k = -M, M
        if (i == S .and. k /= 0) cycle
        do l = max(-M, k - 5), min(M, k + 5)
          if (cost(l, i - 1) > 1.0e300_dp) cycle
          c = cost(l, i - 1) + leg(w, p(:, l, i - 1), p(:, k, i))
          if (c < cost(k, i)) then
            cost(k, i) = c; from(k, i) = l
          end if
        end do
      end do
    end do
    best = cost(0, S)
    kk = 0
    call geo(a, f%blat(1), f%blon(1)); call geo(a, f%glat(1), f%glon(1))
    do i = S, 1, -1
      call geo(p(:, kk, i), f%blat(i + 1), f%blon(i + 1))
      call geo(p(:, 0, i), f%glat(i + 1), f%glon(i + 1))
      kk = from(kk, i)
    end do
    x = 0.0_dp; f%best_km = 0.0_dp
    do i = 1, S
      x = x + leg(w, p(:, 0, i - 1), p(:, 0, i))
      f%best_km = f%best_km + distance_km(w, f%blat(i) * DEG, f%blon(i) * DEG, f%blat(i + 1) * DEG, f%blon(i + 1) * DEG)
    end do
    f%direct_h = x / 3600.0_dp
    f%best_h = best / 3600.0_dp
    f%distance_km = ang * w%b%radius * 1.0e-3_dp
    f%still_h = f%distance_km / 900.0_dp
  end subroutine plan_flight

  !> Seconds to fly a straight leg with the wind sampled at three points.
  real(dp) function leg(w, a, b) result(sec)
    type(world), intent(in) :: w
    real(dp), intent(in) :: a(3), b(3)
    real(dp), parameter :: TAS = 250.0_dp
    real(dp) :: r(3), d(3), e(3), nn3(3), la, lo, u, v, along, across, l, x
    integer :: k
    l = w%b%radius * acos(min(1.0_dp, dot_product(a, b)))
    sec = 0.0_dp
    if (l < 1.0_dp) return
    do k = 1, 3
      x = (2 * k - 1) / 6.0_dp
      r = a + (b - a) * x; r = r / norm2(r)
      la = asin(r(3)); lo = atan2(r(2), r(1))
      e = [-sin(lo), cos(lo), 0.0_dp]; nn3 = cross(r, e)
      d = (b - a) - r * dot_product(b - a, r); d = d / norm2(d)
      u = sample(w%u, la, lo); v = sample(w%v, la, lo)
      along = u * dot_product(d, e) + v * dot_product(d, nn3)
      across = u * u + v * v - along * along
      sec = sec + l / 3.0_dp / max(40.0_dp, along + sqrt(max(0.0_dp, TAS * TAS - max(0.0_dp, across))))
    end do
  end function leg

  pure function unit(la, lo) result(r)
    real(dp), intent(in) :: la, lo
    real(dp) :: r(3)
    r = [cos(la * DEG) * cos(lo * DEG), cos(la * DEG) * sin(lo * DEG), sin(la * DEG)]
  end function unit

  pure function cross(a, b) result(c)
    real(dp), intent(in) :: a(3), b(3)
    real(dp) :: c(3)
    c = [a(2) * b(3) - a(3) * b(2), a(3) * b(1) - a(1) * b(3), a(1) * b(2) - a(2) * b(1)]
  end function cross

  pure subroutine geo(r, la, lo)
    real(dp), intent(in) :: r(3)
    real(dp), intent(out) :: la, lo
    la = asin(min(1.0_dp, max(-1.0_dp, r(3) / norm2(r)))) / DEG
    lo = atan2(r(2), r(1)) / DEG
  end subroutine geo

  ! ---------------------------------------------------------------- ensembles

  !> Run one member: the control (k = 1) starts from the exact state, the others from
  !> slightly different winds, and each sees its own random storm seeding.
  subroutine ensemble_member(w0, k, days, plume, zs)
    type(world), intent(in) :: w0
    integer, intent(in) :: k, days
    real(dp), intent(out) :: plume(4, PLUME_LEN)
    real(sp), intent(out) :: zs(NLON, NLAT, PLUME_LEN)      !< height every 6 hours
    type(world), allocatable :: w
    integer :: n, j, per, i
    real(dp) :: g(NLON, NLAT), la, lo
    complex(dp) :: dv(NSPEC)

    allocate (w, source=w0)
    if (k > 1) then
      w%rng = ieor(w0%rng, ishft(int(k, i8), 33) + 7919_i8 * k)
      do n = 1, 4
        g(1, 1) = rng_uniform(w%rng)
      end do
      do j = 1, NLAT
        do i = 1, NLON
          g(i, j) = rng_uniform(w%rng) - 0.5_dp
        end do
      end do
      call analyse(g, dv)
      do i = 1, NSPEC
        dv(i) = dv(i) * merge(1.0_dp, 0.0_dp, nn(i) >= 4 .and. nn(i) <= 24)
      end do
      call synth(dv, g)
      dv = dv * (1.6e-6_dp * 6.37e6_dp / w%b%radius / sqrt(area_mean(g * g)))
      w%dyn%vor(:, 1) = w%dyn%vor(:, 1) + dv; w%dyn%vor(:, 2) = w%dyn%vor(:, 2) + dv
    end if
    la = w%pin_lat * DEG; lo = w%pin_lon * DEG
    per = max(1, nint(6.0_dp * 3600.0_dp / w%b%tick))
    do n = 1, days * 4 + 1
      if (n > 1) then
        do i = 1, per
          call planet_tick(w)
        end do
      end if
      zs(:, :, n) = real(w%z, sp)
      plume(:, n) = [sample(w%ta, la, lo) - w%b%lapse * max(0.0_dp, sample(w%oro, la, lo)), w%b%depth + sample(w%z, la, lo), &
                     hypot(sample(w%u, la, lo), sample(w%v, la, lo)), max(0.0_dp, sample(w%rain, la, lo))]
    end do
  end subroutine ensemble_member

  !> Combine members into mean, spread, spread growth and one contour per member.
  subroutine ensemble_finish(w0, zs, nmem, days, level, f)
    type(world), intent(in) :: w0
    integer, intent(in) :: nmem, days
    real(sp), intent(in) :: zs(NLON, NLAT, PLUME_LEN, nmem)
    real(dp), intent(in) :: level
    type(forecast_set), intent(inout) :: f
    real(dp), dimension(NLON, NLAT) :: m, s, z
    integer :: k, n, last
    last = days * 4 + 1
    f%members = nmem; f%days = days; f%nplume = last
    do n = 1, last
      m = 0.0_dp; s = 0.0_dp
      do k = 1, nmem
        m = m + real(zs(:, :, n, k), dp) / nmem
      end do
      do k = 1, nmem
        s = s + (real(zs(:, :, n, k), dp) - m)**2 / max(1, nmem - 1)
      end do
      f%growth(n) = sqrt(area_mean(s))
    end do
    f%mean_z = m; f%spread_z = sqrt(s); f%control_z = real(zs(:, :, last, 1), dp)
    f%strand_level = level
    do k = 1, nmem
      z = w0%b%depth + real(zs(:, :, last, k), dp)
      f%strands(k)%nlines = 0; f%strands(k)%npts = 0
      call trace(z, level, f%strands(k), min_pts=8)
    end do
  end subroutine ensemble_finish

end module analysis
