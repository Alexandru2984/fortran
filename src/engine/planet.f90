!> A planet: the dry core plus surface temperature, air temperature, moisture, rain,
!> ice and ash, coupled through a compact energy and water budget.
!>
!> Units: temperature in Celsius, humidity in g/kg, rain in mm/h, ash as optical depth,
!> heights in metres. One "tick" is the physics step (one hour on Earth); the dynamics
!> are sub-stepped inside it. Everything is deterministic for a given seed.
module planet
  use kinds
  use spectral
  use shallow_water
  use geography_data
  implicit none
  private

  integer, parameter, public :: MAX_STORMS = 12, MAX_BALLOONS = 6, TRACK_LEN = 80, HIST_LEN = 240
  integer, parameter, public :: N_SCENARIOS = 10
  integer, parameter, public :: SURF_EARTH = 1, SURF_WATER = 2, SURF_MARS = 3, SURF_GAS = 4

  !> Constants of a planet. The user-adjustable part lives in `dials`.
  type, public :: body
    character(24) :: key = 'earth-january'
    integer :: surface = SURF_EARTH
    real(dp) :: radius = 6.37122e6_dp, omega = 7.292e-5_dp, grav = 9.80616_dp
    real(dp) :: depth = 5600.0_dp            !< mean height of the model surface (m)
    real(dp) :: solar = 1361.0_dp            !< W/m2
    real(dp) :: decl = 0.0_dp                !< solar declination, degrees
    real(dp) :: co2 = 420.0_dp               !< ppm
    real(dp) :: olr_a = 220.0_dp, olr_b = 2.09_dp
    real(dp) :: tick = 3600.0_dp             !< seconds per physics step
    integer :: nsub = 3                      !< dynamical steps per tick
    real(dp) :: relax_days = 12.0_dp, drag_days = 9.0_dp
    real(dp) :: stir = 1.0_dp                !< storm seeding amplitude
    real(dp) :: hyper_hours = 8.0_dp
    logical :: locked = .false.              !< the sun stands still in the sky
    real(dp) :: lapse = 6.5e-3_dp            !< cooling with height over terrain, K/m
    logical :: thermo = .true.               !< run the energy and water budget
    logical :: moist = .true.
  end type body

  type, public :: dials
    real(dp) :: rotation = 1.0_dp            !< multiple of the body's rotation rate
    real(dp) :: sun = 1.0_dp                 !< multiple of its solar constant
    real(dp) :: co2 = 420.0_dp
    real(dp) :: decl = 0.0_dp
    real(dp) :: storminess = 1.0_dp
  end type dials

  type, public :: storm
    integer :: id = 0, name = 0, age = 0, missed = 0, n = 0
    logical :: alive = .false.
    real(dp) :: lat = 0, lon = 0, z = 0, depth = 0, wind = 0, peak = 0
    real(sp) :: tlat(TRACK_LEN) = 0, tlon(TRACK_LEN) = 0
  end type storm

  type, public :: balloon
    logical :: alive = .false.
    integer :: id = 0, n = 0, ticks = 0
    real(dp) :: lat = 0, lon = 0, dist = 0, turned = 0
    real(sp) :: tlat(TRACK_LEN) = 0, tlon(TRACK_LEN) = 0
  end type balloon

  type, public :: world
    type(body) :: b
    type(dials) :: d
    type(sw_state) :: dyn
    complex(dp) :: stirring(NSPEC) = (0.0_dp, 0.0_dp)
    complex(dp) :: phis(NSPEC) = (0.0_dp, 0.0_dp)
    integer :: scenario = 1
    integer :: ticks = 0
    integer(i8) :: rng = 88172645463325252_i8
    integer :: next_id = 1
    real(dp), dimension(NLON, NLAT) :: u = 0, v = 0, z = 0, ta = 15, ts = 15, q = 5, rain = 0, &
                                       cloud = 0, ash = 0, ice = 0, oro = 0, land = 0
    type(storm) :: storms(MAX_STORMS)
    type(balloon) :: balloons(MAX_BALLOONS)
    ! Barograph: a record at one chosen point, one sample per tick.
    real(dp) :: pin_lat = 44.43_dp, pin_lon = 26.10_dp
    integer :: hist_n = 0
    real(sp) :: hist(5, HIST_LEN) = 0        !< height, air temperature, wind, rain, cloud
  end type world

  type :: stencil
    integer :: kind, j, i(4)
    real(dp) :: wx(4), wy(4)
  end type stencil

  !> Fall of temperature with height; model temperatures are reduced to sea level.

  public :: planet_init_module, planet_blank, planet_tick, planet_refresh, planet_brush
  public :: planet_set_pin, planet_release_balloon, sample, qsat, insolation, distance_km
  public :: planet_radiation, rng_uniform, balanced_height, set_surface, terrain_changed, seed_from_text

  real(dp) :: ex(3, NLON, NLAT), east(3, NLON, NLAT), north(3, NLON, NLAT)
  real(dp) :: dlat_g

contains

  subroutine planet_init_module()
    integer :: i, j
    call spectral_init()
    dlat_g = (lat(1) - lat(NLAT)) / (NLAT - 1)
    do j = 1, NLAT
      do i = 1, NLON
        ex(:, i, j) = [coslat(j) * cos(lon(i)), coslat(j) * sin(lon(i)), mu(j)]
        east(:, i, j) = [-sin(lon(i)), cos(lon(i)), 0.0_dp]
        north(:, i, j) = [-mu(j) * cos(lon(i)), -mu(j) * sin(lon(i)), coslat(j)]
      end do
    end do
  end subroutine planet_init_module

  ! ---------------------------------------------------------------- random numbers

  !> xorshift64: only shifts and xors, so there is no integer overflow to worry about.
  real(dp) function rng_uniform(state) result(x)
    integer(i8), intent(inout) :: state
    state = ieor(state, shiftl(state, 13))
    state = ieor(state, shiftr(state, 7))
    state = ieor(state, shiftl(state, 17))
    x = real(shiftr(state, 11), dp) * 2.0_dp**(-53)
  end function rng_uniform

  real(dp) function rng_normal(state) result(x)
    integer(i8), intent(inout) :: state
    real(dp) :: a, b
    a = max(rng_uniform(state), 1.0e-12_dp); b = rng_uniform(state)
    x = sqrt(-2.0_dp * log(a)) * cos(2.0_dp * PI * b)
  end function rng_normal

  pure integer(i8) function seed_from_text(t) result(h)
    character(*), intent(in) :: t
    integer :: k
    h = 1469598103_i8
    do k = 1, len_trim(t)
      h = ieor(h, int(iachar(t(k:k)), i8))
      h = ieor(h, ishftc(h, 23)); h = ieor(h, ishftc(h, 41))
    end do
    if (h == 0) h = 88172645463325252_i8
  end function seed_from_text

  ! ---------------------------------------------------------------- sampling

  !> Interpolation stencil for a point (radians): cubic in the interior, linear in the
  !> first and last rows, and across the pole beyond them.
  pure type(stencil) function locate(la, lo) result(s)
    real(dp), intent(in) :: la, lo
    real(dp) :: x, y, fx, fy
    integer :: i0, j0, k

    x = modulo(lo, 2.0_dp * PI) * (NLON / (2.0_dp * PI))
    i0 = int(x); fx = x - i0
    do k = 1, 4
      s%i(k) = modulo(i0 + k - 2, NLON) + 1
    end do
    if (la >= lat(1) .or. la <= lat(NLAT)) then
      s%kind = 0
      s%j = merge(1, NLAT, la > 0.0_dp)
      s%wy(1) = min(1.0_dp, (abs(la) - lat(1)) / (PI - 2.0_dp * lat(1)))
      s%wx(1) = fx
      return
    end if
    y = (lat(1) - la) / dlat_g
    j0 = min(NLAT - 2, int(y)); fy = y - j0
    s%j = j0 + 1
    if (s%j == 1 .or. s%j == NLAT - 1) then
      s%kind = 1
      s%wx = [0.0_dp, 1.0_dp - fx, fx, 0.0_dp]; s%wy = [0.0_dp, 1.0_dp - fy, fy, 0.0_dp]
    else
      s%kind = 3
      s%wx = cubic(fx); s%wy = cubic(fy)
    end if
  end function locate

  !> Interpolate, limited to the range of the surrounding cell so that sharp fronts
  !> create no new extremes.
  pure real(dp) function at(g, s) result(r)
    real(dp), intent(in) :: g(NLON, NLAT)
    type(stencil), intent(in) :: s
    real(dp) :: a, b, c, d
    integer :: i, j
    j = s%j
    if (s%kind == 0) then
      a = (1 - s%wx(1)) * g(s%i(2), j) + s%wx(1) * g(s%i(3), j)
      i = modulo(s%i(2) - 1 + NLON / 2, NLON) + 1
      b = (1 - s%wx(1)) * g(i, j) + s%wx(1) * g(modulo(i, NLON) + 1, j)
      r = (1 - s%wy(1)) * a + s%wy(1) * b
      return
    end if
    a = g(s%i(2), j); b = g(s%i(3), j); c = g(s%i(2), j + 1); d = g(s%i(3), j + 1)
    r = s%wy(2) * (s%wx(2) * a + s%wx(3) * b) + s%wy(3) * (s%wx(2) * c + s%wx(3) * d)
    if (s%kind == 1) return
    r = r + s%wy(2) * (s%wx(1) * g(s%i(1), j) + s%wx(4) * g(s%i(4), j)) &
          + s%wy(3) * (s%wx(1) * g(s%i(1), j + 1) + s%wx(4) * g(s%i(4), j + 1)) &
          + s%wy(1) * (s%wx(1) * g(s%i(1), j - 1) + s%wx(2) * g(s%i(2), j - 1) &
                     + s%wx(3) * g(s%i(3), j - 1) + s%wx(4) * g(s%i(4), j - 1)) &
          + s%wy(4) * (s%wx(1) * g(s%i(1), j + 2) + s%wx(2) * g(s%i(2), j + 2) &
                     + s%wx(3) * g(s%i(3), j + 2) + s%wx(4) * g(s%i(4), j + 2))
    r = min(max(a, b, c, d), max(min(a, b, c, d), r))
  end function at

  !> Value of a grid field at a point (radians).
  pure real(dp) function sample(g, la, lo)
    real(dp), intent(in) :: g(NLON, NLAT), la, lo
    sample = at(g, locate(la, lo))
  end function sample

  pure function cubic(t) result(w)
    real(dp), intent(in) :: t
    real(dp) :: w(4)
    w(1) = -t * (t - 1) * (t - 2) / 6.0_dp
    w(2) = (t + 1) * (t - 1) * (t - 2) / 2.0_dp
    w(3) = -(t + 1) * t * (t - 2) / 2.0_dp
    w(4) = (t + 1) * t * (t - 1) / 6.0_dp
  end function cubic

  pure real(dp) function distance_km(w, la1, lo1, la2, lo2)
    type(world), intent(in) :: w
    real(dp), intent(in) :: la1, lo1, la2, lo2
    real(dp) :: h
    h = sin(0.5_dp * (la2 - la1))**2 + cos(la1) * cos(la2) * sin(0.5_dp * (lo2 - lo1))**2
    distance_km = 2.0e-3_dp * w%b%radius * asin(sqrt(min(1.0_dp, h)))
  end function distance_km

  ! ---------------------------------------------------------------- set-up

  subroutine set_surface(w)
    type(world), intent(inout) :: w
    select case (w%b%surface)
    case (SURF_EARTH)
      w%oro = max(0.0_dp, real(earth_relief, dp)); w%land = 0.01_dp * real(earth_land, dp)
    case (SURF_MARS)
      w%oro = real(mars_relief, dp); w%land = 1.0_dp
    case default
      w%oro = 0.0_dp; w%land = 0.0_dp
    end select
    call terrain_changed(w)
  end subroutine set_surface

  !> Recompute the spectral surface geopotential. The single layer feels roughly the
  !> flow at 500 hPa, which rides over mountains at a fraction of their height.
  subroutine terrain_changed(w)
    type(world), intent(inout) :: w
    real(dp), parameter :: SHARE = 0.35_dp
    complex(dp) :: c(NSPEC)
    integer :: k
    call analyse(w%oro, c)
    do k = 1, NSPEC
      w%phis(k) = SHARE * w%b%grav * c(k) * exp(-2.0_dp * (real(nn(k) * (nn(k) + 1), dp) / (MT * (MT + 1)))**2)
    end do
    w%phis(1) = (0.0_dp, 0.0_dp)
  end subroutine terrain_changed

  !> Resting planet with a plausible temperature field; scenarios build on this.
  subroutine planet_blank(w, t_eq, t_pole)
    type(world), intent(inout) :: w
    real(dp), intent(in) :: t_eq, t_pole
    integer :: j
    real(dp) :: m
    w%dyn = sw_state()
    w%stirring = (0.0_dp, 0.0_dp)
    w%u = 0; w%v = 0; w%z = 0; w%rain = 0; w%cloud = 0; w%ash = 0; w%ice = 0
    w%d%co2 = w%b%co2; w%d%decl = w%b%decl
    w%d%rotation = 1; w%d%sun = 1; w%d%storminess = 1
    w%storms = storm(); w%balloons = balloon()
    w%ticks = 0; w%hist_n = 0; w%next_id = 1
    do j = 1, NLAT
      m = sin(lat(j) - 0.4_dp * w%b%decl * DEG)
      w%ta(:, j) = t_eq + (t_pole - t_eq) * m * m
    end do
    w%ts = w%ta
    w%q = 0.75_dp * qsat(w%ta)
    if (.not. w%b%moist) w%q = 0.0_dp
    call set_surface(w)
  end subroutine planet_blank

  pure elemental real(dp) function qsat(t)
    real(dp), intent(in) :: t
    real(dp) :: tc
    tc = min(55.0_dp, max(-90.0_dp, t))
    qsat = 3.8_dp * exp(17.27_dp * tc / (tc + 237.3_dp))
  end function qsat

  !> Annual-mean insolation of a latitude row for the tilt of the Earth. Oceans store
  !> summer heat for the winter, so they respond to this more than to the season.
  pure real(dp) function insolation_annual(w, j) result(s)
    type(world), intent(in) :: w
    integer, intent(in) :: j
    integer :: k
    s = 0.0_dp
    do k = 1, 12
      s = s + daily_mean(w%b%solar * w%d%sun, lat(j), 23.44_dp * DEG * sin(2.0_dp * PI * (k - 0.5_dp) / 12.0_dp)) / 12.0_dp
    end do
  end function insolation_annual

  pure real(dp) function daily_mean(s0, la, d) result(s)
    real(dp), intent(in) :: s0, la, d
    real(dp) :: h
    h = acos(min(1.0_dp, max(-1.0_dp, -tan(la) * tan(d))))
    s = s0 / PI * (h * sin(la) * sin(d) + cos(la) * cos(d) * sin(h))
  end function daily_mean

  !> Daily-mean insolation, or the instantaneous one for a tidally locked planet.
  pure real(dp) function insolation(w, i, j) result(s)
    type(world), intent(in) :: w
    integer, intent(in) :: i, j
    real(dp) :: d, s0
    d = w%d%decl * DEG
    s0 = w%b%solar * w%d%sun
    if (w%b%locked) then
      s = s0 * max(0.0_dp, mu(j) * sin(d) + coslat(j) * cos(d) * cos(lon(i)))
    else
      s = daily_mean(s0, lat(j), d)
    end if
  end function insolation

  !> Geopotential in nonlinear balance with a given spectral vorticity.
  subroutine balanced_height(w, vor, phi)
    type(world), intent(in) :: w
    complex(dp), intent(in) :: vor(NSPEC)
    complex(dp), intent(out) :: phi(NSPEC)
    real(dp), dimension(NLON, NLAT) :: u, v, z
    complex(dp), dimension(NSPEC) :: zero, curl, d, e
    integer :: j, k
    zero = (0.0_dp, 0.0_dp)
    call synth_uv(vor, zero, w%b%radius, u, v)
    call synth(vor, z)
    do j = 1, NLAT
      z(:, j) = z(:, j) + 2.0_dp * w%b%omega * w%d%rotation * mu(j)
    end do
    call analyse_curl_div(u * z, v * z, w%b%radius, curl, d)
    call analyse(0.5_dp * (u * u + v * v), e)
    phi(1) = (0.0_dp, 0.0_dp)
    do k = 2, NSPEC
      phi(k) = -curl(k) * w%b%radius**2 / real(nn(k) * (nn(k) + 1), dp) - e(k)
    end do
  end subroutine balanced_height

  ! ---------------------------------------------------------------- time stepping

  subroutine planet_tick(w)
    type(world), intent(inout) :: w
    type(sw_config) :: c
    complex(dp), dimension(NSPEC) :: dvor, dphi
    real(dp) :: umax, cap
    integer :: k

    c%radius = w%b%radius
    c%omega = w%b%omega * w%d%rotation
    c%phibar = w%b%grav * w%b%depth
    c%dt = w%b%tick / w%b%nsub
    c%hyper_hours = w%b%hyper_hours
    c%drag_days = w%b%drag_days

    dvor = (0.0_dp, 0.0_dp); dphi = (0.0_dp, 0.0_dp)
    if (w%b%thermo) call physics(w, dphi)
    if (w%b%stir * w%d%storminess > 0.0_dp) call stir(w, dvor)
    if (w%b%moist .and. .not. w%b%locked) call feed_cyclones(w, dvor)
    do k = 1, w%b%nsub
      call sw_step(w%dyn, c, w%phis, dvor, dphi, w%u, w%v)
    end do

    ! Keep the flow inside the stability range of the time step, whatever the user did.
    umax = sqrt(maxval(w%u**2 + w%v**2))
    cap = 0.8_dp * c%radius / (MT * c%dt)
    if (.not. umax < 10.0_dp * cap) then      ! also catches NaN
      call calm(w)
    else if (umax > cap) then
      w%dyn%vor = w%dyn%vor * (cap / umax); w%dyn%div = w%dyn%div * (cap / umax)
    end if

    call planet_refresh(w)
    call transport(w)
    w%ticks = w%ticks + 1
    call track_storms(w)
    call record(w)
  end subroutine planet_tick

  !> Last resort after a numerical blow-up: stop the wind, keep the climate.
  subroutine calm(w)
    type(world), intent(inout) :: w
    w%dyn = sw_state()
    w%stirring = (0.0_dp, 0.0_dp)
    where (.not. abs(w%ta) < 200.0_dp) w%ta = 0.0_dp
    where (.not. abs(w%ts) < 200.0_dp) w%ts = 0.0_dp
    where (.not. abs(w%q) < 200.0_dp) w%q = 0.0_dp
    where (.not. abs(w%ash) < 200.0_dp) w%ash = 0.0_dp
  end subroutine calm

  !> Bring the grid-point wind and height up to date with the spectral state.
  subroutine planet_refresh(w)
    type(world), intent(inout) :: w
    call synth_uv(w%dyn%vor(:, 2), w%dyn%div(:, 2), w%b%radius, w%u, w%v)
    call synth(w%dyn%phi(:, 2) + w%phis, w%z)
    w%z = w%z / w%b%grav
  end subroutine planet_refresh

  !> Random vorticity forcing in the synoptic band, strongest where the temperature
  !> gradient is strongest. A single layer cannot grow storms from that gradient by
  !> itself; this stands in for baroclinic instability (after Vallis et al., 2004).
  subroutine stir(w, dvor)
    type(world), intent(inout) :: w
    complex(dp), intent(inout) :: dvor(NSPEC)
    real(dp), parameter :: AMP = 2.6e-11_dp
    real(dp) :: g(NLON, NLAT), a, b, tz(0:NLAT + 1), grad
    complex(dp) :: c(NSPEC)
    integer :: k, j, i

    a = exp(-w%b%tick / (1.5_dp * DAY)); b = sqrt(1.0_dp - a * a)
    do k = 1, NSPEC
      if (nn(k) < 6 .or. nn(k) > 18 .or. mm(k) < 3) cycle
      w%stirring(k) = a * w%stirring(k) + b * cmplx(rng_normal(w%rng), rng_normal(w%rng), dp)
    end do
    call synth(w%stirring, g)
    if (w%b%thermo) then
      do j = 1, NLAT
        tz(j) = sum(w%ta(:, j)) / NLON
      end do
      tz(0) = tz(1); tz(NLAT + 1) = tz(NLAT)
      do j = 1, NLAT
        grad = abs(tz(min(NLAT, j + 2)) - tz(max(1, j - 2))) / (4.0_dp * dlat_g / DEG)   ! K per degree
        g(:, j) = g(:, j) * min(1.8_dp, grad / 0.75_dp) * min(1.0_dp, abs(mu(j)) / 0.45_dp)
      end do
    end if
    do j = 1, NLAT
      do i = 1, NLON
        g(i, j) = g(i, j) * AMP * w%b%stir * w%d%storminess
      end do
    end do
    call analyse(g, c)
    c(1) = (0.0_dp, 0.0_dp)
    dvor = dvor + c * (abs(w%b%omega) / 7.292e-5_dp)**2
  end subroutine stir

  !> Surface and air energy budget, evaporation, condensation, ice, ash fallout, and the
  !> resulting tendency of the layer thickness.
  subroutine physics(w, dphi)
    type(world), intent(inout) :: w
    complex(dp), intent(inout) :: dphi(NSPEC)
    real(dp), parameter :: C_AIR = 1.0e7_dp, C_SEA = 4.0e7_dp, C_LAND = 4.0e6_dp
    real(dp), parameter :: LV = 2.5e6_dp, COLUMN = 3000.0_dp, SURF_LW = 0.7_dp
    real(dp), parameter :: THICK = 199.0_dp       ! R ln 2: geopotential thickness per kelvin
    real(dp), parameter :: RAIN_SINK = 0.012_dp   ! layer mass removed by condensation
    real(dp), parameter :: TROPICS = 28.0_dp * DEG
    real(dp), dimension(NLON, NLAT) :: g, div, w_up, heat
    real(dp) :: dt, sw, olr_a, wind, k_sh, evap, cs, tstrop, ta_mean, dx, dy
    real(dp) :: tx, ty, hx, hy, qs, rh, cond, wet, target_ice, qflux, warm, area, sea
    real(dp) :: gain, carried, shared, sun, sun_now, sun_year, drop, belt, near
    integer :: i, j, ip, im, jp, jm

    dt = w%b%tick
    olr_a = w%b%olr_a - 5.35_dp * log(max(1.0_dp, w%d%co2) / max(1.0_dp, w%b%co2))
    call synth(w%dyn%div(:, 2), div)
    ta_mean = area_mean(w%ta)

    tstrop = 0.0_dp; area = 0.0_dp
    do j = 1, NLAT
      if (abs(lat(j)) > 25.0_dp * DEG) cycle
      tstrop = tstrop + wgt(j) * sum(w%ts(:, j)); area = area + wgt(j) * NLON
    end do
    tstrop = tstrop / area

    ! Ascent: over mountains, in convergence, in warm advection, over warm water.
    gain = 0.0_dp
    do j = 1, NLAT
      jp = max(1, j - 1); jm = min(NLAT, j + 1)
      dx = 2.0_dp * w%b%radius * coslat(j) * (2.0_dp * PI / NLON)
      dy = w%b%radius * (lat(jp) - lat(jm))
      do i = 1, NLON
        ip = modulo(i, NLON) + 1; im = modulo(i - 2, NLON) + 1
        tx = (w%ta(ip, j) - w%ta(im, j)) / dx; ty = (w%ta(i, jp) - w%ta(i, jm)) / dy
        hx = (w%oro(ip, j) - w%oro(im, j)) / dx; hy = (w%oro(i, jp) - w%oro(i, jm)) / dy
        warm = -(w%u(i, j) * tx + w%v(i, j) * ty)
        w_up(i, j) = 0.35_dp * (w%u(i, j) * hx + w%v(i, j) * hy) - 3000.0_dp * div(i, j) + 90.0_dp * warm
        if (abs(lat(j)) < 30.0_dp * DEG .and. w%b%moist) &
          w_up(i, j) = w_up(i, j) + 0.0022_dp * (w%ts(i, j) - tstrop) * cos(3.0_dp * lat(j))
        ! Air that is warmer than the surface below it is stable: in the tropics, where rain
        ! means convection, the ascent stops there. Without this rain feeds on its own heat.
        if (abs(lat(j)) < 40.0_dp * DEG .and. w%b%moist .and. w_up(i, j) > 0.0_dp) &
          w_up(i, j) = w_up(i, j) * min(1.0_dp, max(0.0_dp, 1.0_dp - (w%ta(i, j) - w%ts(i, j)) / 3.0_dp))
        w_up(i, j) = min(0.03_dp, max(-0.03_dp, w_up(i, j)))
      end do
      gain = gain + wgt(j) * sum(w%q(:, j) * w_up(:, j))
    end do
    ! Vertical motion only moves water around: remove what it would create globally.
    gain = gain / (2.0_dp * NLON) / max(1.0e-3_dp, area_mean(w%q))
    heat = 0.0_dp
    carried = 0.0_dp; area = 1.0e-9_dp
    do j = 1, NLAT
      sea = wgt(j) * sum(1.0_dp - w%land(:, j))
      carried = carried + 3.0_dp * mu(j)**2 * sea; area = area + sea
    end do
    carried = carried / area         ! so that the oceans as a whole neither gain nor lose

    do j = 1, NLAT
      ! Heat carried poleward by currents the model does not have.
      qflux = merge(26.0_dp, 0.0_dp, w%b%moist .and. .not. w%b%locked) * (3.0_dp * mu(j)**2 - carried)
      sun_now = insolation(w, 1, j); sun_year = sun_now
      if (w%b%moist .and. .not. w%b%locked) sun_year = insolation_annual(w, j)
      do i = 1, NLON
        if (w%b%locked) sun_now = insolation(w, i, j)
        sun = sun_now
        if (.not. w%b%locked) sun = sun_now + (sun_year - sun_now) * (0.25_dp + 0.5_dp * (1.0_dp - w%land(i, j)))
        drop = w%b%lapse * max(0.0_dp, w%oro(i, j))
        wind = sqrt(w%u(i, j)**2 + w%v(i, j)**2)
        sea = 1.0_dp - w%land(i, j)

        ! Water: evaporation, then condensation above a critical humidity.
        cond = 0.0_dp; evap = 0.0_dp; rh = 0.0_dp
        if (w%b%moist) then
          wet = sea * (1.0_dp - 0.9_dp * w%ice(i, j)) + w%land(i, j) * 0.35_dp * (1.0_dp - w%ice(i, j))
          evap = 1.2_dp * 1.3e-3_dp * (3.0_dp + 0.45_dp * wind) * 1.0e-3_dp * &
                 max(0.0_dp, 0.98_dp * qsat(w%ts(i, j) - drop) - w%q(i, j)) * wet            ! kg/m2/s
          w%q(i, j) = max(0.0_dp, w%q(i, j) + dt * (1.0e3_dp * evap / COLUMN + w%q(i, j) * (w_up(i, j) - gain) / 2500.0_dp))
          qs = qsat(w%ta(i, j) - drop - 90.0_dp * w_up(i, j))
          cond = max(0.0_dp, w%q(i, j) - 0.84_dp * qs) * (1.0_dp - exp(-dt / 14400.0_dp))
          w%q(i, j) = w%q(i, j) - cond
          rh = w%q(i, j) / max(0.05_dp, qs)
        end if
        w%rain(i, j) = 0.6_dp * w%rain(i, j) + 0.4_dp * cond * 1.0e-3_dp * COLUMN * 3600.0_dp / dt
        w%cloud(i, j) = 0.7_dp * w%cloud(i, j) + 0.3_dp * &
                        (1.0_dp - sqrt(1.0_dp - min(1.0_dp, max(0.0_dp, (rh - 0.55_dp) / 0.42_dp))))

        ! Sunlight: clouds and ash reflect above a surface that reflects as well.
        sw = sun * (1.0_dp - albedo(w, i, j))

        k_sh = (10.0_dp + 0.8_dp * wind) * (1.0_dp - 0.7_dp * w%ice(i, j) * sea)
        ! Cold ground under warmer air: the inversion shuts most of the exchange down.
        if (w%ts(i, j) < w%ta(i, j) - 1.0_dp) k_sh = 0.3_dp * k_sh
        cs = C_LAND * w%land(i, j) + sea * (C_SEA * (1.0_dp - w%ice(i, j)) + 1.2e7_dp * w%ice(i, j))
        ! Implicit in the exchange term so that thin land surfaces stay stable.
        w%ts(i, j) = (w%ts(i, j) + dt / cs * (sw - SURF_LW * (olr_a + w%b%olr_b * (w%ts(i, j) - drop)) - LV * evap &
                      + k_sh * w%ta(i, j) + sea * qflux)) / (1.0_dp + dt * k_sh / cs)
        w%ta(i, j) = w%ta(i, j) + dt / C_AIR * (k_sh * (w%ts(i, j) - w%ta(i, j)) &
                      - (1.0_dp - SURF_LW) * (olr_a + w%b%olr_b * (w%ta(i, j) - drop)))
        heat(i, j) = LV * cond * 1.0e-3_dp * COLUMN / C_AIR
        w%ts(i, j) = min(90.0_dp, max(-120.0_dp, w%ts(i, j)))
        w%ta(i, j) = min(90.0_dp, max(-120.0_dp, w%ta(i, j)))

        ! Sea ice and snow cover follow the surface temperature with a lag.
        if (w%b%moist) then
          target_ice = min(1.0_dp, max(0.0_dp, (-1.0_dp - w%ts(i, j) + drop) / 9.0_dp))
          ! Greenland and Antarctica outlast any summer: ice sheets live for millennia.
          if (w%b%surface == SURF_EARTH .and. abs(lat(j)) > 59.0_dp * DEG) &
            target_ice = max(target_ice, w%land(i, j) * min(1.0_dp, max(0.0_dp, (w%oro(i, j) - 300.0_dp) / 700.0_dp)))
          w%ice(i, j) = w%ice(i, j) + (target_ice - w%ice(i, j)) * dt / (merge(5.0_dp, 12.0_dp, w%land(i, j) > 0.5_dp) * DAY)
        end if

        w%ash(i, j) = w%ash(i, j) * exp(-dt / (40.0_dp * DAY) - 0.004_dp * w%rain(i, j) * dt / 3600.0_dp)
        if (w%ash(i, j) < 1.0e-4_dp) w%ash(i, j) = 0.0_dp

        ! Warm columns are thick: pull the layer towards hydrostatic balance with the
        ! air temperature, and let condensation draw mass out of it.
        g(i, j) = (THICK * (w%ta(i, j) - ta_mean) - w%b%grav * w%z(i, j)) / (w%b%relax_days * DAY) &
                  - RAIN_SINK * min(12.0_dp, w%rain(i, j))
      end do
    end do
    ! Latent heat warms the air. In the tropics gravity waves spread most of it over the
    ! whole belt within a day or so, which is why temperatures there are so uniform.
    ! On a slowly turning, tidally locked planet the same holds everywhere.
    if (w%b%moist) then
      belt = merge(PI, TROPICS, w%b%locked); near = merge(0.08_dp, 0.3_dp, w%b%locked)
      shared = 0.0_dp; area = 0.0_dp
      do j = 1, NLAT
        if (abs(lat(j)) < belt) then
          shared = shared + (1.0_dp - near) * wgt(j) * sum(heat(:, j)); area = area + wgt(j) * NLON
          heat(:, j) = near * heat(:, j)
        end if
      end do
      do j = 1, NLAT
        if (abs(lat(j)) < belt) heat(:, j) = heat(:, j) + shared / area
      end do
      w%ta = w%ta + heat
    end if
    call analyse(g, dphi)
    dphi(1) = (0.0_dp, 0.0_dp)
  end subroutine physics

  !> Tropical cyclones draw their energy from warm water. The grid is far too coarse for an
  !> eye wall, so vortices that already spin fast over warm water are strengthened in proportion
  !> to the heat on offer, until the wind reaches what such water can sustain. Warm is
  !> relative to the tropical mean, as for potential intensity (Vecchi and Soden 2007).
  !> Over land or cold water the supply stops and drag wins.
  subroutine feed_cyclones(w, dvor)
    type(world), intent(in) :: w
    complex(dp), intent(inout) :: dvor(NSPEC)
    real(dp), parameter :: RATE = 1.0_dp / (0.5_dp * DAY), TOP_WIND = 70.0_dp, SEED = 5.5e-5_dp
    real(dp) :: z(NLON, NLAT), g(NLON, NLAT), spin, fuel, wind, mean, area
    complex(dp) :: d(NSPEC)
    integer :: i, j, a, b
    mean = 0.0_dp; area = 0.0_dp
    do j = 1, NLAT
      if (abs(lat(j)) > 25.0_dp * DEG) cycle
      mean = mean + wgt(j) * sum(w%ts(:, j)); area = area + wgt(j) * NLON
    end do
    mean = mean / area
    call synth(w%dyn%vor(:, 2), z)
    g = 0.0_dp
    do j = 3, NLAT - 2
      if (abs(lat(j)) < 5.0_dp * DEG .or. abs(lat(j)) > 30.0_dp * DEG) cycle
      do i = 1, NLON
        spin = z(i, j) * sign(1.0_dp, mu(j) * w%b%omega)
        if (spin < SEED .or. w%land(i, j) > 0.5_dp .or. w%ts(i, j) < mean - 4.0_dp) cycle
        fuel = min(1.0_dp, (w%ts(i, j) - mean + 4.0_dp) / 3.0_dp) * (1.0_dp - w%land(i, j))
        wind = 0.0_dp
        do b = -2, 2
          do a = -2, 2
            wind = max(wind, w%u(modulo(i + a - 1, NLON) + 1, j + b)**2 + w%v(modulo(i + a - 1, NLON) + 1, j + b)**2)
          end do
        end do
        g(i, j) = z(i, j) * RATE * fuel * min(1.0_dp, (spin - SEED) / 2.0e-5_dp) * max(0.0_dp, 1.0_dp - sqrt(wind) / TOP_WIND)
      end do
    end do
    if (maxval(abs(g)) <= 0.0_dp) return
    call analyse(g, d)
    d(1) = (0.0_dp, 0.0_dp)
    dvor = dvor + d
  end subroutine feed_cyclones

  !> Planetary albedo: clouds and ash above a surface that reflects as well.
  pure real(dp) function albedo(w, i, j) result(a)
    type(world), intent(in) :: w
    integer, intent(in) :: i, j
    real(dp) :: ac, as
    ac = 1.0_dp - (1.0_dp - 0.10_dp - 0.28_dp * w%cloud(i, j)) * exp(-0.18_dp * w%ash(i, j))
    if (.not. w%b%moist) ac = 1.0_dp - 0.97_dp * exp(-0.18_dp * w%ash(i, j))
    as = (0.07_dp * (1.0_dp - w%land(i, j)) + 0.21_dp * w%land(i, j)) * (1.0_dp - w%ice(i, j)) + 0.62_dp * w%ice(i, j)
    a = ac + (1.0_dp - ac)**2 * as / (1.0_dp - ac * as)
  end function albedo

  !> Global means of incoming, reflected and outgoing radiation (W/m2). What is left over
  !> warms the planet; off equinox most of it moves in and out of the ocean.
  pure subroutine planet_radiation(w, incoming, reflected, outgoing)
    type(world), intent(in) :: w
    real(dp), intent(out) :: incoming, reflected, outgoing
    real(dp) :: s, a, drop, share
    integer :: i, j
    incoming = 0.0_dp; reflected = 0.0_dp; outgoing = 0.0_dp
    a = w%b%olr_a - 5.35_dp * log(max(1.0_dp, w%d%co2) / max(1.0_dp, w%b%co2))
    share = 1.0_dp / (2.0_dp * NLON)
    do j = 1, NLAT
      s = insolation(w, 1, j)
      do i = 1, NLON
        if (w%b%locked) s = insolation(w, i, j)
        drop = w%b%lapse * max(0.0_dp, w%oro(i, j))
        incoming = incoming + share * wgt(j) * s
        reflected = reflected + share * wgt(j) * s * albedo(w, i, j)
        outgoing = outgoing + share * wgt(j) * (a + w%b%olr_b * (0.7_dp * w%ts(i, j) + 0.3_dp * w%ta(i, j) - drop))
      end do
    end do
  end subroutine planet_radiation

  !> Semi-Lagrangian transport of air temperature, moisture and ash over one tick, and
  !> drift of the balloons. Near the poles departure points are found in Cartesian space.
  subroutine transport(w)
    type(world), intent(inout) :: w
    real(dp), dimension(NLON, NLAT) :: ta, q, ash, vx, vy, vz
    real(dp) :: r(3), vel(3), la, lo, h
    type(stencil) :: s
    complex(dp) :: c(NSPEC)
    integer :: i, j, k
    logical :: ashy

    h = w%b%tick / w%b%radius
    do j = 1, NLAT
      do i = 1, NLON
        vx(i, j) = w%u(i, j) * east(1, i, j) + w%v(i, j) * north(1, i, j)
        vy(i, j) = w%u(i, j) * east(2, i, j) + w%v(i, j) * north(2, i, j)
        vz(i, j) = w%v(i, j) * north(3, i, j)
      end do
    end do
    ashy = any(w%ash > 0.0_dp)
    do j = 1, NLAT
      do i = 1, NLON
        if (coslat(j) > 0.42_dp) then
          la = lat(j) - 0.5_dp * h * w%v(i, j)
          lo = lon(i) - 0.5_dp * h * w%u(i, j) / coslat(j)
          vel(1) = bilinear(w%u, la, lo); vel(2) = bilinear(w%v, la, lo)
          ! 1/cos at the midpoint, to first order in the displacement.
          lo = lon(i) - h * vel(1) / coslat(j) * (1.0_dp + (la - lat(j)) * mu(j) / coslat(j))
          la = lat(j) - h * vel(2)
        else
          r = ex(:, i, j)
          call to_latlon(r - 0.5_dp * h * [vx(i, j), vy(i, j), vz(i, j)], la, lo)
          vel = [bilinear(vx, la, lo), bilinear(vy, la, lo), bilinear(vz, la, lo)]
          call to_latlon(r - h * vel, la, lo)
        end if
        s = locate(la, lo)
        ta(i, j) = at(w%ta, s)
        q(i, j) = at(w%q, s)
        if (ashy) ash(i, j) = at(w%ash, s)
      end do
    end do
    if (ashy) w%ash = ash
    if (w%b%thermo) then
      ! Weak horizontal mixing by unresolved eddies, exact in spectral space.
      ! Interpolation neither keeps the total heat nor the total water, and with steady
      ! ascent over the same place the error adds up. So both are put back afterwards.
      call analyse(ta, c)
      c(1) = area_mean(w%ta)
      do k = 1, NSPEC
        c(k) = c(k) * exp(-w%b%tick * 5.0e5_dp * real(nn(k) * (nn(k) + 1), dp) / w%b%radius**2)
      end do
      call synth(c, w%ta)
      q = max(0.0_dp, q)
      w%q = q * (area_mean(w%q) / max(1.0e-9_dp, area_mean(q)))
    else
      w%ta = ta
    end if

    do k = 1, MAX_BALLOONS
      associate (b => w%balloons(k))
        if (.not. b%alive) cycle
        r = [cos(b%lat) * cos(b%lon), cos(b%lat) * sin(b%lon), sin(b%lat)]
        vel = [bilinear(vx, b%lat, b%lon), bilinear(vy, b%lat, b%lon), bilinear(vz, b%lat, b%lon)]
        call to_latlon(r + 0.5_dp * h * vel, la, lo)
        vel = [bilinear(vx, la, lo), bilinear(vy, la, lo), bilinear(vz, la, lo)]
        call to_latlon(r + h * vel, la, lo)
        b%dist = b%dist + distance_km(w, b%lat, b%lon, la, lo)
        b%turned = b%turned + (modulo(lo - b%lon + PI, 2.0_dp * PI) - PI) / DEG
        b%lat = la; b%lon = lo; b%ticks = b%ticks + 1
        if (mod(b%ticks, 6) == 0) call push(b%tlat, b%tlon, b%n, la, lo)
      end associate
    end do
  end subroutine transport

  pure subroutine to_latlon(r, la, lo)
    real(dp), intent(in) :: r(3)
    real(dp), intent(out) :: la, lo
    la = asin(min(1.0_dp, max(-1.0_dp, r(3) / norm2(r))))
    lo = atan2(r(2), r(1))
    if (lo < 0.0_dp) lo = lo + 2.0_dp * PI
  end subroutine to_latlon

  pure real(dp) function bilinear(g, la, lo) result(r)
    real(dp), intent(in) :: g(NLON, NLAT), la, lo
    real(dp) :: x, y, fx, fy
    integer :: i, i1, j
    x = modulo(lo, 2.0_dp * PI) * (NLON / (2.0_dp * PI))
    i = int(x); fx = x - i; i = modulo(i, NLON) + 1; i1 = modulo(i, NLON) + 1
    y = min(real(NLAT - 1, dp), max(0.0_dp, (lat(1) - la) / dlat_g))
    j = min(NLAT - 2, int(y)); fy = y - j; j = j + 1
    r = (1 - fy) * ((1 - fx) * g(i, j) + fx * g(i1, j)) + fy * ((1 - fx) * g(i, j + 1) + fx * g(i1, j + 1))
  end function bilinear

  pure subroutine push(a, b, n, la, lo)
    real(sp), intent(inout) :: a(TRACK_LEN), b(TRACK_LEN)
    integer, intent(inout) :: n
    real(dp), intent(in) :: la, lo
    if (n == TRACK_LEN) then
      a(1:n - 1) = a(2:n); b(1:n - 1) = b(2:n)
    else
      n = n + 1
    end if
    a(n) = real(la / DEG, sp); b(n) = real(lo / DEG, sp)
  end subroutine push

  ! ---------------------------------------------------------------- storms

  !> Every six ticks: find closed lows, match them with the known ones, extend tracks.
  subroutine track_storms(w)
    type(world), intent(inout) :: w
    integer, parameter :: MAXC = 24
    real(dp) :: cla(MAXC), clo(MAXC), cz(MAXC), cd(MAXC), cw(MAXC), ring, d, best, wmax
    logical :: used(MAXC)
    integer :: i, j, n, a, b, ii, k, m, slot, half, cnt

    if (mod(w%ticks, 6) /= 0) return
    n = 0
    do j = 4, NLAT - 3
      half = max(3, min(14, nint(3.0_dp / coslat(j))))
      do i = 1, NLON
        if (n == MAXC) exit
        if (is_minimum(w%z, i, j)) then
          ring = 0.0_dp; cnt = 0; wmax = 0.0_dp
          do b = -3, 3
            do a = -half, half
              ii = modulo(i + a - 1, NLON) + 1
              wmax = max(wmax, w%u(ii, j + b)**2 + w%v(ii, j + b)**2)
              if (abs(b) == 3 .or. abs(a) == half) then
                ring = ring + w%z(ii, j + b); cnt = cnt + 1
              end if
            end do
          end do
          d = ring / cnt - w%z(i, j)
          if (d < 55.0_dp) cycle
          n = n + 1
          call refine(w%z, i, j, cla(n), clo(n))
          cz(n) = w%z(i, j); cd(n) = d; cw(n) = sqrt(wmax)
        end if
      end do
    end do

    used = .false.
    do k = 1, MAX_STORMS
      if (.not. w%storms(k)%alive) cycle
      best = 1100.0_dp * w%b%radius / 6.37e6_dp; m = 0
      do a = 1, n
        if (used(a)) cycle
        d = distance_km(w, w%storms(k)%lat, w%storms(k)%lon, cla(a), clo(a))
        if (d < best) then
          best = d; m = a
        end if
      end do
      if (m > 0) then
        used(m) = .true.
        call update(w%storms(k), m)
      else
        w%storms(k)%missed = w%storms(k)%missed + 1
        if (w%storms(k)%missed > 2) w%storms(k)%alive = .false.
      end if
    end do
    do a = 1, n
      if (used(a)) cycle
      slot = 0
      do k = 1, MAX_STORMS
        if (.not. w%storms(k)%alive) slot = k
      end do
      if (slot == 0) exit
      w%storms(slot) = storm(id=w%next_id, alive=.true.)
      w%next_id = w%next_id + 1
      call update(w%storms(slot), a)
    end do

  contains

    subroutine update(s, a)
      type(storm), intent(inout) :: s
      integer, intent(in) :: a
      s%lat = cla(a); s%lon = clo(a); s%z = cz(a); s%depth = cd(a); s%wind = cw(a)
      s%peak = max(s%peak, cw(a)); s%missed = 0
      call push(s%tlat, s%tlon, s%n, cla(a), clo(a))
      s%age = s%age + 6
      if (s%name == 0 .and. s%wind > 32.0_dp .and. s%depth > 110.0_dp) s%name = 1 + mod(s%id * 7, 40)
    end subroutine update
  end subroutine track_storms

  pure logical function is_minimum(z, i, j)
    real(dp), intent(in) :: z(NLON, NLAT)
    integer, intent(in) :: i, j
    integer :: a, b, ii
    is_minimum = .false.
    do b = -2, 2
      do a = -2, 2
        if (a == 0 .and. b == 0) cycle
        ii = modulo(i + a - 1, NLON) + 1
        if (z(ii, j + b) <= z(i, j)) return
      end do
    end do
    is_minimum = .true.
  end function is_minimum

  !> Parabolic fit around an extremum for a position finer than the grid.
  pure subroutine refine(z, i, j, la, lo)
    real(dp), intent(in) :: z(NLON, NLAT)
    integer, intent(in) :: i, j
    real(dp), intent(out) :: la, lo
    real(dp) :: a, b, c, ox, oy
    a = z(modulo(i - 2, NLON) + 1, j); b = z(i, j); c = z(modulo(i, NLON) + 1, j)
    ox = 0.0_dp; oy = 0.0_dp
    if (abs(a - 2 * b + c) > 1.0e-9_dp) ox = 0.5_dp * (a - c) / (a - 2 * b + c)
    a = z(i, j - 1); c = z(i, j + 1)
    if (abs(a - 2 * b + c) > 1.0e-9_dp) oy = 0.5_dp * (a - c) / (a - 2 * b + c)
    ox = min(0.5_dp, max(-0.5_dp, ox)); oy = min(0.5_dp, max(-0.5_dp, oy))
    la = lat(j) - oy * dlat_g
    lo = modulo(lon(i) + ox * 2.0_dp * PI / NLON, 2.0_dp * PI)
  end subroutine refine

  ! ---------------------------------------------------------------- user actions

  subroutine planet_set_pin(w, la_deg, lo_deg)
    type(world), intent(inout) :: w
    real(dp), intent(in) :: la_deg, lo_deg
    w%pin_lat = la_deg; w%pin_lon = lo_deg; w%hist_n = 0
    call record(w)
  end subroutine planet_set_pin

  subroutine record(w)
    type(world), intent(inout) :: w
    real(dp) :: la, lo
    if (w%hist_n == HIST_LEN) then
      w%hist(:, 1:HIST_LEN - 1) = w%hist(:, 2:HIST_LEN)
    else
      w%hist_n = w%hist_n + 1
    end if
    la = w%pin_lat * DEG; lo = w%pin_lon * DEG
    w%hist(:, w%hist_n) = real([w%b%depth + sample(w%z, la, lo), sample(w%ta, la, lo), &
                                hypot(sample(w%u, la, lo), sample(w%v, la, lo)), &
                                sample(w%rain, la, lo), sample(w%cloud, la, lo)], sp)
  end subroutine record

  integer function planet_release_balloon(w, la_deg, lo_deg) result(id)
    type(world), intent(inout) :: w
    real(dp), intent(in) :: la_deg, lo_deg
    integer :: k, slot
    slot = 1
    do k = 1, MAX_BALLOONS
      if (.not. w%balloons(k)%alive) then
        slot = k; exit
      end if
      if (w%balloons(k)%id < w%balloons(slot)%id) slot = k
    end do
    id = w%next_id; w%next_id = w%next_id + 1
    w%balloons(slot) = balloon(alive=.true., id=id, lat=la_deg * DEG, lon=modulo(lo_deg, 360.0_dp) * DEG)
    call push(w%balloons(slot)%tlat, w%balloons(slot)%tlon, w%balloons(slot)%n, w%balloons(slot)%lat, w%balloons(slot)%lon)
  end function planet_release_balloon

  !> Apply a tool at a point (degrees). Radius in km, strength 0..1.
  logical function planet_brush(w, tool, la_deg, lo_deg, radius_km, strength) result(ok)
    type(world), intent(inout) :: w
    character(*), intent(in) :: tool
    real(dp), intent(in) :: la_deg, lo_deg, radius_km, strength
    real(dp) :: g(NLON, NLAT), la, lo, r, sgn, a
    complex(dp), dimension(NSPEC) :: dv, dd, p0, p1
    integer :: i, j

    ok = .true.
    la = la_deg * DEG; lo = lo_deg * DEG
    r = max(radius_km, 1.4e-3_dp * w%b%radius * PI / NLAT)
    do j = 1, NLAT
      do i = 1, NLON
        g(i, j) = exp(-(distance_km(w, la, lo, lat(j), lon(i)) / r)**2)
      end do
    end do
    a = min(1.0_dp, max(0.05_dp, strength))
    sgn = sign(1.0_dp, la * w%b%omega * w%d%rotation)

    select case (tool)
    case ('low', 'high')
      if (tool == 'high') sgn = -0.6_dp * sgn
      ! Peak wind of a Gaussian vortex is about 0.45 * vorticity * radius.
      g = g * sgn * a * 95.0_dp / (r * 1.0e3_dp)
      call analyse(g, dv); dv(1) = (0.0_dp, 0.0_dp)
      dd = (0.0_dp, 0.0_dp)
      call add_flow()
      if (tool == 'low' .and. w%b%moist) then
        w%q = max(w%q, min(1.0_dp, abs(g) / max(1.0e-12_dp, maxval(abs(g)))) * 0.95_dp * qsat(w%ta))
      end if
    case ('jet')
      call analyse_curl_div(60.0_dp * a * g, 0.0_dp * g, w%b%radius, dv, dd)
      call add_flow()
    case ('heat'); w%ta = w%ta + 22.0_dp * a * g; w%ts = w%ts + 22.0_dp * a * g
    case ('cold'); w%ta = w%ta - 22.0_dp * a * g; w%ts = w%ts - 22.0_dp * a * g
    case ('wet'); w%q = w%q + (1.15_dp * qsat(w%ta) - w%q) * a * g
    case ('dry'); w%q = w%q * (1.0_dp - a * g)
    case ('raise')
      w%oro = min(9000.0_dp, w%oro + 3500.0_dp * a * g)
      where (g > 0.25_dp) w%land = 1.0_dp
      call terrain_changed(w)
    case ('sink')
      w%oro = w%oro + (min(w%oro, 0.0_dp) - w%oro) * min(1.0_dp, 1.6_dp * a * g)
      where (1.6_dp * a * g > 0.5_dp) w%land = 0.0_dp
      call terrain_changed(w)
    case ('volcano')
      w%ash = min(30.0_dp, w%ash + 14.0_dp * a * g)
      w%ta = w%ta + 14.0_dp * a * g**2
    case ('ice')
      w%ice = max(w%ice, min(1.0_dp, 1.4_dp * a * g))
      w%ts = w%ts + (min(w%ts, -10.0_dp) - w%ts) * a * g
    case default
      ok = .false.
    end select
    w%ta = min(90.0_dp, w%ta); w%ts = min(90.0_dp, w%ts)
    if (ok) call planet_refresh(w)

  contains

    !> Add the increment to both time levels together with its balanced height, so
    !> that it starts as weather and not as a splash of gravity waves.
    subroutine add_flow()
      call balanced_height(w, w%dyn%vor(:, 2), p0)
      call balanced_height(w, w%dyn%vor(:, 2) + dv, p1)
      p1 = p1 - p0
      w%dyn%vor(:, 1) = w%dyn%vor(:, 1) + dv; w%dyn%vor(:, 2) = w%dyn%vor(:, 2) + dv
      w%dyn%div(:, 1) = w%dyn%div(:, 1) + dd; w%dyn%div(:, 2) = w%dyn%div(:, 2) + dd
      w%dyn%phi(:, 1) = w%dyn%phi(:, 1) + p1; w%dyn%phi(:, 2) = w%dyn%phi(:, 2) + p1
    end subroutine add_flow
  end function planet_brush

end module planet
