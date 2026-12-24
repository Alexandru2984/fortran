!> The catalogue of starting points. Climates need months of model time to settle, so
!> they are spun up once at build time (tools/spinup) and loaded from a file at start-up.
module scenarios
  use kinds
  use spectral
  use shallow_water
  use planet
  implicit none
  private

  type, public :: catalogue_entry
    character(24) :: key
    character(40) :: title(N_LANGS)
    character(200) :: blurb(N_LANGS)
  end type catalogue_entry

  type(catalogue_entry), parameter, public :: CATALOGUE(N_SCENARIOS) = [ &
    catalogue_entry('earth-january', [character(40) :: 'Earth, January', 'Pământ, ianuarie'], &
      [character(200) :: &
      'Northern winter with real coastlines and relief. Strong westerlies, storms crossing the Atlantic and Pacific.', &
      'Iarnă în emisfera nordică, cu relief real. Vânturi puternice de vest și furtuni peste Atlantic și Pacific.']), &
    catalogue_entry('earth-july', [character(40) :: 'Earth, July', 'Pământ, iulie'], &
      [character(200) :: &
      'Northern summer. The jet weakens and retreats north while the Southern Ocean roars.', &
      'Vară în emisfera nordică. Curentul-jet slăbește și se retrage spre nord, iar Oceanul Sudic urlă.']), &
    catalogue_entry('typhoon', [character(40) :: 'Typhoon season', 'Sezonul taifunurilor'], &
      [character(200) :: &
      'One cyclone heads for the Philippine Sea, another for Florida. Both live off warm water and die on land.', &
      'Un ciclon se îndreaptă spre Marea Filipinelor, altul spre Florida. Ambele trăiesc din apa caldă și mor pe uscat.']), &
    catalogue_entry('eruption', [character(40) :: 'Toba erupts again', 'Toba erupe din nou'], &
      [character(200) :: &
      'A supervolcano in Sumatra loads the air with ash. The cloud drifts around the tropics and shades the ground.', &
      'Un supervulcan din Sumatra încarcă aerul cu cenușă. Norul plutește în jurul tropicelor și umbrește solul.']), &
    catalogue_entry('snowball', [character(40) :: 'Snowball Earth', 'Pământul înghețat'], &
      [character(200) :: &
      'The ice is closing in on the equator. Carbon dioxide holds it back, only a brighter sun melts it.', &
      'Gheața se apropie de ecuator. Dioxidul de carbon o ține pe loc, dar numai un soare mai puternic o topește.']), &
    catalogue_entry('mars', [character(40) :: 'Mars, dust season', 'Marte, sezonul prafului'], &
      [character(200) :: &
      'Real Martian relief, a third of the gravity and a dust storm spreading from Hellas.', &
      'Relieful adevărat de pe Marte, o treime din gravitație și o furtună de praf care se întinde din Hellas.']), &
    catalogue_entry('jupiter', [character(40) :: 'Jupiter', 'Jupiter'], &
      [character(200) :: &
      'Alternating jets on a planet that turns in ten hours, with a red spot rolling between two of them.', &
      'Curenți-jet alternanți pe o planetă care se rotește în zece ore, cu o pată roșie prinsă între doi dintre ei.']), &
    catalogue_entry('eyeball', [character(40) :: 'Tidally locked world', 'Planeta cu o față la soare'], &
      [character(200) :: &
      'One side always faces the star, as may be the case for TRAPPIST-1e. One warm sea on a frozen planet.', &
      'O parte privește mereu spre stea, poate ca pe TRAPPIST-1e. O singură mare caldă pe o planetă înghețată.']), &
    catalogue_entry('aquaplanet', [character(40) :: 'Ocean planet', 'Planeta ocean'], &
      [character(200) :: &
      'Earth without continents at equinox. The cleanest place to see how rotation makes the jets.', &
      'Pământul fără continente, la echinocțiu. Aici se vede cel mai bine cum rotația creează curenții-jet.']), &
    catalogue_entry('rossby', [character(40) :: 'Rossby-Haurwitz wave', 'Unda Rossby-Haurwitz'], &
      [character(200) :: &
      'The four-lobed wave used since 1992 to test atmosphere models. No weather, just mathematics.', &
      'Unda cu patru lobi cu care se testează modelele atmosferei din 1992. Fără vreme, doar matematică.']) ]

  integer, parameter :: MAGIC = 826889030, VERSION = 3
  type(world), allocatable, save :: library(:)
  logical, public, protected :: library_ready = .false.

  public :: scenario_index, scenario_start, scenario_spinup, library_save, library_load

contains

  integer function scenario_index(key) result(k)
    character(*), intent(in) :: key
    do k = 1, N_SCENARIOS
      if (CATALOGUE(k)%key == key) return
    end do
    k = 0
  end function scenario_index

  !> Copy a ready-made starting point into `w`.
  subroutine scenario_start(w, k, seed)
    type(world), intent(inout) :: w
    integer, intent(in) :: k
    integer(i8), intent(in) :: seed
    w = library(k)
    w%rng = seed
    if (w%rng == 0) w%rng = 88172645463325252_i8
  end subroutine scenario_start

  pure type(body) function make_body(k) result(b)
    integer, intent(in) :: k
    b%key = CATALOGUE(k)%key
    select case (b%key)
    case ('earth-january'); b%decl = -21.0_dp
    case ('earth-july');    b%decl = 21.0_dp
    case ('typhoon');       b%decl = 6.0_dp
    case ('eruption');      b%decl = 0.0_dp
    case ('snowball');      b%decl = 0.0_dp; b%solar = 1270.0_dp; b%co2 = 120.0_dp
      b%olr_a = 197.0_dp + 5.35_dp * log(420.0_dp / 120.0_dp)
    case ('aquaplanet');    b%surface = SURF_WATER
    case ('mars')
      b%surface = SURF_MARS; b%moist = .false.
      b%radius = 3.3895e6_dp; b%omega = 7.088e-5_dp; b%grav = 3.71_dp; b%depth = 9000.0_dp
      b%solar = 590.0_dp; b%decl = -20.0_dp; b%co2 = 6.0_dp
      b%olr_a = 228.0_dp; b%olr_b = 2.0_dp; b%nsub = 6; b%stir = 0.8_dp
      b%relax_days = 4.0_dp; b%drag_days = 5.0_dp; b%lapse = 2.5e-3_dp
    case ('jupiter')
      b%surface = SURF_GAS; b%thermo = .false.; b%moist = .false.
      b%radius = 7.1492e7_dp; b%omega = 1.7585e-4_dp; b%grav = 24.79_dp; b%depth = 20000.0_dp
      b%solar = 50.3_dp; b%decl = 3.1_dp; b%co2 = 0.0_dp
      b%tick = 7200.0_dp; b%nsub = 4; b%drag_days = 0.0_dp; b%stir = 0.02_dp; b%hyper_hours = 60.0_dp
    case ('eyeball')
      b%surface = SURF_WATER; b%locked = .true.
      b%radius = 5.86e6_dp; b%omega = 2.0_dp * PI / (6.10_dp * DAY); b%grav = 8.0_dp
      b%solar = 900.0_dp; b%olr_a = 215.0_dp; b%stir = 0.5_dp; b%drag_days = 4.0_dp; b%relax_days = 0.8_dp
    case ('rossby')
      b%surface = SURF_GAS; b%thermo = .false.; b%moist = .false.
      b%depth = 9523.0_dp; b%drag_days = 0.0_dp; b%stir = 0.0_dp; b%hyper_hours = 24.0_dp; b%nsub = 6
    end select
  end function make_body

  !> Build a scenario from rest and let it settle.
  subroutine scenario_spinup(w, k, only_days)
    type(world), intent(inout) :: w
    integer, intent(in) :: k
    integer, intent(in), optional :: only_days   !< shorten the run (for experiments)
    integer :: n, days
    logical :: ok
    type(dials) :: keep

    w = world()
    w%b = make_body(k)
    w%scenario = k
    days = 120
    select case (w%b%key)
    case ('mars');     call planet_blank(w, -35.0_dp, -95.0_dp); days = 60
    case ('snowball'); call planet_blank(w, 8.0_dp, -55.0_dp); days = 90
    case ('eyeball');  call planet_blank(w, 5.0_dp, -35.0_dp); call warm_dayside(w); days = 80
    case ('jupiter');  call planet_blank(w, 0.0_dp, 0.0_dp); call jupiter_flow(w); days = 0
    case ('rossby');   call planet_blank(w, 15.0_dp, 15.0_dp); call rossby_flow(w); days = 0
    case default;      call planet_blank(w, 28.0_dp, -28.0_dp)
    end select

    if (present(only_days)) days = min(days, only_days)
    do n = 1, nint(days * DAY / w%b%tick)
      call planet_tick(w)
    end do

    select case (w%b%key)
    case ('typhoon')
      ok = planet_brush(w, 'low', 10.0_dp, 150.0_dp, 600.0_dp, 0.85_dp)
      ok = planet_brush(w, 'low', 12.0_dp, -42.0_dp, 600.0_dp, 0.85_dp)
      w%pin_lat = 25.03_dp; w%pin_lon = 121.56_dp
    case ('eruption')
      ok = planet_brush(w, 'volcano', 2.6_dp, 98.8_dp, 700.0_dp, 1.0_dp)
      ok = planet_brush(w, 'volcano', 2.6_dp, 98.8_dp, 700.0_dp, 1.0_dp)
      w%pin_lat = 1.35_dp; w%pin_lon = 103.82_dp
    case ('mars')
      ok = planet_brush(w, 'volcano', -42.0_dp, 70.0_dp, 1000.0_dp, 0.35_dp)
      w%pin_lat = 18.65_dp; w%pin_lon = -133.8_dp
    case ('jupiter'); w%pin_lat = -22.0_dp; w%pin_lon = 0.0_dp
    case ('eyeball', 'aquaplanet', 'rossby'); w%pin_lat = 0.0_dp; w%pin_lon = 0.0_dp
    end select

    keep = w%d
    w%ticks = 0; w%hist_n = 0; w%next_id = 1
    w%storms = storm(); w%balloons = balloon()
    w%d = keep
    call planet_refresh(w)
    call planet_set_pin(w, w%pin_lat, w%pin_lon)
  end subroutine scenario_spinup

  subroutine warm_dayside(w)
    type(world), intent(inout) :: w
    integer :: i, j
    do j = 1, NLAT
      do i = 1, NLON
        w%ta(i, j) = -45.0_dp + 65.0_dp * max(0.0_dp, coslat(j) * cos(lon(i)))
      end do
    end do
    w%ts = w%ta
    w%q = 0.75_dp * qsat(w%ta)
  end subroutine warm_dayside

  !> Zonal jets shaped like the cloud-top winds of Jupiter, plus one large anticyclone.
  subroutine jupiter_flow(w)
    type(world), intent(inout) :: w
    real(dp), dimension(NLON, NLAT) :: u, v, g
    complex(dp), dimension(NSPEC) :: vor, div, dv
    real(dp) :: la, prof, x
    integer :: i, j
    v = 0.0_dp
    do j = 1, NLAT
      la = lat(j) / DEG
      prof = 95.0_dp * exp(-((abs(la) - 7.0_dp) / 5.0_dp)**2) + 55.0_dp * exp(-(la / 6.0_dp)**2) &
             + 38.0_dp * cos(la * 2.0_dp * PI / 20.0_dp) * exp(-(la / 48.0_dp)**2) * merge(1.0_dp, 0.0_dp, abs(la) > 12.0_dp)
      u(:, j) = prof * min(1.0_dp, coslat(j) / 0.35_dp)
      ! Dark belts and bright zones: a passive dye, shown as the colour of the clouds.
      w%ta(:, j) = 50.0_dp + 40.0_dp * sin(la * 2.0_dp * PI / 20.0_dp) * exp(-(la / 60.0_dp)**2)
    end do
    call analyse_curl_div(u, v, w%b%radius, vor, div)
    do j = 1, NLAT
      do i = 1, NLON
        x = modulo(lon(i) / DEG + 180.0_dp, 360.0_dp) - 180.0_dp
        g(i, j) = exp(-((lat(j) / DEG + 22.0_dp) / 7.0_dp)**2 - (x / 11.0_dp)**2)
        w%ta(i, j) = w%ta(i, j) * (1.0_dp - g(i, j)) + 100.0_dp * g(i, j)
      end do
    end do
    call analyse(g * 2.6e-5_dp, dv); dv(1) = (0.0_dp, 0.0_dp)
    w%dyn%vor(:, 2) = vor + dv
    call balanced_height(w, w%dyn%vor(:, 2), w%dyn%phi(:, 2))
  end subroutine jupiter_flow

  subroutine rossby_flow(w)
    type(world), intent(inout) :: w
    real(dp), parameter :: KW = 7.848e-6_dp
    real(dp), dimension(NLON, NLAT) :: u, v
    complex(dp), dimension(NSPEC) :: div
    integer :: i, j
    do j = 1, NLAT
      do i = 1, NLON
        u(i, j) = w%b%radius * KW * (coslat(j) + coslat(j)**3 * (4 * mu(j)**2 - coslat(j)**2) * cos(4 * lon(i)))
        v(i, j) = -w%b%radius * KW * 4 * coslat(j)**3 * mu(j) * sin(4 * lon(i))
        w%ta(i, j) = 50.0_dp + 50.0_dp * mu(j)
      end do
    end do
    call analyse_curl_div(u, v, w%b%radius, w%dyn%vor(:, 2), div)
    call balanced_height(w, w%dyn%vor(:, 2), w%dyn%phi(:, 2))
  end subroutine rossby_flow

  ! ---------------------------------------------------------------- storage

  subroutine library_save(path, worlds)
    character(*), intent(in) :: path
    type(world), intent(in) :: worlds(:)
    integer :: unit, k
    open (newunit=unit, file=path, access='stream', form='unformatted', status='replace', action='write')
    write (unit) MAGIC, VERSION, size(worlds), NLON, NLAT, MT
    do k = 1, size(worlds)
      associate (w => worlds(k))
        write (unit) w%dyn%vor, w%dyn%div, w%dyn%phi, w%stirring, w%d%rotation, w%d%sun, w%d%co2, w%d%decl, w%d%storminess, &
          w%ta, w%ts, w%q, w%rain, w%cloud, w%ash, w%ice, w%pin_lat, w%pin_lon
      end associate
    end do
    close (unit)
  end subroutine library_save

  subroutine library_load(path, ok)
    character(*), intent(in) :: path
    logical, intent(out) :: ok
    integer :: unit, k, h(6), ios
    ok = .false.
    if (.not. allocated(library)) allocate (library(N_SCENARIOS))
    open (newunit=unit, file=path, access='stream', form='unformatted', status='old', action='read', iostat=ios)
    if (ios /= 0) return
    read (unit, iostat=ios) h
    if (ios == 0 .and. all(h == [MAGIC, VERSION, N_SCENARIOS, NLON, NLAT, MT])) then
      do k = 1, N_SCENARIOS
        associate (w => library(k))
          w%b = make_body(k); w%scenario = k
          read (unit, iostat=ios) w%dyn%vor, w%dyn%div, w%dyn%phi, w%stirring, w%d%rotation, w%d%sun, w%d%co2, w%d%decl, &
            w%d%storminess, w%ta, w%ts, w%q, w%rain, w%cloud, w%ash, w%ice, w%pin_lat, w%pin_lon
          if (ios /= 0) exit
          w%dyn%fresh = .false.
          call set_surface(w)
          call planet_refresh(w)
          call planet_set_pin(w, w%pin_lat, w%pin_lon)
        end associate
      end do
      ok = ios == 0
    end if
    close (unit)
    library_ready = ok
  end subroutine library_load

end module scenarios
