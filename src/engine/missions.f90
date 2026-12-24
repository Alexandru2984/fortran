!> Missions: a fixed start, a few moves and a goal that the model itself measures.
!> Some goals are reached (snow in Cairo), others are kept until the end (no storm in Manila).
module missions
  use kinds
  use spectral
  use planet
  use scenarios, only: scenario_start
  use analysis, only: flight, plan_flight
  implicit none
  private

  integer, parameter, public :: N_MISSIONS = 7
  integer, parameter :: WIND_NEAR = 1, RAIN_AT = 2, SNOW_AT = 3, RAIN_IN = 4, LAP = 5, FLIGHT_TIME = 6, ICE = 7
  integer, parameter, public :: RUNNING = 0, WON = 1, LOST = 2

  type, public :: mission
    character(12) :: key
    character(40) :: title(N_LANGS)
    character(200) :: brief(N_LANGS)
    character(40) :: tools                 !< names of the tools allowed, with a blank around each
    integer :: measure
    logical :: keep                        !< true: stay below the target to the end; false: reach it
    real(dp) :: target
    character(8) :: unit
    integer :: decimals
    integer :: scenario
    integer(i8) :: seed
    integer :: days, moves, par
    real(dp) :: reach                      !< largest tool radius in km
    character(12) :: place(N_LANGS)
    real(dp) :: lat, lon
  end type mission

  type, public :: attempt
    integer :: mission = 0                 !< 0: this planet is not on a mission
    integer :: start = 0                   !< tick of the start
    integer :: moves = 0
    integer :: state = RUNNING
    real(dp) :: value = 0.0_dp
    real(dp) :: first = 0.0_dp                  !< its value at the start
  end type attempt

  type(mission), parameter, public :: MISSIONS_LIST(N_MISSIONS) = [ &
    mission('sahara', [character(40) :: 'Rain for the Sahara', 'Ploaie în Sahara'], &
      [character(200) :: &
      'The marked part of the desert gets two millimetres in this January week. Bring it ten.', &
      'Partea marcată din deșert primește doi milimetri în săptămâna asta de ianuarie. Adu-i zece.'], &
      ' low high jet wet raise ', RAIN_IN, .false., 10.0_dp, 'mm', 1, 1, 1_i8, 7, 3, 2, 2000.0_dp, &
      [character(12) :: 'Sahara', 'Sahara'], 23.0_dp, 12.0_dp), &
    mission('flight', [character(40) :: 'Tailwind to New York', 'Vânt din spate spre New York'], &
      [character(200) :: &
      'London to New York means flying into the wind. Turn the wind around, so that the trip takes 5 hours and 30 minutes.', &
      'De la Londra la New York zbori împotriva vântului. Întoarce vântul, ca drumul să dureze 5 ore și 30 de minute.'], &
      ' high low cold heat ', FLIGHT_TIME, .false., 5.5_dp, 'h', 2, 1, 1_i8, 3, 4, 3, 2000.0_dp, &
      [character(12) :: '', ''], 0.0_dp, 0.0_dp), &
    mission('london', [character(40) :: 'A dry week in London', 'O săptămână uscată la Londra'], &
      [character(200) :: &
      'Seven days, one garden party after another. Let no more than one millimetre of rain fall.', &
      'Șapte zile cu petreceri în grădină. Nu lăsa să cadă mai mult de un milimetru de ploaie.'], &
      ' high low jet ', RAIN_AT, .true., 1.0_dp, 'mm', 2, 1, 2_i8, 7, 3, 2, 2000.0_dp, &
      [character(12) :: 'London', 'Londra'], 51.5_dp, 0.0_dp), &
    mission('typhoon', [character(40) :: 'Turn the typhoon away', 'Întoarce taifunul din drum'], &
      [character(200) :: &
      'In three days a typhoon will cross Taiwan. Keep the wind within 400 km of Taipei below 40 m/s for five days.', &
      'Peste trei zile un taifun trece peste Taiwan. Cinci zile, pe o rază de 400 km de Taipei, ține vântul sub 40 m/s.'], &
      ' high low jet cold dry ', WIND_NEAR, .true., 40.0_dp, 'm/s', 0, 3, 22_i8, 5, 3, 1, 1500.0_dp, &
      [character(12) :: 'Taipei', 'Taipei'], 25.0_dp, 121.5_dp), &
    mission('thaw', [character(40) :: 'Stop the ice age', 'Oprește era glaciară'], &
      [character(200) :: &
      'Every ten days the ice takes another two percent of this planet. Push it back to 64% within a month.', &
      'La fiecare zece zile gheața mai ocupă două procente din planetă. Împinge-o înapoi la 64% într-o lună.'], &
      ' heat low volcano wet jet ', ICE, .false., 64.0_dp, '%', 1, 5, 1_i8, 30, 6, 5, 3000.0_dp, &
      [character(12) :: '', ''], 0.0_dp, 0.0_dp), &
    mission('balloon', [character(40) :: 'Around the world', 'În jurul lumii'], &
      [character(200) :: &
      'Release one balloon and get it once around the planet in ten days.', &
      'Lansează un singur balon și du-l o dată în jurul planetei în zece zile.'], &
      ' balloon jet high low ', LAP, .false., 360.0_dp, 'degrees', 0, 1, 1_i8, 10, 4, 3, 2000.0_dp, &
      [character(12) :: '', ''], 0.0_dp, 0.0_dp), &
    mission('cairo', [character(40) :: 'Snow in Cairo', 'Zăpadă la Cairo'], &
      [character(200) :: &
      'Cover a fifth of the ground around Cairo with snow within a week. The cold has to come with the wind.', &
      'Într-o săptămână, acoperă cu zăpadă o cincime din uscatul din jurul Cairoului. Frigul trebuie adus de vânt.'], &
      ' high low jet wet ', SNOW_AT, .false., 20.0_dp, '%', 0, 1, 1_i8, 7, 5, 4, 1500.0_dp, &
      [character(12) :: 'Cairo', 'Cairo'], 30.0_dp, 31.2_dp) ]

  !> The start of a mission in single precision. The climates in the scenario library depend
  !> on the compiler that spun them up; a puzzle must be the same everywhere.
  type :: level
    character(12) :: key = ''
    integer :: ticks = 0, next_id = 0
    integer(i8) :: rng = 0
    complex(sp) :: spec(NSPEC, 7)
    real(sp) :: grid(NLON, NLAT, 7)
    type(storm) :: storms(MAX_STORMS)
  end type level
  type(level), allocatable, save :: levels(:)
  character(4), parameter :: MAGIC = 'FWM1'

  public :: mission_index, mission_begin, mission_allows, mission_judge, missions_pack, missions_load

contains

  pure integer function mission_index(key) result(k)
    character(*), intent(in) :: key
    do k = 1, N_MISSIONS
      if (MISSIONS_LIST(k)%key == key) return
    end do
    k = 0
  end function mission_index

  !> Set the planet up for mission k.
  subroutine mission_begin(k, w, a)
    integer, intent(in) :: k
    type(world), intent(inout) :: w
    type(attempt), intent(out) :: a
    call scenario_start(w, MISSIONS_LIST(k)%scenario, MISSIONS_LIST(k)%seed)
    associate (l => levels(k))
      w%ticks = l%ticks; w%next_id = l%next_id; w%rng = l%rng; w%storms = l%storms
      w%dyn%vor = l%spec(:, 1:2); w%dyn%div = l%spec(:, 3:4); w%dyn%phi = l%spec(:, 5:6); w%dyn%fresh = .false.
      w%stirring = l%spec(:, 7)
      w%ta = l%grid(:, :, 1); w%ts = l%grid(:, :, 2); w%q = l%grid(:, :, 3); w%rain = l%grid(:, :, 4)
      w%cloud = l%grid(:, :, 5); w%ash = l%grid(:, :, 6); w%ice = l%grid(:, :, 7)
    end associate
    call planet_refresh(w)
    a = attempt(mission=k, start=w%ticks)
    call mission_judge(a, w, .false.)
    a%first = a%value
  end subroutine mission_begin

  !> Write the level file from the scenario library of this machine. Done by hand when a
  !> mission or the model changes; the tests then tell whether the missions still work.
  subroutine missions_pack(path, ok)
    character(*), intent(in) :: path
    logical, intent(out) :: ok
    type(world), allocatable :: w
    type(level), allocatable :: l
    integer :: k, n, unit, ios
    allocate (w, l)
    open (newunit=unit, file=path, access='stream', form='unformatted', status='replace', action='write', iostat=ios)
    if (ios == 0) write (unit, iostat=ios) MAGIC, N_MISSIONS, storage_size(l) / 8
    do k = 1, N_MISSIONS
      call scenario_start(w, MISSIONS_LIST(k)%scenario, MISSIONS_LIST(k)%seed)
      do n = 1, 2                          ! rain, clouds and storms of the seeded planet
        call planet_tick(w)
      end do
      l%key = MISSIONS_LIST(k)%key; l%ticks = w%ticks; l%next_id = w%next_id; l%rng = w%rng; l%storms = w%storms
      l%spec(:, 1:2) = cmplx(w%dyn%vor, kind=sp); l%spec(:, 3:4) = cmplx(w%dyn%div, kind=sp)
      l%spec(:, 5:6) = cmplx(w%dyn%phi, kind=sp); l%spec(:, 7) = cmplx(w%stirring, kind=sp)
      l%grid(:, :, 1) = real(w%ta, sp); l%grid(:, :, 2) = real(w%ts, sp); l%grid(:, :, 3) = real(w%q, sp)
      l%grid(:, :, 4) = real(w%rain, sp); l%grid(:, :, 5) = real(w%cloud, sp); l%grid(:, :, 6) = real(w%ash, sp)
      l%grid(:, :, 7) = real(w%ice, sp)
      if (ios == 0) write (unit, iostat=ios) l
    end do
    ok = ios == 0
    close (unit, iostat=ios)
  end subroutine missions_pack

  subroutine missions_load(path, ok)
    character(*), intent(in) :: path
    logical, intent(out) :: ok
    integer :: unit, ios, n, bytes
    character(4) :: m
    ok = .false.
    open (newunit=unit, file=path, access='stream', form='unformatted', status='old', action='read', iostat=ios)
    if (ios /= 0) return
    allocate (levels(N_MISSIONS))
    read (unit, iostat=ios) m, n, bytes
    if (ios == 0 .and. m == MAGIC .and. n == N_MISSIONS .and. bytes == storage_size(levels) / 8) then
      read (unit, iostat=ios) levels
      ok = ios == 0 .and. all(levels%key == MISSIONS_LIST%key)
    end if
    close (unit)
  end subroutine missions_load

  !> May this tool be used now? One balloon is enough for everybody.
  pure logical function mission_allows(a, w, tool, radius) result(ok)
    type(attempt), intent(in) :: a
    type(world), intent(in) :: w
    character(*), intent(in) :: tool
    real(dp), intent(in) :: radius
    type(mission) :: m
    m = MISSIONS_LIST(a%mission)
    ok = index(m%tools, ' ' // trim(tool) // ' ') > 0 .and. radius <= m%reach
    if (tool == 'balloon') ok = ok .and. .not. any(w%balloons%alive)
  end function mission_allows

  !> Measure the planet after a move or, with `ticked`, after an hour, and decide.
  subroutine mission_judge(a, w, ticked)
    type(attempt), intent(inout) :: a
    type(world), intent(in) :: w
    logical, intent(in) :: ticked
    type(mission) :: m
    type(flight), allocatable :: f
    real(dp) :: x, area
    integer :: i, j
    if (a%mission == 0 .or. a%state /= RUNNING) return
    m = MISSIONS_LIST(a%mission)
    select case (m%measure)
    case (WIND_NEAR)
      do j = 1, NLAT
        if (abs(lat(j) - m%lat * DEG) > 0.07_dp) cycle
        do i = 1, NLON
          if (distance_km(w, m%lat * DEG, m%lon * DEG, lat(j), lon(i)) < 400.0_dp) &
            a%value = max(a%value, hypot(w%u(i, j), w%v(i, j)))
        end do
      end do
    case (RAIN_AT)
      if (ticked) a%value = a%value + sample(w%rain, m%lat * DEG, modulo(m%lon, 360.0_dp) * DEG)
    case (SNOW_AT)
      a%value = 100.0_dp * sample(w%ice, m%lat * DEG, m%lon * DEG)
    case (RAIN_IN)
      x = 0.0_dp; area = 0.0_dp
      do j = 1, NLAT
        if (abs(lat(j) / DEG - m%lat) > 5.0_dp) cycle
        do i = 1, NLON
          if (abs(lon(i) / DEG - m%lon) > 13.0_dp) cycle
          x = x + coslat(j) * w%rain(i, j); area = area + coslat(j)
        end do
      end do
      if (ticked) a%value = a%value + x / area
    case (LAP)
      a%value = maxval(merge(abs(w%balloons%turned), 0.0_dp, w%balloons%alive))
    case (ICE)
      a%value = 100.0_dp * area_mean(w%ice)
    case (FLIGHT_TIME)
      allocate (f)
      call plan_flight(w, 51.5_dp, -0.5_dp, 40.6_dp, -73.8_dp, f)
      a%value = f%best_h
    end select
    if (m%keep) then
      if (a%value > m%target) then
        a%state = LOST
      else if (w%ticks - a%start >= 24 * m%days) then
        a%state = WON
      end if
    else
      if (merge(a%value <= m%target, a%value >= m%target, m%measure >= FLIGHT_TIME)) then
        a%state = WON
      else if (w%ticks - a%start >= 24 * m%days) then
        a%state = LOST
      end if
    end if
  end subroutine mission_judge

end module missions
