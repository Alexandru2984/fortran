!> Turns model state into what goes over the wire: compact binary frames for the map and
!> JSON for everything that is read as numbers.
!>
!> Frame layout: "FWX1", int32 length of the JSON header, the header padded with blanks
!> to a multiple of four, then the layers it lists, row by row from north to south.
!> A stored integer q means the value a + b * q.
module frames
  use kinds
  use spectral
  use planet
  use scenarios
  use contours
  use analysis
  use chart
  use textbuf
  use names
  use missions
  implicit none
  private

  character(5), parameter :: SURFACES(4) = [character(5) :: 'earth', 'water', 'mars', 'gas']

  public :: build_frame, build_terrain, build_catalogue, build_point, build_analysis, build_flight, build_forecast

contains

  !> Longitude in -180..180.
  elemental real(dp) function east(lo)
    real(dp), intent(in) :: lo
    east = modulo(lo + 180.0_dp, 360.0_dp) - 180.0_dp
  end function east

  subroutine open_frame(o, meta)
    type(text), intent(inout) :: o
    type(text), intent(inout) :: meta
    do while (mod(meta%n, 4) /= 0)
      call meta%put(' ')
    end do
    call o%put('FWX1'); call o%raw32(int(meta%n, int32)); call o%put(meta%s(1:meta%n))
  end subroutine open_frame

  !> Quantisation of a layer: offset and step, with the description for the header.
  subroutine describe(meta, id, wide, g, a, b, first)
    type(text), intent(inout) :: meta
    character(*), intent(in) :: id
    logical, intent(in) :: wide, first
    real(dp), intent(in) :: g(NLON, NLAT)
    real(dp), intent(out) :: a, b
    real(dp) :: lo, hi
    lo = minval(g); hi = maxval(g)
    a = 0.5_dp * (lo + hi)
    b = max(1.0e-6_dp, (hi - lo) / merge(65000.0_dp, 250.0_dp, wide))
    if (.not. first) call meta%put(',')
    call meta%put('{'); call meta%kv_str('id', id); call meta%kv_str('t', merge('i16', 'i8 ', wide))
    call meta%kv_num('a', a, 5)
    call meta%key('b'); call exact(meta, b); call meta%put('}')
    ! The reader sees the printed offset, so quantise against the same rounded number.
    a = anint(a * 1.0e5_dp) * 1.0e-5_dp
  end subroutine describe

  !> A small positive number in scientific notation with enough digits to be harmless.
  subroutine exact(t, x)
    type(text), intent(inout) :: t
    real(dp), intent(in) :: x
    character(24) :: c
    write (c, '(es16.9e2)') x
    call t%put(trim(adjustl(c)))
  end subroutine exact

  subroutine put_layer(o, wide, g, a, b)
    type(text), intent(inout) :: o
    logical, intent(in) :: wide
    real(dp), intent(in) :: g(NLON, NLAT), a, b
    if (wide) then
      call o%raw_i16(int(nint(min(32000.0_dp, max(-32000.0_dp, (g - a) / b))), int16))
    else
      call o%raw_i8(int(nint(min(126.0_dp, max(-126.0_dp, (g - a) / b))), int8))
    end if
  end subroutine put_layer

  subroutine put_state(m, w)
    type(text), intent(inout) :: m
    type(world), intent(in) :: w
    type(centre) :: c(MAX_CENTRES)
    type(line_set), allocatable :: l
    real(dp) :: speed(MAX_LINES)
    integer :: k, n, p
    logical :: first

    call m%put('{"v":1'); call m%kv_int('nlon', NLON); call m%kv_int('nlat', NLAT)
    call m%kv_str('scenario', w%b%key); call m%kv_str('title', CATALOGUE(w%scenario)%title(LANG_EN))
    call m%kv_str('surface', SURFACES(w%b%surface))
    call m%kv_int('tick', w%ticks); call m%kv_num('hours', w%ticks * w%b%tick / 3600.0_dp, 1)
    call m%kv_num('depth', w%b%depth, 0); call m%kv_num('radius', w%b%radius / 1000.0_dp, 0)
    call m%key('dials'); call m%put('{')
    call m%kv_num('rotation', w%d%rotation, 2); call m%kv_num('sun', w%d%sun, 2); call m%kv_num('co2', w%d%co2, 0)
    call m%kv_num('decl', w%d%decl, 1); call m%kv_num('storminess', w%d%storminess, 2); call m%put('}')
    call m%key('stats'); call m%put('{')
    call m%kv_num('temp', area_mean(w%ta - merge(w%b%lapse, 0.0_dp, w%b%thermo) * max(0.0_dp, w%oro)), 2)
    call m%kv_num('wind', sqrt(maxval(w%u**2 + w%v**2)), 1); call m%kv_num('rain', 24 * area_mean(w%rain), 2)
    call m%kv_num('ice', 100 * area_mean(w%ice), 1); call m%kv_num('cloud', 100 * area_mean(w%cloud), 0)
    call m%kv_num('ash', area_mean(w%ash), 3); call m%put('}')

    call m%key('storms'); call m%put('['); first = .true.
    do k = 1, MAX_STORMS
      associate (s => w%storms(k))
        if (.not. s%alive) cycle
        if (.not. first) call m%put(',')
        first = .false.
        call m%put('{'); call m%kv_int('id', s%id); call m%kv_str('name', model_name(s%name))
        call m%kv_num('lat', s%lat / DEG, 1); call m%kv_num('lon', east(s%lon / DEG), 1); call m%kv_num('z', w%b%depth + s%z, 0)
        call m%kv_num('depth', s%depth, 0); call m%kv_num('wind', s%wind, 1); call m%kv_num('peak', s%peak, 1)
        call m%kv_int('age', nint(s%age * w%b%tick / 3600.0_dp)); call put_track(m, s%tlat, s%tlon, s%n); call m%put('}')
      end associate
    end do
    call m%put(']')

    call find_centres(w, c, n)
    call m%key('centres'); call m%put('[')
    do k = 1, n
      if (k > 1) call m%put(',')
      call m%put('{'); call m%kv_int('h', merge(1, 0, c(k)%high)); call m%kv_num('lat', c(k)%lat, 1)
      call m%kv_num('lon', east(c(k)%lon), 1); call m%kv_num('z', w%b%depth + c(k)%z, 0); call m%put('}')
    end do
    call m%put(']')

    allocate (l)
    call find_fronts(w, l, speed)
    call m%key('fronts'); call m%put('[')
    do k = 1, min(24, l%nlines)
      if (k > 1) call m%put(',')
      call m%put('{'); call m%kv_int('cold', merge(1, 0, speed(k) > 0)); call m%kv_int('side', heading(k))
      call m%key('pts'); call m%put('[')
      do p = l%first(k), l%first(k + 1) - 1
        if (p > l%first(k)) call m%put(',')
        call m%num(real(l%la(p), dp), 1); call m%put(','); call m%num(real(l%lo(p), dp), 1)
      end do
      call m%put(']}')
    end do
    call m%put(']')

    call m%key('balloons'); call m%put('['); first = .true.
    do k = 1, MAX_BALLOONS
      associate (b => w%balloons(k))
        if (.not. b%alive) cycle
        if (.not. first) call m%put(',')
        first = .false.
        call m%put('{'); call m%kv_int('id', b%id); call m%kv_num('lat', b%lat / DEG, 1); call m%kv_num('lon', east(b%lon / DEG), 1)
        call m%kv_num('km', b%dist, 0); call m%kv_num('turns', b%turned / 360.0_dp, 2)
        call m%kv_num('hours', b%ticks * w%b%tick / 3600.0_dp, 0); call put_track(m, b%tlat, b%tlon, b%n); call m%put('}')
      end associate
    end do
    call m%put(']')
    call m%key('pin'); call m%put('{'); call m%kv_num('lat', w%pin_lat, 2); call m%kv_num('lon', w%pin_lon, 2); call m%put('}')

  contains

    !> The side a front moves to, seen along its points: 1 left, -1 right. Cold fronts
    !> move towards the warm air, warm fronts towards the cold air.
    integer function heading(k) result(s)
      integer, intent(in) :: k
      integer :: i
      real(dp) :: dx, dy, d, warm, c
      warm = 0.0_dp
      do i = l%first(k), l%first(k + 1) - 2
        c = cos(l%la(i) * DEG)
        dx = (l%lo(i + 1) - l%lo(i)) * c; dy = l%la(i + 1) - l%la(i)
        d = max(1.0e-3_dp, hypot(dx, dy)) / 3.0_dp
        warm = warm + sample(w%ta, (l%la(i) + dx / d) * DEG, (l%lo(i) - dy / d / max(0.1_dp, c)) * DEG) &
               - sample(w%ta, (l%la(i) - dx / d) * DEG, (l%lo(i) + dy / d / max(0.1_dp, c)) * DEG)
      end do
      s = merge(1, -1, (warm > 0.0_dp) .eqv. (speed(k) > 0.0_dp))
    end function heading
  end subroutine put_state

  subroutine put_track(m, la, lo, n)
    type(text), intent(inout) :: m
    real(sp), intent(in) :: la(:), lo(:)
    integer, intent(in) :: n
    integer :: k
    call m%key('track'); call m%put('[')
    do k = 1, n
      if (k > 1) call m%put(',')
      call m%num(real(la(k), dp), 1); call m%put(','); call m%num(real(lo(k), dp), 1)
    end do
    call m%put(']')
  end subroutine put_track

  !> The map: height, wind and one field to colour, plus the difference from the twin.
  subroutine build_frame(w, field, o, twin, job)
    type(world), intent(in) :: w
    integer, intent(in) :: field
    type(text), intent(inout) :: o
    type(world), intent(in), optional :: twin
    type(attempt), intent(in), optional :: job
    type(text) :: m
    real(dp), allocatable :: g(:, :, :)
    real(dp) :: a(5), b(5)
    real(sp) :: lo, hi
    integer :: k, n
    logical, parameter :: WIDE(5) = [.true., .false., .false., .true., .true.]
    character(7), parameter :: STATES(0:2) = [character(7) :: 'running', 'won', 'lost']
    character(4), parameter :: IDS(5) = [character(4) :: 'z', 'u', 'v', 'f', 'd']

    call m%reset(120000); call o%reset(200000)
    allocate (g(NLON, NLAT, 5))
    g(:, :, 1) = w%b%depth + w%z; g(:, :, 2) = w%u; g(:, :, 3) = w%v
    call field_values(w, field, g(:, :, 4))
    n = 4
    call put_state(m, w)
    if (present(twin)) then
      n = 5
      g(:, :, 5) = w%z - twin%z
      call m%kv_num('twin_rms', sqrt(area_mean(g(:, :, 5)**2)), 2)
    end if
    if (present(job)) then
      if (job%mission > 0) then
        associate (d => MISSIONS_LIST(job%mission))
          call m%key('mission'); call m%put('{'); call m%kv_str('key', trim(d%key))
          call m%kv_str('state', trim(STATES(job%state))); call m%kv_num('value', job%value, 2)
          call m%kv_num('first', job%first, 2)
          call m%kv_int('moves', job%moves); call m%kv_int('hour', w%ticks - job%start); call m%put('}')
        end associate
      end if
    end if
    call m%kv_str('field', FIELDS(field)%key)
    call field_range(w, field, g(:, :, 4), lo, hi)
    call m%key('range'); call m%nums(real([lo, hi], dp), 3)
    call m%key('layers'); call m%put('[')
    do k = 1, n
      call describe(m, trim(IDS(k)), WIDE(k), g(:, :, k), a(k), b(k), k == 1)
    end do
    call m%put(']}')
    call open_frame(o, m)
    do k = 1, n
      call put_layer(o, WIDE(k), g(:, :, k), a(k), b(k))
    end do
  end subroutine build_frame

  subroutine build_terrain(w, o)
    type(world), intent(in) :: w
    type(text), intent(inout) :: o
    type(text) :: m
    real(dp) :: a(3), b(3)
    call m%reset(2000); call o%reset(60000)
    call m%put('{"v":1'); call m%kv_str('surface', SURFACES(w%b%surface)); call m%key('layers'); call m%put('[')
    call describe(m, 'land', .false., w%land, a(1), b(1), .true.)
    call describe(m, 'oro', .true., w%oro, a(2), b(2), .false.)
    call describe(m, 'ice', .false., w%ice, a(3), b(3), .false.)
    call m%put(']}')
    call open_frame(o, m)
    call put_layer(o, .false., w%land, a(1), b(1)); call put_layer(o, .true., w%oro, a(2), b(2))
    call put_layer(o, .false., w%ice, a(3), b(3))
  end subroutine build_terrain

  !> Everything the client needs to know once: grid, scenarios, fields, cities.
  subroutine build_catalogue(lang, o)
    integer, intent(in) :: lang
    type(text), intent(inout) :: o
    integer :: k
    call o%reset(20000)
    call o%put('{'); call o%kv_int('nlon', NLON); call o%kv_int('nlat', NLAT); call o%kv_int('truncation', MT)
    call o%key('lat'); call o%nums(lat / DEG, 4)
    call o%key('scenarios'); call o%put('[')
    do k = 1, N_SCENARIOS
      if (k > 1) call o%put(',')
      call o%put('{'); call o%kv_str('key', CATALOGUE(k)%key); call o%kv_str('title', CATALOGUE(k)%title(lang))
      call o%kv_str('blurb', CATALOGUE(k)%blurb(lang)); call o%put('}')
    end do
    call o%put(']'); call o%key('fields'); call o%put('[')
    do k = 1, N_FIELDS
      if (k > 1) call o%put(',')
      call o%put('{'); call o%kv_str('key', FIELDS(k)%key); call o%kv_str('unit', FIELDS(k)%unit); call o%put('}')
    end do
    call o%put(']'); call o%key('cities'); call o%put('[')
    do k = 1, size(STATIONS)
      if (k > 1) call o%put(',')
      call o%put('{'); call o%kv_str('icao', STATIONS(k)%icao); call o%kv_str('name', STATIONS(k)%name(lang))
      call o%kv_num('lat', STATIONS(k)%lat, 2); call o%kv_num('lon', STATIONS(k)%lon, 2); call o%put('}')
    end do
    call o%put(']'); call o%key('missions'); call o%put('[')
    do k = 1, N_MISSIONS
      associate (m => MISSIONS_LIST(k))
        if (k > 1) call o%put(',')
        call o%put('{'); call o%kv_str('key', trim(m%key)); call o%kv_str('title', trim(m%title(lang)))
        call o%kv_str('brief', trim(m%brief(lang))); call o%kv_str('tools', trim(adjustl(m%tools)))
        call o%kv_int('keep', merge(1, 0, m%keep)); call o%kv_num('target', m%target, m%decimals)
        call o%kv_str('unit', trim(m%unit)); call o%kv_int('decimals', m%decimals); call o%kv_int('days', m%days)
        call o%kv_int('moves', m%moves); call o%kv_int('par', m%par); call o%kv_num('reach', m%reach, 0)
        if (m%lat /= 0.0_dp) then
          call o%kv_str('place', trim(m%place(lang))); call o%kv_num('lat', m%lat, 1); call o%kv_num('lon', m%lon, 1)
        end if
        call o%put('}')
      end associate
    end do
    call o%put(']'); call o%key('names'); call o%put('[')
    call words(FIRST); call o%put(','); call words(SECOND); call o%put(']}')

  contains

    subroutine words(list)
      character(*), intent(in) :: list(:)
      integer :: j
      call o%put('[')
      do j = 1, size(list)
        if (j > 1) call o%put(',')
        call o%put('"' // trim(list(j)) // '"')
      end do
      call o%put(']')
    end subroutine words
  end subroutine build_catalogue

  subroutine put_report(o, w, la, lo)
    type(text), intent(inout) :: o
    type(world), intent(in) :: w
    real(dp), intent(in) :: la, lo
    type(report) :: r
    r = point_report(w, la, lo)
    call o%kv_num('lat', la, 2); call o%kv_num('lon', lo, 2)
    ! What a planet does not have is left out: gas giants have no ground, Mars has no rain.
    if (w%b%thermo) then
      call o%kv_num('air', r%air, 1); call o%kv_num('surface', r%surface, 1)
    end if
    if (w%b%moist) then
      call o%kv_num('dew', r%dew, 1); call o%kv_num('humidity', r%humidity, 0)
      call o%kv_num('rain', r%rain, 2); call o%kv_num('cloud', 100 * r%cloud, 0); call o%kv_num('ice', 100 * r%ice, 0)
    end if
    call o%kv_num('height', r%height, 0)
    call o%kv_num('wind', r%wind, 1); call o%kv_num('from', r%from_deg, 0)
    call o%kv_num('ash', r%ash, 2)
    call o%kv_num('elevation', r%elevation, 0); call o%kv_num('land', r%land, 2)
  end subroutine put_report

  subroutine build_point(w, la, lo, history, o)
    type(world), intent(in) :: w
    real(dp), intent(in) :: la, lo
    logical, intent(in) :: history
    type(text), intent(inout) :: o
    character(6), parameter :: NAMES(5) = [character(6) :: 'height', 'air', 'wind', 'rain', 'cloud']
    integer :: k
    call o%reset(24000)
    call o%put('{'); call put_report(o, w, la, lo)
    if (history) then
      call o%key('history'); call o%put('{')
      call o%kv_num('step_hours', w%b%tick / 3600.0_dp, 2)
      do k = 1, 5
        call o%key(trim(NAMES(k))); call o%nums(real(w%hist(k, 1:w%hist_n), dp), merge(0, 2, k == 1))
      end do
      call o%put('}')
    end if
    call o%put('}')
  end subroutine build_point

  subroutine build_analysis(w, o)
    type(world), intent(in) :: w
    type(text), intent(inout) :: o
    real(dp) :: rot(MT), dv(MT), u(NLAT), t(NLAT), r(NLAT), s1, s2, s3
    integer :: k
    call o%reset(24000)
    call kinetic_spectrum(w, rot, dv); call zonal_means(w, u, t, r)
    call o%put('{'); call o%key('spectrum'); call o%put('{')
    call o%key('rotational'); call sci(rot); call o%key('divergent'); call sci(dv); call o%put('}')
    call o%key('zonal'); call o%put('{'); call o%key('lat'); call o%nums(lat / DEG, 1)
    call o%key('wind'); call o%nums(u, 1); call o%key('temp'); call o%nums(t, 1); call o%key('rain'); call o%nums(r, 1)
    call o%put('}')
    if (w%b%thermo) then
      call energy_budget(w, s1, s2, s3)
      call o%key('energy'); call o%put('{'); call o%kv_num('incoming', s1, 1); call o%kv_num('reflected', s2, 1)
      call o%kv_num('outgoing', s3, 1); call o%kv_num('imbalance', s1 - s2 - s3, 1); call o%put('}')
    end if
    if (w%b%surface == SURF_EARTH) then
      call o%key('cities'); call o%put('[')
      do k = 1, size(STATIONS)
        if (k > 1) call o%put(',')
        call o%put('{'); call o%kv_str('icao', STATIONS(k)%icao); call o%kv_str('name', STATIONS(k)%name(LANG_EN))
        call put_report(o, w, STATIONS(k)%lat, STATIONS(k)%lon); call o%put('}')
      end do
      call o%put(']')
    end if
    call o%put('}')
  contains
    subroutine sci(x)
      real(dp), intent(in) :: x(:)
      integer :: n
      call o%put('[')
      do n = 1, size(x)
        if (n > 1) call o%put(',')
        call exact(o, max(1.0e-20_dp, x(n)))
      end do
      call o%put(']')
    end subroutine sci
  end subroutine build_analysis

  subroutine build_flight(f, o)
    type(flight), intent(in) :: f
    type(text), intent(inout) :: o
    call o%reset(8000)
    call o%put('{'); call o%kv_num('distance_km', f%distance_km, 0); call o%kv_num('best_km', f%best_km, 0)
    call o%kv_num('direct_hours', f%direct_h, 3); call o%kv_num('best_hours', f%best_h, 3)
    call o%kv_num('still_air_hours', f%still_h, 3)
    call o%key('direct'); call pairs(f%glat, f%glon); call o%key('best'); call pairs(f%blat, f%blon); call o%put('}')
  contains
    subroutine pairs(a, b)
      real(dp), intent(in) :: a(:), b(:)
      integer :: k
      call o%put('[')
      do k = 1, size(a)
        if (k > 1) call o%put(',')
        call o%num(a(k), 2); call o%put(','); call o%num(b(k), 2)
      end do
      call o%put(']')
    end subroutine pairs
  end subroutine build_flight

  !> Ensemble result: mean height and spread as layers, one contour per member, plumes.
  subroutine build_forecast(w, f, o)
    type(world), intent(in) :: w
    type(forecast_set), intent(in) :: f
    type(text), intent(inout) :: o
    type(text) :: m
    real(dp) :: a(2), b(2)
    integer :: k, l, p, v
    character(6), parameter :: NAMES(4) = [character(6) :: 'air', 'height', 'wind', 'rain']
    call m%reset(400000); call o%reset(500000)
    call m%put('{"v":1'); call m%kv_int('members', f%members); call m%kv_int('days', f%days)
    call m%kv_num('start_hours', w%ticks * w%b%tick / 3600.0_dp, 1); call m%kv_num('level', f%strand_level, 0)
    call m%key('growth'); call m%nums(f%growth(1:f%nplume), 1)
    call m%key('pin'); call m%put('{'); call m%kv_num('lat', w%pin_lat, 2); call m%kv_num('lon', w%pin_lon, 2); call m%put('}')
    call m%key('plume'); call m%put('{')
    do v = 1, 4
      call m%key(trim(NAMES(v))); call m%put('[')
      do k = 1, f%members
        if (k > 1) call m%put(',')
        call m%nums(f%plume(v, 1:f%nplume, k), merge(0, merge(2, 1, v == 4), v == 2))
      end do
      call m%put(']')
    end do
    call m%put('}'); call m%key('strands'); call m%put('[')
    do k = 1, f%members
      if (k > 1) call m%put(',')
      call m%put('[')
      do l = 1, min(12, f%strands(k)%nlines)
        if (l > 1) call m%put(',')
        call m%put('[')
        do p = f%strands(k)%first(l), f%strands(k)%first(l + 1) - 1
          if (p > f%strands(k)%first(l)) call m%put(',')
          call m%num(real(f%strands(k)%la(p), dp), 1); call m%put(','); call m%num(real(f%strands(k)%lo(p), dp), 1)
        end do
        call m%put(']')
      end do
      call m%put(']')
    end do
    call m%put(']'); call m%key('layers'); call m%put('[')
    call describe(m, 'mean', .true., w%b%depth + f%mean_z, a(1), b(1), .true.)
    call describe(m, 'spread', .true., f%spread_z, a(2), b(2), .false.)
    call m%put(']}')
    call open_frame(o, m)
    call put_layer(o, .true., w%b%depth + f%mean_z, a(1), b(1)); call put_layer(o, .true., f%spread_z, a(2), b(2))
  end subroutine build_forecast

end module frames
