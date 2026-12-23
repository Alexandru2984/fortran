!> A shipping forecast in the manner of the BBC, written by the model for the model's own
!> weather. Winds are those of the 500 hPa layer reduced to the sea surface by a constant
!> factor; "later" and "becoming" come from actually running the planet 24 hours ahead.
module bulletin
  use kinds
  use planet
  use analysis
  use textbuf
  implicit none
  private

  real(dp), parameter :: SURFACE_WIND = 0.6_dp

  type :: sea_area
    character(18) :: name
    real(dp) :: lat, lon
  end type sea_area
  type(sea_area), parameter :: AREAS(18) = [ &
    sea_area('Viking', 60.5_dp, 1.0_dp), sea_area('German Bight', 54.5_dp, 7.0_dp), &
    sea_area('Biscay', 45.5_dp, -5.0_dp), sea_area('Southeast Iceland', 62.5_dp, -14.0_dp), &
    sea_area('Newfoundland', 47.0_dp, -48.0_dp), sea_area('Cape Hatteras', 35.0_dp, -72.0_dp), &
    sea_area('Caribbean', 15.0_dp, -73.0_dp), sea_area('Black Sea', 43.0_dp, 34.0_dp), &
    sea_area('Arabian Sea', 15.0_dp, 65.0_dp), sea_area('Bay of Bengal', 14.0_dp, 88.0_dp), &
    sea_area('South China Sea', 15.0_dp, 115.0_dp), sea_area('Kuril Islands', 47.0_dp, 154.0_dp), &
    sea_area('Gulf of Alaska', 56.0_dp, -146.0_dp), sea_area('Galapagos', -1.0_dp, -91.0_dp), &
    sea_area('Drake Passage', -58.5_dp, -65.0_dp), sea_area('Cape Agulhas', -37.0_dp, 20.0_dp), &
    sea_area('Kerguelen', -49.0_dp, 70.0_dp), sea_area('Tasman Sea', -38.0_dp, 160.0_dp) ]
  character(13), parameter :: COMPASS(0:7) = [character(13) :: 'northerly', 'northeasterly', 'easterly', &
    'southeasterly', 'southerly', 'southwesterly', 'westerly', 'northwesterly']
  character(9), parameter :: HEADING(0:7) = [character(9) :: 'north', 'northeast', 'east', 'southeast', 'south', &
    'southwest', 'west', 'northwest']

  public :: write_bulletin, beaufort

contains

  elemental integer function beaufort(v) result(b)
    real(dp), intent(in) :: v          !< m/s near the surface
    b = min(12, nint((max(0.0_dp, v) / 0.836_dp)**(2.0_dp / 3.0_dp)))
  end function beaufort

  pure function force(b) result(s)
    integer, intent(in) :: b
    character(18) :: s
    character(14), parameter :: PREFIX(8:12) = [character(14) :: 'gale', 'severe gale', 'storm', 'violent storm', &
                                                'hurricane']
    if (b >= 8) then
      write (s, '(a,1x,i0)') trim(PREFIX(b)), b
    else
      write (s, '(i0)') b
    end if
  end function force

  subroutine write_bulletin(w0, o)
    type(world), intent(in) :: w0
    type(text), intent(inout) :: o
    type(world), allocatable :: w
    type(report) :: r(3, size(AREAS))
    character(400) :: line
    integer :: k, n, h, ticks, gales
    logical :: first

    allocate (w)
    w = w0
    ticks = max(1, nint(12 * 3600 / w%b%tick))
    do n = 1, 3
      do k = 1, size(AREAS)
        r(n, k) = point_report(w, AREAS(k)%lat, AREAS(k)%lon)
      end do
      if (n == 3) exit
      do k = 1, ticks
        call planet_tick(w)
      end do
    end do

    call o%reset(12000)
    h = nint(w0%ticks * w0%b%tick / 3600.0_dp)
    write (line, '(a,i2.2,a,i0)') 'Issued by Fortran at ', mod(h, 24), ':00 on day ', h / 24
    call o%put('{'); call o%kv_str('issued', trim(line))
    call o%key('warnings'); call o%put('['); gales = 0
    if (w0%b%surface == SURF_EARTH) then
      do k = 1, size(AREAS)
        n = beaufort(SURFACE_WIND * maxval(r(:, k)%wind))
        if (n < 8) cycle
        if (gales > 0) call o%put(',')
        gales = gales + 1
        call o%put('{'); call o%kv_str('area', trim(AREAS(k)%name)); call o%kv_int('force', n); call o%put('}')
      end do
    end if
    call o%put(']')
    call o%kv_str('synopsis', trim(synopsis(w0, w)))
    call o%key('areas'); call o%put('['); first = .true.
    if (w0%b%surface == SURF_EARTH) then
      do k = 1, size(AREAS)
        if (.not. first) call o%put(',')
        first = .false.
        call o%put('{'); call o%kv_str('name', trim(AREAS(k)%name)); call o%kv_num('lat', AREAS(k)%lat, 1)
        call o%kv_num('lon', AREAS(k)%lon, 1); call o%kv_str('text', trim(area_text(r(:, k)))); call o%put('}')
      end do
    end if
    call o%put(']}')
  end subroutine write_bulletin

  pure integer function octant(deg_from) result(k)
    real(dp), intent(in) :: deg_from
    k = modulo(nint(deg_from / 45.0_dp), 8)
  end function octant

  !> "Southwesterly 5 to 7, veering northwesterly, gale 8 later. Rain. Moderate."
  function area_text(r) result(s)
    type(report), intent(in) :: r(3)
    character(400) :: s
    integer :: b(3), d(3), lo, hi
    real(dp) :: turn
    character(18) :: f

    b = beaufort(SURFACE_WIND * r%wind)
    d = [octant(r(1)%from_deg), octant(r(2)%from_deg), octant(r(3)%from_deg)]
    lo = minval(b(1:2)); hi = maxval(b(1:2))
    if (hi <= 2) then
      s = 'Variable 2 or less'
    else
      s = capital(COMPASS(d(1))) // ' ' // force(lo)
      f = force(hi)
      if (hi == lo + 1) then
        s = trim(s) // ' or ' // f
      else if (hi > lo) then
        s = trim(s) // ' to ' // f
      end if
      if (d(3) /= d(1) .and. b(3) > 2) then
        turn = modulo(r(3)%from_deg - r(1)%from_deg + 180.0_dp, 360.0_dp) - 180.0_dp
        s = trim(s) // merge(', veering ', ', backing ', turn > 0.0_dp) // COMPASS(d(3))
      end if
    end if
    if (b(3) >= hi + 1) then
      f = force(b(3)); s = trim(s) // ', increasing ' // trim(f) // ' later'
    else if (b(3) <= lo - 1) then
      f = force(b(3)); s = trim(s) // ', decreasing ' // trim(f) // ' later'
    end if
    s = trim(s) // '. ' // trim(weather(r)) // '. ' // trim(visibility(r)) // '.'
  end function area_text

  pure function sky(r) result(s)
    type(report), intent(in) :: r
    character(14) :: s
    logical :: snow
    snow = r%air < 0.5_dp
    if (r%ash > 0.5_dp) then
      s = 'volcanic ash'
    else if (r%rain > 2.0_dp) then
      s = merge('heavy snow', 'heavy rain', snow)
    else if (r%rain > 0.35_dp) then
      s = merge('snow', 'rain', snow)
    else if (r%rain > 0.06_dp) then
      s = merge('wintry showers', 'showers       ', snow)
    else
      s = 'fair'
    end if
  end function sky

  pure function weather(r) result(s)
    type(report), intent(in) :: r(3)
    character(40) :: s
    character(14) :: a, b
    a = sky(r(1)); b = sky(r(3))
    s = capital(a)
    if (a /= b) s = trim(s) // ', ' // trim(b) // ' later'
    ! The ice field also holds snow on nearby land, hence the test for freezing water.
    if (r(1)%ice > 0.5_dp .and. r(1)%surface < -1.5_dp .and. r(1)%land < 0.4_dp) s = trim(s) // ', sea ice'
  end function weather

  pure function visibility(r) result(s)
    type(report), intent(in) :: r(3)
    character(40) :: s
    character(9) :: a, b
    a = seen(r(1)); b = seen(r(3))
    s = capital(a)
    if (a /= b) s = trim(s) // ', becoming ' // b
  contains
    pure function seen(q) result(v)
      type(report), intent(in) :: q
      character(9) :: v
      v = 'good'
      if (q%rain > 0.3_dp) v = 'moderate'
      if (q%rain > 2.0_dp .or. q%ash > 0.3_dp) v = 'poor'
      if (q%ash > 1.5_dp) v = 'very poor'
    end function seen
  end function visibility

  pure function capital(a) result(s)
    character(*), intent(in) :: a
    character(:), allocatable :: s
    s = trim(a)
    if (len(s) > 0) then
      if (s(1:1) >= 'a' .and. s(1:1) <= 'z') s(1:1) = achar(iachar(s(1:1)) - 32)
    end if
  end function capital

  pure function position(la, lo) result(s)
    real(dp), intent(in) :: la, lo          !< degrees
    character(24) :: s
    integer :: e
    e = modulo(nint(lo) + 180, 360) - 180
    write (s, '(i0,a,i0,a)') abs(nint(la)), merge(' north ', ' south ', la >= 0.0_dp), abs(e), &
      merge(' east', ' west', e >= 0)
  end function position

  !> The two deepest lows now, where they are a day later, and the strongest high.
  function synopsis(w0, w) result(s)
    type(world), intent(in) :: w0, w
    character(400) :: s
    type(centre) :: c(MAX_CENTRES)
    integer :: k, n, best, pass, used, head
    real(dp) :: la, lo, la2, lo2, bearing, km
    character(12) :: num
    character(11) :: name

    s = ''; used = 0
    do pass = 1, 2
      best = 0
      do k = 1, MAX_STORMS
        if (.not. w0%storms(k)%alive .or. k == used) cycle
        if (best > 0) then
          if (w0%storms(k)%depth <= w0%storms(best)%depth) cycle
        end if
        best = k
      end do
      if (best == 0) exit
      used = best
      associate (t => w0%storms(best))
        la = t%lat / DEG; lo = t%lon / DEG
        write (num, '(i0)') nint(0.1_dp * (w0%b%depth + t%z))
        name = ''
        if (t%name > 0) name = model_name(t%name)
        if (name /= '') then
          s = trim(s) // ' Low ' // trim(name) // ' ' // trim(num)
        else
          s = trim(s) // ' Low ' // trim(num)
        end if
        s = trim(s) // ', ' // trim(position(la, lo))
        if (w%storms(best)%alive .and. w%storms(best)%id == t%id) then
          la2 = w%storms(best)%lat / DEG; lo2 = w%storms(best)%lon / DEG
          km = distance_km(w0, la * DEG, lo * DEG, la2 * DEG, lo2 * DEG)
          if (km > 250.0_dp) then
            bearing = atan2(sin((lo2 - lo) * DEG) * cos(la2 * DEG), cos(la * DEG) * sin(la2 * DEG) &
                            - sin(la * DEG) * cos(la2 * DEG) * cos((lo2 - lo) * DEG)) / DEG
            head = octant(modulo(bearing, 360.0_dp))
            s = trim(s) // ', moving ' // trim(HEADING(head)) // ', expected ' // trim(position(la2, lo2)) // ' in 24 hours'
          else
            s = trim(s) // ', slow moving'
          end if
          if (w%storms(best)%depth > 1.15_dp * t%depth) s = trim(s) // ', deepening'
          if (w%storms(best)%depth < 0.85_dp * t%depth) s = trim(s) // ', filling'
        else
          s = trim(s) // ', losing its identity'
        end if
        s = trim(s) // '.'
      end associate
    end do
    call find_centres(w0, c, n)
    best = 0
    do k = 1, n
      if (.not. c(k)%high) cycle
      if (best > 0) then
        if (c(k)%z <= c(best)%z) cycle
      end if
      best = k
    end do
    if (best > 0) then
      write (num, '(i0)') nint(0.1_dp * (w0%b%depth + c(best)%z))
      s = trim(s) // ' High ' // trim(num) // ', ' // trim(position(c(best)%lat, c(best)%lon)) // '.'
    end if
    s = adjustl(s)
    if (s == '') s = 'No organised systems.'
  end function synopsis

end module bulletin
