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
    character(20) :: name(N_LANGS)
    real(dp) :: lat, lon
  end type sea_area
  type(sea_area), parameter :: AREAS(18) = [ &
    sea_area([character(20) :: 'Viking', 'Viking'], 60.5_dp, 1.0_dp), &
    sea_area([character(20) :: 'German Bight', 'Golful Germaniei'], 54.5_dp, 7.0_dp), &
    sea_area([character(20) :: 'Biscay', 'Golful Biscaya'], 45.5_dp, -5.0_dp), &
    sea_area([character(20) :: 'Southeast Iceland', 'Islanda de sud-est'], 62.5_dp, -14.0_dp), &
    sea_area([character(20) :: 'Newfoundland', 'Terra Nova'], 47.0_dp, -48.0_dp), &
    sea_area([character(20) :: 'Cape Hatteras', 'Capul Hatteras'], 35.0_dp, -72.0_dp), &
    sea_area([character(20) :: 'Caribbean', 'Marea Caraibilor'], 15.0_dp, -73.0_dp), &
    sea_area([character(20) :: 'Black Sea', 'Marea Neagră'], 43.0_dp, 34.0_dp), &
    sea_area([character(20) :: 'Arabian Sea', 'Marea Arabiei'], 15.0_dp, 65.0_dp), &
    sea_area([character(20) :: 'Bay of Bengal', 'Golful Bengal'], 14.0_dp, 88.0_dp), &
    sea_area([character(20) :: 'South China Sea', 'Marea Chinei de Sud'], 15.0_dp, 115.0_dp), &
    sea_area([character(20) :: 'Kuril Islands', 'Insulele Kurile'], 47.0_dp, 154.0_dp), &
    sea_area([character(20) :: 'Gulf of Alaska', 'Golful Alaska'], 56.0_dp, -146.0_dp), &
    sea_area([character(20) :: 'Galapagos', 'Galapagos'], -1.0_dp, -91.0_dp), &
    sea_area([character(20) :: 'Drake Passage', 'Strâmtoarea Drake'], -58.5_dp, -65.0_dp), &
    sea_area([character(20) :: 'Cape Agulhas', 'Capul Agulhas'], -37.0_dp, 20.0_dp), &
    sea_area([character(20) :: 'Kerguelen', 'Kerguelen'], -49.0_dp, 70.0_dp), &
    sea_area([character(20) :: 'Tasman Sea', 'Marea Tasman'], -38.0_dp, 160.0_dp) ]
  character(13), parameter :: COMPASS(0:7) = [character(13) :: 'northerly', 'northeasterly', 'easterly', &
    'southeasterly', 'southerly', 'southwesterly', 'westerly', 'northwesterly']
  character(9), parameter :: HEADING(0:7, N_LANGS) = reshape([character(9) :: &
    'north', 'northeast', 'east', 'southeast', 'south', 'southwest', 'west', 'northwest', &
    'nord', 'nord-est', 'est', 'sud-est', 'sud', 'sud-vest', 'vest', 'nord-vest'], [8, N_LANGS])
  character(24), parameter :: STRONG(8:12, N_LANGS) = reshape([character(24) :: &
    'gale', 'severe gale', 'storm', 'violent storm', 'hurricane', &
    'vânt foarte puternic', 'furtună', 'furtună puternică', 'furtună violentă', 'uragan'], [5, N_LANGS])

  !> The sea areas now, in 12 and in 24 hours, and the planet a day later.
  type, public :: outlook
    type(world), allocatable :: later
    type(report) :: r(3, size(AREAS))
  end type outlook

  public :: look_ahead, write_bulletin, beaufort

contains

  elemental integer function beaufort(v) result(b)
    real(dp), intent(in) :: v          !< m/s near the surface
    b = min(12, nint((max(0.0_dp, v) / 0.836_dp)**(2.0_dp / 3.0_dp)))
  end function beaufort

  !> "gale 8" or "8 (vânt foarte puternic)"
  pure function force(b, lang) result(s)
    integer, intent(in) :: b, lang
    character(28) :: s
    if (b >= 8 .and. lang == LANG_RO) then
      write (s, '(i0,3a)') b, ' (', trim(STRONG(b, lang)), ')'
    else if (b >= 8) then
      write (s, '(a,1x,i0)') trim(STRONG(b, lang)), b
    else
      write (s, '(i0)') b
    end if
  end function force

  !> Run a copy of the planet for a day. This is the slow part; the words come after it.
  subroutine look_ahead(w0, f)
    type(world), intent(in) :: w0
    type(outlook), intent(out) :: f
    integer :: k, n, ticks
    allocate (f%later)
    f%later = w0
    ticks = max(1, nint(12 * 3600 / w0%b%tick))
    do n = 1, 3
      do k = 1, size(AREAS)
        f%r(n, k) = point_report(f%later, AREAS(k)%lat, AREAS(k)%lon)
      end do
      if (n == 3) exit
      do k = 1, ticks
        call planet_tick(f%later)
      end do
    end do
  end subroutine look_ahead

  subroutine write_bulletin(w0, f, lang, o)
    type(world), intent(in) :: w0
    type(outlook), intent(in) :: f
    integer, intent(in) :: lang
    type(text), intent(inout) :: o
    character(80) :: line
    integer :: k, n, h, gales
    logical :: first

    call o%reset(12000)
    h = nint(w0%ticks * w0%b%tick / 3600.0_dp)
    write (line, '(a,i2.2,2a,i0)') say(lang, 'Issued by Fortran at ', 'Emis de Fortran la ora '), mod(h, 24), ':00', &
      say(lang, ' on day ', ', ziua '), h / 24
    call o%put('{'); call o%kv_str('issued', trim(line))
    call o%key('warnings'); call o%put('['); gales = 0
    if (w0%b%surface == SURF_EARTH) then
      do k = 1, size(AREAS)
        n = beaufort(SURFACE_WIND * maxval(f%r(:, k)%wind))
        if (n < 8) cycle
        if (gales > 0) call o%put(',')
        gales = gales + 1
        call o%put('{'); call o%kv_str('area', trim(AREAS(k)%name(lang))); call o%kv_int('force', n); call o%put('}')
      end do
    end if
    call o%put(']')
    call o%kv_str('synopsis', trim(synopsis(w0, f%later, lang)))
    call o%key('areas'); call o%put('['); first = .true.
    if (w0%b%surface == SURF_EARTH) then
      do k = 1, size(AREAS)
        if (.not. first) call o%put(',')
        first = .false.
        call o%put('{'); call o%kv_str('name', trim(AREAS(k)%name(lang))); call o%kv_num('lat', AREAS(k)%lat, 1)
        call o%kv_num('lon', AREAS(k)%lon, 1); call o%kv_str('text', trim(area_text(f%r(:, k), lang))); call o%put('}')
      end do
    end if
    call o%put(']}')
  end subroutine write_bulletin

  pure integer function octant(deg_from) result(k)
    real(dp), intent(in) :: deg_from
    k = modulo(nint(deg_from / 45.0_dp), 8)
  end function octant

  !> "Southwesterly 5 to 7, veering northwesterly, increasing gale 8 later. Rain. Moderate."
  !> "Vânt din sud-vest, forța 5 până la 7, apoi din nord-vest, în creștere la 9 (furtună). Ploaie. ..."
  function area_text(r, lang) result(s)
    type(report), intent(in) :: r(3)
    integer, intent(in) :: lang
    character(400) :: s
    integer :: b(3), d(3), lo, hi
    real(dp) :: turn
    character(28) :: f

    b = beaufort(SURFACE_WIND * r%wind)
    d = [octant(r(1)%from_deg), octant(r(2)%from_deg), octant(r(3)%from_deg)]
    lo = minval(b(1:2)); hi = maxval(b(1:2))
    if (hi <= 2) then
      s = say(lang, 'Variable 2 or less', 'Vânt variabil, cel mult forța 2')
    else
      s = say(lang, capital(COMPASS(d(1))) // ' ', 'Vânt din ' // trim(HEADING(d(1), LANG_RO)) // ', forța ') // force(lo, lang)
      f = force(hi, lang)
      if (hi == lo + 1) then
        s = trim(s) // say(lang, ' or ', ' sau ') // f
      else if (hi > lo) then
        s = trim(s) // say(lang, ' to ', ' până la ') // f
      end if
      if (d(3) /= d(1) .and. b(3) > 2) then
        turn = modulo(r(3)%from_deg - r(1)%from_deg + 180.0_dp, 360.0_dp) - 180.0_dp
        s = trim(s) // say(lang, merge(', veering ', ', backing ', turn > 0.0_dp) // COMPASS(d(3)), &
                           ', apoi din ' // HEADING(d(3), LANG_RO))
      end if
    end if
    if (b(3) >= hi + 1) then
      f = force(b(3), lang)
      s = trim(s) // say(lang, ', increasing ' // trim(f) // ' later', ', în creștere la ' // trim(f))
    else if (b(3) <= lo - 1) then
      f = force(b(3), lang)
      s = trim(s) // say(lang, ', decreasing ' // trim(f) // ' later', ', în scădere la ' // trim(f))
    end if
    s = trim(s) // '. ' // trim(weather(r, lang)) // '. ' // trim(visibility(r, lang)) // '.'
  end function area_text

  pure function sky(r, lang) result(s)
    type(report), intent(in) :: r
    integer, intent(in) :: lang
    character(20) :: s
    logical :: snow
    snow = r%air < 0.5_dp
    if (r%ash > 0.5_dp) then
      s = say(lang, 'volcanic ash', 'cenușă vulcanică')
    else if (r%rain > 2.0_dp) then
      s = say(lang, 'heavy rain', 'ploaie torențială')
      if (snow) s = say(lang, 'heavy snow', 'ninsoare abundentă')
    else if (r%rain > 0.35_dp) then
      s = say(lang, 'rain', 'ploaie')
      if (snow) s = say(lang, 'snow', 'ninsoare')
    else if (r%rain > 0.06_dp) then
      s = say(lang, 'showers', 'averse')
      if (snow) s = say(lang, 'wintry showers', 'averse de ninsoare')
    else
      s = say(lang, 'fair', 'vreme bună')
    end if
  end function sky

  pure function weather(r, lang) result(s)
    type(report), intent(in) :: r(3)
    integer, intent(in) :: lang
    character(80) :: s
    character(20) :: a, b
    a = sky(r(1), lang); b = sky(r(3), lang)
    s = capital(a)
    if (a /= b) s = trim(s) // say(lang, ', ' // trim(b) // ' later', ', apoi ' // trim(b))
    ! The ice field also holds snow on nearby land, hence the test for freezing water.
    if (r(1)%ice > 0.5_dp .and. r(1)%surface < -1.5_dp .and. r(1)%land < 0.4_dp) s = trim(s) // &
      say(lang, ', sea ice', ', gheață pe mare')
  end function weather

  pure function visibility(r, lang) result(s)
    type(report), intent(in) :: r(3)
    integer, intent(in) :: lang
    character(60) :: s
    character(14) :: a, b
    a = seen(r(1)); b = seen(r(3))
    s = say(lang, capital(a), 'Vizibilitate ' // a)
    if (a /= b) s = trim(s) // say(lang, ', becoming ', ', apoi ') // b
  contains
    pure function seen(q) result(v)
      type(report), intent(in) :: q
      character(14) :: v
      v = say(lang, 'good', 'bună')
      if (q%rain > 0.3_dp) v = say(lang, 'moderate', 'moderată')
      if (q%rain > 2.0_dp .or. q%ash > 0.3_dp) v = say(lang, 'poor', 'slabă')
      if (q%ash > 1.5_dp) v = say(lang, 'very poor', 'foarte slabă')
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

  pure function position(la, lo, lang) result(s)
    real(dp), intent(in) :: la, lo          !< degrees
    integer, intent(in) :: lang
    character(24) :: s
    integer :: e
    e = modulo(nint(lo) + 180, 360) - 180
    write (s, '(i0,3a,i0,2a)') abs(nint(la)), say(lang, ' ', '° '), trim(HEADING(merge(0, 4, la >= 0.0_dp), lang)), ' ', &
      abs(e), say(lang, ' ', '° '), trim(HEADING(merge(2, 6, e >= 0), lang))
  end function position

  !> The two deepest lows now, where they are a day later, and the strongest high.
  function synopsis(w0, w, lang) result(s)
    type(world), intent(in) :: w0, w
    integer, intent(in) :: lang
    character(600) :: s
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
          s = trim(s) // say(lang, ' Low ', ' Depresiunea ') // trim(name) // ' ' // trim(num)
        else
          s = trim(s) // say(lang, ' Low ', ' Depresiune ') // trim(num)
        end if
        s = trim(s) // say(lang, ', ', ', la ') // trim(position(la, lo, lang))
        if (w%storms(best)%alive .and. w%storms(best)%id == t%id) then
          la2 = w%storms(best)%lat / DEG; lo2 = w%storms(best)%lon / DEG
          km = distance_km(w0, la * DEG, lo * DEG, la2 * DEG, lo2 * DEG)
          if (km > 250.0_dp) then
            bearing = atan2(sin((lo2 - lo) * DEG) * cos(la2 * DEG), cos(la * DEG) * sin(la2 * DEG) &
                            - sin(la * DEG) * cos(la2 * DEG) * cos((lo2 - lo) * DEG)) / DEG
            head = octant(modulo(bearing, 360.0_dp))
            s = trim(s) // say(lang, ', moving ', ', se deplasează spre ') // trim(HEADING(head, lang)) // &
                say(lang, ', expected ', ', așteptată la ') // trim(position(la2, lo2, lang)) // &
                say(lang, ' in 24 hours', ' peste 24 de ore')
          else
            s = trim(s) // say(lang, ', slow moving', ', aproape staționară')
          end if
          if (w%storms(best)%depth > 1.15_dp * t%depth) s = trim(s) // say(lang, ', deepening', ', se adâncește')
          if (w%storms(best)%depth < 0.85_dp * t%depth) s = trim(s) // say(lang, ', filling', ', se umple')
        else
          s = trim(s) // say(lang, ', losing its identity', ', se destramă')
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
      s = trim(s) // say(lang, ' High ' // trim(num) // ', ', ' Anticiclon ' // trim(num) // ', la ') // &
          trim(position(c(best)%lat, c(best)%lon, lang)) // '.'
    end if
    s = adjustl(s)
    if (s == '') s = say(lang, 'No organised systems.', 'Niciun sistem organizat.')
  end function synopsis

end module bulletin
