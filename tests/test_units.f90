!> Unit tests for everything that is not the atmosphere: parser, text, images, contours.
program test_units
  use kinds
  use spectral
  use planet
  use scenarios
  use contours
  use analysis
  use bulletin
  use missions, only: MISSIONS_LIST, N_MISSIONS
  use textbuf
  use raster
  use imagefile
  use http
  use static
  use posix, only: parse_ipv4, random_token
  use, intrinsic :: iso_c_binding, only: c_int32_t
  implicit none
  integer :: failures = 0, checks = 0
  character(2), parameter :: NL = achar(13) // achar(10)
  character(*), parameter :: H = 'Host: x' // NL

  call planet_init_module()
  call parser()
  call parameters()
  call visitors()
  call text_builder()
  call images()
  call lines_and_centres()
  call wording()
  print '(a,i0,a,i0,a)', 'units: ', checks - failures, ' of ', checks, ' checks passed'
  if (failures > 0) stop 1

contains

  subroutine check(ok, what)
    logical, intent(in) :: ok
    character(*), intent(in) :: what
    checks = checks + 1
    if (ok) return
    failures = failures + 1
    print '(a)', 'FAILED: ' // what
  end subroutine check

  integer function parse(s, r) result(status)
    character(*), intent(in) :: s
    type(request), intent(inout) :: r
    character(REQ_MAX) :: buf
    buf = s
    call parse_request(buf, len(s), r, status)
  end function parse

  subroutine parser()
    type(request) :: r
    character(:), allocatable :: s
    integer :: k, st
    call check(parse('GET /a?b=1 HTTP/1.1' // NL // H // NL, r) == PARSE_OK, 'plain GET')
    call check(r%method == 'GET' .and. r%path == '/a' .and. r%query == 'b=1' .and. r%keep_alive, 'GET fields')
    s = 'POST /p HTTP/1.1' // NL // H // 'Content-Length: 3' // NL // NL // 'a=1'
    call check(parse(s // 'GET', r) == PARSE_OK, 'POST with a body')
    call check(r%body(1:r%body_len) == 'a=1' .and. r%total == len(s), 'body length and consumed bytes')
    ! Every possible split of a request must ask for more, never fail.
    do k = 1, len(s) - 1
      st = parse(s(1:k), r)
      if (st /= PARSE_MORE) exit
    end do
    call check(k == len(s), 'request split at any byte')

    call check(parse('GET / HTTP/1.1' // NL // NL, r) == 400, 'missing Host')
    call check(parse('GET / HTTP/1.1' // NL // H // H // NL, r) == 400, 'two Host headers')
    call check(parse('GET / HTTP/2.0' // NL // H // NL, r) == 505, 'unknown version')
    call check(parse('GET http://x/ HTTP/1.1' // NL // H // NL, r) == 400, 'absolute form')
    call check(parse('GET /' // achar(0) // ' HTTP/1.1' // NL // H // NL, r) == 400, 'NUL byte')
    call check(parse('GET / HTTP/1.1' // achar(10) // H // NL, r) == 400, 'bare line feed')
    call check(parse('GET / HTTP/1.1' // NL // H // 'A: b' // achar(13) // 'c' // NL // NL, r) == 400, 'bare CR')
    call check(parse('GET / HTTP/1.1' // NL // H // ' folded: x' // NL // NL, r) == 400, 'folded header')
    call check(parse('GET / HTTP/1.1' // NL // H // 'A : b' // NL // NL, r) == 400, 'blank before the colon')
    call check(parse('GET / HTTP/1.1' // NL // 'nocolon' // NL // NL, r) == 400, 'header without colon')
    call check(parse('GET /' // repeat('a', 200) // ' HTTP/1.1' // NL // H // NL, r) == 414, 'long path')
    call check(parse('GET / HTTP/1.1' // NL // 'A: ' // repeat('a', 7000), r) == 431, 'endless header')
    ! Request smuggling.
    s = 'POST / HTTP/1.1' // NL // H
    call check(parse(s // 'Transfer-Encoding: chunked' // NL // NL, r) == 501, 'chunked body')
    call check(parse(s // 'Content-Length: 1' // NL // 'Content-Length: 2' // NL // NL // 'ab', r) == 400, 'two lengths')
    call check(parse(s // 'Content-Length: +1' // NL // NL // 'a', r) == 400, 'signed length')
    call check(parse(s // 'Content-Length: -1' // NL // NL, r) == 400, 'negative length')
    call check(parse(s // 'Content-Length: 1,1' // NL // NL // 'a', r) == 400, 'length list')
    call check(parse(s // 'Content-Length: 99999' // NL // NL, r) == 413, 'large body')
    call check(parse(s // 'Expect: 100-continue' // NL // NL, r) == 417, 'Expect')
    ! Tokens.
    call check(parse(s // 'X-World: none' // NL // NL, r) == PARSE_OK .and. r%own_header .and. r%world == '', 'X-World none')
    call check(parse(s // 'x-world: ' // repeat('ab', 16) // NL // NL, r) == PARSE_OK .and. r%world == repeat('ab', 16), 'token')
    call check(parse(s // 'X-World: ' // repeat('AB', 16) // NL // NL, r) == 400, 'upper-case token')
    call check(parse(s // 'X-World: ../../etc' // NL // NL, r) == 400, 'odd token')
    call check(parse(s // NL, r) == PARSE_OK .and. .not. r%own_header, 'POST without X-World is recognisable')
    call check(parse(s // 'X-Real-IP: 1.2.3.4; rm' // NL // NL, r) == 400, 'odd client address')
  end subroutine parser

  subroutine parameters()
    type(request) :: r
    real(dp) :: x
    integer :: i, k
    logical :: ok
    character(12), parameter :: BAD(12) = [character(12) :: 'nan', 'inf', '1e5', '1,5', '1 5', '--1', '1-2', '1.2.3', '.', '-', &
                                           '0x10', '1%30']
    r%method = 'GET'; r%query = 'lat=-12.5&lon=7&n=3&empty=&name=abc'
    ok = .true.
    call param_num(r, 'lat', x, -90.0_dp, 90.0_dp, ok); call check(ok .and. x == -12.5_dp, 'number')
    call param_num(r, 'lon', x, -5.0_dp, 5.0_dp, ok); call check(.not. ok, 'range')
    ok = .true.; i = 9
    call param_int(r, 'n', i, 1, 24, ok); call check(ok .and. i == 3, 'integer')
    call param_int(r, 'lat', i, -90, 90, ok); call check(.not. ok .and. i == 3, 'fraction is not an integer')
    ok = .true.; i = 9
    call param_int(r, 'missing', i, 1, 24, ok); call check(ok .and. i == 9, 'default')
    call check(param(r, 'name') == 'abc' .and. param(r, 'am') == '' .and. param(r, 'empty') == '', 'names match whole')
    do k = 1, size(BAD)
      r%query = 'x=' // trim(BAD(k)); ok = .true.; x = 1.0_dp
      call param_num(r, 'x', x, -1.0e9_dp, 1.0e9_dp, ok)
      call check(.not. ok .and. x == 1.0_dp, 'rejects "' // trim(BAD(k)) // '"')
    end do
    call check(safe_path('/js/app.js') .and. safe_path('/index.html'), 'good paths')
    call check(.not. (safe_path('/../secret') .or. safe_path('/.git/head') .or. safe_path('//x') .or. safe_path('/a/..') &
                      .or. safe_path('/%2e%2e/x') .or. safe_path('x') .or. safe_path('/A')), 'bad paths')
  end subroutine parameters

  subroutine visitors()
    integer(c_int32_t) :: a
    logical :: ok
    character(32) :: one, two
    call check(client_key('203.0.113.9') == '203.0.113.9', 'IPv4 visitor')
    call check(client_key('2001:db8:1:2:3:4:5:6') == client_key('2001:db8:1:2::9'), 'one IPv6 network is one visitor')
    call check(client_key('2001:db8:1:2::9') /= client_key('2001:db8:1:3::9'), 'two IPv6 networks are two visitors')
    call check(client_key('2001:db8::1') == '2001:db8:0:0::/64', 'compressed IPv6')
    call check(client_key('::1') == '0:0:0:0::/64' .and. client_key('') == 'local', 'loopback')
    call parse_ipv4('127.0.0.1', a, ok); call check(ok .and. a == 16777343, 'IPv4 address')
    call parse_ipv4('127.0.0.256', a, ok); call check(.not. ok, 'octet over 255')
    call parse_ipv4('127.0.1', a, ok); call check(.not. ok, 'three octets')
    one = random_token(); two = random_token()
    call check(one /= two .and. verify(one // two, '0123456789abcdef') == 0, 'random tokens')
  end subroutine visitors

  subroutine text_builder()
    type(text) :: t
    real(dp) :: zero
    call t%reset(200)
    call t%num(-0.004_dp, 2); call t%put(' '); call t%num(-1.005e3_dp, 1); call t%put(' '); call t%num(0.05_dp, 2)
    call check(t%view() == '0.00 -1005.0 0.05', 'numbers: ' // t%view())
    zero = 0.0_dp
    call t%reset(200); call t%num(zero / zero, 1); call t%put(' '); call t%num(1.0_dp / zero, 1)
    call check(t%view() == 'null null', 'not finite: ' // t%view())
    call t%reset(200); call t%put('{'); call t%kv_str('a', 'x"\' // achar(10)); call t%kv_int('b', -3); call t%put('}')
    call check(index(t%view(), achar(10)) == 0 .and. index(t%view(), '\"') > 0 .and. index(t%view(), ',"b":-3}') > 0, &
               'escaping: ' // t%view())
    call t%reset(200); call t%kv_str('a', 'Iași')
    call check(t%view() == '"a":"Iași"', 'UTF-8 passes: ' // t%view())
    call t%reset(4)
    if (len(t%s) > 4) deallocate (t%s)
    call t%reset(4); call t%put('abc'); call t%put('de')
    call check(t%overflow .and. t%n == 3, 'overflow is reported, not written')
  end subroutine text_builder

  subroutine images()
    type(canvas) :: c
    type(bytes) :: b
    integer :: pal(3, 0:255)
    integer, allocatable :: lut(:), idx(:)
    call c%create(40, 30, [10.0, 20.0, 30.0])
    call c%segment(5.0, 5.0, 35.0, 25.0, 3.0, [250.0, 0.0, 0.0], 1.0)
    call check(all(abs(c%px(:, 20, 15) - [250.0, 0.0, 0.0]) < 1.0) .and. c%px(1, 1, 30) == 10.0, 'stroke')
    call c%segment(-50.0, 0.0, 90.0, 60.0, 2.0, [0.0, 0.0, 0.0], 1.0)
    call c%label(-10.0, 5.0, 'CLIPPED 123', 12.0, 1.0, [0.0, 0.0, 0.0])
    call png_encode(c, b)
    call check(b%n > 60 .and. b%b(1) == -119 .and. letter(b%b(2)) == 'P', 'PNG signature')
    call check(all(b%b(b%n - 11:b%n) == [0, 0, 0, 0, 73, 69, 78, 68, -82, 66, 96, -126]), 'PNG end chunk and its CRC')
    allocate (lut(0:32767), idx(40 * 30)); lut = -1
    call make_palette(c, pal); call map_colours(c, pal, lut, idx)
    call check(minval(idx) >= 0 .and. maxval(idx) <= 255, 'palette indices')
  end subroutine images

  character(1) function letter(b)
    integer(int8), intent(in) :: b
    letter = achar(iand(int(b), 255))
  end function letter

  subroutine lines_and_centres()
    type(world), allocatable :: w
    type(line_set), allocatable :: l
    type(centre) :: c(MAX_CENTRES)
    type(report) :: r
    real(dp) :: g(NLON, NLAT), u(NLAT), t(NLAT), rn(NLAT), rot(MT), dv(MT)
    integer :: i, j, k, n
    logical :: ok
    allocate (w, l)
    w%b%surface = SURF_WATER
    ! A cone centred on 40 N 30 E: the contour is a circle of known radius.
    call planet_blank(w, 15.0_dp, 15.0_dp)
    do j = 1, NLAT
      do i = 1, NLON
        g(i, j) = distance_km(w, 40 * DEG, 30 * DEG, lat(j), lon(i))
      end do
    end do
    call trace(g, 2500.0_dp, l)
    ok = l%nlines == 1
    if (ok) ok = l%closed(1)
    do k = 1, l%npts
      ok = ok .and. abs(distance_km(w, 40 * DEG, 30 * DEG, real(l%la(k), dp) * DEG, real(l%lo(k), dp) * DEG) - 2500.0_dp) < 60.0_dp
    end do
    call check(ok .and. l%npts > 20, 'contour of a cone is one closed circle')
    ! The same across the date line.
    do j = 1, NLAT
      do i = 1, NLON
        g(i, j) = distance_km(w, -30 * DEG, 180 * DEG, lat(j), lon(i))
      end do
    end do
    l%nlines = 0; l%npts = 0
    call trace(g, 2000.0_dp, l)
    call check(l%nlines == 1, 'contour across the date line stays whole')

    ok = planet_brush(w, 'low', 45.0_dp, 20.0_dp, 1200.0_dp, 0.8_dp)
    call check(ok, 'known brush')
    ok = planet_brush(w, 'nonsense', 0.0_dp, 0.0_dp, 900.0_dp, 0.5_dp)
    call check(.not. ok, 'unknown brush')
    call find_centres(w, c, n)
    k = 0
    do i = 1, n
      if (.not. c(i)%high .and. abs(c(i)%lat - 45) < 4 .and. abs(modulo(c(i)%lon + 180, 360.0_dp) - 200) < 5) k = k + 1
    end do
    call check(k == 1, 'a brushed low is found where it was put')
    ! Buys Ballot: north of the equator the wind keeps the low on its left.
    r = point_report(w, 45.0_dp, 32.0_dp)
    call check(r%wind > 5.0_dp .and. abs(r%from_deg - 180.0_dp) < 25.0_dp, 'southerly wind east of a northern low')
    ok = planet_brush(w, 'low', -45.0_dp, 20.0_dp, 1200.0_dp, 0.8_dp)
    r = point_report(w, -45.0_dp, 32.0_dp)
    call check(r%wind > 5.0_dp .and. min(r%from_deg, 360 - r%from_deg) < 25.0_dp, 'northerly wind east of a southern low')
    call kinetic_spectrum(w, rot, dv); call zonal_means(w, u, t, rn)
    call check(all(rot >= 0) .and. abs(sum(rot) + sum(dv) - 0.5_dp * area_mean(w%u**2 + w%v**2)) &
               < 0.02_dp * sum(rot), 'spectrum adds up to the kinetic energy')
    call check(maxval(abs(u - sum(w%u, 1) / NLON)) < 1.0e-9_dp, 'zonal mean wind')
  end subroutine lines_and_centres

  subroutine wording()
    type(world), allocatable :: w
    type(text) :: o
    type(outlook), allocatable :: f
    integer :: k
    call check(all(beaufort([0.0_dp, 1.0_dp, 10.0_dp, 18.9_dp, 33.0_dp, 90.0_dp]) == [0, 1, 5, 8, 12, 12]), 'Beaufort scale')
    allocate (w, f)
    call planet_blank(w, 15.0_dp, 15.0_dp)
    call look_ahead(w, f)
    call write_bulletin(w, f, LANG_EN, o)
    call check(.not. o%overflow .and. index(o%view(), '*') == 0 .and. index(o%view(), 'Variable 2 or less') > 0, 'calm bulletin')
    k = index(o%view(), '"warnings":[]')
    call check(k > 0, 'no gale warnings on a calm planet')
    call write_bulletin(w, f, LANG_RO, o)
    call check(.not. o%overflow .and. index(o%view(), 'Vânt variabil, cel mult forța 2') > 0 .and. &
               index(o%view(), 'Marea Neagră') > 0 .and. index(o%view(), 'later') == 0, 'calm bulletin in Romanian')
    call check(text_width('ȘȚĂÂÎ', 12.0) == text_width('STAAI', 12.0), 'accents take no room of their own')
    call check(all([(CATALOGUE(k)%title(LANG_RO) /= '' .and. CATALOGUE(k)%blurb(LANG_RO) /= '', k = 1, N_SCENARIOS)]) .and. &
               all([(MISSIONS_LIST(k)%title(LANG_RO) /= '' .and. MISSIONS_LIST(k)%brief(LANG_RO) /= '', k = 1, N_MISSIONS)]), &
               'every scenario and mission has Romanian texts')
  end subroutine wording

end program test_units
