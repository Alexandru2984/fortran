!> A strict parser for the small part of HTTP/1.1 the server speaks. It accepts only
!> what it understands; anything ambiguous (the raw material of request smuggling) is
!> refused. The module does no input or output, so it can be tested on plain strings.
module http
  use kinds
  implicit none
  private

  integer, parameter, public :: REQ_MAX = 8192, BODY_MAX = 2048

  type, public :: request
    character(8) :: method = ''
    character(128) :: path = ''
    character(1024) :: query = ''
    character(BODY_MAX) :: body = ''
    character(32) :: world = ''              !< X-World header: the private planet
    logical :: own_header = .false.          !< X-World was sent, so this is not a foreign form
    character(64) :: client = ''             !< X-Real-IP, set by the reverse proxy
    character(48) :: if_none_match = ''
    logical :: keep_alive = .true.
    integer :: body_len = 0
    integer :: total = 0                     !< bytes consumed from the buffer
  end type request

  integer, parameter, public :: PARSE_MORE = 0, PARSE_OK = 1

  public :: parse_request, param, param_num, param_int, status_text, client_key

contains

  !> Returns PARSE_MORE, PARSE_OK or an HTTP error status.
  subroutine parse_request(buf, n, r, status)
    character(*), intent(in) :: buf
    integer, intent(in) :: n
    type(request), intent(inout) :: r
    integer, intent(out) :: status
    character(2), parameter :: CRLF = achar(13) // achar(10)
    integer :: head, p, q, e, k, length, ios
    logical :: have_length, have_host
    character(32) :: name
    character(:), allocatable :: v

    r = request()
    status = PARSE_MORE
    head = index(buf(1:n), CRLF // CRLF)
    if (head == 0) then
      if (n >= REQ_MAX - BODY_MAX) status = 431
      return
    end if
    if (head > REQ_MAX - BODY_MAX) then
      status = 431; return
    end if
    status = 400
    ! Printable ASCII only between the line ends: no bare CR or LF, no NUL, no tabs.
    p = 1
    do while (p < head)
      k = iachar(buf(p:p))
      if (k == 13) then
        if (buf(p:p + 1) /= CRLF) return
        p = p + 2
      else if (k < 32 .or. k > 126) then
        return
      else
        p = p + 1
      end if
    end do

    e = index(buf(1:head + 1), CRLF) - 1
    p = index(buf(1:e), ' ')
    if (p < 2 .or. p > 8) return
    r%method = buf(1:p - 1)
    q = index(buf(p + 1:e), ' ')
    if (q < 2) return
    q = p + q
    if (buf(q + 1:e) == 'HTTP/1.0') then
      r%keep_alive = .false.
    else if (buf(q + 1:e) /= 'HTTP/1.1') then
      status = 505; return
    end if
    if (buf(p + 1:p + 1) /= '/') return
    k = index(buf(p + 1:q - 1), '?')
    if (k == 0) k = q - p
    if (k - 1 > len(r%path) .or. q - 1 - (p + k) > len(r%query)) then
      status = 414; return
    end if
    r%path = buf(p + 1:p + k - 1)
    r%query = buf(p + k + 1:q - 1)

    length = 0; have_length = .false.; have_host = .false.
    p = e + 3
    do while (p < head)
      e = p + index(buf(p:head + 1), CRLF) - 2
      k = index(buf(p:e), ':')
      if (k < 2) return
      if (scan(buf(p:p + k - 2), ' ()<>@,;\"/[]?={}') > 0) return      ! also rejects folded lines
      if (k - 1 <= len(name)) then
        name = lower(buf(p:p + k - 2))
        v = trim(adjustl(buf(p + k:e)))
        select case (name)
        case ('host')
          if (have_host) return
          have_host = .true.
        case ('transfer-encoding')
          status = 501; return
        case ('expect')
          status = 417; return
        case ('content-length')
          if (have_length .or. len(v) == 0 .or. len(v) > 6 .or. verify(v, '0123456789') > 0) return
          have_length = .true.
          read (v, *, iostat=ios) length
          if (ios /= 0) return
        case ('connection')
          if (index(lower(v), 'close') > 0) r%keep_alive = .false.
        case ('x-world')
          if (r%own_header) return
          r%own_header = .true.
          if (v == 'none') then
            r%world = ''
          else if (len(v) == 32 .and. verify(v, '0123456789abcdef') == 0) then
            r%world = v
          else
            return
          end if
        case ('x-real-ip')
          if (len(v) > len(r%client) .or. verify(v, '0123456789abcdefABCDEF.:') > 0) return
          r%client = v
        case ('if-none-match')
          if (len(v) <= len(r%if_none_match)) r%if_none_match = v
        end select
      end if
      p = e + 3
    end do
    if (.not. have_host .and. r%keep_alive) return
    if (length > BODY_MAX) then
      status = 413; return
    end if
    r%body_len = length
    r%total = head + 3 + length
    if (n < r%total) then
      status = PARSE_MORE
      return
    end if
    if (length > 0) r%body = buf(head + 4:head + 3 + length)
    status = PARSE_OK
  end subroutine parse_request

  pure function lower(a) result(b)
    character(*), intent(in) :: a
    character(len(a)) :: b
    integer :: k
    b = a
    do k = 1, len(a)
      if (a(k:k) >= 'A' .and. a(k:k) <= 'Z') b(k:k) = achar(iachar(a(k:k)) + 32)
    end do
  end function lower

  !> Value of a parameter from the query (GET) or the form body (POST). Values are plain
  !> words and numbers: a percent sign or a plus is not decoded and will fail validation.
  pure function param(r, key) result(v)
    type(request), intent(in) :: r
    character(*), intent(in) :: key
    character(64) :: v
    character(:), allocatable :: s
    integer :: p, e, q
    if (r%method == 'POST') then
      s = r%body(1:r%body_len)
    else
      s = trim(r%query)
    end if
    v = ''
    p = 1
    do while (p <= len(s))
      e = index(s(p:), '&')
      e = merge(len(s), p + e - 2, e == 0)
      q = index(s(p:e), '=')
      if (q > 1) then
        if (s(p:p + q - 2) == key) then
          if (e - (p + q) + 1 <= len(v) .and. e >= p + q) v = s(p + q:e)
          return
        end if
      end if
      p = e + 2
    end do
  end function param

  !> A number within [lo, hi]. `ok` stays true for a missing optional value.
  subroutine param_num(r, key, x, lo, hi, ok, given)
    type(request), intent(in) :: r
    character(*), intent(in) :: key
    real(dp), intent(inout) :: x
    real(dp), intent(in) :: lo, hi
    logical, intent(inout) :: ok
    logical, intent(out), optional :: given
    character(64) :: v
    real(dp) :: y
    integer :: ios
    v = param(r, key)
    if (present(given)) given = v /= ''
    if (v == '') return
    ! Digits, one sign, one point: no exponents, no NaN, no list-directed surprises.
    if (len_trim(v) > 16 .or. verify(trim(v), '-0123456789.') > 0 .or. index(v(2:), '-') > 0 &
        .or. index(v, '.') /= index(v, '.', back=.true.) .or. scan(v, '0123456789') == 0) then
      ok = .false.; return
    end if
    read (v, '(f16.0)', iostat=ios) y
    if (ios /= 0) then
      ok = .false.; return
    end if
    if (.not. (y >= lo .and. y <= hi)) then
      ok = .false.; return
    end if
    x = y
  end subroutine param_num

  subroutine param_int(r, key, i, lo, hi, ok)
    type(request), intent(in) :: r
    character(*), intent(in) :: key
    integer, intent(inout) :: i
    integer, intent(in) :: lo, hi
    logical, intent(inout) :: ok
    real(dp) :: x
    x = i
    call param_num(r, key, x, real(lo, dp), real(hi, dp), ok)
    if (abs(x - anint(x)) > 0.0_dp) ok = .false.
    if (ok) i = nint(x)
  end subroutine param_int

  !> What counts as one visitor: an IPv4 address or an IPv6 /64 network.
  pure function client_key(ip) result(key)
    character(*), intent(in) :: ip
    character(64) :: key
    character(4) :: g(8), tail(8)
    integer :: k, nh, nt, start
    logical :: after
    key = ip
    if (ip == '') key = 'local'
    if (index(ip, ':') == 0 .or. index(ip, '.') > 0) return
    g = '0'; tail = '0'; nh = 0; nt = 0; after = .false.; start = 1
    do k = 1, len_trim(ip) + 1
      if (k <= len_trim(ip)) then
        if (ip(k:k) /= ':') cycle
      end if
      if (k > start) then
        if (k - start > 4 .or. nh + nt >= 8) return
        if (after) then
          nt = nt + 1; tail(nt) = ip(start:k - 1)
        else
          nh = nh + 1; g(nh) = ip(start:k - 1)
        end if
      else if (k > 1 .and. k <= len_trim(ip)) then
        after = .true.
      end if
      start = k + 1
    end do
    do k = 1, nt
      g(8 - nt + k) = tail(k)
    end do
    key = trim(g(1)) // ':' // trim(g(2)) // ':' // trim(g(3)) // ':' // trim(g(4)) // '::/64'
  end function client_key

  pure function status_text(code) result(s)
    integer, intent(in) :: code
    character(:), allocatable :: s
    select case (code)
    case (200); s = '200 OK'
    case (304); s = '304 Not Modified'
    case (400); s = '400 Bad Request'
    case (403); s = '403 Forbidden'
    case (404); s = '404 Not Found'
    case (405); s = '405 Method Not Allowed'
    case (408); s = '408 Request Timeout'
    case (409); s = '409 Conflict'
    case (410); s = '410 Gone'
    case (413); s = '413 Content Too Large'
    case (414); s = '414 URI Too Long'
    case (417); s = '417 Expectation Failed'
    case (429); s = '429 Too Many Requests'
    case (431); s = '431 Request Header Fields Too Large'
    case (501); s = '501 Not Implemented'
    case (503); s = '503 Service Unavailable'
    case (505); s = '505 HTTP Version Not Supported'
    case default; s = '500 Internal Server Error'
    end select
  end function status_text

end module http
