!> The handful of C library calls the server needs, bound directly from Fortran.
!> Linux only: structure layouts and constants follow the x86-64 and AArch64 glibc ABI.
module posix
  use, intrinsic :: iso_c_binding
  implicit none
  private

  integer(c_int), parameter, public :: AF_INET = 2, SOCK_STREAM = 1
  integer(c_int), parameter, public :: SOCK_FLAGS = int(o'2004000', c_int)       ! CLOEXEC | NONBLOCK
  integer(c_int), parameter, public :: SOL_SOCKET = 1, SO_REUSEADDR = 2
  integer(c_int), parameter, public :: IPPROTO_TCP = 6, TCP_NODELAY = 1
  integer(c_int), parameter, public :: MSG_NOSIGNAL = int(z'4000', c_int)
  integer(c_int), parameter, public :: EINTR = 4, EAGAIN = 11
  integer(c_short), parameter, public :: POLLIN = 1, POLLOUT = 4, POLLERR = 8, POLLHUP = 16, POLLNVAL = 32
  integer(c_int), parameter, public :: SIGINT = 2, SIGPIPE = 13, SIGTERM = 15

  type, bind(c), public :: sockaddr_in
    integer(c_short) :: family = 2
    integer(c_int16_t) :: port = 0              !< network order
    integer(c_int32_t) :: addr = 0              !< network order
    integer(c_signed_char) :: zero(8) = 0
  end type sockaddr_in

  type, bind(c), public :: pollfd
    integer(c_int) :: fd = -1
    integer(c_short) :: events = 0
    integer(c_short) :: revents = 0
  end type pollfd

  type, bind(c) :: timespec
    integer(c_long) :: sec = 0, nsec = 0
  end type timespec

  interface
    integer(c_int) function c_socket(domain, kind, protocol) bind(c, name='socket')
      import :: c_int
      integer(c_int), value :: domain, kind, protocol
    end function c_socket
    integer(c_int) function c_setsockopt(fd, level, name, val, len) bind(c, name='setsockopt')
      import :: c_int
      integer(c_int), value :: fd, level, name, len
      integer(c_int), intent(in) :: val
    end function c_setsockopt
    integer(c_int) function c_bind(fd, addr, len) bind(c, name='bind')
      import :: c_int, sockaddr_in
      integer(c_int), value :: fd, len
      type(sockaddr_in), intent(in) :: addr
    end function c_bind
    integer(c_int) function c_listen(fd, backlog) bind(c, name='listen')
      import :: c_int
      integer(c_int), value :: fd, backlog
    end function c_listen
    integer(c_int) function c_accept4(fd, addr, len, flags) bind(c, name='accept4')
      import :: c_int, c_ptr
      integer(c_int), value :: fd, flags
      type(c_ptr), value :: addr, len
    end function c_accept4
    integer(c_size_t) function c_recv(fd, buf, n, flags) bind(c, name='recv')
      import :: c_int, c_size_t, c_ptr
      integer(c_int), value :: fd, flags
      type(c_ptr), value :: buf
      integer(c_size_t), value :: n
    end function c_recv
    integer(c_size_t) function c_send(fd, buf, n, flags) bind(c, name='send')
      import :: c_int, c_size_t, c_ptr
      integer(c_int), value :: fd, flags
      type(c_ptr), value :: buf
      integer(c_size_t), value :: n
    end function c_send
    integer(c_int) function c_close(fd) bind(c, name='close')
      import :: c_int
      integer(c_int), value :: fd
    end function c_close
    integer(c_int) function c_poll(fds, n, timeout) bind(c, name='poll')
      import :: c_int, c_long, pollfd
      type(pollfd), intent(inout) :: fds(*)
      integer(c_long), value :: n
      integer(c_int), value :: timeout
    end function c_poll
    integer(c_int) function c_pipe2(fds, flags) bind(c, name='pipe2')
      import :: c_int
      integer(c_int), intent(out) :: fds(2)
      integer(c_int), value :: flags
    end function c_pipe2
    integer(c_size_t) function c_write(fd, buf, n) bind(c, name='write')
      import :: c_int, c_size_t, c_ptr
      integer(c_int), value :: fd
      type(c_ptr), value :: buf
      integer(c_size_t), value :: n
    end function c_write
    integer(c_size_t) function c_read(fd, buf, n) bind(c, name='read')
      import :: c_int, c_size_t, c_ptr
      integer(c_int), value :: fd
      type(c_ptr), value :: buf
      integer(c_size_t), value :: n
    end function c_read
    integer(c_size_t) function c_getrandom(buf, n, flags) bind(c, name='getrandom')
      import :: c_int, c_size_t, c_ptr
      type(c_ptr), value :: buf
      integer(c_size_t), value :: n
      integer(c_int), value :: flags
    end function c_getrandom
    integer(c_int) function c_clock_gettime(id, ts) bind(c, name='clock_gettime')
      import :: c_int, timespec
      integer(c_int), value :: id
      type(timespec), intent(out) :: ts
    end function c_clock_gettime
    type(c_funptr) function c_signal(sig, handler) bind(c, name='signal')
      import :: c_int, c_funptr
      integer(c_int), value :: sig
      type(c_funptr), value :: handler
    end function c_signal
    integer(c_int) function c_rename(a, b) bind(c, name='rename')
      import :: c_int, c_char
      character(kind=c_char), intent(in) :: a(*), b(*)
    end function c_rename
    type(c_ptr) function c_errno() bind(c, name='__errno_location')
      import :: c_ptr
    end function c_errno
  end interface

  !> Raised by SIGINT and SIGTERM; the loops of the server look at it.
  integer(c_int), volatile, bind(c, name='fw_stop_flag'), public :: stopping = 0

  public :: on_signal
  public :: c_socket, c_setsockopt, c_bind, c_listen, c_accept4, c_recv, c_send, c_close, c_poll, c_pipe2
  public :: c_write, c_read, c_signal
  public :: errno, monotonic, wall_clock, random_token, rename_file, port_order, parse_ipv4

contains

  subroutine on_signal(sig) bind(c)
    integer(c_int), value :: sig
    stopping = sig
  end subroutine on_signal

  integer(c_int) function errno()
    integer(c_int), pointer :: e
    call c_f_pointer(c_errno(), e)
    errno = e
  end function errno

  !> Seconds from an arbitrary origin; never jumps.
  real(c_double) function monotonic()
    type(timespec) :: t
    integer(c_int) :: rc
    rc = c_clock_gettime(1_c_int, t)
    monotonic = real(t%sec, c_double) + 1.0e-9_c_double * real(t%nsec, c_double)
  end function monotonic

  !> Seconds since 1970.
  integer(c_long) function wall_clock()
    type(timespec) :: t
    integer(c_int) :: rc
    rc = c_clock_gettime(0_c_int, t)
    wall_clock = t%sec
  end function wall_clock

  !> 128 bits from the kernel as 32 hexadecimal digits; blank if the kernel refuses.
  function random_token() result(s)
    character(32) :: s
    integer(c_signed_char), target :: b(16)
    character(16), parameter :: HEX = '0123456789abcdef'
    integer :: k, v
    s = ''
    if (c_getrandom(c_loc(b), 16_c_size_t, 0_c_int) /= 16) return
    do k = 1, 16
      v = iand(int(b(k)), 255)
      s(2 * k - 1:2 * k - 1) = HEX(v / 16 + 1:v / 16 + 1)
      s(2 * k:2 * k) = HEX(mod(v, 16) + 1:mod(v, 16) + 1)
    end do
  end function random_token

  logical function rename_file(a, b) result(ok)
    character(*), intent(in) :: a, b
    ok = c_rename(trim(a) // c_null_char, trim(b) // c_null_char) == 0
  end function rename_file

  pure integer(c_int16_t) function port_order(p)
    integer, intent(in) :: p
    port_order = transfer([achar(iand(p / 256, 255)), achar(iand(p, 255))], port_order)
  end function port_order

  pure subroutine parse_ipv4(t, addr, ok)
    character(*), intent(in) :: t
    integer(c_int32_t), intent(out) :: addr
    logical, intent(out) :: ok
    integer :: part(4), k, n, v
    character(1) :: b(4)
    part = -1; n = 1; v = -1; ok = .false.; addr = 0
    do k = 1, len_trim(t) + 1
      if (k > len_trim(t)) then
        part(n) = v
      else if (t(k:k) == '.') then
        part(n) = v; v = -1; n = n + 1
        if (n > 4) return
      else if (t(k:k) >= '0' .and. t(k:k) <= '9') then
        v = max(0, v) * 10 + iachar(t(k:k)) - 48
        if (v > 255) return
      else
        return
      end if
    end do
    if (n /= 4 .or. any(part < 0)) return
    do k = 1, 4
      b(k) = achar(part(k))
    end do
    addr = transfer(b, addr)
    ok = .true.
  end subroutine parse_ipv4

end module posix
