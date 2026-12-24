!> The server process. One thread runs an event loop over all sockets and never computes;
!> a fixed team of workers runs the model; one more thread keeps the public planet turning
!> and prepares the daily challenge. Threads talk through two pipes that carry connection
!> numbers, so waiting costs nothing and there are no locks around the sockets.
program server
  use, intrinsic :: iso_c_binding
  use, intrinsic :: iso_fortran_env, only: error_unit
  use omp_lib
  use kinds
  use planet
  use scenarios
  use textbuf
  use http
  use posix
  use service
  use missions, only: missions_load
  use api
  use static
  implicit none

  integer, parameter :: MAX_CONN = 256, JOBS_PER_CLIENT = 3, QUEUE_PER_CLIENT = 24
  integer, parameter :: IDLE = 0, READING = 1, WORKING = 2, WRITING = 3, WAITING = 4
  real(dp), parameter :: READ_LIMIT = 10.0_dp, KEEP_LIMIT = 60.0_dp, WRITE_LIMIT = 60.0_dp, &
                         WAIT_LIMIT = 30.0_dp
  real(dp), parameter :: LIVE_PERIOD = 2.0_dp          !< seconds per model hour of the public planet

  type :: connection
    integer(c_int) :: fd = -1
    integer :: state = IDLE
    integer :: n = 0                                    !< bytes in the input buffer
    integer :: sent = 0
    real(dp) :: deadline = 0
    logical :: close_after = .false.
    character(64) :: client = ''
    character(REQ_MAX) :: in = ''
    type(request) :: req
    type(response) :: rsp
    type(text) :: head
  end type connection

  type(connection), allocatable, target :: conn(:)
  integer(c_int) :: listener, jobs(2), done(2)
  integer :: port, workers, me

  call configure()
  !$omp parallel num_threads(workers + 2) private(me)
  me = omp_get_thread_num()
  if (me == 0) then
    call event_loop()
  else if (me == 1) then
    call keeper()
  else
    call worker()
  end if
  !$omp end parallel
  call live_save()
  print '(a)', 'stopped'

contains

  subroutine configure()
    character(256) :: v, address, dir
    integer :: ios, rc
    integer(c_int32_t) :: addr
    logical :: ok
    type(sockaddr_in) :: sa
    type(c_funptr) :: old

    call get_environment_variable('FORTRAN_PORT', v)
    port = 8080
    if (v /= '') then
      read (v, *, iostat=ios) port
      if (ios /= 0 .or. port < 1 .or. port > 65535) call die('FORTRAN_PORT is not a port number')
    end if
    call get_environment_variable('FORTRAN_BIND_ADDR', address)
    if (address == '') address = '127.0.0.1'
    call parse_ipv4(address, addr, ok)
    if (.not. ok) call die('FORTRAN_BIND_ADDR is not an IPv4 address')
    call get_environment_variable('FORTRAN_WORKERS', v)
    workers = max(2, min(6, omp_get_num_procs() / 2))
    if (v /= '') then
      read (v, *, iostat=ios) workers
      if (ios /= 0 .or. workers < 1 .or. workers > 64) call die('FORTRAN_WORKERS must be 1 to 64')
    end if
    call get_environment_variable('FORTRAN_BUDGET', v)
    if (v /= '') then
      read (v, *, iostat=ios) budget_max
      if (ios /= 0 .or. .not. (budget_max > 0.0_dp .and. budget_max < 1.0e6_dp)) call die('FORTRAN_BUDGET is in seconds')
    end if
    call get_environment_variable('FORTRAN_STATIC', static_dir)
    call get_environment_variable('FORTRAN_STATE', dir)
    if (dir == '') call get_environment_variable('STATE_DIRECTORY', dir)       ! set by systemd
    call get_environment_variable('FORTRAN_LIBRARY', v)
    if (v == '') v = 'data/scenarios.bin'

    call omp_set_dynamic(.false.)
    call omp_set_max_active_levels(2)
    call planet_init_module()
    call library_load(trim(v), ok)
    if (.not. ok) call die('cannot read ' // trim(v) // '; run "make" to build it')
    call missions_load('data/missions.bin', ok)
    if (.not. ok) call die('cannot read data/missions.bin; it belongs to the source')
    call service_init(trim(dir))
    allocate (conn(MAX_CONN))

    old = c_signal(SIGPIPE, transfer(1_c_intptr_t, old))           ! SIG_IGN
    old = c_signal(SIGTERM, c_funloc(on_signal)); old = c_signal(SIGINT, c_funloc(on_signal))
    if (c_pipe2(jobs, int(o'2000000', c_int)) /= 0) call die('pipe failed')              ! CLOEXEC, blocking
    if (c_pipe2(done, SOCK_FLAGS) /= 0) call die('pipe failed')
    listener = c_socket(AF_INET, ior(SOCK_STREAM, SOCK_FLAGS), 0_c_int)
    if (listener < 0) call die('socket failed')
    rc = c_setsockopt(listener, SOL_SOCKET, SO_REUSEADDR, 1_c_int, 4_c_int)
    sa%port = port_order(port); sa%addr = addr
    if (c_bind(listener, sa, 16_c_int) /= 0) call die('cannot bind to ' // trim(address) // '; is the port taken?')
    if (c_listen(listener, 128_c_int) /= 0) call die('listen failed')
    print '(a,a,a,i0,a,i0,a)', 'listening on ', trim(address), ':', port, ' with ', workers, ' workers'
    flush (6)
  end subroutine configure

  subroutine die(message)
    character(*), intent(in) :: message
    write (error_unit, '(a)') 'error: ' // message
    stop 1
  end subroutine die

  ! ---------------------------------------------------------------- compute threads

  subroutine worker()
    integer(c_int), target :: k
    integer(c_int) :: rc
    integer(c_size_t) :: got
    do
      got = c_read(jobs(1), c_loc(k), 4_c_size_t)
      if (got /= 4) then
        if (got == 0) exit
        if (errno() == EINTR) cycle
        exit
      end if
      if (k < 1) exit
      call handle(conn(k)%req, conn(k)%rsp)
      do while (c_write(done(2), c_loc(k), 4_c_size_t) /= 4)
        rc = errno()
        if (rc /= EINTR .and. rc /= EAGAIN) exit
      end do
    end do
  end subroutine worker

  subroutine keeper()
    real(dp) :: next, now
    next = monotonic()
    do while (stopping == 0)
      if (daily_due()) call daily_prepare()
      call live_advance()
      now = monotonic()
      next = max(now, next + LIVE_PERIOD)
      do while (stopping == 0 .and. now < next)
        call nap(min(200, 1 + int(1000 * (next - now))))
        now = monotonic()
      end do
    end do
  end subroutine keeper

  subroutine nap(ms)
    integer, intent(in) :: ms
    type(pollfd) :: none(1)
    integer(c_int) :: rc
    rc = c_poll(none, 0_c_long, int(ms, c_int))
  end subroutine nap

  ! ---------------------------------------------------------------- event loop

  subroutine event_loop()
    type(pollfd) :: p(MAX_CONN + 2)
    integer :: who(MAX_CONN + 2), k, m, np
    integer(c_int) :: rc
    integer(c_int), target :: job
    real(dp) :: now, grace

    grace = huge(1.0_dp)
    do
      now = monotonic()
      if (stopping /= 0) then
        if (grace > 1.0e300_dp) grace = now + 5.0_dp
        if (now > grace .or. all(conn%state == IDLE .or. conn%state == READING)) exit
      end if
      p(1)%fd = done(1); p(1)%events = POLLIN
      p(2)%fd = listener; p(2)%events = POLLIN
      if (stopping /= 0) p(2)%fd = -1
      np = 2
      do k = 1, MAX_CONN
        select case (conn(k)%state)
        case (READING)
          np = np + 1; who(np) = k; p(np)%fd = conn(k)%fd; p(np)%events = POLLIN
        case (WRITING)
          np = np + 1; who(np) = k; p(np)%fd = conn(k)%fd; p(np)%events = POLLOUT
        end select
      end do
      rc = c_poll(p, int(np, c_long), 500_c_int)
      if (rc < 0) cycle                                   ! interrupted by a signal
      now = monotonic()
      do m = 3, np
        if (p(m)%revents == 0) cycle
        k = who(m)
        if (conn(k)%state == READING) then
          call receive(k, now)
        else
          call send_some(k, now)
        end if
      end do
      if (p(1)%revents /= 0) then
        do while (c_read(done(1), c_loc(job), 4_c_size_t) == 4)
          call respond(int(job), now)
        end do
        call dispatch()
      end if
      do k = 1, MAX_CONN
        if (conn(k)%state == IDLE .or. conn(k)%state == WORKING) cycle
        if (now > conn(k)%deadline) then
          if (conn(k)%state == READING .and. conn(k)%n > 0) then
            call fail(conn(k)%rsp, 408, 'timeout', 'The request took too long to arrive.')
            conn(k)%req = request(); conn(k)%close_after = .true.; conn(k)%n = 0
            call respond(k, now)
          else if (conn(k)%state == WAITING) then
            call fail(conn(k)%rsp, 503, 'queue', 'The server is busy. Try again in a few seconds.')
            call respond(k, now)
          else
            call drop(k)
          end if
        end if
      end do
      if (p(2)%revents /= 0 .and. p(2)%fd >= 0) call accept_all(now)
    end do
    rc = c_close(listener)
    do k = 1, workers
      job = 0
      if (c_write(jobs(2), c_loc(job), 4_c_size_t) /= 4) exit
    end do
  end subroutine event_loop

  !> Take new connections. When all slots are taken the quietest reader makes room, so
  !> idle sockets cannot lock anybody out.
  subroutine accept_all(now)
    real(dp), intent(in) :: now
    integer(c_int) :: fd, rc
    integer :: k, slot, taken
    do taken = 1, 64
      slot = 0
      do k = 1, MAX_CONN
        if (conn(k)%state == IDLE) then
          slot = k
          exit
        end if
      end do
      if (slot == 0) then
        do k = 1, MAX_CONN
          if (conn(k)%state /= READING) cycle
          if (slot == 0) slot = k
          if (conn(k)%deadline < conn(slot)%deadline) slot = k
        end do
        if (slot == 0) return                             ! everybody is busy: stay in the backlog
      end if
      fd = c_accept4(listener, c_null_ptr, c_null_ptr, SOCK_FLAGS)
      if (fd < 0) return
      if (conn(slot)%state == READING) call drop(slot)
      rc = c_setsockopt(fd, IPPROTO_TCP, TCP_NODELAY, 1_c_int, 4_c_int)
      conn(slot)%fd = fd; conn(slot)%state = READING; conn(slot)%n = 0
      conn(slot)%deadline = now + READ_LIMIT; conn(slot)%close_after = .false.
    end do
  end subroutine accept_all

  subroutine drop(k)
    integer, intent(in) :: k
    integer(c_int) :: rc
    rc = c_close(conn(k)%fd)
    conn(k)%fd = -1; conn(k)%state = IDLE; conn(k)%n = 0; conn(k)%client = ''
    ! Give large answers back to the system.
    if (allocated(conn(k)%rsp%body%s)) deallocate (conn(k)%rsp%body%s)
  end subroutine drop

  subroutine receive(k, now)
    integer, intent(in) :: k
    real(dp), intent(in) :: now
    integer(c_size_t) :: got
    integer(c_int) :: rc
    associate (c => conn(k))
      if (c%n >= REQ_MAX) then
        call drop(k)
        return
      end if
      got = c_recv(c%fd, c_loc(conn(k)%in(c%n + 1:c%n + 1)), int(REQ_MAX - c%n, c_size_t), 0_c_int)
      if (got == 0) then
        call drop(k)
      else if (got < 0) then
        rc = errno()
        if (rc /= EAGAIN .and. rc /= EINTR) call drop(k)
      else
        if (c%n == 0) c%deadline = now + READ_LIMIT       ! the clock starts with the first byte
        c%n = c%n + int(got)
        call try_parse(k, now)
      end if
    end associate
  end subroutine receive

  subroutine try_parse(k, now)
    integer, intent(in) :: k
    real(dp), intent(in) :: now
    integer :: status, queued
    associate (c => conn(k))
      call parse_request(c%in, c%n, c%req, status)
      if (status == PARSE_MORE) return
      if (status /= PARSE_OK) then
        ! The stream can no longer be trusted: answer and hang up.
        call fail(c%rsp, status, 'request', trim(status_text(status)))
        c%req = request(); c%close_after = .true.; c%n = 0
        call respond(k, now)
        return
      end if
      c%n = c%n - c%req%total
      if (c%n > 0) c%in(1:c%n) = c%in(c%req%total + 1:c%req%total + c%n)
      c%close_after = .not. c%req%keep_alive .or. stopping /= 0
      c%client = client_key(c%req%client)
      queued = count(conn%state == WAITING .and. conn%client == c%client)
      if (queued >= QUEUE_PER_CLIENT) then
        call fail(c%rsp, 429, 'concurrency', 'Too many requests at the same time.')
        call respond(k, now)
        return
      end if
      c%state = WAITING; c%deadline = now + WAIT_LIMIT
      call dispatch()
    end associate
  end subroutine try_parse

  !> Hand waiting requests to the workers, oldest first, a few at a time per visitor, so
  !> that one busy visitor cannot take all the workers.
  subroutine dispatch()
    logical :: skip(MAX_CONN)
    integer(c_int), target :: job
    integer :: k
    skip = .false.
    do
      k = 0
      do job = 1, MAX_CONN
        if (conn(job)%state /= WAITING .or. skip(job)) cycle
        if (k == 0) k = job
        if (conn(job)%deadline < conn(k)%deadline) k = job
      end do
      if (k == 0) return
      skip(k) = .true.
      if (count(conn%state == WORKING .and. conn%client == conn(k)%client) >= JOBS_PER_CLIENT) cycle
      conn(k)%state = WORKING
      job = k
      if (c_write(jobs(2), c_loc(job), 4_c_size_t) /= 4) call drop(k)
    end do
  end subroutine dispatch

  !> Build the response head and start sending.
  subroutine respond(k, now)
    integer, intent(in) :: k
    real(dp), intent(in) :: now
    character(2), parameter :: NL = achar(13) // achar(10)
    associate (c => conn(k), h => conn(k)%head, p => conn(k)%rsp)
      call h%reset(1500)
      call h%put('HTTP/1.1 ' // trim(status_text(p%status)) // NL)
      call h%put('Content-Type: ' // trim(p%ctype) // NL)
      call h%put('Content-Length: '); call h%int(p%body%n); call h%put(NL)
      call h%put('Cache-Control: ' // trim(p%cache) // NL)
      call h%put('X-Content-Type-Options: nosniff' // NL)
      if (p%page) then
        call h%put("Content-Security-Policy: default-src 'none'; script-src 'self'; style-src 'self'; img-src 'self' blob:; " &
                   // "font-src 'self'; connect-src 'self'; manifest-src 'self'; frame-src 'self'; base-uri 'none'; " &
                   // "form-action 'none'" // trim(merge("                        ", "; frame-ancestors 'none'", p%framed)) // NL)
        call h%put('Referrer-Policy: strict-origin-when-cross-origin' // NL)
      else
        call h%put("Content-Security-Policy: default-src 'none'; frame-ancestors 'none'" // NL)
        ! The public planet is open data. There are no cookies, so this exposes nothing private.
        call h%put('Access-Control-Allow-Origin: *' // NL)
        call h%put('Cross-Origin-Resource-Policy: cross-origin' // NL)
      end if
      if (p%status == 429 .or. p%status == 503) call h%put('Retry-After: 5' // NL)
      if (p%status == 405) call h%put('Allow: GET, HEAD, POST' // NL)
      call h%put('Connection: ' // trim(merge('close     ', 'keep-alive', c%close_after)) // NL // NL)
      if (c%req%method == 'HEAD') p%body%n = 0
      c%sent = 0; c%state = WRITING; c%deadline = now + WRITE_LIMIT
    end associate
    call send_some(k, now)
  end subroutine respond

  subroutine send_some(k, now)
    integer, intent(in) :: k
    real(dp), intent(in) :: now
    integer(c_size_t) :: put
    integer :: nh, nb
    associate (c => conn(k))
      nh = c%head%n; nb = c%rsp%body%n
      do while (c%sent < nh + nb)
        if (c%sent < nh) then
          put = c_send(c%fd, c_loc(conn(k)%head%s(c%sent + 1:c%sent + 1)), int(nh - c%sent, c_size_t), &
                       ior(MSG_NOSIGNAL, merge(int(z'8000', c_int), 0_c_int, nb > 0)))        ! MSG_MORE
        else
          put = c_send(c%fd, c_loc(conn(k)%rsp%body%s(c%sent - nh + 1:c%sent - nh + 1)), &
                       int(nh + nb - c%sent, c_size_t), MSG_NOSIGNAL)
        end if
        if (put < 0) then
          if (errno() == EINTR) cycle
          if (errno() /= EAGAIN) call drop(k)
          return
        end if
        c%sent = c%sent + int(put)
      end do
      if (c%close_after) then
        call drop(k)
        return
      end if
      c%state = READING; c%deadline = now + merge(READ_LIMIT, KEEP_LIMIT, c%n > 0)
      if (c%n > 0) call try_parse(k, now)                 ! a pipelined request is already here
    end associate
  end subroutine send_some

end program server
