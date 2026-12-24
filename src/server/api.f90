!> The HTTP API. Every route is listed in `handle`; reading is GET, anything that changes
!> a planet is POST. Private planets are addressed by a secret token in the X-World header.
!> All POST requests must carry that header ("none" when there is no planet), which a form
!> on another site cannot send, so there is no cross-site request forgery to defend against.
module api
  use kinds
  use spectral
  use planet
  use scenarios
  use analysis
  use bulletin
  use chart
  use raster
  use imagefile
  use textbuf
  use http
  use frames
  use service
  use names
  use postcards
  use missions
  use static
  use posix, only: monotonic, wall_clock
  implicit none
  private

  type, public :: response
    integer :: status = 200
    character(40) :: ctype = 'application/json'
    character(40) :: cache = 'no-store'
    character(40) :: etag = ''
    logical :: page = .false.             !< part of the web client, needs its own policy
    logical :: framed = .false.           !< a page that other sites may show inside their own
    type(text) :: body
  end type response

  integer, parameter :: ENSEMBLE_THREADS = 3
  integer :: heavy_jobs = 0
  integer, parameter :: HEAVY_MAX = 2     !< ensembles and films running at the same time

  public :: handle, fail

contains

  subroutine fail(p, status, code, message)
    type(response), intent(inout) :: p
    integer, intent(in) :: status
    character(*), intent(in) :: code, message
    p%status = status; p%ctype = 'application/json'; p%cache = 'no-store'; p%etag = ''
    call p%body%reset(400)
    call p%body%put('{'); call p%body%kv_str('error', code); call p%body%kv_str('message', message); call p%body%put('}')
  end subroutine fail

  subroutine handle(r, p)
    type(request), intent(in) :: r
    type(response), intent(inout) :: p
    character(64) :: client
    logical :: get, post
    real(dp) :: t0

    p%status = 200; p%ctype = 'application/json'; p%cache = 'no-store'; p%etag = ''; p%page = .false.; p%framed = .false.
    p%body%n = 0; p%body%overflow = .false.
    get = r%method == 'GET' .or. r%method == 'HEAD'
    post = r%method == 'POST'
    client = client_key(r%client)

    if (.not. get .and. .not. post) then
      call fail(p, 405, 'method', 'Use GET or POST.')
      return
    end if
    if (r%path(1:5) /= '/api/' .and. r%path(1:3) /= '/p/' .and. r%path(1:6) /= '/ro/p/') then
      call site(r, p, get)
      return
    end if
    if (post .and. .not. r%own_header) then
      call fail(p, 403, 'header', 'POST needs an X-World header: a planet token, or "none".')
      return
    end if
    if (.not. budget_ok(client)) then
      call fail(p, 429, 'budget', 'You used up your share of computing time. It refills in a few seconds.')
      return
    end if

    t0 = monotonic()
    select case (r%path)
    case ('/api/health');         if (allowed(get)) call health()
    case ('/api/catalogue');      if (allowed(get)) call catalogue_route()
    case ('/api/frame');          if (allowed(get)) call frame_route()
    case ('/api/terrain');        if (allowed(get)) call terrain_route()
    case ('/api/point');          if (allowed(get)) call point_route()
    case ('/api/analysis');       if (allowed(get)) call analysis_route()
    case ('/api/flight');         if (allowed(get)) call flight_route()
    case ('/api/bulletin');       if (allowed(get)) call bulletin_route()
    case ('/api/chart.png');      if (allowed(get)) call chart_route()
    case ('/api/daily');          if (allowed(get)) call daily_route()
    case ('/api/card.png');       if (allowed(get)) call card_chart_route()
    case ('/api/missions');       if (allowed(get)) call missions_route()
    case ('/api/share');          if (allowed(post)) call share_route()
    case ('/api/daily/frame');    if (allowed(get)) call daily_frame_route()
    case ('/api/daily/guess');    if (allowed(post)) call daily_guess_route()
    case ('/api/forecast');       if (allowed(post)) call forecast_route()
    case ('/api/film.gif');       if (allowed(post)) call film_route()
    case ('/api/world');          if (allowed(post)) call world_route()
    case ('/api/world/step');     if (allowed(post)) call step_route()
    case ('/api/world/brush');    if (allowed(post)) call brush_route()
    case ('/api/world/dials');    if (allowed(post)) call dials_route()
    case ('/api/world/pin');      if (allowed(post)) call pin_route()
    case ('/api/world/balloon');  if (allowed(post)) call balloon_route()
    case ('/api/world/butterfly'); if (allowed(post)) call butterfly_route()
    case default
      if (r%path(1:5) /= '/api/') then
        if (allowed(get)) call card_page_route(merge(LANG_RO, LANG_EN, r%path(1:4) == '/ro/'))
      else
        call fail(p, 404, 'route', 'No such endpoint.')
      end if
    end select
    call budget_charge(client, monotonic() - t0)
    if (p%body%overflow) call fail(p, 500, 'overflow', 'The answer did not fit its buffer.')

  contains

    ! Internal procedures are never passed as arguments: that would need executable stack.
    logical function allowed(method_ok) result(ok)
      logical, intent(in) :: method_ok
      ok = method_ok
      if (.not. ok) call fail(p, 405, 'method', merge('Use POST.', 'Use GET. ', get))
    end function allowed

    subroutine bad(what)
      character(*), intent(in) :: what
      call fail(p, 400, 'parameter', 'Missing or invalid: ' // what)
    end subroutine bad

    !> Claim the caller's private planet. On failure the response is already set.
    integer function mine() result(k)
      call world_take(r%world, k)
      if (k == 0) call fail(p, 410, 'gone', 'This planet has expired. Start a new one.')
      if (k < 0) call fail(p, 409, 'busy', 'This planet is still computing the previous request.')
    end function mine

    !> A copy of the private planet, or of the public one when no token is given.
    logical function borrowed(w) result(ok)
      type(world), intent(inout) :: w
      integer :: k
      ok = .true.
      if (r%world == '') then
        call live_copy(w)
      else
        k = mine()
        ok = k > 0
        if (ok) then
          w = pool(k)%w
          call world_release(k)
        end if
      end if
    end function borrowed

    logical function field_given(f) result(ok)
      integer, intent(out) :: f
      character(64) :: v
      v = param(r, 'field')
      f = 1
      if (v /= '') f = field_index(trim(v))
      ok = f > 0
      if (.not. ok) then
        f = 1
        call bad('field')
      end if
    end function field_given

    logical function lang_given(lang) result(ok)
      integer, intent(out) :: lang
      character(64) :: v
      v = param(r, 'lang')
      lang = merge(LANG_RO, LANG_EN, v == 'ro')
      ok = v == '' .or. v == 'en' .or. v == 'ro'
      if (.not. ok) call bad('lang')
    end function lang_given

    logical function place(la, lo) result(ok)
      real(dp), intent(out) :: la, lo
      logical :: g1, g2
      la = 0; lo = 0; ok = .true.
      call param_num(r, 'lat', la, -90.0_dp, 90.0_dp, ok, g1)
      call param_num(r, 'lon', lo, -360.0_dp, 360.0_dp, ok, g2)
      ok = ok .and. g1 .and. g2
      lo = modulo(lo + 180.0_dp, 360.0_dp) - 180.0_dp
      if (.not. ok) call bad('lat, lon')
    end function place

    subroutine binary()
      p%ctype = 'application/octet-stream'
    end subroutine binary

    subroutine health()
      call p%body%reset(300)
      call p%body%put('{'); call p%body%kv_str('status', 'ok'); call p%body%kv_int('worlds', pool_count())
      call p%body%kv_int('capacity', MAX_WORLDS); call p%body%kv_int('live_tick', live_ticks()); call p%body%put('}')
    end subroutine health

    subroutine catalogue_route()
      integer :: lang
      if (.not. lang_given(lang)) return
      call build_catalogue(lang, p%body)
      p%cache = 'public, max-age=600'
    end subroutine catalogue_route

    ! While a mission runs, only its tools work and every use counts. Afterwards the planet is free.
    logical function on_mission(k)
      integer, intent(in) :: k
      on_mission = pool(k)%job%mission > 0 .and. pool(k)%job%state == RUNNING
    end function on_mission

    logical function move_allowed(k, tool, radius) result(ok)
      integer, intent(in) :: k
      character(*), intent(in) :: tool
      real(dp), intent(in) :: radius
      ok = .true.
      if (.not. on_mission(k)) return
      ok = mission_allows(pool(k)%job, pool(k)%w, tool, radius)
      if (tool == 'balloon' .and. any(pool(k)%w%balloons%alive)) then
        call fail(p, 403, 'mission', 'There is only one balloon, and it is in the air.')
      else if (.not. ok) then
        call fail(p, 403, 'mission', 'This tool or size is not part of the mission.')
      else if (pool(k)%job%moves >= MISSIONS_LIST(pool(k)%job%mission)%moves) then
        ok = .false.
        call fail(p, 403, 'moves', 'No moves are left. Let the time run, or start over.')
      end if
    end function move_allowed

    subroutine moved(k)
      integer, intent(in) :: k
      if (.not. on_mission(k)) return
      pool(k)%job%moves = pool(k)%job%moves + 1
      call mission_judge(pool(k)%job, pool(k)%w, .false.)
      if (.not. on_mission(k)) call mission_finished(pool(k)%job)
    end subroutine moved

    subroutine missions_route()
      type(record) :: got(N_MISSIONS)
      integer :: k
      got = mission_records()
      call p%body%reset(2000)
      call p%body%put('[')
      do k = 1, N_MISSIONS
        if (k > 1) call p%body%put(',')
        call p%body%put('{'); call p%body%kv_str('key', trim(MISSIONS_LIST(k)%key)); call p%body%kv_int('played', got(k)%played)
        call p%body%kv_int('won', got(k)%won); call p%body%kv_int('best', got(k)%best); call p%body%put('}')
      end do
      call p%body%put(']')
    end subroutine missions_route

    subroutine frame_route()
      integer :: f, k
      if (.not. field_given(f)) return
      if (r%world == '') then
        call live_frame(f, p%body)
      else
        k = mine()
        if (k <= 0) return
        call private_frame(k, f)
        call world_release(k)
      end if
      call binary()
    end subroutine frame_route

    subroutine private_frame(k, f)
      integer, intent(in) :: k, f
      if (allocated(pool(k)%twin)) then
        call build_frame(pool(k)%w, f, p%body, twin=pool(k)%twin)
      else
        call build_frame(pool(k)%w, f, p%body, job=pool(k)%job)
      end if
      call binary()
    end subroutine private_frame

    subroutine terrain_route()
      type(world), allocatable :: w
      allocate (w)
      if (.not. borrowed(w)) return
      call build_terrain(w, p%body)
      call binary()
    end subroutine terrain_route

    subroutine world_route()
      character(64) :: name
      character(32) :: token
      integer :: s, k, seed, goal
      logical :: ok
      type(world), allocatable :: w
      name = param(r, 'scenario'); ok = .true.
      s = 0; goal = 0
      if (name == 'mission') then
        goal = mission_index(trim(param(r, 'id')))
        if (goal == 0) then
          call bad('id'); return
        end if
      else if (name == 'card') then
        allocate (w)
        call card_load(param(r, 'id'), w, ok)
        if (.not. ok) then
          call fail(p, 404, 'card', 'This shared planet is no longer kept.')
          return
        end if
      else if (name /= 'live') then
        s = scenario_index(trim(name))
        if (s == 0) then
          call bad('scenario'); return
        end if
      end if
      seed = int(modulo(int(wall_clock(), i8) * 7919_i8 + int(1.0e6_dp * mod(monotonic(), 1000.0_dp), i8), 1000000000_i8))
      call param_int(r, 'seed', seed, 0, 999999999, ok)
      if (.not. ok) then
        call bad('seed'); return
      end if
      call world_open(client, k, token)
      if (k == 0) then
        call fail(p, 503, 'full', 'All private planets are in use. Try again in a minute.')
        return
      end if
      if (goal > 0) then
        call mission_begin(goal, pool(k)%w, pool(k)%job)
      else if (allocated(w)) then
        pool(k)%w = w
      else if (s == 0) then
        call live_copy(pool(k)%w)
      else
        call scenario_start(pool(k)%w, s, int(seed, i8))
      end if
      call world_release(k)
      call p%body%reset(300)
      call p%body%put('{'); call p%body%kv_str('world', token); call p%body%kv_str('scenario', trim(name))
      call p%body%kv_int('seed', seed); call p%body%put('}')
    end subroutine world_route

    !> Keep the planet as it is now, for others to open.
    subroutine share_route()
      type(world), allocatable :: w
      character(CARD_LEN) :: id
      integer :: outcome
      allocate (w)
      if (.not. borrowed(w)) return
      call card_save(client, w, id, outcome)
      select case (outcome)
      case (CARD_OK)
        call p%body%reset(200)
        call p%body%put('{'); call p%body%kv_str('id', id); call p%body%kv_str('path', '/p/' // id); call p%body%put('}')
      case (CARD_LIMIT); call fail(p, 429, 'cards', 'You can share ten planets a day. Try again tomorrow.')
      case (CARD_FULL);  call fail(p, 503, 'full', 'There is no room for another shared planet. Try again tomorrow.')
      case default;      call fail(p, 503, 'storage', 'This planet could not be stored.')
      end select
    end subroutine share_route

    subroutine card_page_route(lang)
      integer, intent(in) :: lang
      type(world), allocatable :: w
      character(len(r%path)) :: id
      logical :: ok
      allocate (w)
      id = r%path(merge(7, 4, lang == LANG_RO):)
      call card_load(trim(id), w, ok)
      if (ok) then
        call card_page(w, trim(id), lang, p%body)
      else
        call gone_page(lang, p%body)
        p%status = 404
      end if
      p%ctype = 'text/html; charset=utf-8'; p%page = .true.
    end subroutine card_page_route

    subroutine card_chart_route()
      type(world), allocatable :: w
      type(canvas) :: c
      type(bytes) :: b
      integer :: lang
      logical :: ok
      if (.not. lang_given(lang)) return
      allocate (w)
      call card_load(param(r, 'id'), w, ok)
      if (.not. ok) then
        call fail(p, 404, 'card', 'This shared planet is no longer kept.')
        return
      end if
      call draw_chart(w, c, 1200, field_index('synoptic'), .false., lang)
      call png_encode(c, b)
      call put_bytes(b)
      p%ctype = 'image/png'; p%cache = 'public, max-age=86400'            ! a card never changes
    end subroutine card_chart_route

    subroutine step_route()
      integer :: f, k, n, i
      logical :: ok
      if (.not. field_given(f)) return
      n = 1; ok = .true.
      call param_int(r, 'n', n, 1, 24, ok)
      if (.not. ok) then
        call bad('n (1 to 24)'); return
      end if
      k = mine()
      if (k <= 0) return
      do i = 1, n
        call planet_tick(pool(k)%w)
        if (allocated(pool(k)%twin)) call planet_tick(pool(k)%twin)
        if (on_mission(k)) then
          call mission_judge(pool(k)%job, pool(k)%w, .true.)
          if (.not. on_mission(k)) then                       ! show the hour in which it was decided
            call mission_finished(pool(k)%job)
            exit
          end if
        end if
      end do
      call private_frame(k, f)
      call world_release(k)
    end subroutine step_route

    subroutine brush_route()
      integer :: f, k
      real(dp) :: la, lo, radius, strength
      character(64) :: tool
      logical :: ok
      if (.not. field_given(f)) return
      if (.not. place(la, lo)) return
      ok = .true.; radius = 900.0_dp; strength = 0.6_dp
      call param_num(r, 'radius', radius, 100.0_dp, 20000.0_dp, ok)
      call param_num(r, 'strength', strength, 0.0_dp, 1.0_dp, ok)
      if (.not. ok) then
        call bad('radius or strength'); return
      end if
      tool = param(r, 'tool')
      k = mine()
      if (k <= 0) return
      if (.not. move_allowed(k, trim(tool), radius)) then
        continue                                              ! the answer is set
      else if (planet_brush(pool(k)%w, trim(tool), la, lo, radius, strength)) then
        call moved(k)
        call private_frame(k, f)
      else
        call bad('tool')
      end if
      call world_release(k)
    end subroutine brush_route

    subroutine dials_route()
      integer :: k
      logical :: ok
      type(dials) :: d
      k = mine()
      if (k <= 0) return
      ok = .true.
      if (on_mission(k)) then
        call fail(p, 403, 'mission', 'The dials are fixed during a mission.')
        call world_release(k)
        return
      end if
      d = pool(k)%w%d
      call param_num(r, 'rotation', d%rotation, 0.1_dp, 3.0_dp, ok)
      call param_num(r, 'sun', d%sun, 0.5_dp, 1.5_dp, ok)
      call param_num(r, 'co2', d%co2, 100.0_dp, 10000.0_dp, ok)
      call param_num(r, 'decl', d%decl, -45.0_dp, 45.0_dp, ok)
      call param_num(r, 'storminess', d%storminess, 0.0_dp, 3.0_dp, ok)
      if (ok) then
        pool(k)%w%d = d
        if (allocated(pool(k)%twin)) pool(k)%twin%d = d
        call p%body%reset(300)
        call p%body%put('{'); call p%body%kv_num('rotation', d%rotation, 2); call p%body%kv_num('sun', d%sun, 2)
        call p%body%kv_num('co2', d%co2, 0); call p%body%kv_num('decl', d%decl, 1)
        call p%body%kv_num('storminess', d%storminess, 2); call p%body%put('}')
      else
        call bad('dial out of range')
      end if
      call world_release(k)
    end subroutine dials_route

    subroutine pin_route()
      integer :: k
      real(dp) :: la, lo
      if (.not. place(la, lo)) return
      k = mine()
      if (k <= 0) return
      call planet_set_pin(pool(k)%w, la, lo)
      call build_point(pool(k)%w, la, lo, .true., p%body)
      call world_release(k)
    end subroutine pin_route

    !> Without coordinates: the pinned place with its history.
    subroutine point_route()
      type(world), allocatable :: w
      real(dp) :: la, lo
      logical :: pinned
      pinned = param(r, 'lat') == '' .and. param(r, 'lon') == ''
      if (.not. pinned) then
        if (.not. place(la, lo)) return
      end if
      allocate (w)
      if (.not. borrowed(w)) return
      if (pinned) then
        la = w%pin_lat; lo = w%pin_lon
      end if
      call build_point(w, la, lo, pinned, p%body)
    end subroutine point_route

    subroutine balloon_route()
      integer :: k, id
      real(dp) :: la, lo
      if (.not. place(la, lo)) return
      k = mine()
      if (k <= 0) return
      if (.not. move_allowed(k, 'balloon', 0.0_dp)) then
        call world_release(k)
        return
      end if
      id = planet_release_balloon(pool(k)%w, la, lo)
      call moved(k)
      call world_release(k)
      call p%body%reset(60)
      call p%body%put('{'); call p%body%kv_int('id', id); call p%body%put('}')
    end subroutine balloon_route

    !> Lorenz's question: a second planet that differs by one flap, about 1 m/s in one spot.
    subroutine butterfly_route()
      integer :: k
      real(dp) :: la, lo
      logical :: ok
      if (param(r, 'off') == '1') then
        k = mine()
        if (k <= 0) return
        if (allocated(pool(k)%twin)) deallocate (pool(k)%twin)
        call world_release(k)
      else
        if (.not. place(la, lo)) return
        k = mine()
        if (k <= 0) return
        if (on_mission(k)) then
          call fail(p, 403, 'mission', 'There is no butterfly during a mission.')
          call world_release(k)
          return
        end if
        if (.not. allocated(pool(k)%twin)) allocate (pool(k)%twin)
        pool(k)%twin = pool(k)%w
        ok = planet_brush(pool(k)%twin, 'jet', la, lo, 600.0_dp, 0.05_dp)
        call world_release(k)
      end if
      call p%body%reset(60); call p%body%put('{"ok":true}')
    end subroutine butterfly_route

    subroutine analysis_route()
      type(world), allocatable :: w
      allocate (w)
      if (.not. borrowed(w)) return
      call build_analysis(w, p%body)
    end subroutine analysis_route

    subroutine flight_route()
      type(world), allocatable :: w
      type(flight), allocatable :: f
      real(dp) :: q(4)
      logical :: ok, g(4)
      ok = .true.; q = 0
      call param_num(r, 'lat1', q(1), -89.0_dp, 89.0_dp, ok, g(1))
      call param_num(r, 'lon1', q(2), -180.0_dp, 180.0_dp, ok, g(2))
      call param_num(r, 'lat2', q(3), -89.0_dp, 89.0_dp, ok, g(3))
      call param_num(r, 'lon2', q(4), -180.0_dp, 180.0_dp, ok, g(4))
      if (.not. ok .or. .not. all(g)) then
        call bad('lat1, lon1, lat2, lon2'); return
      end if
      allocate (w, f)
      if (.not. borrowed(w)) return
      if (distance_km(w, q(1) * DEG, q(2) * DEG, q(3) * DEG, q(4) * DEG) < 300.0_dp .or. &
          distance_km(w, q(1) * DEG, q(2) * DEG, -q(3) * DEG, (q(4) + 180.0_dp) * DEG) < 300.0_dp) then
        call bad('the two places must be apart, and not exactly opposite each other'); return
      end if
      call plan_flight(w, q(1), q(2), q(3), q(4), f)
      call build_flight(f, p%body)
    end subroutine flight_route

    subroutine bulletin_route()
      type(world), allocatable :: w
      type(outlook), allocatable :: f
      integer :: lang
      if (.not. lang_given(lang)) return
      if (r%world == '') then
        call live_bulletin(lang, p%body)
      else
        allocate (w, f)
        if (.not. borrowed(w)) return
        call look_ahead(w, f)
        call write_bulletin(w, f, lang, p%body)
      end if
    end subroutine bulletin_route

    subroutine chart_route()
      type(world), allocatable :: w
      type(canvas) :: c
      type(bytes) :: b
      integer :: f, lang
      if (.not. field_given(f)) return
      if (.not. lang_given(lang)) return
      if (r%world == '' .and. param(r, 'field') == '') then
        call live_chart(lang, p%body)
        p%cache = 'public, max-age=300'
      else
        allocate (w)
        if (.not. borrowed(w)) return
        call draw_chart(w, c, 1200, f, .false., lang)
        call png_encode(c, b)
        call put_bytes(b)
      end if
      p%ctype = 'image/png'
    end subroutine chart_route

    subroutine put_bytes(b)
      type(bytes), intent(in) :: b
      integer :: k, m
      call p%body%reset(b%n)
      do k = 1, b%n, 4096
        m = min(4096, b%n - k + 1)
        call p%body%raw_i8(reshape(b%b(k:k + m - 1), [m, 1]))
      end do
    end subroutine put_bytes

    !> At most a few long computations at once; the rest are told to wait.
    logical function heavy_begin() result(ok)
      !$omp critical (heavy_lock)
      ok = heavy_jobs < HEAVY_MAX
      if (ok) heavy_jobs = heavy_jobs + 1
      !$omp end critical (heavy_lock)
      if (.not. ok) call fail(p, 503, 'queue', 'Other forecasts are being computed. Try again in a few seconds.')
    end function heavy_begin

    subroutine heavy_end(cpu_seconds)
      real(dp), intent(in) :: cpu_seconds
      !$omp critical (heavy_lock)
      heavy_jobs = heavy_jobs - 1
      !$omp end critical (heavy_lock)
      call budget_charge(client, cpu_seconds)
    end subroutine heavy_end

    subroutine forecast_route()
      type(world), allocatable :: w
      type(forecast_set), allocatable :: f
      real(sp), allocatable :: zs(:, :, :, :)
      real(dp), allocatable :: plume(:, :, :)
      real(dp) :: la, lo, t1, level, zm(NLAT), g, best
      integer :: days, members, k, j
      logical :: ok
      days = 5; members = 6; ok = .true.
      call param_int(r, 'days', days, 1, 7, ok)
      call param_int(r, 'members', members, 3, MAX_MEMBERS, ok)
      if (.not. ok) then
        call bad('days (1 to 7) or members (3 to 8)'); return
      end if
      if (.not. place(la, lo)) return
      allocate (w, f)
      if (.not. borrowed(w)) return
      if (.not. heavy_begin()) return
      call planet_set_pin(w, la, lo)
      allocate (zs(NLON, NLAT, PLUME_LEN, members), plume(4, PLUME_LEN, members))
      ! The contour that follows the middle-latitude jet makes the most telling spaghetti.
      zm = sum(w%z, 1) / NLON; best = 0.0_dp; level = w%b%depth
      do j = 2, NLAT - 1
        if (lat(j) < 28 * DEG .or. lat(j) > 62 * DEG) cycle
        g = abs(zm(j + 1) - zm(j - 1))
        if (g > best) then
          best = g; level = 60.0_dp * anint((w%b%depth + zm(j)) / 60.0_dp)
        end if
      end do
      t1 = monotonic()
      ! The members write to plain arrays: gfortran 15 loses updates to a component of an
      ! allocatable object inside a parallel region.
      !$omp parallel do schedule(dynamic, 1) num_threads(ENSEMBLE_THREADS)
      do k = 1, members
        call ensemble_member(w, k, days, plume(:, :, k), zs(:, :, :, k))
      end do
      !$omp end parallel do
      f%plume(:, :, :members) = plume
      call ensemble_finish(w, zs, members, days, level, f)
      call heavy_end((ENSEMBLE_THREADS - 1) * (monotonic() - t1))
      call build_forecast(w, f, p%body)
      call binary()
    end subroutine forecast_route

    !> The next three days as an animated GIF.
    subroutine film_route()
      type(world), allocatable :: w
      type(canvas) :: c
      type(bytes) :: b
      integer :: f, n, k, pal(3, 0:255), per, lang
      integer, allocatable :: lut(:), idx(:)
      if (.not. field_given(f)) return
      if (.not. lang_given(lang)) return
      allocate (w)
      if (.not. borrowed(w)) return
      if (.not. heavy_begin()) return
      call bytes_init(b, 1000000)
      per = max(1, nint(4 * 3600 / w%b%tick))
      do n = 0, 18
        call draw_chart(w, c, 600, f, .true., lang)
        if (n == 0) then
          call make_palette(c, pal)
          allocate (lut(0:32767), idx(c%w * c%h)); lut = -1
          call gif_begin(b, c%w, c%h, pal)
        end if
        call map_colours(c, pal, lut, idx)
        call gif_frame(b, c%w, c%h, idx, merge(90, 14, n == 18))
        if (n == 18) exit
        do k = 1, per
          call planet_tick(w)
        end do
      end do
      call gif_end(b)
      call heavy_end(0.0_dp)
      call put_bytes(b)
      p%ctype = 'image/gif'
    end subroutine film_route

    subroutine daily_route()
      !$omp critical (daily_lock)
      if (.not. daily%ready) then
        call fail(p, 503, 'preparing', 'Today''s challenge is being computed. Try again in a few seconds.')
      else
        call p%body%reset(4000)
        call p%body%put('{'); call p%body%kv_str('date', daily%date); call p%body%kv_str('storm', trim(daily%name))
        call p%body%kv_int('frames', DAILY_PAST); call p%body%kv_int('step_hours', 6); call p%body%kv_int('lead_hours', 72)
        call p%body%kv_int('guesses', daily%guesses)
        call p%body%key('lat'); call p%body%nums(daily%tlat(:DAILY_PAST), 1)
        call p%body%key('lon'); call p%body%nums(daily%tlon(:DAILY_PAST), 1)
        call put_top(daily%n, daily%top)
        if (daily%previous%n > 0) then
          call p%body%key('previous'); call p%body%put('{'); call p%body%kv_str('date', daily%previous%date)
          call p%body%kv_str('storm', trim(daily%previous%storm)); call p%body%kv_int('guesses', daily%previous%guesses)
          call put_top(daily%previous%n, daily%previous%top); call p%body%put('}')
        end if
        call p%body%put('}')
      end if
      !$omp end critical (daily_lock)
    end subroutine daily_route

    subroutine put_top(n, top)
      integer, intent(in) :: n
      type(score), intent(in) :: top(:)
      integer :: k
      call p%body%key('top'); call p%body%put('[')
      do k = 1, n
        if (k > 1) call p%body%put(',')
        call p%body%put('{'); call p%body%kv_str('name', trim(player_name(top(k)%name))); call p%body%kv_num('km', top(k)%km, 0)
        call p%body%put('}')
      end do
      call p%body%put(']')
    end subroutine put_top

    subroutine daily_frame_route()
      integer :: n
      logical :: ok
      n = 0; ok = .true.
      call param_int(r, 'n', n, 1, DAILY_ALL, ok)
      if (n == 0 .or. .not. ok) then
        call bad('n'); return
      end if
      !$omp critical (daily_lock)
      if (.not. daily%ready) then
        call fail(p, 503, 'preparing', 'Today''s challenge is being computed.')
      else if (n > DAILY_PAST .and. param(r, 'key') /= daily%key) then
        call fail(p, 403, 'future', 'Make your forecast first.')
      else
        call copy_text(daily%frame(n), p%body)
        call binary()
      end if
      !$omp end critical (daily_lock)
    end subroutine daily_frame_route

    subroutine daily_guess_route()
      real(dp) :: la, lo, km, beaten
      integer :: points, name, rank
      logical :: counted, ready, ok
      if (.not. place(la, lo)) return
      ok = .true.
      name = int(modulo(int(1.0e6_dp * mod(monotonic(), 1000.0_dp), i8), int(N_NAMES, i8)))
      call param_int(r, 'name', name, 0, N_NAMES - 1, ok)
      if (.not. ok) then
        call bad('name'); return
      end if
      !$omp critical (daily_lock)
      ready = daily%ready
      !$omp end critical (daily_lock)
      if (.not. ready) then
        call fail(p, 503, 'preparing', 'Today''s challenge is being computed.'); return
      end if
      call daily_score(client, la, lo, name, km, beaten, points, counted, rank)
      call p%body%reset(4000)
      !$omp critical (daily_lock)
      call p%body%put('{'); call p%body%kv_str('date', daily%date); call p%body%kv_num('km', km, 0)
      call p%body%kv_int('points', points); call p%body%kv_num('beaten', beaten, 0)
      call p%body%kv_num('persistence_km', daily%persist_km, 0); call p%body%kv_int('guesses', daily%guesses)
      call p%body%kv_int('counted', merge(1, 0, counted)); call p%body%kv_str('key', daily%key)
      call p%body%kv_str('name', trim(player_name(name))); call p%body%kv_int('rank', rank); call put_top(daily%n, daily%top)
      call p%body%kv_int('frames', DAILY_ALL)
      call p%body%key('histogram'); call p%body%nums(real(daily%histogram, dp), 0)
      call p%body%key('lat'); call p%body%nums(daily%tlat, 1); call p%body%key('lon'); call p%body%nums(daily%tlon, 1)
      call p%body%put('}')
      !$omp end critical (daily_lock)
    end subroutine daily_guess_route
  end subroutine handle

  !> The web client, only when a directory was configured.
  subroutine site(r, p, get)
    type(request), intent(in) :: r
    type(response), intent(inout) :: p
    logical, intent(in) :: get
    character(140) :: path
    logical :: ok
    ok = .false.
    if (static_dir /= '' .and. get) then
      path = r%path
      if (path(len_trim(path):) == '/') path = trim(path) // 'index'
      if (index(path, '.') == 0) path = trim(path) // '.html'
      if (safe_path(trim(path))) then
        p%ctype = content_type(trim(path))
        if (p%ctype /= '') call read_file(trim(path), p%body, ok)
      end if
      if (.not. ok) then
        call read_file(merge('/ro/404.html', '/404.html   ', path(1:4) == '/ro/'), p%body, ok)
        p%status = 404; p%ctype = 'text/html; charset=utf-8'
      end if
      p%cache = 'no-cache'; p%page = .true.
      p%framed = path == '/embed.html' .or. path == '/ro/embed.html'
    end if
    if (.not. ok) then
      p%page = .false.
      call fail(p, 404, 'route', 'No such page.')
    end if
  end subroutine site

end module api
