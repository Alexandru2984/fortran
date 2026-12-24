!> Shared state behind the API: the public planet, the pool of private planets, compute
!> budgets per visitor and the daily forecasting challenge.
!>
!> Concurrency: requests run on worker threads. Tables are guarded by named critical
!> sections; a private planet is used by one request at a time (a second one is told
!> that it is busy); the public planet is copied out under a lock.
module service
  use kinds
  use spectral
  use planet
  use scenarios
  use contours
  use analysis
  use chart
  use raster
  use imagefile
  use textbuf
  use frames
  use bulletin
  use postcards
  use missions
  use posix, only: monotonic, wall_clock, random_token, rename_file
  implicit none
  private

  integer, parameter, public :: MAX_WORLDS = 48, WORLDS_PER_CLIENT = 3
  integer, parameter :: MAX_CLIENTS = 512
  real(dp), parameter :: IDLE_LIMIT = 2400.0_dp        !< seconds before a private planet is dropped
  real(dp), parameter :: BUDGET_RATE = 0.6_dp          !< compute seconds given back per second
  real(dp), public :: budget_max = 12.0_dp             !< compute seconds a visitor can save up

  type :: slot
    character(32) :: token = ''
    character(64) :: client = ''
    logical :: busy = .false.
    real(dp) :: used = 0.0_dp
    type(world), allocatable :: w, twin
    type(attempt) :: job                       !< the mission this planet is on, if any
  end type slot
  type(slot), public, target :: pool(MAX_WORLDS)

  type :: account
    character(64) :: client = ''
    real(dp) :: left = 0.0_dp, seen = -1.0e9_dp
  end type account
  type(account) :: accounts(MAX_CLIENTS)

  type(world), allocatable :: live
  integer(i8), public :: live_since = 0
  logical, public :: live_ready = .false.
  real(dp) :: live_saved = 0.0_dp

  ! A chart of the public planet, redrawn at most every few minutes.
  type :: picture
    integer(int8), allocatable :: png(:)
    real(dp) :: made = -1.0e9_dp
  end type picture
  type(picture) :: charts(N_LANGS)

  integer, parameter, public :: DAILY_PAST = 9, DAILY_ALL = 21       !< six-hourly frames: 48 h + 72 h
  integer, parameter, public :: N_TOP = 10
  type, public :: score
    integer :: name = 0                        !< number of a player name
    real(dp) :: km = 0
  end type score
  type, public :: results
    character(10) :: date = ''
    character(11) :: storm = ''
    integer :: guesses = 0, n = 0
    type(score) :: top(N_TOP)
  end type results

  type, public :: challenge
    character(10) :: date = ''
    logical :: ready = .false.
    character(32) :: key = ''                  !< opens the frames that come after the guess
    character(11) :: name = ''
    real(dp) :: tlat(DAILY_ALL) = 0, tlon(DAILY_ALL) = 0, twind(DAILY_ALL) = 0      !< degrees, m/s
    real(dp) :: persist_km = 0
    integer :: guesses = 0, histogram(30) = 0                       !< errors in bins of 100 km
    type(text) :: frame(DAILY_ALL)
    integer :: n = 0
    type(score) :: top(N_TOP)                  !< best forecasts of the day, best first
    type(results) :: previous                  !< the last day on which somebody played
  end type challenge
  type(challenge), allocatable, public :: daily

  character(256) :: state_dir = ''

  ! Frames of the public planet are shared: a thousand viewers cost one encoding.
  type :: cached
    integer :: tick = -1
    type(text) :: body
  end type cached
  type(cached) :: live_frames(N_FIELDS)
  type(text) :: live_words(N_LANGS)
  real(dp) :: words_made = -1.0e9_dp

  integer(i8) :: guessed(4096) = 0_i8          !< hashes of visitors already counted today, forgotten the next day
  integer :: n_guessed = 0

  type, public :: record
    integer :: played = 0, won = 0, best = 0   !< finished attempts, successful ones, fewest moves
  end type record
  type(record) :: records(N_MISSIONS)

  public :: service_init, mission_finished, mission_records, budget_ok, budget_charge, world_open, world_take, world_release
  public :: live_copy, live_advance, live_save, live_chart, live_frame, live_bulletin, live_ticks
  public :: daily_prepare, daily_due, daily_score, today, pool_count, copy_text

contains

  subroutine service_init(dir)
    character(*), intent(in) :: dir
    integer(i8) :: seed
    state_dir = dir
    allocate (live, daily)
    seed = seed_from_text('public planet')
    call scenario_start(live, 1, seed)
    live_since = wall_clock()
    call live_load()
    call cards_init(dir)
    live_ready = .true.
    live_saved = monotonic()
  end subroutine service_init

  pure function iso_date(t) result(s)
    integer(i8), intent(in) :: t
    character(10) :: s
    integer(i8) :: z, era, doe, yoe, doy, mp, y, m, d
    ! Civil date from days since 1970 (Howard Hinnant's algorithm).
    z = t / 86400 + 719468
    era = z / 146097; doe = z - era * 146097
    yoe = (doe - doe / 1460 + doe / 36524 - doe / 146096) / 365
    doy = doe - (365 * yoe + yoe / 4 - yoe / 100)
    mp = (5 * doy + 2) / 153
    d = doy - (153 * mp + 2) / 5 + 1
    m = merge(mp + 3, mp - 9, mp < 10)
    y = yoe + era * 400 + merge(1, 0, m <= 2)
    write (s, '(i4.4,a,i2.2,a,i2.2)') y, '-', m, '-', d
  end function iso_date

  function today() result(s)
    character(10) :: s
    s = iso_date(int(wall_clock(), i8))
  end function today

  ! ---------------------------------------------------------------- compute budgets

  !> May this visitor start another computation? Budgets refill with time.
  logical function budget_ok(client) result(ok)
    character(*), intent(in) :: client
    integer :: k
    !$omp critical (accounts_lock)
    k = find_account(client)
    ok = accounts(k)%left > 0.0_dp
    !$omp end critical (accounts_lock)
  end function budget_ok

  subroutine budget_charge(client, seconds)
    character(*), intent(in) :: client
    real(dp), intent(in) :: seconds
    integer :: k
    !$omp critical (accounts_lock)
    k = find_account(client)
    accounts(k)%left = accounts(k)%left - seconds
    !$omp end critical (accounts_lock)
  end subroutine budget_charge

  integer function find_account(client) result(k)
    character(*), intent(in) :: client
    real(dp) :: now
    now = monotonic()
    do k = 1, MAX_CLIENTS
      if (accounts(k)%client == client .and. accounts(k)%seen > 0.0_dp) then
        accounts(k)%left = min(budget_max, accounts(k)%left + BUDGET_RATE * (now - accounts(k)%seen))
        accounts(k)%seen = now
        return
      end if
    end do
    k = minloc(accounts%seen, 1)
    accounts(k) = account(client=client, left=budget_max, seen=now)
  end function find_account

  ! ---------------------------------------------------------------- private planets

  integer function pool_count() result(n)
    !$omp critical (pool_lock)
    n = count(pool%token /= '')
    !$omp end critical (pool_lock)
  end function pool_count

  !> Reserve a slot for a new planet. Idle planets are recycled, a visitor's own first.
  subroutine world_open(client, k, token)
    character(*), intent(in) :: client
    integer, intent(out) :: k
    character(32), intent(out) :: token
    real(dp) :: now
    integer :: i, mine, oldest_mine, oldest
    k = 0
    token = random_token()
    if (token == '') return
    now = monotonic()
    !$omp critical (pool_lock)
    mine = 0; oldest_mine = 0; oldest = 0
    do i = 1, MAX_WORLDS
      if (pool(i)%token /= '' .and. .not. pool(i)%busy .and. now - pool(i)%used > IDLE_LIMIT) pool(i)%token = ''
      if (pool(i)%token == '') then
        if (.not. pool(i)%busy) k = i
        cycle
      end if
      if (pool(i)%client == client) mine = mine + 1
      if (pool(i)%busy) cycle
      if (pool(i)%client == client) then
        if (oldest_mine == 0) oldest_mine = i
        if (pool(i)%used < pool(oldest_mine)%used) oldest_mine = i
      end if
      if (oldest == 0) oldest = i
      if (pool(i)%used < pool(oldest)%used) oldest = i
    end do
    if (mine >= WORLDS_PER_CLIENT) k = oldest_mine
    if (k == 0 .and. oldest > 0) then
      if (now - pool(oldest)%used > 180.0_dp) k = oldest
    end if
    if (k > 0) then
      pool(k)%token = token; pool(k)%client = client; pool(k)%busy = .true.; pool(k)%used = now
    end if
    !$omp end critical (pool_lock)
    if (k == 0) return
    pool(k)%job = attempt()
    if (allocated(pool(k)%twin)) deallocate (pool(k)%twin)
    if (.not. allocated(pool(k)%w)) allocate (pool(k)%w)
  end subroutine world_open

  !> Claim a planet for one request: k > 0, or 0 = unknown, -1 = busy.
  subroutine world_take(token, k)
    character(32), intent(in) :: token
    integer, intent(out) :: k
    integer :: i
    k = 0
    if (token == '') return
    !$omp critical (pool_lock)
    do i = 1, MAX_WORLDS
      if (pool(i)%token == token) then
        if (pool(i)%busy) then
          k = -1
        else
          pool(i)%busy = .true.; pool(i)%used = monotonic(); k = i
        end if
        exit
      end if
    end do
    !$omp end critical (pool_lock)
  end subroutine world_take

  subroutine world_release(k)
    integer, intent(in) :: k
    !$omp critical (pool_lock)
    pool(k)%busy = .false.; pool(k)%used = monotonic()
    !$omp end critical (pool_lock)
  end subroutine world_release

  ! ---------------------------------------------------------------- missions

  subroutine mission_finished(a)
    type(attempt), intent(in) :: a
    !$omp critical (records_lock)
    associate (r => records(a%mission))
      r%played = r%played + 1
      if (a%state == WON) then
        r%won = r%won + 1
        r%best = merge(a%moves, min(r%best, a%moves), r%won == 1)
      end if
    end associate
    !$omp end critical (records_lock)
  end subroutine mission_finished

  function mission_records() result(r)
    type(record) :: r(N_MISSIONS)
    !$omp critical (records_lock)
    r = records
    !$omp end critical (records_lock)
  end function mission_records

  ! ---------------------------------------------------------------- public planet

  subroutine live_copy(w)
    type(world), intent(inout) :: w
    !$omp critical (live_lock)
    w = live
    !$omp end critical (live_lock)
  end subroutine live_copy

  !> One model hour. The season follows the planet's own calendar.
  subroutine live_advance()
    type(world), allocatable :: w
    allocate (w)
    w = live                      ! only this routine writes `live`, so reading needs no lock
    w%d%decl = 23.44_dp * sin(2.0_dp * PI * (w%ticks / 24.0_dp - 65.0_dp) / 365.25_dp)
    call planet_tick(w)
    !$omp critical (live_lock)
    live = w
    !$omp end critical (live_lock)
    if (monotonic() - live_saved > 600.0_dp) call live_save()
  end subroutine live_advance

  !> Write the public planet and today's scores, atomically, so a restart loses little.
  subroutine live_save()
    integer :: unit, ios
    type(world), allocatable :: w
    live_saved = monotonic()
    if (state_dir == '') return
    allocate (w)
    call live_copy(w)
    open (newunit=unit, file=trim(state_dir) // '/live.tmp', access='stream', form='unformatted', &
          status='replace', action='write', iostat=ios)
    if (ios /= 0) return
    write (unit, iostat=ios) 'FWL1', storage_size(w) / 8, live_since, w%dyn%vor, w%dyn%div, w%dyn%phi, w%stirring, &
      w%ticks, w%rng, w%next_id, w%ta, w%ts, w%q, w%rain, w%cloud, w%ash, w%ice
    !$omp critical (daily_lock)
    if (ios == 0) write (unit, iostat=ios) daily%date, daily%guesses, daily%histogram, daily%name, daily%n, &
      daily%top, daily%previous, n_guessed, guessed(:n_guessed)
    !$omp end critical (daily_lock)
    if (ios == 0) write (unit, iostat=ios) N_MISSIONS, mission_records()
    close (unit, iostat=ios)
    if (ios == 0) then
      if (.not. rename_file(trim(state_dir) // '/live.tmp', trim(state_dir) // '/live.bin')) &
        print '(a)', 'warning: could not store the public planet'
    end if
  end subroutine live_save

  subroutine live_load()
    integer :: unit, ios, bytes, guesses, hist(30), n
    character(11) :: storm
    type(score) :: top(N_TOP)
    type(results) :: previous
    integer(i8) :: since
    character(4) :: magic
    character(10) :: date
    type(world), allocatable :: w
    if (state_dir == '') return
    open (newunit=unit, file=trim(state_dir) // '/live.bin', access='stream', form='unformatted', &
          status='old', action='read', iostat=ios)
    if (ios /= 0) return
    allocate (w)
    w = live
    read (unit, iostat=ios) magic, bytes, since
    if (ios == 0 .and. magic == 'FWL1' .and. bytes == storage_size(w) / 8) then
      read (unit, iostat=ios) w%dyn%vor, w%dyn%div, w%dyn%phi, w%stirring, w%ticks, w%rng, w%next_id, &
        w%ta, w%ts, w%q, w%rain, w%cloud, w%ash, w%ice
      if (ios == 0) then
        w%dyn%fresh = .false.
        call planet_refresh(w)
        if (maxval(abs(w%u)) < 500.0_dp .and. maxval(abs(w%ta)) < 200.0_dp) then
          live = w; live_since = since
        end if
        read (unit, iostat=ios) date, guesses, hist
        if (ios == 0 .and. guesses >= 0) then
          daily%date = date; daily%guesses = guesses; daily%histogram = hist
          read (unit, iostat=ios) storm, n, top, previous        ! missing in files of the first version
          if (ios == 0 .and. n >= 0 .and. n <= N_TOP) then
            daily%name = storm; daily%n = n; daily%top = top; daily%previous = previous
            read (unit, iostat=ios) n
            if (ios == 0 .and. n >= 0 .and. n <= size(guessed)) then
              read (unit, iostat=ios) guessed(:n)
              if (ios == 0) n_guessed = n
              if (ios == 0) read (unit, iostat=ios) n
              if (ios == 0 .and. n == N_MISSIONS) read (unit, iostat=ios) records
              if (ios /= 0) records = record()
            end if
          end if
        end if
      end if
    end if
    close (unit, iostat=ios)
  end subroutine live_load

  integer function live_ticks() result(n)
    !$omp critical (live_lock)
    n = live%ticks
    !$omp end critical (live_lock)
  end function live_ticks

  subroutine live_frame(field, o)
    integer, intent(in) :: field
    type(text), intent(inout) :: o
    type(world), allocatable :: w
    !$omp critical (frames_lock)
    if (live_frames(field)%tick /= live_ticks()) then
      allocate (w)
      call live_copy(w)
      call build_frame(w, field, live_frames(field)%body)
      live_frames(field)%tick = w%ticks
    end if
    call copy_text(live_frames(field)%body, o)
    !$omp end critical (frames_lock)
  end subroutine live_frame

  subroutine live_bulletin(lang, o)
    integer, intent(in) :: lang
    type(text), intent(inout) :: o
    type(world), allocatable :: w
    type(outlook), allocatable :: f
    integer :: k
    !$omp critical (words_lock)
    if (monotonic() - words_made > 30.0_dp) then
      allocate (w, f)
      call live_copy(w)
      call look_ahead(w, f)
      do k = 1, N_LANGS
        call write_bulletin(w, f, k, live_words(k))
      end do
      words_made = monotonic()
    end if
    call copy_text(live_words(lang), o)
    !$omp end critical (words_lock)
  end subroutine live_bulletin

  subroutine copy_text(a, b)
    type(text), intent(in) :: a
    type(text), intent(inout) :: b
    call b%reset(a%n)
    b%s(1:a%n) = a%s(1:a%n)
    b%n = a%n; b%overflow = a%overflow
  end subroutine copy_text

  !> PNG of the public planet for social cards and embeds.
  subroutine live_chart(lang, o)
    integer, intent(in) :: lang
    type(text), intent(inout) :: o
    type(world), allocatable :: w
    type(canvas) :: c
    type(bytes) :: b
    logical :: stale
    !$omp critical (chart_lock)
    stale = monotonic() - charts(lang)%made > 300.0_dp
    if (stale) then
      allocate (w)
      call live_copy(w)
      call draw_chart(w, c, 1200, field_index('synoptic'), .false., lang)
      call png_encode(c, b)
      charts(lang)%png = b%b(1:b%n)
      charts(lang)%made = monotonic()
    end if
    associate (png => charts(lang)%png)
      call o%reset(size(png))
      o%s(1:size(png)) = transfer(png, repeat(' ', size(png)))
      o%n = size(png)
    end associate
    !$omp end critical (chart_lock)
  end subroutine live_chart

  ! ---------------------------------------------------------------- daily challenge

  logical function daily_due() result(due)
    !$omp critical (daily_lock)
    due = daily%date /= today() .or. .not. daily%ready
    !$omp end critical (daily_lock)
  end function daily_due

  !> Everybody gets the same storm on the same day: run Earth from a seed made of the
  !> date, pick a storm that lives long enough and moves, and record its true path.
  subroutine daily_prepare()
    type(world), allocatable :: w
    type(challenge), allocatable :: c
    character(10) :: date
    integer :: try, k, n, id, best, month
    integer :: ids(MAX_STORMS, DAILY_ALL)
    real(dp), dimension(MAX_STORMS, DAILY_ALL) :: la, lo, wi
    real(dp) :: moved, score, top, dl, plat, plon

    date = today()
    read (date(6:7), '(i2)') month
    allocate (w, c)
    tries: do try = 1, 8
      call scenario_start(w, merge(1, 2, month >= 10 .or. month <= 3), &
                          seed_from_text('daily ' // date // achar(48 + try)))
      do n = 1, 24 * 6
        call planet_tick(w)
      end do
      ids = 0
      do n = 1, DAILY_ALL
        if (n > 1) then
          do k = 1, 6
            call planet_tick(w)
          end do
        end if
        call build_frame(w, field_index('synoptic'), c%frame(n))
        do k = 1, MAX_STORMS
          if (.not. w%storms(k)%alive .or. w%storms(k)%missed > 0) cycle
          ids(k, n) = w%storms(k)%id
          la(k, n) = w%storms(k)%lat; lo(k, n) = w%storms(k)%lon; wi(k, n) = w%storms(k)%wind
        end do
      end do
      best = 0; top = 0.0_dp
      do k = 1, MAX_STORMS
        id = ids(k, DAILY_PAST)
        if (id == 0 .or. any(ids(k, :) /= id)) cycle
        if (abs(la(k, DAILY_PAST)) > 66.0_dp * DEG) cycle
        moved = distance_km(w, la(k, DAILY_PAST), lo(k, DAILY_PAST), la(k, DAILY_ALL), lo(k, DAILY_ALL))
        score = min(3500.0_dp, moved) + 20.0_dp * wi(k, DAILY_PAST)
        if (moved > 700.0_dp .and. score > top) then
          top = score; best = k
        end if
      end do
      if (best > 0) exit tries
    end do tries
    if (best == 0) return
    c%date = date
    c%name = model_name(1 + mod(ids(best, 1) * 7, 40))
    c%tlat = la(best, :) / DEG; c%tlon = modulo(lo(best, :) / DEG + 180.0_dp, 360.0_dp) - 180.0_dp; c%twind = wi(best, :)
    ! What a lazy forecaster would say: keep moving as in the last 24 hours.
    dl = modulo(c%tlon(DAILY_PAST) - c%tlon(DAILY_PAST - 4) + 180.0_dp, 360.0_dp) - 180.0_dp
    plat = max(-89.0_dp, min(89.0_dp, c%tlat(DAILY_PAST) + 3 * (c%tlat(DAILY_PAST) - c%tlat(DAILY_PAST - 4))))
    plon = c%tlon(DAILY_PAST) + 3 * dl
    c%persist_km = distance_km(w, plat * DEG, plon * DEG, la(best, DAILY_ALL), lo(best, DAILY_ALL))
    c%key = random_token(); c%ready = .true.
    !$omp critical (daily_lock)
    if (daily%date == date) then            ! scores restored from disk
      c%guesses = daily%guesses; c%histogram = daily%histogram; c%n = daily%n; c%top = daily%top
      c%previous = daily%previous
    else
      n_guessed = 0
      c%previous = daily%previous
      if (daily%n > 0) c%previous = results(daily%date, daily%name, daily%guesses, daily%n, daily%top)
    end if
    daily = c
    !$omp end critical (daily_lock)
  end subroutine daily_prepare

  !> Distance between a guess and the truth, and the share of players it beats (percent).
  !> Only the first guess of a visitor enters the statistics.
  subroutine daily_score(client, la, lo, name, km, beaten, points, counted, rank)
    character(*), intent(in) :: client
    real(dp), intent(in) :: la, lo
    real(dp), intent(out) :: km, beaten
    integer, intent(in) :: name
    integer, intent(out) :: points, rank              !< place among the best, or 0
    logical, intent(out) :: counted
    type(world), allocatable :: w
    integer(i8) :: h
    integer :: b
    rank = 0
    allocate (w)
    !$omp critical (daily_lock)
    h = seed_from_text(daily%date // client)
    km = distance_km(w, la * DEG, lo * DEG, daily%tlat(DAILY_ALL) * DEG, daily%tlon(DAILY_ALL) * DEG)
    b = min(30, 1 + int(km / 100.0_dp))
    beaten = 100.0_dp
    if (daily%guesses > 0) beaten = 100.0_dp * (sum(daily%histogram(b + 1:)) + 0.5_dp * daily%histogram(b)) / daily%guesses
    counted = n_guessed < size(guessed) .and. .not. any(guessed(:n_guessed) == h)
    if (counted) then
      n_guessed = n_guessed + 1; guessed(n_guessed) = h
      daily%guesses = daily%guesses + 1; daily%histogram(b) = daily%histogram(b) + 1
      b = 1 + count(daily%top(:daily%n)%km <= km)
      if (b <= N_TOP) then
        rank = b
        daily%n = min(N_TOP, daily%n + 1)
        daily%top(b + 1:daily%n) = daily%top(b:daily%n - 1)
        daily%top(b) = score(name, km)
      end if
    end if
    !$omp end critical (daily_lock)
    points = nint(100.0_dp * exp(-km / 1100.0_dp))
  end subroutine daily_score

end module service
