!> Postcards: a planet frozen at one moment and kept on disk under a short public name, so
!> that it can be sent to somebody else. Files have fixed numbered names; what a visitor
!> sends is only ever compared with the names in memory and never becomes part of a path.
module postcards
  use kinds
  use spectral, only: area_mean
  use planet
  use scenarios, only: CATALOGUE
  use analysis, only: model_name
  use textbuf
  use posix, only: wall_clock, random_token, rename_file
  implicit none
  private

  integer, parameter, public :: CARD_LEN = 12, CARD_OK = 0, CARD_FULL = 1, CARD_LIMIT = 2, CARD_ERROR = 3
  integer, parameter :: MAX_CARDS = 500                !< about 0.9 MB each
  integer, parameter :: PER_CLIENT = 10                !< new ones per visitor and day
  integer(i8), parameter :: ONE_DAY = 86400_i8, KEEP = 7_i8 * ONE_DAY     !< kept at least this long after the last visit
  character(4), parameter :: MAGIC = 'FWP1'

  type :: card
    character(CARD_LEN) :: id = ''
    character(64) :: client = ''                       !< in memory only, never written
    integer(i8) :: made = 0, opened = 0
    logical :: ready = .false.
  end type card
  type(card) :: cards(MAX_CARDS)
  character(256) :: folder = ''

  character(*), parameter :: SITE = 'https://fortran.micutu.com', NL = achar(10)
  character(3), parameter :: BASES(N_LANGS) = [character(3) :: '', '/ro']

  public :: cards_init, card_save, card_load, card_page, gone_page

contains

  subroutine cards_init(dir)
    character(*), intent(in) :: dir
    type(card) :: c
    integer :: k, unit, ios
    folder = dir
    if (folder == '') return
    do k = 1, MAX_CARDS
      open (newunit=unit, file=path(k, 'bin'), access='stream', form='unformatted', status='old', action='read', iostat=ios)
      if (ios /= 0) cycle
      call read_header(unit, c, ios)
      close (unit)
      if (ios == 0) then
        c%ready = .true.
        cards(k) = c
      end if
    end do
  end subroutine cards_init

  pure function path(k, ending) result(p)
    integer, intent(in) :: k
    character(*), intent(in) :: ending
    character(len_trim(folder) + 11 + len(ending)) :: p
    character(4) :: n
    write (n, '(i4.4)') k
    p = trim(folder) // '/card-' // n // '.' // ending
  end function path

  !> ios /= 0 also when the file belongs to another version of the model.
  subroutine read_header(unit, c, ios)
    integer, intent(in) :: unit
    type(card), intent(out) :: c
    integer, intent(out) :: ios
    character(4) :: m
    integer :: bytes
    type(world), allocatable :: w
    read (unit, iostat=ios) m, bytes, c%opened, c%made, c%id
    if (ios == 0 .and. (m /= MAGIC .or. bytes /= storage_size(w) / 8)) ios = 1
  end subroutine read_header

  subroutine card_save(client, w, id, outcome)
    character(*), intent(in) :: client
    type(world), intent(in) :: w
    character(CARD_LEN), intent(out) :: id
    integer, intent(out) :: outcome
    character(32) :: token
    integer(i8) :: now
    integer :: k, slot, unit, ios
    logical :: ok
    outcome = CARD_ERROR; id = ''
    token = random_token()
    if (folder == '' .or. token == '') return
    now = wall_clock()
    !$omp critical (cards_lock)
    slot = 0
    if (count(cards%client == client .and. now - cards%made < ONE_DAY) >= PER_CLIENT) then
      outcome = CARD_LIMIT
    else
      do k = 1, MAX_CARDS
        if (cards(k)%id == '') then
          slot = k
          exit
        end if
        if (.not. cards(k)%ready .or. now - cards(k)%opened < KEEP) cycle
        if (slot == 0) slot = k
        if (cards(k)%opened < cards(slot)%opened) slot = k
      end do
      if (slot == 0) outcome = CARD_FULL
    end if
    if (slot > 0) cards(slot) = card(id=token(:CARD_LEN), client=client, made=now, opened=now, ready=.false.)
    !$omp end critical (cards_lock)
    if (slot == 0) return

    ! One file at a time: the Fortran runtime refuses to open the same file twice.
    !$omp critical (card_files)
    open (newunit=unit, file=path(slot, 'tmp'), access='stream', form='unformatted', status='replace', &
          action='write', iostat=ios)
    ok = ios == 0
    if (ok) then
      write (unit, iostat=ios) MAGIC, storage_size(w) / 8, now, now, token(:CARD_LEN), w
      ok = ios == 0
      close (unit, iostat=ios)
      ok = ok .and. ios == 0
      if (ok) ok = rename_file(path(slot, 'tmp'), path(slot, 'bin'))
    end if
    !$omp end critical (card_files)

    !$omp critical (cards_lock)
    if (ok) then
      cards(slot)%ready = .true.
    else
      cards(slot) = card()
    end if
    !$omp end critical (cards_lock)
    if (.not. ok) return
    id = token(:CARD_LEN)
    outcome = CARD_OK
  end subroutine card_save

  subroutine card_load(id, w, ok)
    character(*), intent(in) :: id
    type(world), intent(inout) :: w
    logical, intent(out) :: ok
    type(card) :: c
    integer(i8) :: now
    integer :: k, slot, unit, ios
    logical :: touch
    ok = .false.
    if (len_trim(id) /= CARD_LEN) return
    now = wall_clock()
    slot = 0; touch = .false.
    !$omp critical (cards_lock)
    do k = 1, MAX_CARDS
      if (cards(k)%id == id .and. cards(k)%ready) then
        slot = k
        touch = now - cards(k)%opened > ONE_DAY
        if (touch) cards(k)%opened = now
        exit
      end if
    end do
    !$omp end critical (cards_lock)
    if (slot == 0) return
    !$omp critical (card_files)
    open (newunit=unit, file=path(slot, 'bin'), access='stream', form='unformatted', status='old', &
          action='readwrite', iostat=ios)
    if (ios == 0) then
      call read_header(unit, c, ios)
      if (ios == 0 .and. c%id == id) then
        read (unit, iostat=ios) w
        ok = ios == 0
        if (ok .and. touch) write (unit, pos=9, iostat=ios) now        ! after the magic word and the size
      end if
      close (unit, iostat=ios)
    end if
    !$omp end critical (card_files)
  end subroutine card_load

  ! ---------------------------------------------------------------- pages

  !> The page behind a shared link. All words come from the program itself.
  subroutine card_page(w, id, lang, o)
    type(world), intent(in) :: w
    character(*), intent(in) :: id
    integer, intent(in) :: lang
    type(text), intent(inout) :: o
    character(:), allocatable :: name, title, base
    integer :: hours, k, n
    hours = nint(w%ticks * w%b%tick / 3600.0_dp)
    name = trim(CATALOGUE(w%scenario)%title(lang))
    title = name // say(lang, ', a planet to continue', ', o planetă de continuat')
    base = trim(BASES(lang))
    call o%reset(8000)
    call head(o, lang, title)
    call meta(o, 'og:type', 'website'); call meta(o, 'og:site_name', 'Fortran Weather')
    call meta(o, 'og:url', SITE // base // '/p/' // id)
    call meta(o, 'og:title', title)
    call meta(o, 'og:description', say(lang, &
              'Somebody stopped this planet for you. Open it and decide what the weather does next.', &
              'Cineva a oprit planeta asta pentru tine. Deschide-o și hotărăște ce face vremea mai departe.'))
    call meta(o, 'og:image', SITE // '/api/card.png?id=' // id // say(lang, '', '&amp;lang=ro'))
    call meta(o, 'og:image:width', '1200'); call meta(o, 'og:image:height', '625')
    call o%put('<meta name="twitter:card" content="summary_large_image">' // NL)
    call top(o, lang, '/p/' // id)
    call o%put('  <p class="issued">' // say(lang, 'Day ', 'Ziua ')); call o%int(hours / 24); call o%put(', ')
    if (mod(hours, 24) < 10) call o%put('0')
    call o%int(mod(hours, 24)); call o%put(':00</p>' // NL // '  <h1>' // name // '</h1>' // NL)
    call o%put('  <p class="lead">')
    if (w%b%thermo) then
      call o%put(say(lang, 'The mean temperature is ', 'Temperatura medie este de '))
      n = o%n
      call o%num(area_mean(w%ta - w%b%lapse * max(0.0_dp, w%oro)), 1)
      k = index(o%s(n + 1:o%n), '.')
      if (lang == LANG_RO .and. k > 0) o%s(n + k:n + k) = ','
      call o%put(say(lang, ' °C and the strongest wind ', ' °C, iar cel mai puternic vânt are '))
    else
      call o%put(say(lang, 'The strongest wind is ', 'Cel mai puternic vânt are '))
    end if
    call o%num(sqrt(maxval(w%u**2 + w%v**2)), 0); call o%put(' m/s.')
    n = 0
    do k = 1, size(w%storms)
      if (.not. w%storms(k)%alive .or. w%storms(k)%missed > 0 .or. model_name(w%storms(k)%name) == '') cycle
      n = n + 1
      if (n > 6) exit
      if (n == 1) call o%put(say(lang, ' On the map: ', ' Pe hartă: '))
      if (n > 1) call o%put(', ')
      call o%put(trim(model_name(w%storms(k)%name)))
    end do
    if (n > 0) call o%put('.')
    call o%put('</p>' // NL // '  <p class="wide"><a href="' // base // '/?card=' // id // '">' // &
               '<img src="/api/card.png?id=' // id // &
               say(lang, '', '&amp;lang=ro') // '" width="1200" height="625" alt="' // &
               say(lang, 'Chart of this planet', 'Harta acestei planete') // '"></a></p>' // NL)
    call o%put('  <p class="go"><a class="primary" href="' // base // '/?card=' // id // '">' // &
               say(lang, 'Open this planet', 'Deschide planeta') // '</a></p>' // NL)
    call o%put('  <p>' // say(lang, &
               'You get your own copy of this exact moment. Left alone, every copy has the same future; one touch changes it.', &
               'Primești copia ta a acestui moment. Neatinse, toate copiile au același viitor. O atingere îl schimbă.') // &
               '</p>' // NL)
    call bottom(o)
  end subroutine card_page

  subroutine gone_page(lang, o)
    integer, intent(in) :: lang
    type(text), intent(inout) :: o
    call o%reset(4000)
    call head(o, lang, say(lang, 'This planet is gone', 'Planeta asta nu mai există'))
    call top(o, lang, '/')
    call o%put('  <h1>' // say(lang, 'This planet is gone', 'Planeta asta nu mai există') // '</h1>' // NL // &
               '  <p class="lead">' // &
               say(lang, 'Shared planets are kept for at least a week after somebody last opened them. ' // &
               'This one was not opened in time, or the link is incomplete.', &
               'Planetele partajate se păstrează cel puțin o săptămână după ultima deschidere. ' // &
               'Aceasta nu a fost deschisă la timp sau linkul este incomplet.') // '</p>' // NL)
    call o%put('  <p class="go"><a class="primary" href="' // trim(BASES(lang)) // '/">' // &
               say(lang, 'See the public planet', 'Vezi planeta publică') // '</a></p>' // NL)
    call bottom(o)
  end subroutine gone_page

  subroutine head(o, lang, title)
    type(text), intent(inout) :: o
    integer, intent(in) :: lang
    character(*), intent(in) :: title
    call o%put('<!DOCTYPE html>' // NL // '<html lang="' // say(lang, 'en', 'ro') // '">' // NL // '<head>' // NL // &
               '<meta charset="utf-8">' // NL // &
               '<meta name="viewport" content="width=device-width, initial-scale=1, viewport-fit=cover">' // NL // &
               '<title>' // title // '</title>' // NL // '<meta name="robots" content="noindex">' // NL // &
               '<meta name="theme-color" content="#f3f5f1">' // NL // &
               '<link rel="icon" href="/favicon.svg" type="image/svg+xml">' // NL // &
               '<link rel="stylesheet" href="/style.css?v=2">' // NL // &
               '<script type="module" src="/js/page.js"></script>' // NL)
  end subroutine head

  subroutine meta(o, name, content)
    type(text), intent(inout) :: o
    character(*), intent(in) :: name, content
    call o%put('<meta property="' // name // '" content="' // content // '">' // NL)
  end subroutine meta

  !> `path` is this page without the prefix of its language, for the link to the other one.
  subroutine top(o, lang, path)
    type(text), intent(inout) :: o
    integer, intent(in) :: lang
    character(*), intent(in) :: path
    character(:), allocatable :: base
    base = trim(BASES(lang))
    call o%put('</head>' // NL // '<body class="page">' // NL // '<header class="top">' // NL // &
               '  <a class="brand" href="' // base // '/">Fortran Weather</a>' // NL // '  <nav aria-label="Site">' // NL // &
               '    <a href="' // say(lang, '/how-it-works">How it works', '/ro/cum-functioneaza">Cum funcționează') // &
               '</a>' // NL)
    call o%put('    <a href="' // say(lang, '/scenarios">Scenarios', '/ro/scenarii">Scenarii') // '</a>' // NL // &
               '    <a class="extra" href="/developers">API</a>' // NL // &
               '    <a class="extra" href="https://github.com/Alexandru2984/fortran">' // say(lang, 'Source', 'Cod sursă') // &
               '</a>' // NL)
    call o%put('    <a href="' // trim(BASES(3 - lang)) // path // &
               say(lang, '" lang="ro" hreflang="ro" title="Română">RO', '" lang="en" hreflang="en" title="English">EN') // &
               '</a>' // NL // '  </nav>' // NL // '</header>' // NL // '<main class="prose">' // NL)
  end subroutine top

  subroutine bottom(o)
    type(text), intent(inout) :: o
    call o%put('</main>' // NL // '</body>' // NL // '</html>' // NL)
  end subroutine bottom

end module postcards
