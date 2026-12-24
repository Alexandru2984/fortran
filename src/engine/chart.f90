!> The printed weather chart: land and sea tints, a shaded field, height contours with
!> labels, pressure centres, fronts, storm tracks and a title block, drawn in Fortran.
module chart
  use kinds
  use spectral
  use planet
  use scenarios
  use contours
  use analysis
  use raster
  use coast_data
  implicit none
  private

  integer, parameter, public :: N_FIELDS = 8
  type, public :: field_info
    character(8) :: key
    character(28) :: title(N_LANGS)
    character(6) :: unit
  end type field_info
  type(field_info), parameter, public :: FIELDS(N_FIELDS) = [ &
    field_info('synoptic', [character(28) :: 'RAIN AND FRONTS', 'PLOAIE ȘI FRONTURI'], 'MM/H'), &
    field_info('temp', [character(28) :: 'AIR TEMPERATURE', 'TEMPERATURA AERULUI'], 'C'), &
    field_info('wind', [character(28) :: 'WIND SPEED', 'VITEZA VÂNTULUI'], 'M/S'), &
    field_info('height', [character(28) :: 'HEIGHT OF 500 HPA', 'ÎNĂLȚIMEA LA 500 HPA'], 'DAM'), &
    field_info('vort', [character(28) :: 'RELATIVE VORTICITY', 'VORTICITATE RELATIVĂ'], '1E-5/S'), &
    field_info('water', [character(28) :: 'WATER IN THE AIR', 'APA DIN AER'], 'MM'), &
    field_info('ash', [character(28) :: 'ASH AND DUST', 'CENUȘĂ ȘI PRAF'], 'OPT.D'), &
    field_info('ice', [character(28) :: 'ICE AND SNOW', 'GHEAȚĂ ȘI ZĂPADĂ'], '%') ]

  real(sp), parameter :: INK(3) = [23, 36, 43], PAPER(3) = [243, 245, 241], MAGENTA(3) = [168, 36, 110]
  real(sp), parameter :: SEA(3) = [215, 230, 234], SOIL(3) = [235, 221, 180], LINE(3) = [52, 84, 104]
  real(sp), parameter :: COLD(3) = [31, 79, 163], WARM(3) = [194, 49, 43]

  public :: draw_chart, field_values, field_index, field_range

contains

  pure integer function field_index(key) result(k)
    character(*), intent(in) :: key
    do k = 1, N_FIELDS
      if (FIELDS(k)%key == key) return
    end do
    k = 0
  end function field_index

  !> Grid values of a displayable field in the unit shown to people.
  subroutine field_values(w, k, g)
    type(world), intent(in) :: w
    integer, intent(in) :: k
    real(dp), intent(out) :: g(NLON, NLAT)
    select case (FIELDS(k)%key)
    case ('temp')
      g = w%ta
      if (w%b%thermo) g = g - w%b%lapse * max(0.0_dp, w%oro)
    case ('wind');   g = hypot(w%u, w%v)
    case ('height'); g = 0.1_dp * (w%b%depth + w%z)
    case ('vort');   call synth(w%dyn%vor(:, 2), g); g = 1.0e5_dp * g
    case ('water');  g = 3.0_dp * w%q
    case ('ash');    g = w%ash
    case ('ice');    g = 100.0_dp * w%ice
    case default;    g = w%rain
    end select
  end subroutine field_values

  !> Range of the colour scale. Earth-like planets keep fixed scales so that charts can be
  !> compared; Mars and Jupiter get one that fits, rounded so that it rarely changes.
  pure subroutine field_range(w, k, g, lo, hi)
    type(world), intent(in) :: w
    integer, intent(in) :: k
    real(dp), intent(in) :: g(NLON, NLAT)
    real(sp), intent(out) :: lo, hi
    real(sp) :: a, b, s
    call legend_range(k, lo, hi)
    if (w%b%surface == SURF_EARTH .or. w%b%surface == SURF_WATER) return
    a = real(minval(g), sp); b = real(maxval(g), sp)
    select case (FIELDS(k)%key)
    case ('temp', 'height', 'wind', 'vort')
      if (lo < 0.0_sp .and. abs(lo + hi) < 1.0_sp) then           ! symmetric scale
        b = 0.8_sp * max(abs(a), abs(b)); a = -b
      end if
      if (lo >= 0.0_sp .and. FIELDS(k)%key == 'wind') a = 0.0_sp
      s = max(1.0e-3_sp, (b - a) / 8.0_sp)
      s = s / 10.0_sp**floor(log10(s))
      s = merge(1.0_sp, merge(2.0_sp, merge(5.0_sp, 10.0_sp, s <= 5.0_sp), s <= 2.0_sp), s <= 1.0_sp) &
          * 10.0_sp**floor(log10(max(1.0e-3_sp, (b - a) / 8.0_sp)))
      lo = s * floor(a / s); hi = s * ceiling(b / s)
      if (hi - lo < s) hi = lo + s
    end select
  end subroutine field_range

  !> Colour and opacity of a value; the browser uses the same stops.
  pure subroutine shade(k, x, rgb, a)
    integer, intent(in) :: k
    real(sp), intent(in) :: x
    real(sp), intent(out) :: rgb(3), a
    select case (FIELDS(k)%key)
    case ('temp')
      call ramp([-50., -30., -15., 0., 10., 20., 30., 42.], reshape([44., 42., 107., 63., 99., 174., 127., 176., 214., &
        228., 238., 240., 243., 230., 184., 239., 184., 103., 217., 105., 60., 142., 31., 50.], [3, 8]), x, rgb)
      a = 0.86
    case ('wind')
      call ramp([0., 15., 30., 50., 75.], reshape([225., 234., 226., 183., 214., 198., 105., 170., 156., 44., 106., 126., &
        59., 42., 99.], [3, 5]), x, rgb)
      a = min(0.88, 0.1 + x / 22.)
    case ('height')
      call ramp([480., 516., 540., 564., 590.], reshape([110., 134., 168., 157., 185., 201., 214., 224., 220., 240., 226., &
        192., 232., 190., 140.], [3, 5]), x, rgb)
      a = 0.8
    case ('vort')
      call ramp([-12., -5., 0., 5., 12.], reshape([20., 94., 84., 122., 182., 168., 242., 243., 238., 200., 150., 196., &
        108., 34., 110.], [3, 5]), x, rgb)
      a = min(0.9, 0.15 + abs(x) / 5.)
    case ('water')
      call ramp([0., 15., 35., 60.], reshape([240., 236., 214., 158., 204., 188., 58., 132., 150., 28., 62., 104.], [3, 4]), x, rgb)
      a = 0.86
    case ('ash')
      call ramp([0., .5, 3., 10.], reshape([196., 178., 150., 164., 138., 112., 104., 80., 66., 46., 34., 34.], [3, 4]), x, rgb)
      a = min(0.94, 1.15 * (1. - exp(-1.6 * max(0., x))))
    case ('ice')
      rgb = [252., 253., 254.]; a = min(0.95, max(0., x) / 80.)
    case default
      call ramp([.05, .3, 1., 3., 8.], reshape([156., 201., 222., 95., 160., 205., 47., 96., 170., 118., 48., 142., 210., &
        60., 119.], [3, 5]), x, rgb)
      a = min(0.92, max(0., (x - 0.03) / 0.35))
    end select
  end subroutine shade

  pure subroutine ramp(at, col, x, rgb)
    real(sp), intent(in) :: at(:), col(:, :), x
    real(sp), intent(out) :: rgb(3)
    integer :: k
    real(sp) :: t
    k = 1
    do while (k < size(at) - 1 .and. x > at(min(size(at), k + 1)))
      k = k + 1
    end do
    t = min(1.0_sp, max(0.0_sp, (x - at(k)) / (at(k + 1) - at(k))))
    rgb = col(:, k) + (col(:, k + 1) - col(:, k)) * t
  end subroutine ramp

  pure function day_label(w, lang) result(s)
    type(world), intent(in) :: w
    integer, intent(in) :: lang
    character(20) :: s
    integer :: h, d
    h = nint(w%ticks * w%b%tick / 3600.0_dp)
    d = h / 24
    write (s, '(a,i0,a,i2.2,a)') trim(merge('ZIUA', 'DAY ', lang == LANG_RO)) // ' ', d, '  ', mod(h, 24), ':00'
  end function day_label

  subroutine draw_chart(w, c, width, field, plain, lang)
    type(world), intent(in) :: w
    type(canvas), intent(inout) :: c
    integer, intent(in) :: width, field
    logical, intent(in) :: plain          !< skip small print, for thumbnails and film frames
    integer, intent(in) :: lang
    type(line_set), allocatable :: l
    type(centre) :: ctr(MAX_CENTRES)
    real(dp) :: g(NLON, NLAT), level, step, speed(MAX_LINES), la, lo
    real(sp) :: rgb(3), a, x, y, s, base(3), v, xlab(200), ylab(200), lo_v, hi_v, lo0, hi0
    integer :: nlab, height, strip, px, py, k, p, n, f
    real(dp), parameter :: TOP = 82.0_dp

    s = width / 1200.0_sp
    strip = nint(merge(34.0_sp, 78.0_sp, plain) * s)
    height = nint(width * 2.0 * TOP / 360.0) + strip
    call c%create(width, height, PAPER)
    f = max(1, field); nlab = 0
    call field_values(w, f, g)
    call field_range(w, f, g, lo_v, hi_v); call legend_range(f, lo0, hi0)
    allocate (l)

    do py = 1, height - strip
      la = yla(real(py, sp))
      do px = 1, width
        lo = (px - 0.5_dp) * 360.0_dp / width - 180.0_dp
        base = SEA
        v = real(sample(w%land, la * DEG, lo * DEG), sp)
        if (w%b%surface == SURF_MARS) then
          base = [226., 188., 152.] + 30.0 * real(tanh(sample(w%oro, la * DEG, lo * DEG) / 5000.0_dp), sp)
        else if (w%b%surface == SURF_GAS) then
          base = [236., 228., 212.]
        else if (v > 0.5_sp) then
          base = SOIL
        end if
        if (f /= 8) base = base + ([250., 251., 252.] - base) * 0.75 * real(sample(w%ice, la * DEG, lo * DEG), sp)
        call shade(f, on_scale(real(sample(g, la * DEG, lo * DEG), sp)), rgb, a)
        c%px(:, px, py) = base + (rgb - base) * a
      end do
    end do

    ! Graticule and coast.
    do k = -150, 150, 30
      call c%segment(xlo(real(k, dp)), 1.0_sp, xlo(real(k, dp)), real(height - strip, sp), 0.7_sp, INK, 0.13_sp)
    end do
    do k = -60, 60, 30
      call c%segment(1.0_sp, yy(real(k, dp)), real(width, sp), yy(real(k, dp)), 0.7_sp, INK, merge(0.3_sp, 0.13_sp, k == 0))
    end do
    if (w%b%surface == SURF_EARTH) then
      do k = 1, COAST_LINES
        do p = coast_first(k), coast_first(k + 1) - 2
          if (abs(int(coast_lon(p)) - int(coast_lon(p + 1))) > 9000) cycle
          if (abs(int(coast_lon(p))) == 18000 .and. coast_lon(p) == coast_lon(p + 1)) cycle
          call c%segment((180 + 0.01 * coast_lon(p)) * width / 360, yy(0.01_dp * coast_lat(p)), &
                         (180 + 0.01 * coast_lon(p + 1)) * width / 360, yy(0.01_dp * coast_lat(p + 1)), &
                         1.1_sp * s, [96., 84., 60.], 0.75_sp)
        end do
      end do
    end if

    ! Height contours, every 60 m or a rounded step that gives about 15 lines.
    step = 60.0_dp
    do while ((maxval(w%z) - minval(w%z)) / step > 22.0_dp)
      step = 2.0_dp * step
    end do
    level = step * ceiling((w%b%depth + minval(w%z)) / step)
    do while (level < w%b%depth + maxval(w%z))
      l%nlines = 0; l%npts = 0
      call trace(w%b%depth + w%z, level, l, min_pts=8)
      a = merge(1.9_sp, 1.0_sp, mod(nint(level / step), 5) == 0)
      do k = 1, l%nlines
        call draw_line(k, a * s, LINE, 0.85_sp)
        if (.not. plain .and. l%first(k + 1) - l%first(k) > 24) call contour_label(k)
      end do
      level = level + step
    end do

    if (.not. plain .or. f == 1) then
      l%nlines = 0; l%npts = 0
      call find_fronts(w, l, speed)
      do k = 1, l%nlines
        call draw_front(k, speed(k))
      end do
    end if

    do k = 1, MAX_STORMS
      associate (t => w%storms(k))
        if (.not. t%alive .or. t%n < 2) cycle
        do p = 2, t%n
          if (abs(xlo(real(t%tlon(p), dp)) - xlo(real(t%tlon(p - 1), dp))) > width / 4) cycle
          call c%segment(xlo(real(t%tlon(p - 1), dp)), yy(real(t%tlat(p - 1), dp)), xlo(real(t%tlon(p), dp)), &
                         yy(real(t%tlat(p), dp)), 1.6_sp * s, MAGENTA, 0.75_sp)
        end do
        if (t%name > 0 .and. .not. plain) then
          x = xlo(t%lon / DEG); y = yy(t%lat / DEG)
          call halo_label(x + 9 * s, y - 9 * s, trim(model_name(t%name)), 9.5_sp * s, 1.4_sp * s, MAGENTA)
        end if
      end associate
    end do

    call find_centres(w, ctr, n)
    do k = 1, n
      x = xlo(ctr(k)%lon); y = yy(ctr(k)%lat)
      if (y < 14 * s .or. y > height - strip - 10 * s) cycle
      call halo_label(x - 6 * s, y + 8 * s, centre_letter(ctr(k)%high), 17.0_sp * s, 2.8_sp * s, &
                      merge(COLD, WARM, ctr(k)%high))
    end do
    call title_block()

  contains

    !> Position of a value on the default scale, for planets with a scale of their own.
    pure real(sp) function on_scale(v)
      real(sp), intent(in) :: v
      on_scale = lo0 + (v - lo_v) * (hi0 - lo0) / (hi_v - lo_v)
    end function on_scale

    pure real(dp) function yla(y)
      real(sp), intent(in) :: y
      yla = TOP - (y - 0.5_dp) * 360.0_dp / width
    end function yla
    pure real(sp) function yy(la)
      real(dp), intent(in) :: la
      yy = real((TOP - la) * width / 360.0_dp + 0.5_dp, sp)
      yy = min(real(height - strip, sp) + 400.0_sp, yy)
    end function yy
    pure real(sp) function xlo(lo)
      real(dp), intent(in) :: lo
      xlo = real((modulo(lo + 180.0_dp, 360.0_dp)) * width / 360.0_dp + 0.5_dp, sp)
    end function xlo

    subroutine draw_line(k, wd, rgb, al)
      integer, intent(in) :: k
      real(sp), intent(in) :: wd, rgb(3), al
      integer :: p, last
      real(sp) :: x1, x2, y1, y2
      last = l%first(k + 1) - 2
      do p = l%first(k), last
        x1 = xlo(real(l%lo(p), dp)); x2 = xlo(real(l%lo(p + 1), dp))
        y1 = yy(real(l%la(p), dp)); y2 = yy(real(l%la(p + 1), dp))
        if (abs(x2 - x1) > width / 2 .or. max(y1, y2) > height - strip) cycle
        call c%segment(x1, y1, x2, y2, wd, rgb, al)
      end do
    end subroutine draw_line

    !> High and low; in Romanian M for "maxim" and D for "depresiune".
    pure character(1) function centre_letter(high) result(ch)
      logical, intent(in) :: high
      ch = merge(merge('M', 'D', high), merge('H', 'L', high), lang == LANG_RO)
    end function centre_letter

    subroutine contour_label(k)
      integer, intent(in) :: k
      character(6) :: t
      integer :: p
      real(sp) :: x0, y0
      p = (l%first(k) + l%first(k + 1)) / 2
      write (t, '(i0)') nint(level / 10)
      x0 = xlo(real(l%lo(p), dp)); y0 = yy(real(l%la(p), dp))
      if (y0 > height - strip - 12 * s .or. y0 < 12 * s .or. nlab == size(xlab)) return
      if (any(abs(xlab(:nlab) - x0) < 30 * s .and. abs(ylab(:nlab) - y0) < 13 * s)) return
      nlab = nlab + 1; xlab(nlab) = x0; ylab(nlab) = y0
      call halo_label(x0 - 0.5 * text_width(trim(t), 8.0_sp * s), y0 + 4 * s, trim(t), 8.0_sp * s, 1.1_sp * s, INK)
    end subroutine contour_label

    subroutine halo_label(x, y, t, size, weight, rgb)
      real(sp), intent(in) :: x, y, size, weight, rgb(3)
      character(*), intent(in) :: t
      call c%label(x, y, t, size, weight + 3.4_sp * s, PAPER, 0.7_sp)
      call c%label(x, y, t, size, weight, rgb)
    end subroutine halo_label

    !> Triangles point where cold air is going, half discs where warm air is.
    subroutine draw_front(k, flow)
      integer, intent(in) :: k
      real(dp), intent(in) :: flow
      real(sp) :: rgb(3), x1, y1, x2, y2, run, nx, ny, d, gap, r, side
      real(dp) :: la, lo
      integer :: p
      logical :: is_cold
      is_cold = flow > 0.0_dp
      rgb = merge(COLD, WARM, is_cold)
      call draw_line(k, 2.6_sp * s, rgb, 1.0_sp)
      gap = 34.0_sp * s; run = 0.5_sp * gap; r = 6.0_sp * s
      do p = l%first(k), l%first(k + 1) - 2
        x1 = xlo(real(l%lo(p), dp)); y1 = yy(real(l%la(p), dp))
        x2 = xlo(real(l%lo(p + 1), dp)); y2 = yy(real(l%la(p + 1), dp))
        d = hypot(x2 - x1, y2 - y1)
        if (d < 0.01_sp .or. d > 200.0_sp) cycle
        run = run + d
        if (run < gap) cycle
        run = 0.0_sp
        nx = -(y2 - y1) / d; ny = (x2 - x1) / d
        ! Symbols sit on the side the front moves to: warm side for cold fronts.
        la = yla(y2 + 14 * s * ny) * DEG; lo = ((x2 + 14 * s * nx) * 360.0_dp / width - 180.0_dp) * DEG
        side = real(sample(w%ta, la, lo), sp)
        la = yla(y2 - 14 * s * ny) * DEG; lo = ((x2 - 14 * s * nx) * 360.0_dp / width - 180.0_dp) * DEG
        side = side - real(sample(w%ta, la, lo), sp)
        if ((side > 0.0_sp) .neqv. is_cold) then
          nx = -nx; ny = -ny
        end if
        if (is_cold) then
          call c%triangle([x2 - ny * r, x2 + ny * r, x2 + 1.5 * nx * r], [y2 + nx * r, y2 - nx * r, y2 + 1.5 * ny * r], rgb)
        else
          call half_disc(x2, y2, nx, ny, r, rgb)
        end if
      end do
    end subroutine draw_front

    subroutine half_disc(x0, y0, nx, ny, r, rgb)
      real(sp), intent(in) :: x0, y0, nx, ny, r, rgb(3)
      integer :: i, j
      do j = floor(y0 - r - 1), ceiling(y0 + r + 1)
        do i = floor(x0 - r - 1), ceiling(x0 + r + 1)
          if ((i - x0) * nx + (j - y0) * ny < 0.0_sp) cycle
          call c%blend(i, j, rgb, r + 0.5_sp - hypot(i - x0, j - y0))
        end do
      end do
    end subroutine half_disc

    subroutine title_block()
      integer :: y0, k
      real(sp) :: x, u, rgb(3), a
      character(40) :: t
      y0 = height - strip
      call c%rect(1, y0 + 1, width, height, PAPER, 1.0_sp)
      call c%segment(1.0_sp, y0 + 0.5_sp, real(width, sp), y0 + 0.5_sp, 1.6_sp * s, INK, 1.0_sp)
      if (plain) then
        call c%label(10 * s, height - 10 * s, 'FORTRAN.MICUTU.COM', 13.0_sp * s, 1.8_sp * s, INK)
        call c%label(330 * s, height - 10 * s, trim(day_label(w, lang)), 13.0_sp * s, 1.8_sp * s, MAGENTA)
        call c%label(620 * s, height - 10 * s, trim(CATALOGUE(w%scenario)%title(lang)), 13.0_sp * s, 1.5_sp * s, INK)
        return
      end if
      call c%label(18 * s, y0 + 36 * s, 'FORTRAN WEATHER', 20.0_sp * s, 3.0_sp * s, INK)
      call c%label(18 * s, y0 + 62 * s, 'FORTRAN.MICUTU.COM', 11.0_sp * s, 1.4_sp * s, INK)
      call c%segment(330 * s, y0 + 1.0_sp, 330 * s, real(height, sp), 1.0_sp * s, INK, 1.0_sp)
      call c%label(350 * s, y0 + 32 * s, trim(CATALOGUE(w%scenario)%title(lang)), 14.0_sp * s, 2.0_sp * s, INK)
      call c%label(350 * s, y0 + 60 * s, trim(day_label(w, lang)), 14.0_sp * s, 2.0_sp * s, MAGENTA)
      call c%segment(750 * s, y0 + 1.0_sp, 750 * s, real(height, sp), 1.0_sp * s, INK, 1.0_sp)
      call c%label(770 * s, y0 + 26 * s, trim(FIELDS(f)%title(lang)) // '  ' // trim(FIELDS(f)%unit), 10.0_sp * s, 1.4_sp * s, INK)
      do k = 0, nint(400 * s)
        x = 770 * s + k; u = lo_v + (hi_v - lo_v) * k / (400 * s)
        call shade(f, on_scale(u), rgb, a)
        rgb = SEA + (rgb - SEA) * a
        call c%rect(nint(x), nint(y0 + 34 * s), nint(x), nint(y0 + 48 * s), rgb, 1.0_sp)
      end do
      do k = 0, 4
        u = lo_v + (hi_v - lo_v) * k / 4
        write (t, '(i0)') nint(u)
        call c%label(770 * s + 100 * k * s - 0.5 * text_width(trim(t), 9.0_sp * s) * merge(0, 1, k == 0), y0 + 66 * s, trim(t), &
                     9.0_sp * s, 1.2_sp * s, INK)
      end do
    end subroutine title_block
  end subroutine draw_chart

  pure subroutine legend_range(k, lo, hi)
    integer, intent(in) :: k
    real(sp), intent(out) :: lo, hi
    lo = 0.0_sp
    select case (FIELDS(k)%key)
    case ('temp'); lo = -48; hi = 40
    case ('wind'); hi = 80
    case ('height'); lo = 480; hi = 600
    case ('vort'); lo = -12; hi = 12
    case ('water'); hi = 60
    case ('ice'); hi = 100
    case default; hi = 8
    end select
  end subroutine legend_range

end module chart
