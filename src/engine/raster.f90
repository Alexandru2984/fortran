!> A small software rasteriser: anti-aliased strokes, fills and a stroke font.
module raster
  use kinds
  implicit none
  private

  type, public :: canvas
    integer :: w = 0, h = 0
    real(sp), allocatable :: px(:, :, :)          !< (3, w, h), 0..255
  contains
    procedure :: create
    procedure :: blend
    procedure :: segment
    procedure :: disc
    procedure :: triangle
    procedure :: rect
    procedure :: label
  end type canvas

  !> Strokes on a 4 x 6 cell, "xy" pairs, blanks lift the pen. Upper case only, as the
  !> plotters of the day would have it.
  character(56), parameter :: GLYPHS(0:42) = [character(56) :: &
    '1001051636454130 10', '112026', '01103041420646', '01103041423313 334445361605', '36300444', &
    '4000023243453616 05', '413010010516364544331304', '004016', '103041423313020110 1304051636454433', &
    '423313020110304145361605', &
    '062046 1434', '06003041423303 3344453606', '4130100105163645', '06002042442606', '40000646 0333', &
    '400006 0333', '41301001051636454323', '0006 4046 0343', '2026', '4045361605', '0006 4004 1346', &
    '000646', '0600234046', '06004640', '100105163645413010', '06003041423303', '100105163645413010 2446', &
    '06003041423303 2346', '413010010213334445361605', '0040 2026', '000516364540', '002640', '0016233640', &
    '0046 4006', '0023 4023 2326', '00400646', &
    '2526', '1333', '1333 2224', '0640', '1021120110', '2223 2526', '2517']
  character(*), parameter :: ORDER = '0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZ.-+/*:,'

  public :: text_width

contains

  subroutine create(c, w, h, rgb)
    class(canvas), intent(inout) :: c
    integer, intent(in) :: w, h
    real(sp), intent(in) :: rgb(3)
    integer :: k
    if (allocated(c%px)) deallocate (c%px)
    c%w = w; c%h = h
    allocate (c%px(3, w, h))
    do k = 1, 3
      c%px(k, :, :) = rgb(k)
    end do
  end subroutine create

  pure subroutine blend(c, x, y, rgb, a)
    class(canvas), intent(inout) :: c
    integer, intent(in) :: x, y
    real(sp), intent(in) :: rgb(3), a
    if (x < 1 .or. y < 1 .or. x > c%w .or. y > c%h) return
    c%px(:, x, y) = c%px(:, x, y) + (rgb - c%px(:, x, y)) * min(1.0_sp, max(0.0_sp, a))
  end subroutine blend

  !> A line of the given width with soft edges and round ends.
  pure subroutine segment(c, x1, y1, x2, y2, width, rgb, alpha)
    class(canvas), intent(inout) :: c
    real(sp), intent(in) :: x1, y1, x2, y2, width, rgb(3), alpha
    real(sp) :: dx, dy, l2, t, d, r
    integer :: x, y
    if (abs(x1) > 1.0e5 .or. abs(x2) > 1.0e5 .or. abs(y1) > 1.0e5 .or. abs(y2) > 1.0e5) return
    r = 0.5_sp * width
    dx = x2 - x1; dy = y2 - y1; l2 = dx * dx + dy * dy
    do y = max(1, floor(min(y1, y2) - r - 1)), min(c%h, ceiling(max(y1, y2) + r + 1))
      do x = max(1, floor(min(x1, x2) - r - 1)), min(c%w, ceiling(max(x1, x2) + r + 1))
        t = 0.0_sp
        if (l2 > 0.0_sp) t = min(1.0_sp, max(0.0_sp, ((x - x1) * dx + (y - y1) * dy) / l2))
        d = hypot(x - x1 - t * dx, y - y1 - t * dy)
        if (d < r + 0.5_sp) call c%blend(x, y, rgb, alpha * min(1.0_sp, r + 0.5_sp - d))
      end do
    end do
  end subroutine segment

  pure subroutine disc(c, x0, y0, r, rgb, alpha)
    class(canvas), intent(inout) :: c
    real(sp), intent(in) :: x0, y0, r, rgb(3), alpha
    integer :: x, y
    do y = max(1, floor(y0 - r - 1)), min(c%h, ceiling(y0 + r + 1))
      do x = max(1, floor(x0 - r - 1)), min(c%w, ceiling(x0 + r + 1))
        call c%blend(x, y, rgb, alpha * (r + 0.5_sp - hypot(x - x0, y - y0)))
      end do
    end do
  end subroutine disc

  pure subroutine triangle(c, x, y, rgb)
    class(canvas), intent(inout) :: c
    real(sp), intent(in) :: x(3), y(3), rgb(3)
    integer :: i, j, k, m
    real(sp) :: s, a, d
    s = (x(2) - x(1)) * (y(3) - y(1)) - (x(3) - x(1)) * (y(2) - y(1))
    if (abs(s) < 1.0e-3_sp) return
    s = sign(1.0_sp, s)
    do j = max(1, floor(minval(y)) - 1), min(c%h, ceiling(maxval(y)) + 1)
      do i = max(1, floor(minval(x)) - 1), min(c%w, ceiling(maxval(x)) + 1)
        a = 1.0_sp
        do k = 1, 3
          m = modulo(k, 3) + 1
          d = s * ((x(m) - x(k)) * (j - y(k)) - (y(m) - y(k)) * (i - x(k))) / hypot(x(m) - x(k), y(m) - y(k))
          a = min(a, d + 0.5_sp)
        end do
        if (a > 0.0_sp) call c%blend(i, j, rgb, a)
      end do
    end do
  end subroutine triangle

  pure subroutine rect(c, x1, y1, x2, y2, rgb, alpha)
    class(canvas), intent(inout) :: c
    integer, intent(in) :: x1, y1, x2, y2
    real(sp), intent(in) :: rgb(3), alpha
    integer :: x, y
    do y = max(1, y1), min(c%h, y2)
      do x = max(1, x1), min(c%w, x2)
        call c%blend(x, y, rgb, alpha)
      end do
    end do
  end subroutine rect

  pure real(sp) function text_width(t, size) result(w)
    character(*), intent(in) :: t
    real(sp), intent(in) :: size
    character(1) :: ch
    character(8) :: accent
    integer :: k
    w = 0.0_sp; k = 1
    do while (k <= len_trim(t))
      call next_letter(t, k, ch, accent)
      w = w + advance(ch) * size / 6.0_sp
    end do
    w = w - 2.0_sp * size / 6.0_sp
  end function text_width

  pure real(sp) function advance(ch)
    character(1), intent(in) :: ch
    select case (ch)
    case ('.', ',', ':', 'I', 'i'); advance = 3.6_sp
    case default; advance = 6.0_sp
    end select
  end function advance

  !> The plain letter at t(k:) and the strokes of its accent; k moves on to the next letter.
  !> Knows the five Romanian letters outside ASCII. Digits below 0 are above the cap height.
  pure subroutine next_letter(t, k, ch, accent)
    character(*), intent(in) :: t
    integer, intent(inout) :: k
    character(1), intent(out) :: ch
    character(8), intent(out) :: accent
    ch = t(k:k); accent = ''
    if (ichar(ch) >= 128 .and. k < len(t)) then
      ch = '?'
      select case (t(k:k + 1))
      case ('ă', 'Ă'); ch = 'A'; accent = '1.2/3.'
      case ('â', 'Â'); ch = 'A'; accent = '1/2.3/'
      case ('î', 'Î'); ch = 'I'; accent = '1/2.3/'
      case ('ș', 'Ș'); ch = 'S'; accent = '2718'
      case ('ț', 'Ț'); ch = 'T'; accent = '2718'
      end select
      k = k + 2
    else
      if (ch >= 'a' .and. ch <= 'z') ch = achar(iachar(ch) - 32)
      k = k + 1
    end if
  end subroutine next_letter

  !> Text with cap height `size`; (x, y) is the left end of the baseline.
  pure subroutine label(c, x, y, t, size, weight, rgb, alpha)
    class(canvas), intent(inout) :: c
    real(sp), intent(in) :: x, y, size, weight, rgb(3)
    character(*), intent(in) :: t
    real(sp), intent(in), optional :: alpha
    character(1) :: ch
    character(8) :: accent
    integer :: k, p
    real(sp) :: s, x0, a
    s = size / 6.0_sp; x0 = x; a = 1.0_sp
    if (present(alpha)) a = alpha
    k = 1
    do while (k <= len_trim(t))
      call next_letter(t, k, ch, accent)
      p = index(ORDER, ch)
      if (advance(ch) < 5.0_sp) x0 = x0 - 1.2_sp * s
      if (p > 0) then
        call strokes(c, GLYPHS(p - 1))
        call strokes(c, accent)
      end if
      x0 = x0 + advance(ch) * s
      if (advance(ch) < 5.0_sp) x0 = x0 + 1.2_sp * s
    end do

  contains

    pure subroutine strokes(c, g)
      class(canvas), intent(inout) :: c
      character(*), intent(in) :: g
      integer :: m, ax, ay, bx, by
      logical :: pen
      pen = .false.; m = 1; ax = 0; ay = 0
      do while (m < len_trim(g))
        if (g(m:m) == ' ') then
          pen = .false.; m = m + 1
          cycle
        end if
        bx = iachar(g(m:m)) - 48; by = iachar(g(m + 1:m + 1)) - 48
        if (pen) call c%segment(x0 + ax * s, y + (ay - 6) * s, x0 + bx * s, y + (by - 6) * s, weight, rgb, a)
        ax = bx; ay = by; pen = .true.; m = m + 2
      end do
    end subroutine strokes
  end subroutine label

end module raster
