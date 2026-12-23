!> Contour lines on the model grid by marching squares, traced into polylines.
!> Used for the printed chart, the fronts and the ensemble "spaghetti" plot.
module contours
  use kinds
  use spectral, only: NLON, NLAT, lat
  implicit none
  private

  integer, parameter, public :: MAX_PTS = 6000, MAX_LINES = 400

  type, public :: line_set
    integer :: nlines = 0, npts = 0
    integer :: first(MAX_LINES + 1) = 1
    logical :: closed(MAX_LINES) = .false.
    real(sp) :: la(MAX_PTS) = 0, lo(MAX_PTS) = 0     !< degrees; longitude is unwrapped along a line
  end type line_set

  public :: trace

contains

  !> Lines where g = level, optionally only through cells whose four corners are in `mask`.
  subroutine trace(g, level, lines, mask, min_pts)
    real(dp), intent(in) :: g(NLON, NLAT), level
    type(line_set), intent(inout) :: lines
    logical, intent(in), optional :: mask(NLON, NLAT)
    integer, intent(in), optional :: min_pts
    ! An edge is numbered 2*(cell-1)+1 (eastward) or +2 (southward) from its corner point.
    integer :: link(2, 2 * NLON * NLAT), ends(2 * NLON * NLAT)
    logical :: seen(2 * NLON * NLAT)
    integer :: i, j, ip, c, n, k, e(4), least, pass
    logical :: up(4)
    real(dp) :: mid

    least = 3
    if (present(min_pts)) least = min_pts
    link = 0; ends = 0; seen = .false.
    do j = 1, NLAT - 1
      do i = 1, NLON
        ip = modulo(i, NLON) + 1
        if (present(mask)) then
          if (.not. (mask(i, j) .and. mask(ip, j) .and. mask(i, j + 1) .and. mask(ip, j + 1))) cycle
        end if
        up = [g(i, j) >= level, g(ip, j) >= level, g(ip, j + 1) >= level, g(i, j + 1) >= level]
        c = count(up)
        if (c == 0 .or. c == 4) cycle
        e = [edge(i, j, 1), edge(ip, j, 2), edge(i, j + 1, 1), edge(i, j, 2)]    ! N, E, S, W
        if (c == 2 .and. (up(1) .eqv. up(3))) then
          ! Saddle: the cell mean decides which corners stay connected.
          mid = 0.25_dp * (g(i, j) + g(ip, j) + g(i, j + 1) + g(ip, j + 1))
          if ((mid >= level) .eqv. up(1)) then
            call join(e(1), e(2)); call join(e(3), e(4))
          else
            call join(e(1), e(4)); call join(e(2), e(3))
          end if
        else
          n = 0
          do k = 1, 4
            if (up(k) .neqv. up(modulo(k, 4) + 1)) then
              if (n == 0) then
                n = e(k)
              else
                call join(n, e(k))
              end if
            end if
          end do
        end if
      end do
    end do

    do pass = 1, 2                 ! open lines from their ends first, then closed loops
      do k = 1, 2 * NLON * NLAT
        if (seen(k) .or. ends(k) == 0) cycle
        if (pass == 1 .and. ends(k) /= 1) cycle
        call follow(k, pass == 2)
      end do
    end do

  contains

    pure integer function edge(i, j, d)
      integer, intent(in) :: i, j, d
      edge = 2 * ((j - 1) * NLON + i - 1) + d
    end function edge

    subroutine join(a, b)
      integer, intent(in) :: a, b
      if (ends(a) == 2 .or. ends(b) == 2) return
      ends(a) = ends(a) + 1; link(ends(a), a) = b
      ends(b) = ends(b) + 1; link(ends(b), b) = a
    end subroutine join

    subroutine follow(start, loop)
      integer, intent(in) :: start
      logical, intent(in) :: loop
      integer :: cur, prev, nxt, p0, m
      real(dp) :: la, lo, last
      if (lines%nlines == MAX_LINES) return
      p0 = lines%npts; cur = start; prev = 0; last = 0.0_dp
      do
        if (lines%npts == MAX_PTS) exit
        seen(cur) = .true.
        call crossing(cur, la, lo)
        if (lines%npts > p0) lo = last + modulo(lo - last + 180.0_dp, 360.0_dp) - 180.0_dp
        last = lo
        lines%npts = lines%npts + 1
        lines%la(lines%npts) = real(la, sp); lines%lo(lines%npts) = real(lo, sp)
        nxt = 0
        do m = 1, ends(cur)
          if (link(m, cur) /= prev .and. .not. seen(link(m, cur))) nxt = link(m, cur)
        end do
        if (nxt == 0) exit
        prev = cur; cur = nxt
      end do
      if (lines%npts - p0 < least) then
        lines%npts = p0
        return
      end if
      lines%nlines = lines%nlines + 1
      lines%closed(lines%nlines) = loop
      lines%first(lines%nlines) = p0 + 1
      lines%first(lines%nlines + 1) = lines%npts + 1
    end subroutine follow

    subroutine crossing(e0, la, lo)
      integer, intent(in) :: e0
      real(dp), intent(out) :: la, lo
      integer :: i, j, d
      real(dp) :: a, b, t
      d = mod(e0 - 1, 2) + 1
      j = (e0 - 1) / (2 * NLON) + 1
      i = mod((e0 - 1) / 2, NLON) + 1
      a = g(i, j)
      if (d == 1) then
        b = g(modulo(i, NLON) + 1, j)
      else
        b = g(i, min(NLAT, j + 1))
      end if
      t = 0.5_dp
      if (abs(b - a) > 1.0e-12_dp) t = min(1.0_dp, max(0.0_dp, (level - a) / (b - a)))
      la = lat(j) / DEG; lo = (i - 1) * 360.0_dp / NLON
      if (d == 1) then
        lo = lo + t * 360.0_dp / NLON
      else
        la = la + t * (lat(min(NLAT, j + 1)) - lat(j)) / DEG
      end if
    end subroutine crossing
  end subroutine trace

end module contours
