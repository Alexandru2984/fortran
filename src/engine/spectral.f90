!> Spherical-harmonic transforms on a T42 Gaussian grid (128 x 64).
!>
!> Conventions
!>   f(lon, mu) = sum_m sum_n f(m,n) P(m,n; mu) exp(i m lon),  mu = sin(latitude)
!>   with (1/2) * integral P(m,n)**2 dmu = 1, so f(0,0) is the global mean.
!>
!> Latitude index 1 is the northernmost row. Legendre functions are stored for the
!> northern hemisphere only; the southern one follows from their parity.
module spectral
  use kinds
  implicit none
  private

  integer, parameter, public :: MT = 42                       !< triangular truncation
  integer, parameter, public :: NLON = 128
  integer, parameter, public :: NLAT = 64
  integer, parameter, public :: NHEM = NLAT / 2
  integer, parameter, public :: NSPEC = (MT + 1) * (MT + 2) / 2

  integer, public, protected :: ms(0:MT)                      !< index of (m, n=m)
  integer, public, protected :: nn(NSPEC), mm(NSPEC)          !< total / zonal wavenumber
  real(dp), public, protected :: mu(NLAT), wgt(NLAT)          !< Gaussian nodes, weights (sum = 2)
  real(dp), public, protected :: lat(NLAT), coslat(NLAT)
  real(dp), public, protected :: lon(NLON)

  real(dp) :: pl(NHEM, NSPEC), hl(NHEM, NSPEC)
  real(dp) :: tw_re(0:NLON - 1), tw_im(0:NLON - 1)
  logical :: ready = .false.

  public :: spectral_init, synth, synth_uv, analyse, analyse_curl_div, area_mean

contains

  subroutine spectral_init()
    integer :: j, k, m, n, idx
    real(dp) :: x, p0, p1, p2, dpdx, dx, sinth, pmm
    real(dp) :: p(0:MT + 1)

    if (ready) return

    ! Gaussian nodes by Newton iteration on the Legendre polynomial P_NLAT.
    do j = 1, NHEM
      x = cos(PI * (real(j, dp) - 0.25_dp) / (real(NLAT, dp) + 0.5_dp))
      do k = 1, 100
        p0 = 1.0_dp; p1 = x
        do n = 2, NLAT
          p2 = ((2 * n - 1) * x * p1 - (n - 1) * p0) / n
          p0 = p1; p1 = p2
        end do
        dpdx = NLAT * (x * p1 - p0) / (x * x - 1.0_dp)
        dx = p1 / dpdx
        x = x - dx
        if (abs(dx) < 1.0e-15_dp) exit
      end do
      mu(j) = x
      wgt(j) = 2.0_dp / ((1.0_dp - x * x) * dpdx * dpdx)
      mu(NLAT + 1 - j) = -x
      wgt(NLAT + 1 - j) = wgt(j)
    end do
    lat = asin(mu)
    coslat = sqrt(1.0_dp - mu * mu)
    do k = 1, NLON
      lon(k) = 2.0_dp * PI * real(k - 1, dp) / NLON
    end do

    idx = 1
    do m = 0, MT
      ms(m) = idx
      do n = m, MT
        nn(idx) = n; mm(idx) = m
        idx = idx + 1
      end do
    end do

    do j = 1, NHEM
      x = mu(j); sinth = coslat(j)
      pmm = 1.0_dp
      do m = 0, MT
        if (m > 0) pmm = pmm * sinth * sqrt(real(2 * m + 1, dp) / real(2 * m, dp))
        p = 0.0_dp
        p(m) = pmm
        if (m <= MT) p(m + 1) = sqrt(real(2 * m + 3, dp)) * x * pmm
        do n = m + 2, MT + 1
          p(n) = (x * p(n - 1) - eps(m, n - 1) * p(n - 2)) / eps(m, n)
        end do
        do n = m, MT
          idx = ms(m) + n - m
          pl(j, idx) = p(n)
          hl(j, idx) = -n * eps(m, n + 1) * p(n + 1)
          if (n > m) hl(j, idx) = hl(j, idx) + (n + 1) * eps(m, n) * p(n - 1)
        end do
      end do
    end do

    do k = 0, NLON - 1
      tw_re(k) = cos(2.0_dp * PI * k / NLON)
      tw_im(k) = sin(2.0_dp * PI * k / NLON)
    end do
    ready = .true.
  end subroutine spectral_init

  pure real(dp) function eps(m, n)
    integer, intent(in) :: m, n
    eps = sqrt(real(n * n - m * m, dp) / real(4 * n * n - 1, dp))
  end function eps

  !> Stockham radix-2 FFT over the second dimension, vectorised over the first.
  !> The result is returned in slot `out` of the work arrays.
  pure subroutine fft(xr, xi, sgn, out)
    real(dp), intent(inout) :: xr(NHEM, 0:NLON - 1, 0:1), xi(NHEM, 0:NLON - 1, 0:1)
    integer, intent(in) :: sgn
    integer, intent(out) :: out
    integer :: l, m, j, k, a, b, ia, ib, oa, ob
    real(dp) :: wr, wi, dr(NHEM), di(NHEM)

    l = NLON / 2; m = 1; a = 0
    do while (l >= 1)
      b = 1 - a
      do j = 0, l - 1
        wr = tw_re(j * m); wi = sgn * tw_im(j * m)
        do k = 0, m - 1
          ia = k + j * m;      ib = ia + l * m
          oa = k + 2 * j * m;  ob = oa + m
          dr = xr(:, ia, a) - xr(:, ib, a)
          di = xi(:, ia, a) - xi(:, ib, a)
          xr(:, oa, b) = xr(:, ia, a) + xr(:, ib, a)
          xi(:, oa, b) = xi(:, ia, a) + xi(:, ib, a)
          xr(:, ob, b) = wr * dr - wi * di
          xi(:, ob, b) = wr * di + wi * dr
        end do
      end do
      l = l / 2; m = m * 2; a = b
    end do
    out = a
  end subroutine fft

  !> Fourier coefficients of both hemispheres -> grid. One complex transform carries
  !> the northern row in its real part and the mirrored southern row in the imaginary.
  pure subroutine fourier_to_grid(nr, ni, sr, si, g)
    real(dp), intent(in), dimension(NHEM, 0:MT) :: nr, ni, sr, si
    real(dp), intent(out) :: g(NLON, NLAT)
    real(dp), dimension(NHEM, 0:NLON - 1, 0:1) :: xr, xi
    integer :: m, i, j, o

    xr(:, :, 0) = 0.0_dp; xi(:, :, 0) = 0.0_dp
    xr(:, 0, 0) = nr(:, 0); xi(:, 0, 0) = sr(:, 0)
    do m = 1, MT
      xr(:, m, 0) = nr(:, m) - si(:, m)
      xi(:, m, 0) = ni(:, m) + sr(:, m)
      xr(:, NLON - m, 0) = nr(:, m) + si(:, m)
      xi(:, NLON - m, 0) = sr(:, m) - ni(:, m)
    end do
    call fft(xr, xi, 1, o)
    do j = 1, NHEM
      do i = 1, NLON
        g(i, j) = xr(j, i - 1, o)
        g(i, NLAT + 1 - j) = xi(j, i - 1, o)
      end do
    end do
  end subroutine fourier_to_grid

  pure subroutine grid_to_fourier(g, nr, ni, sr, si)
    real(dp), intent(in) :: g(NLON, NLAT)
    real(dp), intent(out), dimension(NHEM, 0:MT) :: nr, ni, sr, si
    real(dp), dimension(NHEM, 0:NLON - 1, 0:1) :: xr, xi
    real(dp), parameter :: H = 0.5_dp / NLON
    integer :: m, i, j, o

    do i = 1, NLON
      do j = 1, NHEM
        xr(j, i - 1, 0) = g(i, j)
        xi(j, i - 1, 0) = g(i, NLAT + 1 - j)
      end do
    end do
    call fft(xr, xi, -1, o)
    nr(:, 0) = 2.0_dp * H * xr(:, 0, o); ni(:, 0) = 0.0_dp
    sr(:, 0) = 2.0_dp * H * xi(:, 0, o); si(:, 0) = 0.0_dp
    do m = 1, MT
      nr(:, m) = H * (xr(:, m, o) + xr(:, NLON - m, o))
      ni(:, m) = H * (xi(:, m, o) - xi(:, NLON - m, o))
      sr(:, m) = H * (xi(:, m, o) + xi(:, NLON - m, o))
      si(:, m) = H * (xr(:, NLON - m, o) - xr(:, m, o))
    end do
  end subroutine grid_to_fourier

  !> Spectral coefficients -> grid values.
  pure subroutine synth(c, g)
    complex(dp), intent(in) :: c(NSPEC)
    real(dp), intent(out) :: g(NLON, NLAT)
    real(dp), dimension(NHEM, 0:MT) :: nr, ni, sr, si
    real(dp), dimension(NHEM) :: er, ei, ar, ai
    integer :: m, n, k

    do m = 0, MT
      er = 0.0_dp; ei = 0.0_dp; ar = 0.0_dp; ai = 0.0_dp
      do n = m, MT, 2
        k = ms(m) + n - m
        er = er + real(c(k), dp) * pl(:, k)
        ei = ei + aimag(c(k)) * pl(:, k)
      end do
      do n = m + 1, MT, 2
        k = ms(m) + n - m
        ar = ar + real(c(k), dp) * pl(:, k)
        ai = ai + aimag(c(k)) * pl(:, k)
      end do
      nr(:, m) = er + ar; ni(:, m) = ei + ai
      sr(:, m) = er - ar; si(:, m) = ei - ai
    end do
    call fourier_to_grid(nr, ni, sr, si, g)
  end subroutine synth

  !> Vorticity and divergence -> wind components (m/s) on a sphere of radius `a`.
  pure subroutine synth_uv(vor, div, a, u, v)
    complex(dp), intent(in) :: vor(NSPEC), div(NSPEC)
    real(dp), intent(in) :: a
    real(dp), intent(out) :: u(NLON, NLAT), v(NLON, NLAT)
    real(dp), dimension(NHEM, 0:MT) :: unr, uni, usr, usi, vnr, vni, vsr, vsi
    real(dp), dimension(NHEM) :: uer, uei, uar, uai, ver, vei, var, vai
    complex(dp) :: psi, chi, ipsi, ichi
    real(dp) :: f
    integer :: m, n, k, j

    do m = 0, MT
      uer = 0.0_dp; uei = 0.0_dp; uar = 0.0_dp; uai = 0.0_dp
      ver = 0.0_dp; vei = 0.0_dp; var = 0.0_dp; vai = 0.0_dp
      do n = max(m, 1), MT
        k = ms(m) + n - m
        f = -a / real(n * (n + 1), dp)
        psi = f * vor(k); chi = f * div(k)
        ipsi = cmplx(-m * aimag(psi), m * real(psi, dp), dp)
        ichi = cmplx(-m * aimag(chi), m * real(chi, dp), dp)
        if (mod(n - m, 2) == 0) then
          uer = uer + real(ichi, dp) * pl(:, k); uei = uei + aimag(ichi) * pl(:, k)
          uar = uar - real(psi, dp) * hl(:, k);  uai = uai - aimag(psi) * hl(:, k)
          ver = ver + real(ipsi, dp) * pl(:, k); vei = vei + aimag(ipsi) * pl(:, k)
          var = var + real(chi, dp) * hl(:, k);  vai = vai + aimag(chi) * hl(:, k)
        else
          uar = uar + real(ichi, dp) * pl(:, k); uai = uai + aimag(ichi) * pl(:, k)
          uer = uer - real(psi, dp) * hl(:, k);  uei = uei - aimag(psi) * hl(:, k)
          var = var + real(ipsi, dp) * pl(:, k); vai = vai + aimag(ipsi) * pl(:, k)
          ver = ver + real(chi, dp) * hl(:, k);  vei = vei + aimag(chi) * hl(:, k)
        end if
      end do
      unr(:, m) = uer + uar; uni(:, m) = uei + uai
      usr(:, m) = uer - uar; usi(:, m) = uei - uai
      vnr(:, m) = ver + var; vni(:, m) = vei + vai
      vsr(:, m) = ver - var; vsi(:, m) = vei - vai
    end do
    call fourier_to_grid(unr, uni, usr, usi, u)
    call fourier_to_grid(vnr, vni, vsr, vsi, v)
    do j = 1, NLAT
      u(:, j) = u(:, j) / coslat(j)
      v(:, j) = v(:, j) / coslat(j)
    end do
  end subroutine synth_uv

  !> Grid values -> spectral coefficients (Gaussian quadrature).
  pure subroutine analyse(g, c)
    real(dp), intent(in) :: g(NLON, NLAT)
    complex(dp), intent(out) :: c(NSPEC)
    real(dp), dimension(NHEM, 0:MT) :: nr, ni, sr, si
    real(dp), dimension(NHEM) :: er, ei, ar, ai, hw
    integer :: m, n, k

    call grid_to_fourier(g, nr, ni, sr, si)
    hw = 0.5_dp * wgt(1:NHEM)
    do m = 0, MT
      er = hw * (nr(:, m) + sr(:, m)); ei = hw * (ni(:, m) + si(:, m))
      ar = hw * (nr(:, m) - sr(:, m)); ai = hw * (ni(:, m) - si(:, m))
      do n = m, MT
        k = ms(m) + n - m
        if (mod(n - m, 2) == 0) then
          c(k) = cmplx(dot_product(er, pl(:, k)), dot_product(ei, pl(:, k)), dp)
        else
          c(k) = cmplx(dot_product(ar, pl(:, k)), dot_product(ai, pl(:, k)), dp)
        end if
      end do
    end do
  end subroutine analyse

  !> Curl and divergence of the vector field (fx, fy), east/north components, on a
  !> sphere of radius `a`. Derivatives are moved onto the basis functions by parts.
  pure subroutine analyse_curl_div(fx, fy, a, curl, div)
    real(dp), intent(in) :: fx(NLON, NLAT), fy(NLON, NLAT), a
    complex(dp), intent(out) :: curl(NSPEC), div(NSPEC)
    real(dp), dimension(NHEM, 0:MT) :: xnr, xni, xsr, xsi, ynr, yni, ysr, ysi
    real(dp), dimension(NHEM) :: xer, xei, xar, xai, yer, yei, yar, yai, hw
    complex(dp) :: xp, yp, xh, yh
    integer :: m, n, k

    call grid_to_fourier(fx, xnr, xni, xsr, xsi)
    call grid_to_fourier(fy, ynr, yni, ysr, ysi)
    hw = 0.5_dp * wgt(1:NHEM) / (a * coslat(1:NHEM))
    do m = 0, MT
      xer = hw * (xnr(:, m) + xsr(:, m)); xei = hw * (xni(:, m) + xsi(:, m))
      xar = hw * (xnr(:, m) - xsr(:, m)); xai = hw * (xni(:, m) - xsi(:, m))
      yer = hw * (ynr(:, m) + ysr(:, m)); yei = hw * (yni(:, m) + ysi(:, m))
      yar = hw * (ynr(:, m) - ysr(:, m)); yai = hw * (yni(:, m) - ysi(:, m))
      do n = m, MT
        k = ms(m) + n - m
        if (mod(n - m, 2) == 0) then
          xp = cmplx(dot_product(xer, pl(:, k)), dot_product(xei, pl(:, k)), dp)
          yp = cmplx(dot_product(yer, pl(:, k)), dot_product(yei, pl(:, k)), dp)
          xh = cmplx(dot_product(xar, hl(:, k)), dot_product(xai, hl(:, k)), dp)
          yh = cmplx(dot_product(yar, hl(:, k)), dot_product(yai, hl(:, k)), dp)
        else
          xp = cmplx(dot_product(xar, pl(:, k)), dot_product(xai, pl(:, k)), dp)
          yp = cmplx(dot_product(yar, pl(:, k)), dot_product(yai, pl(:, k)), dp)
          xh = cmplx(dot_product(xer, hl(:, k)), dot_product(xei, hl(:, k)), dp)
          yh = cmplx(dot_product(yer, hl(:, k)), dot_product(yei, hl(:, k)), dp)
        end if
        div(k) = cmplx(-m * aimag(xp), m * real(xp, dp), dp) - yh
        curl(k) = cmplx(-m * aimag(yp), m * real(yp, dp), dp) + xh
      end do
    end do
  end subroutine analyse_curl_div

  !> Area-weighted global mean of a grid field.
  pure real(dp) function area_mean(g)
    real(dp), intent(in) :: g(NLON, NLAT)
    integer :: j
    area_mean = 0.0_dp
    do j = 1, NLAT
      area_mean = area_mean + wgt(j) * sum(g(:, j))
    end do
    area_mean = area_mean / (2.0_dp * NLON)
  end function area_mean

end module spectral
