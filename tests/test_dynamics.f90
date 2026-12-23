!> Verification of the spectral transforms and the dynamical core against analytic
!> solutions and the standard test set of Williamson et al. (1992), J. Comput. Phys. 102.
program test_dynamics
  use kinds
  use spectral
  use shallow_water
  implicit none
  integer :: failures = 0

  call spectral_init()
  call test_roundtrip()
  call test_laplacian_and_wind()
  call test_williamson_2()
  call test_williamson_6()
  call test_speed()
  if (failures > 0) then
    print '(a,i0,a)', 'dynamics: ', failures, ' check(s) FAILED'
    error stop 1
  end if
  print '(a)', 'dynamics: all checks passed'

contains

  subroutine check(name, ok, val)
    character(*), intent(in) :: name
    logical, intent(in) :: ok
    real(dp), intent(in) :: val
    if (.not. ok) failures = failures + 1
    print '(2x,a,1x,a,t62,es11.3)', merge('ok  ', 'FAIL', ok), name, val
  end subroutine check

  subroutine test_roundtrip()
    complex(dp) :: a(NSPEC), b(NSPEC)
    real(dp) :: g(NLON, NLAT), r(2), err
    integer :: k
    do k = 1, NSPEC
      call random_number(r)
      a(k) = cmplx(r(1) - 0.5_dp, merge(0.0_dp, r(2) - 0.5_dp, mm(k) == 0), dp)
    end do
    call synth(a, g)
    call analyse(g, b)
    err = maxval(abs(a - b))
    call check('spectral round trip', err < 1.0e-12_dp, err)
    err = abs(area_mean(g) - real(a(1), dp))
    call check('coefficient (0,0) is the global mean', err < 1.0e-13_dp, err)
  end subroutine test_roundtrip

  !> Solid-body rotation u = u0 cos(lat) has vorticity 2 u0 mu / a and no divergence.
  subroutine test_laplacian_and_wind()
    real(dp), parameter :: A = 6.37122e6_dp, U0 = 40.0_dp
    real(dp), dimension(NLON, NLAT) :: u, v, z
    complex(dp) :: vor(NSPEC), div(NSPEC), vor0(NSPEC), div0(NSPEC)
    real(dp) :: err, r(4)
    integer :: j, k
    ! Random smooth flow, started from its spectral vorticity and divergence.
    do k = 1, NSPEC
      call random_number(r)
      r = 1.0e-5_dp * (r - 0.5_dp)
      if (mm(k) == 0) r([2, 4]) = 0.0_dp
      if (nn(k) == 0) r = 0.0_dp
      vor0(k) = cmplx(r(1), r(2), dp); div0(k) = cmplx(r(3), r(4), dp)
    end do
    call synth_uv(vor0, div0, A, u, v)
    call analyse_curl_div(u, v, A, vor, div)
    err = max(maxval(abs(vor - vor0)), maxval(abs(div - div0))) / 1.0e-5_dp
    call check('(vor, div) -> wind -> (vor, div) (relative)', err < 1.0e-11_dp, err)
    do j = 1, NLAT
      u(:, j) = U0 * coslat(j)
    end do
    v = 0.0_dp
    call analyse_curl_div(u, v, A, vor, div)
    call synth(vor, z)
    err = 0.0_dp
    do j = 1, NLAT
      err = max(err, maxval(abs(z(:, j) - 2.0_dp * U0 * mu(j) / A)) * A / U0)
    end do
    call check('vorticity of solid-body rotation (relative)', err < 1.0e-12_dp, err)
    err = maxval(abs(div)) * A / U0
    call check('divergence of solid-body rotation (relative)', err < 1.0e-12_dp, err)
  end subroutine test_laplacian_and_wind

  !> Test case 2: steady zonal geostrophic flow must stay steady.
  subroutine test_williamson_2()
    type(sw_state), allocatable :: s
    type(sw_config) :: c
    real(dp), dimension(NLON, NLAT) :: u, v, p, p0
    complex(dp) :: d(NSPEC)
    real(dp) :: u0, l2, linf
    integer :: j, n
    allocate (s)
    c%phibar = 2.94e4_dp; c%dt = 1200.0_dp; c%hyper_hours = 0.0_dp
    u0 = 2.0_dp * PI * c%radius / (12.0_dp * DAY)
    do j = 1, NLAT
      u(:, j) = u0 * coslat(j)
      p0(:, j) = -(c%radius * c%omega * u0 + 0.5_dp * u0 * u0) * mu(j)**2
    end do
    v = 0.0_dp
    call analyse_curl_div(u, v, c%radius, s%vor(:, 2), d)
    call analyse(p0, s%phi(:, 2))
    do n = 1, 5 * 72
      call sw_step(s, c)
    end do
    call synth(s%phi(:, 2), p)
    l2 = sqrt(area_mean((p - p0)**2) / area_mean((p0 + c%phibar)**2))
    linf = maxval(abs(p - p0)) / maxval(abs(p0 + c%phibar))
    call check('Williamson 2, height l2 error after 5 days', l2 < 1.0e-9_dp, l2)
    call check('Williamson 2, height max error after 5 days', linf < 1.0e-8_dp, linf)
  end subroutine test_williamson_2

  !> Test case 6: a wavenumber-4 Rossby-Haurwitz wave keeps its shape and drifts east.
  !> Checks mass, energy and the pattern speed. Non-divergent theory gives 12.2
  !> degrees/day; divergence slows the shallow-water wave down a little.
  subroutine test_williamson_6()
    type(sw_state), allocatable :: s
    type(sw_config) :: c
    real(dp), dimension(NLON, NLAT) :: u, v, p
    complex(dp) :: d(NSPEC)
    real(dp) :: e0, e1, m0, m1, ph0, ph1, drift, r4
    integer :: i, j, n, k4
    real(dp), parameter :: W = 7.848e-6_dp, KW = 7.848e-6_dp, G = 9.80616_dp, H0 = 8000.0_dp
    integer, parameter :: R = 4
    real(dp) :: cc, aa, bb, dd, th
    allocate (s)

    c%dt = 600.0_dp; c%hyper_hours = 24.0_dp
    do j = 1, NLAT
      cc = coslat(j)
      aa = 0.5_dp * W * (2 * c%omega + W) * cc**2 + 0.25_dp * KW**2 * cc**(2 * R) * &
           ((R + 1) * cc**2 + (2 * R * R - R - 2) - 2 * R * R / cc**2)
      bb = 2 * (c%omega + W) * KW / ((R + 1) * (R + 2)) * cc**R * ((R * R + 2 * R + 2) - (R + 1)**2 * cc**2)
      dd = 0.25_dp * KW**2 * cc**(2 * R) * ((R + 1) * cc**2 - (R + 2))
      do i = 1, NLON
        th = R * lon(i)
        u(i, j) = c%radius * W * cc + c%radius * KW * cc**(R - 1) * (R * mu(j)**2 - cc**2) * cos(th)
        v(i, j) = -c%radius * KW * R * cc**(R - 1) * mu(j) * sin(th)
        p(i, j) = G * H0 + c%radius**2 * (aa + bb * cos(th) + dd * cos(2 * th))
      end do
    end do
    c%phibar = area_mean(p)
    call analyse_curl_div(u, v, c%radius, s%vor(:, 2), d)
    call analyse(p - c%phibar, s%phi(:, 2))
    m0 = area_mean(p); e0 = energy(u, v, p)
    k4 = ms(4) + 1                       ! (m=4, n=5) carries the wave
    ph0 = atan2(aimag(s%vor(k4, 2)), real(s%vor(k4, 2), dp))
    r4 = 0.0_dp
    ph1 = ph0
    do n = 1, 7 * 144
      call sw_step(s, c)
      th = atan2(aimag(s%vor(k4, 2)), real(s%vor(k4, 2), dp))
      r4 = r4 + modulo(ph1 - th + PI, 2 * PI) - PI
      ph1 = th
    end do
    call synth(s%phi(:, 2), p); p = p + c%phibar
    call synth_uv(s%vor(:, 2), s%div(:, 2), c%radius, u, v)
    m1 = area_mean(p); e1 = energy(u, v, p)
    drift = r4 / 4.0_dp / DEG / 7.0_dp
    call check('Williamson 6, relative mass change after 7 days', abs(m1 / m0 - 1) < 1.0e-12_dp, abs(m1 / m0 - 1))
    call check('Williamson 6, relative energy change after 7 days', abs(e1 / e0 - 1) < 2.0e-3_dp, abs(e1 / e0 - 1))
    call check('Williamson 6, eastward drift in degrees/day', drift > 10.5_dp .and. drift < 12.2_dp, drift)
  end subroutine test_williamson_6

  real(dp) function energy(u, v, p)
    real(dp), intent(in), dimension(NLON, NLAT) :: u, v, p
    energy = area_mean(0.5_dp * p * (u * u + v * v) + 0.5_dp * p * p)
  end function energy

  subroutine test_speed()
    type(sw_state), allocatable :: s
    type(sw_config) :: c
    integer :: n
    integer(i8) :: t0, t1, r
    allocate (s)
    s%vor(ms(4) + 1, 2) = (1.0e-5_dp, 0.0_dp)
    call system_clock(t0, r)
    do n = 1, 720
      call sw_step(s, c)
    end do
    call system_clock(t1)
    print '(2x,a,t62,f8.3,a)', 'info cost of one dynamical step', 1.0e3_dp * real(t1 - t0, dp) / real(r, dp) / 720, ' ms'
  end subroutine test_speed
end program test_dynamics
