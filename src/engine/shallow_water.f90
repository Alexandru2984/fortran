!> Dry dynamical core: the shallow-water equations on a rotating sphere in
!> vorticity-divergence form, spectral in space, semi-implicit leapfrog in time.
!>
!> The state holds two time levels (1 = previous, 2 = current) of relative vorticity,
!> divergence and the perturbation geopotential phi = g h - phibar. Gravity waves are
!> treated implicitly, so the time step is limited by the wind and not by their speed.
module shallow_water
  use kinds
  use spectral
  implicit none
  private

  type, public :: sw_state
    complex(dp) :: vor(NSPEC, 2) = (0.0_dp, 0.0_dp)
    complex(dp) :: div(NSPEC, 2) = (0.0_dp, 0.0_dp)
    complex(dp) :: phi(NSPEC, 2) = (0.0_dp, 0.0_dp)
    logical :: fresh = .true.          !< next step is a forward (starting) step
  end type sw_state

  type, public :: sw_config
    real(dp) :: radius = 6.37122e6_dp
    real(dp) :: omega = 7.292e-5_dp
    real(dp) :: phibar = 5.4e4_dp      !< mean geopotential g*H (m2/s2)
    real(dp) :: dt = 1200.0_dp
    real(dp) :: hyper_hours = 8.0_dp   !< damping time of the smallest resolved scale; 0 = off
    real(dp) :: drag_days = 0.0_dp     !< Rayleigh drag on the wind; 0 = off
  end type sw_config

  public :: sw_step, coriolis

contains

  pure real(dp) function coriolis(c, j)
    type(sw_config), intent(in) :: c
    integer, intent(in) :: j
    coriolis = 2.0_dp * c%omega * mu(j)
  end function coriolis

  !> Advance one time step. Optional arguments: surface geopotential, spectral tendencies
  !> of vorticity and geopotential, and the grid-point fields of the current time level.
  subroutine sw_step(s, c, phis, dvor, dphi, u_out, v_out)
    type(sw_state), intent(inout) :: s
    type(sw_config), intent(in) :: c
    complex(dp), intent(in), optional :: phis(NSPEC), dvor(NSPEC), dphi(NSPEC)
    real(dp), intent(out), optional :: u_out(NLON, NLAT), v_out(NLON, NLAT)

    real(dp), dimension(NLON, NLAT) :: u, v, z, p, e
    complex(dp), dimension(NSPEC) :: curl_m, div_m, curl_p, div_p, espec, nv, nd, np, vn, dn, pn, x
    real(dp) :: f, l, tau, h, r2, hyp, drag, lmax
    complex(dp) :: rd, rp
    integer :: j, k
    real(dp), parameter :: RAW_NU = 0.06_dp, RAW_ALPHA = 0.53_dp

    call synth_uv(s%vor(:, 2), s%div(:, 2), c%radius, u, v)
    call synth(s%vor(:, 2), z)
    call synth(s%phi(:, 2), p)
    if (present(u_out)) u_out = u
    if (present(v_out)) v_out = v

    e = 0.5_dp * (u * u + v * v)
    call analyse(e, espec)
    if (present(phis)) espec = espec + phis
    call analyse_curl_div(u * p, v * p, c%radius, curl_p, div_p)
    do j = 1, NLAT
      f = coriolis(c, j)
      z(:, j) = z(:, j) + f
    end do
    call analyse_curl_div(u * z, v * z, c%radius, curl_m, div_m)

    r2 = 1.0_dp / (c%radius * c%radius)
    do k = 1, NSPEC
      l = real(nn(k) * (nn(k) + 1), dp) * r2
      nv(k) = -div_m(k)
      nd(k) = curl_m(k) + l * espec(k)
      np(k) = -div_p(k)
    end do
    if (present(dvor)) nv = nv + dvor
    if (present(dphi)) np = np + dphi

    ! Leapfrog over 2 dt, or a forward step of dt when starting.
    h = c%dt
    if (s%fresh) then
      s%vor(:, 1) = s%vor(:, 2); s%div(:, 1) = s%div(:, 2); s%phi(:, 1) = s%phi(:, 2)
      h = 0.5_dp * c%dt
    end if
    tau = 2.0_dp * h
    lmax = real(MT * (MT + 1), dp)
    drag = 1.0_dp
    if (c%drag_days > 0.0_dp) drag = 1.0_dp / (1.0_dp + tau / (c%drag_days * DAY))

    do k = 1, NSPEC
      l = real(nn(k) * (nn(k) + 1), dp) * r2
      vn(k) = s%vor(k, 1) + tau * nv(k)
      rd = s%div(k, 1) + tau * nd(k) + h * l * s%phi(k, 1)
      rp = s%phi(k, 1) + tau * np(k) - h * c%phibar * s%div(k, 1)
      dn(k) = (rd + h * l * rp) / (1.0_dp + h * h * l * c%phibar)
      pn(k) = rp - h * c%phibar * dn(k)
      if (c%hyper_hours > 0.0_dp) then
        hyp = 1.0_dp / (1.0_dp + tau / (c%hyper_hours * 3600.0_dp) * (real(nn(k) * (nn(k) + 1), dp) / lmax)**2)
        vn(k) = vn(k) * hyp; dn(k) = dn(k) * hyp; pn(k) = pn(k) * hyp
      end if
      if (nn(k) > 0) then
        vn(k) = vn(k) * drag; dn(k) = dn(k) * drag
      end if
    end do
    vn(1) = (0.0_dp, 0.0_dp); dn(1) = (0.0_dp, 0.0_dp)

    ! Robert-Asselin-Williams filter keeps the leapfrog computational mode quiet.
    if (s%fresh) then
      s%fresh = .false.
      s%vor(:, 1) = s%vor(:, 2); s%div(:, 1) = s%div(:, 2); s%phi(:, 1) = s%phi(:, 2)
    else
      x = 0.5_dp * RAW_NU * (s%vor(:, 1) - 2.0_dp * s%vor(:, 2) + vn)
      s%vor(:, 1) = s%vor(:, 2) + RAW_ALPHA * x; vn = vn + (RAW_ALPHA - 1.0_dp) * x
      x = 0.5_dp * RAW_NU * (s%div(:, 1) - 2.0_dp * s%div(:, 2) + dn)
      s%div(:, 1) = s%div(:, 2) + RAW_ALPHA * x; dn = dn + (RAW_ALPHA - 1.0_dp) * x
      x = 0.5_dp * RAW_NU * (s%phi(:, 1) - 2.0_dp * s%phi(:, 2) + pn)
      s%phi(:, 1) = s%phi(:, 2) + RAW_ALPHA * x; pn = pn + (RAW_ALPHA - 1.0_dp) * x
    end if
    s%vor(:, 2) = vn; s%div(:, 2) = dn; s%phi(:, 2) = pn
  end subroutine sw_step

end module shallow_water
