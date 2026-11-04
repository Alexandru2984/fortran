module simulation
  use iso_c_binding, only: c_int, c_double, c_char, c_null_char
  use, intrinsic :: ieee_arithmetic, only: ieee_is_nan
  implicit none
  private

  integer(c_int), parameter :: NX = 100
  integer(c_int), parameter :: NY = 100
  integer(c_int), parameter :: HIST_LEN = 32
  real(c_double), parameter :: PI = 3.14159265358979323846_c_double

  ! Primary prognostic & diagnostic state grids managed natively in Fortran
  real(c_double), save :: g_h(NX, NY) = 1.0_c_double
  real(c_double), save :: g_u(NX, NY) = 0.0_c_double
  real(c_double), save :: g_v(NX, NY) = 0.0_c_double
  real(c_double), save :: g_t(NX, NY) = 15.0_c_double
  real(c_double), save :: g_q(NX, NY) = 0.5_c_double
  real(c_double), save :: g_z(NX, NY) = 0.0_c_double
  real(c_double), save :: g_rain(NX, NY) = 0.0_c_double
  real(c_double), save :: g_ice(NX, NY) = 0.0_c_double
  real(c_double), save :: g_aero(NX, NY) = 0.0_c_double
  real(c_double), save :: g_vort(NX, NY) = 0.0_c_double

  ! Scratch buffers for time integration
  real(c_double), save :: n_h(NX, NY)
  real(c_double), save :: n_u(NX, NY)
  real(c_double), save :: n_v(NX, NY)
  real(c_double), save :: n_t(NX, NY)
  real(c_double), save :: n_q(NX, NY)
  real(c_double), save :: n_rain(NX, NY)
  real(c_double), save :: n_ice(NX, NY)
  real(c_double), save :: n_aero(NX, NY)

  ! Planetary & physical forcing parameters controlled via Fortran
  real(c_double), save :: p_solar = 1.0_c_double      ! Solar insolation multiplier (0.5 .. 1.6)
  real(c_double), save :: p_coriolis = 1.0_c_double   ! Planetary rotation multiplier (0.0 .. 2.5)
  real(c_double), save :: p_co2 = 1.0_c_double        ! Greenhouse forcing multiplier (0.5 .. 2.5)
  real(c_double), save :: p_diffusion = 1.0_c_double  ! Eddy turbulent diffusion (0.2 .. 2.0)

  ! Simulation clock & telemetry state in Fortran
  integer(c_int), save :: sim_tick = 0
  integer(c_int), save :: active_preset = 1
  integer(c_int), save :: hist_count = 0
  real(c_double), save :: hist_t(HIST_LEN) = 0.0_c_double
  real(c_double), save :: hist_w(HIST_LEN) = 0.0_c_double
  real(c_double), save :: hist_r(HIST_LEN) = 0.0_c_double
  real(c_double), save :: hist_e(HIST_LEN) = 0.0_c_double

  ! Global summary diagnostics computed in Fortran
  real(c_double), save :: stat_t_mean = 15.0_c_double
  real(c_double), save :: stat_t_min = -10.0_c_double
  real(c_double), save :: stat_t_max = 30.0_c_double
  real(c_double), save :: stat_w_max = 0.0_c_double
  real(c_double), save :: stat_w_mean = 0.0_c_double
  real(c_double), save :: stat_p_min_hpa = 1013.25_c_double
  real(c_double), save :: stat_p_max_hpa = 1013.25_c_double
  real(c_double), save :: stat_rain_mean = 0.0_c_double
  real(c_double), save :: stat_cloud_pct = 0.0_c_double
  real(c_double), save :: stat_ice_pct = 0.0_c_double
  real(c_double), save :: stat_aero_mean = 0.0_c_double
  real(c_double), save :: stat_energy = 0.0_c_double
  real(c_double), save :: stat_enstrophy = 0.0_c_double
  integer(c_int), save :: storm_cx = 50
  integer(c_int), save :: storm_cy = 50
  integer(c_int), save :: heat_cx = 50
  integer(c_int), save :: heat_cy = 50
  integer(c_int), save :: alert_code = 0

  public :: init_grid, step_grid, interact
  public :: sim_init_preset, sim_step_n, sim_interact_ext, sim_set_params
  public :: sim_export_snapshot, sim_probe_json, sim_telemetry_json

contains

  ! ---------------------------------------------------------------------------
  ! Helper: copy Fortran string into C char array safely
  ! ---------------------------------------------------------------------------
  subroutine copy_str_to_c(fstr, cbuf, max_len, out_len)
    character(len=*), intent(in) :: fstr
    integer(c_int), intent(in) :: max_len
    character(kind=c_char), intent(out) :: cbuf(*)
    integer(c_int), intent(out) :: out_len
    integer :: i, n

    n = min(len_trim(fstr), int(max_len) - 1)
    if (n < 0) n = 0
    do i = 1, n
      cbuf(i) = fstr(i:i)
    end do
    cbuf(n + 1) = c_null_char
    out_len = int(n, c_int)
  end subroutine copy_str_to_c

  ! ---------------------------------------------------------------------------
  ! Helper: compute diagnostic vorticity, global telemetry & storm tracking
  ! ---------------------------------------------------------------------------
  subroutine update_diagnostics(record_history)
    logical, intent(in) :: record_history
    integer :: i, j, ip, im, jp, jm, idx
    real(c_double) :: spd, p_hpa, min_h, max_t
    real(c_double) :: sum_t, sum_w, sum_r, sum_e, sum_ens, sum_aero
    integer :: cnt_cloud, cnt_ice

    sum_t = 0.0_c_double
    sum_w = 0.0_c_double
    sum_r = 0.0_c_double
    sum_e = 0.0_c_double
    sum_ens = 0.0_c_double
    sum_aero = 0.0_c_double
    cnt_cloud = 0
    cnt_ice = 0

    stat_t_min = 999.0_c_double
    stat_t_max = -999.0_c_double
    stat_w_max = 0.0_c_double
    stat_p_min_hpa = 2000.0_c_double
    stat_p_max_hpa = 0.0_c_double
    min_h = 999.0_c_double
    max_t = -999.0_c_double

    do j = 1, NY
      jp = j + 1; if (jp > NY) jp = 1
      jm = j - 1; if (jm < 1) jm = NY
      do i = 1, NX
        ip = i + 1; if (ip > NX) ip = 1
        im = i - 1; if (im < 1) im = NX

        ! Relative vorticity zeta = dv/dx - du/dy
        g_vort(i, j) = 0.5_c_double * ((g_v(ip, j) - g_v(im, j)) - (g_u(i, jp) - g_u(i, jm)))

        spd = sqrt(g_u(i, j)**2 + g_v(i, j)**2)
        p_hpa = 1013.25_c_double + (g_h(i, j) - 1.0_c_double) * 85.0_c_double

        sum_t = sum_t + g_t(i, j)
        sum_w = sum_w + spd
        sum_r = sum_r + g_rain(i, j)
        sum_aero = sum_aero + g_aero(i, j)
        sum_e = sum_e + 0.5_c_double * g_h(i, j) * (g_u(i, j)**2 + g_v(i, j)**2)
        sum_ens = sum_ens + 0.5_c_double * (g_vort(i, j)**2)

        if (g_t(i, j) < stat_t_min) stat_t_min = g_t(i, j)
        if (g_t(i, j) > stat_t_max) stat_t_max = g_t(i, j)
        if (spd > stat_w_max) stat_w_max = spd
        if (p_hpa < stat_p_min_hpa) stat_p_min_hpa = p_hpa
        if (p_hpa > stat_p_max_hpa) stat_p_max_hpa = p_hpa

        if (g_q(i, j) > 1.15_c_double) cnt_cloud = cnt_cloud + 1
        if (g_ice(i, j) > 0.25_c_double) cnt_ice = cnt_ice + 1

        if (g_h(i, j) < min_h) then
          min_h = g_h(i, j)
          storm_cx = int(i - 1, c_int)
          storm_cy = int(j - 1, c_int)
        end if

        if (g_t(i, j) > max_t) then
          max_t = g_t(i, j)
          heat_cx = int(i - 1, c_int)
          heat_cy = int(j - 1, c_int)
        end if
      end do
    end do

    stat_t_mean = sum_t / real(NX * NY, c_double)
    stat_w_mean = sum_w / real(NX * NY, c_double)
    stat_rain_mean = sum_r / real(NX * NY, c_double)
    stat_aero_mean = sum_aero / real(NX * NY, c_double)
    stat_cloud_pct = (real(cnt_cloud, c_double) * 100.0_c_double) / real(NX * NY, c_double)
    stat_ice_pct = (real(cnt_ice, c_double) * 100.0_c_double) / real(NX * NY, c_double)
    stat_energy = sum_e / real(NX * NY, c_double)
    stat_enstrophy = sum_ens / real(NX * NY, c_double)

    ! Meteorological alert classification in Fortran
    alert_code = 0
    if (stat_p_min_hpa < 972.0_c_double .and. stat_w_max > 3.8_c_double) then
      alert_code = 1 ! Tropical Cyclone / Hurricane Warning
    else if (stat_aero_mean > 0.35_c_double) then
      alert_code = 3 ! Volcanic Ash & Aerosol Advisory
    else if (stat_t_max > 43.0_c_double) then
      alert_code = 2 ! Extreme Heat Dome Warning
    else if (stat_ice_pct > 45.0_c_double .or. stat_t_mean < -2.0_c_double) then
      alert_code = 4 ! Planetary Glaciation / Blizzard Alert
    else if (stat_w_max > 5.2_c_double) then
      alert_code = 5 ! Severe Gale / Jet Stream Anomaly
    end if

    if (record_history) then
      if (hist_count < HIST_LEN) then
        hist_count = hist_count + 1
        idx = int(hist_count)
      else
        do idx = 1, HIST_LEN - 1
          hist_t(idx) = hist_t(idx + 1)
          hist_w(idx) = hist_w(idx + 1)
          hist_r(idx) = hist_r(idx + 1)
          hist_e(idx) = hist_e(idx + 1)
        end do
        idx = HIST_LEN
      end if
      hist_t(idx) = stat_t_mean
      hist_w(idx) = stat_w_max
      hist_r(idx) = stat_rain_mean
      hist_e(idx) = stat_energy
    end if
  end subroutine update_diagnostics

  ! ---------------------------------------------------------------------------
  ! Initialize planetary scenario preset (1..6) in Fortran
  ! ---------------------------------------------------------------------------
  subroutine sim_init_preset(preset_id) bind(c, name="sim_init_preset")
    integer(c_int), value :: preset_id
    integer :: i, j
    real(c_double) :: lat_factor, lat_signed, dx, dy, r, angle, swirl, ridge1, ridge2

    active_preset = preset_id
    if (active_preset < 1 .or. active_preset > 6) active_preset = 1

    sim_tick = 0
    hist_count = 0

    ! Default planetary parameters
    p_solar = 1.0_c_double
    p_coriolis = 1.0_c_double
    p_co2 = 1.0_c_double
    p_diffusion = 1.0_c_double

    if (active_preset == 4) then
      p_solar = 0.78_c_double
      p_co2 = 0.65_c_double
    else if (active_preset == 5) then
      p_coriolis = 1.85_c_double
      p_diffusion = 0.45_c_double
    else if (active_preset == 6) then
      p_solar = 1.22_c_double
      p_co2 = 1.45_c_double
    end if

    do j = 1, NY
      lat_signed = (real(j, c_double) - real(NY, c_double) * 0.5_c_double) / (real(NY, c_double) * 0.5_c_double)
      lat_factor = abs(lat_signed)

      do i = 1, NX
        g_h(i, j) = 1.0_c_double
        g_u(i, j) = 0.0_c_double
        g_v(i, j) = 0.0_c_double
        g_t(i, j) = 31.0_c_double - 28.0_c_double * (lat_factor**1.35_c_double)
        g_q(i, j) = 0.65_c_double * (1.0_c_double - 0.5_c_double * lat_factor)
        g_z(i, j) = 0.0_c_double
        g_rain(i, j) = 0.0_c_double
        g_ice(i, j) = 0.0_c_double
        g_aero(i, j) = 0.0_c_double
        g_vort(i, j) = 0.0_c_double

        select case (active_preset)
        case (1)
          ! Preset 1: Earth Mid-Latitude Continents, Mountain Cordilleras & Jet Stream
          ridge1 = exp(-((real(i - 28, c_double) / 5.5_c_double)**2) - ((real(j - 50, c_double) / 26.0_c_double)**2))
          ridge2 = exp(-((real(i - 72, c_double) / 9.0_c_double)**2) - ((real(j - 38, c_double) / 14.0_c_double)**2))
          g_z(i, j) = min(1.2_c_double, 0.85_c_double * ridge1 + 0.65_c_double * ridge2)
          if (g_z(i, j) < 0.04_c_double) g_z(i, j) = 0.0_c_double

          ! Subtropical westerly jet streams + Rossby wave perturbation
          g_u(i, j) = 1.8_c_double * exp(-((lat_factor - 0.45_c_double) / 0.18_c_double)**2) &
                      - 0.7_c_double * exp(-(lat_factor / 0.20_c_double)**2)
          g_v(i, j) = 0.35_c_double * sin(real(i, c_double) * 4.0_c_double * PI / real(NX, c_double)) &
                      * exp(-((lat_factor - 0.45_c_double) / 0.22_c_double)**2)
          g_h(i, j) = 1.0_c_double + 0.08_c_double * cos(lat_factor * PI) &
                      - 0.12_c_double * exp(-((real(i - 52, c_double)/10.0_c_double)**2 + (real(j - 32, c_double)/10.0_c_double)**2))
          if (g_t(i, j) < -2.0_c_double) g_ice(i, j) = min(1.0_c_double, (-2.0_c_double - g_t(i, j)) / 10.0_c_double)

        case (2)
          ! Preset 2: Category 5 Super-Typhoon (Rankine Vortex in Warm Western Basin)
          g_t(i, j) = 29.5_c_double - 16.0_c_double * (lat_factor**1.6_c_double)
          g_q(i, j) = 1.15_c_double * (1.0_c_double - 0.35_c_double * lat_factor)
          ! Coastal island arc on western edge
          if (i > 12 .and. i < 22 .and. j > 28 .and. j < 72) then
            g_z(i, j) = 0.55_c_double * sin(real(i - 12, c_double) / 10.0_c_double * PI) &
                        * sin(real(j - 28, c_double) / 44.0_c_double * PI)
          end if
          dx = real(i - 58, c_double)
          dy = real(j - 44, c_double)
          r = sqrt(dx * dx + dy * dy)
          angle = atan2(dy, dx)
          ! Deep low-pressure eye + warm core + Rankine tangential wind profile
          g_h(i, j) = 1.04_c_double - 0.56_c_double * exp(-(r / 11.5_c_double)**2)
          if (r < 4.5_c_double) then
            swirl = 5.8_c_double * (r / 4.5_c_double)
          else
            swirl = 5.8_c_double * (4.5_c_double / max(4.5_c_double, r))**0.65_c_double * exp(-max(0.0_c_double, r - 4.5_c_double) / 22.0_c_double)
          end if
          ! Counter-clockwise northern hemisphere cyclone + radial inflow
          g_u(i, j) = -swirl * sin(angle) - 0.45_c_double * cos(angle) * exp(-(r / 16.0_c_double)**2) - 0.4_c_double
          g_v(i, j) =  swirl * cos(angle) - 0.45_c_double * sin(angle) * exp(-(r / 16.0_c_double)**2)
          g_q(i, j) = g_q(i, j) + 1.35_c_double * exp(-((r - 5.5_c_double) / 7.5_c_double)**2)
          g_t(i, j) = g_t(i, j) + 4.5_c_double * exp(-(r / 6.0_c_double)**2)

        case (3)
          ! Preset 3: Supervolcano Caldera Eruption & Stratospheric Ash Cloud
          dx = real(i - 45, c_double)
          dy = real(j - 52, c_double)
          r = sqrt(dx * dx + dy * dy)
          ! Volcanic cone with central collapsed caldera
          g_z(i, j) = 1.15_c_double * exp(-(r / 8.5_c_double)**2) - 0.55_c_double * exp(-(r / 2.8_c_double)**2)
          if (g_z(i, j) < 0.03_c_double) g_z(i, j) = 0.0_c_double
          ! Intense thermal anomaly + pressure shockwave ring + dense aerosol ash cloud
          g_t(i, j) = g_t(i, j) + 52.0_c_double * exp(-(r / 5.2_c_double)**2)
          g_aero(i, j) = 4.6_c_double * exp(-(r / 9.0_c_double)**2)
          g_h(i, j) = 1.0_c_double + 0.38_c_double * exp(-((r - 9.0_c_double) / 3.2_c_double)**2)
          g_u(i, j) = 1.4_c_double * cos(lat_signed * PI) + 1.8_c_double * (dx / max(1.0_c_double, r)) * exp(-(r / 9.0_c_double)**2)
          g_v(i, j) = 1.8_c_double * (dy / max(1.0_c_double, r)) * exp(-(r / 9.0_c_double)**2)

        case (4)
          ! Preset 4: Snowball Earth / Glacial Maximum
          g_t(i, j) = 12.0_c_double - 38.0_c_double * (lat_factor**1.15_c_double)
          ridge1 = exp(-((real(i - 50, c_double) / 18.0_c_double)**2) - ((real(j - 50, c_double) / 28.0_c_double)**2))
          g_z(i, j) = 0.45_c_double * ridge1
          if (g_t(i, j) < 0.0_c_double) then
            g_ice(i, j) = min(1.0_c_double, max(0.15_c_double, (-g_t(i, j)) / 14.0_c_double))
          end if
          g_u(i, j) = 2.6_c_double * sin(lat_signed * PI * 2.0_c_double)
          g_q(i, j) = 0.35_c_double * exp(-(lat_factor / 0.35_c_double)**2)

        case (5)
          ! Preset 5: Jovian Gas Giant Alternating Bands & Great Red Spot
          g_z(i, j) = 0.0_c_double
          g_ice(i, j) = 0.0_c_double
          g_u(i, j) = 4.5_c_double * cos(lat_signed * PI * 3.5_c_double)
          g_t(i, j) = 22.0_c_double + 10.0_c_double * cos(lat_signed * PI * 3.5_c_double)
          g_h(i, j) = 1.0_c_double + 0.14_c_double * sin(lat_signed * PI * 3.5_c_double)
          g_q(i, j) = 0.9_c_double + 0.6_c_double * abs(sin(lat_signed * PI * 3.5_c_double))
          ! Great Red Spot anticyclone in southern hemisphere
          dx = real(i - 62, c_double) / 1.45_c_double
          dy = real(j - 68, c_double)
          r = sqrt(dx * dx + dy * dy)
          angle = atan2(dy, dx)
          if (r < 16.0_c_double) then
            swirl = 4.8_c_double * (r / 6.0_c_double) * exp(-(r / 7.5_c_double)**2)
            g_h(i, j) = g_h(i, j) + 0.42_c_double * exp(-(r / 8.0_c_double)**2)
            g_u(i, j) = g_u(i, j) + swirl * sin(angle)
            g_v(i, j) = g_v(i, j) - swirl * cos(angle)
            g_t(i, j) = g_t(i, j) + 12.0_c_double * exp(-(r / 8.0_c_double)**2)
            g_aero(i, j) = 1.8_c_double * exp(-(r / 8.5_c_double)**2)
          end if

        case (6)
          ! Preset 6: Continental Heat Dome & Blocking Anticyclone
          dx = real(i - 50, c_double)
          dy = real(j - 50, c_double)
          r = sqrt((dx / 1.3_c_double)**2 + dy**2)
          if (r < 28.0_c_double) then
            g_z(i, j) = 0.25_c_double * (1.0_c_double - (r / 28.0_c_double)**2)
          end if
          g_h(i, j) = 1.0_c_double + 0.36_c_double * exp(-(r / 18.0_c_double)**2)
          g_t(i, j) = g_t(i, j) + 16.0_c_double * exp(-(r / 17.0_c_double)**2)
          g_q(i, j) = max(0.05_c_double, g_q(i, j) * (1.0_c_double - 0.85_c_double * exp(-(r / 18.0_c_double)**2)))
          angle = atan2(dy, dx)
          swirl = 1.6_c_double * (r / 12.0_c_double) * exp(-(r / 16.0_c_double)**2)
          g_u(i, j) = swirl * sin(angle)
          g_v(i, j) = -swirl * cos(angle)
        end select
      end do
    end do

    call update_diagnostics(.true.)
  end subroutine sim_init_preset

  ! ---------------------------------------------------------------------------
  ! Backwards-compatible init_grid(h, u, v, t, q, z, nx, ny)
  ! ---------------------------------------------------------------------------
  subroutine init_grid(h, u, v, t_temp, q_moist, z_terr, nx_in, ny_in) bind(c, name="init_grid")
    integer(c_int), value :: nx_in, ny_in
    real(c_double), intent(out) :: h(nx_in, ny_in), u(nx_in, ny_in), v(nx_in, ny_in)
    real(c_double), intent(out) :: t_temp(nx_in, ny_in), q_moist(nx_in, ny_in), z_terr(nx_in, ny_in)

    call sim_init_preset(1_c_int)
    if (nx_in == NX .and. ny_in == NY) then
      h = g_h
      u = g_u
      v = g_v
      t_temp = g_t
      q_moist = g_q
      z_terr = g_z
    end if
  end subroutine init_grid

  ! ---------------------------------------------------------------------------
  ! Core single-step Fortran multi-physics integration on internal state
  ! ---------------------------------------------------------------------------
  subroutine step_internal()
    integer :: i, j, ip, im, jp, jm
    real(c_double) :: g_grav, dt, dx, dy, f_cor, alpha_cor, denom_cor
    real(c_double) :: U0_n, U0_s, U0_e, U0_w, U0_c
    real(c_double) :: U1_n, U1_s, U1_e, U1_w, U1_c
    real(c_double) :: U2_n, U2_s, U2_e, U2_w, U2_c
    real(c_double) :: F0_e, F0_w, F1_e, F1_w, F2_e, F2_w
    real(c_double) :: G0_n, G0_s, G1_n, G1_s, G2_n, G2_s
    real(c_double) :: U1_raw, U2_raw, U1_rot, U2_rot
    real(c_double) :: H_e, H_w, H_n, H_s
    real(c_double) :: lat_signed, lat_factor, eq_temp, albedo_cool, ghg_warm
    real(c_double) :: slope_u, slope_v, orographic_lift, sat_q, excess_q, visc

    g_grav = 9.81_c_double
    dt = 0.028_c_double
    dx = 1.0_c_double
    dy = 1.0_c_double
    visc = 0.16_c_double * min(2.0_c_double, max(0.2_c_double, p_diffusion))

    do j = 1, NY
      lat_signed = (real(j, c_double) - real(NY, c_double) * 0.5_c_double) / (real(NY, c_double) * 0.5_c_double)
      lat_factor = abs(lat_signed)

      jp = j + 1; if (jp > NY) jp = 1
      jm = j - 1; if (jm < 1) jm = NY

      ! Coriolis parameter: positive in Northern Hemisphere (top, j < NY/2), negative in Southern
      f_cor = -0.24_c_double * p_coriolis * lat_signed

      do i = 1, NX
        ip = i + 1; if (ip > NX) ip = 1
        im = i - 1; if (im < 1) im = NX

        ! Effective geopotential height includes fluid depth, terrain & thermal expansion
        H_e = g_h(ip, j) + 0.55_c_double * g_z(ip, j) + 0.0035_c_double * g_t(ip, j)
        H_w = g_h(im, j) + 0.55_c_double * g_z(im, j) + 0.0035_c_double * g_t(im, j)
        H_n = g_h(i, jp) + 0.55_c_double * g_z(i, jp) + 0.0035_c_double * g_t(i, jp)
        H_s = g_h(i, jm) + 0.55_c_double * g_z(i, jm) + 0.0035_c_double * g_t(i, jm)

        U0_c = g_h(i, j);  U1_c = g_h(i, j) * g_u(i, j);  U2_c = g_h(i, j) * g_v(i, j)
        U0_n = g_h(i, jp); U1_n = g_h(i, jp) * g_u(i, jp); U2_n = g_h(i, jp) * g_v(i, jp)
        U0_s = g_h(i, jm); U1_s = g_h(i, jm) * g_u(i, jm); U2_s = g_h(i, jm) * g_v(i, jm)
        U0_e = g_h(ip, j); U1_e = g_h(ip, j) * g_u(ip, j); U2_e = g_h(ip, j) * g_v(ip, j)
        U0_w = g_h(im, j); U1_w = g_h(im, j) * g_u(im, j); U2_w = g_h(im, j) * g_v(im, j)

        F0_e = U1_e
        F1_e = (U1_e**2) / max(0.12_c_double, U0_e) + 0.5_c_double * g_grav * (H_e**2)
        F2_e = (U1_e * U2_e) / max(0.12_c_double, U0_e)

        F0_w = U1_w
        F1_w = (U1_w**2) / max(0.12_c_double, U0_w) + 0.5_c_double * g_grav * (H_w**2)
        F2_w = (U1_w * U2_w) / max(0.12_c_double, U0_w)

        G0_n = U2_n
        G1_n = (U1_n * U2_n) / max(0.12_c_double, U0_n)
        G2_n = (U2_n**2) / max(0.12_c_double, U0_n) + 0.5_c_double * g_grav * (H_n**2)

        G0_s = U2_s
        G1_s = (U1_s * U2_s) / max(0.12_c_double, U0_s)
        G2_s = (U2_s**2) / max(0.12_c_double, U0_s) + 0.5_c_double * g_grav * (H_s**2)

        ! Blend center state with 4-neighbor average (controlled numerical viscosity so vortices persist)
        n_h(i, j) = (1.0_c_double - visc) * U0_c + 0.25_c_double * visc * (U0_n + U0_s + U0_e + U0_w) &
                    - 0.5_c_double * (dt / dx) * (F0_e - F0_w) - 0.5_c_double * (dt / dy) * (G0_n - G0_s)

        U1_raw = (1.0_c_double - visc) * U1_c + 0.25_c_double * visc * (U1_n + U1_s + U1_e + U1_w) &
                 - 0.5_c_double * (dt / dx) * (F1_e - F1_w) - 0.5_c_double * (dt / dy) * (G1_n - G1_s)

        U2_raw = (1.0_c_double - visc) * U2_c + 0.25_c_double * visc * (U2_n + U2_s + U2_e + U2_w) &
                 - 0.5_c_double * (dt / dx) * (F2_e - F2_w) - 0.5_c_double * (dt / dy) * (G2_n - G2_s)

        ! Exact semi-implicit 2x2 Crank-Nicolson Coriolis rotation (conserves kinetic energy!)
        alpha_cor = 0.5_c_double * f_cor * dt
        denom_cor = 1.0_c_double + alpha_cor * alpha_cor
        U1_rot = ((1.0_c_double - alpha_cor * alpha_cor) * U1_raw + 2.0_c_double * alpha_cor * U2_raw) / denom_cor
        U2_rot = ((1.0_c_double - alpha_cor * alpha_cor) * U2_raw - 2.0_c_double * alpha_cor * U1_raw) / denom_cor

        ! Orographic surface drag over elevated terrain
        if (g_z(i, j) > 0.05_c_double) then
          U1_rot = U1_rot * (1.0_c_double - min(0.18_c_double, 0.12_c_double * g_z(i, j)))
          U2_rot = U2_rot * (1.0_c_double - min(0.18_c_double, 0.12_c_double * g_z(i, j)))
        end if

        n_h(i, j) = max(0.18_c_double, n_h(i, j) * 0.9985_c_double + 0.0015_c_double)
        n_u(i, j) = (U1_rot / n_h(i, j)) * 0.994_c_double
        n_v(i, j) = (U2_rot / n_h(i, j)) * 0.994_c_double

        ! Orographic slope lifting (upslope cooling / downslope Foehn warming)
        slope_u = 0.5_c_double * (g_z(ip, j) - g_z(im, j))
        slope_v = 0.5_c_double * (g_z(i, jp) - g_z(i, jm))
        orographic_lift = n_u(i, j) * slope_u + n_v(i, j) * slope_v

        ! Advection-diffusion for Temperature, Moisture & Aerosols
        n_t(i, j) = (1.0_c_double - visc) * g_t(i, j) &
                    + 0.25_c_double * visc * (g_t(i, jp) + g_t(i, jm) + g_t(ip, j) + g_t(im, j)) &
                    - 0.5_c_double * (dt / dx) * g_u(i, j) * (g_t(ip, j) - g_t(im, j)) &
                    - 0.5_c_double * (dt / dy) * g_v(i, j) * (g_t(i, jp) - g_t(i, jm)) &
                    - 2.4_c_double * dt * orographic_lift

        n_q(i, j) = (1.0_c_double - visc) * g_q(i, j) &
                    + 0.25_c_double * visc * (g_q(i, jp) + g_q(i, jm) + g_q(ip, j) + g_q(im, j)) &
                    - 0.5_c_double * (dt / dx) * g_u(i, j) * (g_q(ip, j) - g_q(im, j)) &
                    - 0.5_c_double * (dt / dy) * g_v(i, j) * (g_q(i, jp) - g_q(i, jm)) &
                    + max(0.0_c_double, 1.5_c_double * dt * orographic_lift)

        n_aero(i, j) = (1.0_c_double - 0.12_c_double) * g_aero(i, j) &
                       + 0.03_c_double * (g_aero(i, jp) + g_aero(i, jm) + g_aero(ip, j) + g_aero(im, j)) &
                       - 0.5_c_double * (dt / dx) * g_u(i, j) * (g_aero(ip, j) - g_aero(im, j)) &
                       - 0.5_c_double * (dt / dy) * g_v(i, j) * (g_aero(i, jp) - g_aero(i, jm))

        ! Radiative equilibrium temperature with solar insolation, elevation lapse rate, ice albedo & CO2
        albedo_cool = 6.5_c_double * g_ice(i, j) + 3.2_c_double * g_aero(i, j)
        ghg_warm = 7.5_c_double * (p_co2 - 1.0_c_double)
        eq_temp = (32.0_c_double * p_solar - 30.0_c_double * (lat_factor**1.35_c_double)) &
                  - 9.8_c_double * g_z(i, j) - albedo_cool + ghg_warm

        n_t(i, j) = n_t(i, j) * 0.996_c_double + eq_temp * 0.004_c_double

        ! Clausius-Clapeyron inspired saturation threshold & condensation / precipitation
        sat_q = 0.55_c_double * exp(0.042_c_double * max(-30.0_c_double, min(45.0_c_double, n_t(i, j))))
        if (n_q(i, j) > sat_q) then
          excess_q = (n_q(i, j) - sat_q) * 0.32_c_double
          n_q(i, j) = n_q(i, j) - excess_q
          n_rain(i, j) = 0.65_c_double * g_rain(i, j) + excess_q * 18.0_c_double
          ! Latent heat release fuels cyclones & convective storms
          n_t(i, j) = n_t(i, j) + excess_q * 2.2_c_double
          n_h(i, j) = n_h(i, j) - excess_q * 0.06_c_double
          ! Wet deposition scavenges volcanic ash / aerosols
          n_aero(i, j) = n_aero(i, j) * max(0.70_c_double, 1.0_c_double - excess_q * 1.5_c_double)
        else
          n_rain(i, j) = g_rain(i, j) * 0.72_c_double
          if (n_rain(i, j) < 0.01_c_double) n_rain(i, j) = 0.0_c_double
        end if

        ! Ocean evaporation over low terrain / open water (inhibited by sea ice)
        if (g_z(i, j) < 0.03_c_double .and. g_ice(i, j) < 0.5_c_double) then
          n_q(i, j) = n_q(i, j) + 0.0035_c_double * max(0.0_c_double, n_t(i, j) - 4.0_c_double) &
                      * (1.0_c_double - g_ice(i, j))
        end if

        ! Sea-ice / glacial cryosphere dynamics
        if (n_t(i, j) < -1.8_c_double) then
          n_ice(i, j) = g_ice(i, j) + 0.008_c_double * min(3.0_c_double, (-1.8_c_double - n_t(i, j)) * 0.25_c_double)
        else if (n_t(i, j) > 0.5_c_double) then
          n_ice(i, j) = g_ice(i, j) - 0.012_c_double * min(3.0_c_double, (n_t(i, j) - 0.5_c_double) * 0.25_c_double)
        else
          n_ice(i, j) = g_ice(i, j)
        end if

        ! Natural gravitational settling of aerosols
        n_aero(i, j) = n_aero(i, j) * 0.997_c_double
        if (n_aero(i, j) < 0.002_c_double) n_aero(i, j) = 0.0_c_double

        ! Strict physical clamping & NaN immunity
        n_h(i, j) = min(3.5_c_double, max(0.20_c_double, n_h(i, j)))
        n_u(i, j) = min(12.0_c_double, max(-12.0_c_double, n_u(i, j)))
        n_v(i, j) = min(12.0_c_double, max(-12.0_c_double, n_v(i, j)))
        n_t(i, j) = min(85.0_c_double, max(-65.0_c_double, n_t(i, j)))
        n_q(i, j) = min(4.5_c_double, max(0.0_c_double, n_q(i, j)))
        n_rain(i, j) = min(50.0_c_double, max(0.0_c_double, n_rain(i, j)))
        n_ice(i, j) = min(1.0_c_double, max(0.0_c_double, n_ice(i, j)))
        n_aero(i, j) = min(5.0_c_double, max(0.0_c_double, n_aero(i, j)))

        if (ieee_is_nan(n_h(i, j))) n_h(i, j) = 1.0_c_double
        if (ieee_is_nan(n_u(i, j))) n_u(i, j) = 0.0_c_double
        if (ieee_is_nan(n_v(i, j))) n_v(i, j) = 0.0_c_double
        if (ieee_is_nan(n_t(i, j))) n_t(i, j) = eq_temp
        if (ieee_is_nan(n_q(i, j))) n_q(i, j) = 0.4_c_double
        if (ieee_is_nan(n_rain(i, j))) n_rain(i, j) = 0.0_c_double
        if (ieee_is_nan(n_ice(i, j))) n_ice(i, j) = 0.0_c_double
        if (ieee_is_nan(n_aero(i, j))) n_aero(i, j) = 0.0_c_double
      end do
    end do

    g_h = n_h
    g_u = n_u
    g_v = n_v
    g_t = n_t
    g_q = n_q
    g_rain = n_rain
    g_ice = n_ice
    g_aero = n_aero
    sim_tick = sim_tick + 1
  end subroutine step_internal

  ! ---------------------------------------------------------------------------
  ! Multi-step Fortran runner bind(c, name="sim_step_n")
  ! ---------------------------------------------------------------------------
  subroutine sim_step_n(n_steps) bind(c, name="sim_step_n")
    integer(c_int), value :: n_steps
    integer :: s, clamped_steps

    clamped_steps = max(1, min(25, int(n_steps)))
    do s = 1, clamped_steps
      call step_internal()
    end do
    call update_diagnostics(.true.)
  end subroutine sim_step_n

  ! ---------------------------------------------------------------------------
  ! Backwards-compatible step_grid subroutine
  ! ---------------------------------------------------------------------------
  subroutine step_grid(h, u, v, t_temp, q_moist, z_terr, &
                       h_nxt, u_nxt, v_nxt, t_nxt, q_nxt, nx_in, ny_in) bind(c, name="step_grid")
    integer(c_int), value :: nx_in, ny_in
    real(c_double), intent(in) :: h(nx_in, ny_in), u(nx_in, ny_in), v(nx_in, ny_in)
    real(c_double), intent(in) :: t_temp(nx_in, ny_in), q_moist(nx_in, ny_in), z_terr(nx_in, ny_in)
    real(c_double), intent(out) :: h_nxt(nx_in, ny_in), u_nxt(nx_in, ny_in), v_nxt(nx_in, ny_in)
    real(c_double), intent(out) :: t_nxt(nx_in, ny_in), q_nxt(nx_in, ny_in)

    if (nx_in == NX .and. ny_in == NY) then
      g_h = h; g_u = u; g_v = v; g_t = t_temp; g_q = q_moist; g_z = z_terr
    end if
    call sim_step_n(1_c_int)
    if (nx_in == NX .and. ny_in == NY) then
      h_nxt = g_h; u_nxt = g_u; v_nxt = g_v; t_nxt = g_t; q_nxt = g_q
    end if
  end subroutine step_grid

  ! ---------------------------------------------------------------------------
  ! Extended 10-tool interactive Fortran brush with configurable radius
  ! ---------------------------------------------------------------------------
  subroutine sim_interact_ext(cx, cy, brush_type, radius, val) bind(c, name="sim_interact_ext")
    integer(c_int), value :: cx, cy, brush_type, radius
    real(c_double), value :: val
    integer :: i, j
    real(c_double) :: dx, dy, dist, rad, weight, angle, mag

    rad = max(2.0_c_double, min(30.0_c_double, real(radius, c_double)))
    mag = max(-25.0_c_double, min(25.0_c_double, val))

    do j = 1, NY
      do i = 1, NX
        dx = real(i - cx, c_double)
        dy = real(j - cy, c_double)
        ! Handle periodic wrap-around in X for seamless brushing near edges
        if (dx > real(NX, c_double) * 0.5_c_double) dx = dx - real(NX, c_double)
        if (dx < -real(NX, c_double) * 0.5_c_double) dx = dx + real(NX, c_double)

        dist = sqrt(dx * dx + dy * dy)
        if (dist < rad) then
          weight = 0.5_c_double * (1.0_c_double + cos(PI * dist / rad))
          angle = atan2(dy, dx)

          select case (brush_type)
          case (1)
            ! High/Low Pressure + geostrophic swirl
            g_h(i, j) = min(3.2_c_double, max(0.25_c_double, g_h(i, j) + mag * 0.18_c_double * weight))
            g_u(i, j) = min(10.0_c_double, max(-10.0_c_double, g_u(i, j) + mag * 1.4_c_double * weight * sin(angle)))
            g_v(i, j) = min(10.0_c_double, max(-10.0_c_double, g_v(i, j) - mag * 1.4_c_double * weight * cos(angle)))
          case (2)
            ! Thermal Heating / Cooling (+ Cryosphere coupling)
            g_t(i, j) = min(80.0_c_double, max(-60.0_c_double, g_t(i, j) + mag * 8.5_c_double * weight))
            if (g_t(i, j) < -2.0_c_double .and. mag < 0.0_c_double) then
              g_ice(i, j) = min(1.0_c_double, g_ice(i, j) + abs(mag) * 0.22_c_double * weight)
            else if (g_t(i, j) > 2.0_c_double .and. mag > 0.0_c_double) then
              g_ice(i, j) = max(0.0_c_double, g_ice(i, j) - mag * 0.25_c_double * weight)
            end if
          case (3)
            ! Moisture / Desiccation
            g_q(i, j) = min(4.2_c_double, max(0.0_c_double, g_q(i, j) + mag * 0.85_c_double * weight))
            if (mag < 0.0_c_double) g_rain(i, j) = g_rain(i, j) * (1.0_c_double - min(0.9_c_double, weight))
          case (4)
            ! Orography: Raise Mountain / Dig Ocean Basin
            g_z(i, j) = min(1.8_c_double, max(0.0_c_double, g_z(i, j) + mag * 0.25_c_double * weight))
            if (g_z(i, j) < 0.02_c_double .and. mag < 0.0_c_double) then
              g_q(i, j) = min(3.5_c_double, g_q(i, j) + 0.35_c_double * weight)
            end if
          case (5)
            ! Volcanic Eruption / Scrubber (Aerosol + Heat + Cone)
            if (mag >= 0.0_c_double) then
              g_aero(i, j) = min(5.0_c_double, g_aero(i, j) + mag * 1.4_c_double * weight)
              g_t(i, j) = min(85.0_c_double, g_t(i, j) + mag * 9.0_c_double * weight)
              g_z(i, j) = min(1.8_c_double, g_z(i, j) + mag * 0.12_c_double * weight)
            else
              g_aero(i, j) = max(0.0_c_double, g_aero(i, j) * (1.0_c_double - min(0.95_c_double, weight)))
              g_rain(i, j) = max(0.0_c_double, g_rain(i, j) * (1.0_c_double - 0.5_c_double * weight))
            end if
          case (6)
            ! Zonal Wind Jet Burst (+Westerly / -Easterly)
            g_u(i, j) = min(11.0_c_double, max(-11.0_c_double, g_u(i, j) + mag * 2.5_c_double * weight))
          case (7)
            ! Spawn Tropical Cyclone Vortex directly in Fortran
            g_h(i, j) = max(0.32_c_double, g_h(i, j) - abs(mag) * 0.26_c_double * weight)
            g_q(i, j) = min(4.0_c_double, g_q(i, j) + abs(mag) * 0.75_c_double * weight)
            g_u(i, j) = min(11.0_c_double, max(-11.0_c_double, g_u(i, j) - abs(mag) * 2.8_c_double * weight * sin(angle)))
            g_v(i, j) = min(11.0_c_double, max(-11.0_c_double, g_v(i, j) + abs(mag) * 2.8_c_double * weight * cos(angle)))
          end select
        end if
      end do
    end do

    call update_diagnostics(.false.)
  end subroutine sim_interact_ext

  ! ---------------------------------------------------------------------------
  ! Backwards-compatible interact subroutine
  ! ---------------------------------------------------------------------------
  subroutine interact(h, u, v, t_temp, q_moist, z_terr, nx_in, ny_in, cx, cy, brush_type, val) bind(c, name="interact")
    integer(c_int), value :: nx_in, ny_in, cx, cy, brush_type
    real(c_double), value :: val
    real(c_double), intent(inout) :: h(nx_in, ny_in), u(nx_in, ny_in), v(nx_in, ny_in)
    real(c_double), intent(inout) :: t_temp(nx_in, ny_in), q_moist(nx_in, ny_in), z_terr(nx_in, ny_in)

    if (nx_in == NX .and. ny_in == NY) then
      g_h = h; g_u = u; g_v = v; g_t = t_temp; g_q = q_moist; g_z = z_terr
    end if
    call sim_interact_ext(cx, cy, brush_type, 10_c_int, val)
    if (nx_in == NX .and. ny_in == NY) then
      h = g_h; u = g_u; v = g_v; t_temp = g_t; q_moist = g_q; z_terr = g_z
    end if
  end subroutine interact

  ! ---------------------------------------------------------------------------
  ! Set planetary forcing parameters in Fortran bind(c, name="sim_set_params")
  ! ---------------------------------------------------------------------------
  subroutine sim_set_params(solar, coriolis, co2, diffusion) bind(c, name="sim_set_params")
    real(c_double), value :: solar, coriolis, co2, diffusion

    p_solar = min(1.6_c_double, max(0.5_c_double, solar))
    p_coriolis = min(2.5_c_double, max(0.0_c_double, coriolis))
    p_co2 = min(2.5_c_double, max(0.5_c_double, co2))
    p_diffusion = min(2.0_c_double, max(0.2_c_double, diffusion))
    call update_diagnostics(.false.)
  end subroutine sim_set_params

  ! ---------------------------------------------------------------------------
  ! Export all 10 grid layers + Fortran-formatted telemetry metadata
  ! ---------------------------------------------------------------------------
  subroutine sim_export_snapshot(sh, su, sv, st, sq, sz, srain, sice, saero, svort, &
                                 meta_json, meta_cap, meta_len) bind(c, name="sim_export_snapshot")
    real(c_double), intent(out) :: sh(NX, NY), su(NX, NY), sv(NX, NY)
    real(c_double), intent(out) :: st(NX, NY), sq(NX, NY), sz(NX, NY)
    real(c_double), intent(out) :: srain(NX, NY), sice(NX, NY), saero(NX, NY), svort(NX, NY)
    integer(c_int), value :: meta_cap
    character(kind=c_char), intent(out) :: meta_json(*)
    integer(c_int), intent(out) :: meta_len

    sh = g_h
    su = g_u
    sv = g_v
    st = g_t
    sq = g_q
    sz = g_z
    srain = g_rain
    sice = g_ice
    saero = g_aero
    svort = g_vort

    call sim_telemetry_json(meta_json, meta_cap, meta_len)
  end subroutine sim_export_snapshot

  ! ---------------------------------------------------------------------------
  ! 100% Native Fortran JSON Builder for Global Telemetry & Time-Series History
  ! ---------------------------------------------------------------------------
  subroutine sim_telemetry_json(out_json, max_len, actual_len) bind(c, name="sim_telemetry_json")
    integer(c_int), value :: max_len
    character(kind=c_char), intent(out) :: out_json(*)
    integer(c_int), intent(out) :: actual_len

    character(len=8192) :: buf
    character(len=1024) :: ht_str, hw_str, hr_str, he_str
    character(len=64) :: alert_name, tmp
    integer :: k, pos_t, pos_w, pos_r, pos_e, tl

    select case (alert_code)
    case (1)
      alert_name = "TROPICAL CYCLONE WARNING"
    case (2)
      alert_name = "EXTREME HEAT DOME"
    case (3)
      alert_name = "VOLCANIC ASH ADVISORY"
    case (4)
      alert_name = "PLANETARY GLACIATION ALERT"
    case (5)
      alert_name = "SEVERE JET STREAM GALE"
    case default
      alert_name = "NOMINAL ATMOSPHERE"
    end select

    ht_str = "["
    hw_str = "["
    hr_str = "["
    he_str = "["
    pos_t = 2; pos_w = 2; pos_r = 2; pos_e = 2

    do k = 1, int(hist_count)
      write(tmp, '(F8.2)') hist_t(k)
      tmp = adjustl(tmp); tl = len_trim(tmp)
      if (k > 1) then; ht_str(pos_t:pos_t) = ","; pos_t = pos_t + 1; end if
      ht_str(pos_t:pos_t+tl-1) = tmp(1:tl); pos_t = pos_t + tl

      write(tmp, '(F8.2)') hist_w(k)
      tmp = adjustl(tmp); tl = len_trim(tmp)
      if (k > 1) then; hw_str(pos_w:pos_w) = ","; pos_w = pos_w + 1; end if
      hw_str(pos_w:pos_w+tl-1) = tmp(1:tl); pos_w = pos_w + tl

      write(tmp, '(F8.3)') hist_r(k)
      tmp = adjustl(tmp); tl = len_trim(tmp)
      if (k > 1) then; hr_str(pos_r:pos_r) = ","; pos_r = pos_r + 1; end if
      hr_str(pos_r:pos_r+tl-1) = tmp(1:tl); pos_r = pos_r + tl

      write(tmp, '(F8.3)') hist_e(k)
      tmp = adjustl(tmp); tl = len_trim(tmp)
      if (k > 1) then; he_str(pos_e:pos_e) = ","; pos_e = pos_e + 1; end if
      he_str(pos_e:pos_e+tl-1) = tmp(1:tl); pos_e = pos_e + tl
    end do

    ht_str(pos_t:pos_t) = "]"
    hw_str(pos_w:pos_w) = "]"
    hr_str(pos_r:pos_r) = "]"
    he_str(pos_e:pos_e) = "]"

    write(buf, '(A,I0,A,I0,A,F8.2,A,F8.2,A,F8.2,A,F8.2,A,F8.2,A,F8.2,A,F8.2,A,' // &
               'F8.3,A,F8.2,A,F8.2,A,F8.3,A,F8.4,A,F8.4,A,I0,A,I0,A,I0,A,I0,A,' // &
               'I0,A,A,A,F6.2,A,F6.2,A,F6.2,A,F6.2,A,A,A,A,A,A,A,A,A)') &
      '{"tick":', sim_tick, &
      ',"preset":', active_preset, &
      ',"t_mean":', stat_t_mean, &
      ',"t_min":', stat_t_min, &
      ',"t_max":', stat_t_max, &
      ',"wind_max":', stat_w_max, &
      ',"wind_mean":', stat_w_mean, &
      ',"p_min_hpa":', stat_p_min_hpa, &
      ',"p_max_hpa":', stat_p_max_hpa, &
      ',"rain_mean":', stat_rain_mean, &
      ',"cloud_pct":', stat_cloud_pct, &
      ',"ice_pct":', stat_ice_pct, &
      ',"aero_mean":', stat_aero_mean, &
      ',"energy":', stat_energy, &
      ',"enstrophy":', stat_enstrophy, &
      ',"storm_x":', storm_cx, &
      ',"storm_y":', storm_cy, &
      ',"heat_x":', heat_cx, &
      ',"heat_y":', heat_cy, &
      ',"alert_code":', alert_code, &
      ',"alert_text":"', trim(alert_name), &
      '","params":{"solar":', p_solar, &
      ',"coriolis":', p_coriolis, &
      ',"co2":', p_co2, &
      ',"diffusion":', p_diffusion, &
      '},"history":{"t":', ht_str(1:pos_t), &
      ',"wind":', hw_str(1:pos_w), &
      ',"rain":', hr_str(1:pos_r), &
      ',"energy":', he_str(1:pos_e), '}}'

    call copy_str_to_c(buf, out_json, max_len, actual_len)
  end subroutine sim_telemetry_json

  ! ---------------------------------------------------------------------------
  ! 100% Native Fortran Weather Sonde & 24-Hour Numerical Point Forecast
  ! ---------------------------------------------------------------------------
  subroutine sim_probe_json(px, py, out_json, max_len, actual_len) bind(c, name="sim_probe_json")
    integer(c_int), value :: px, py, max_len
    character(kind=c_char), intent(out) :: out_json(*)
    integer(c_int), intent(out) :: actual_len

    integer :: i, j, ip, im, jp, jm, step_k, beaufort, aqi
    real(c_double) :: lat_deg, lon_deg, h_loc, u_loc, v_loc, t_loc, q_loc, z_loc
    real(c_double) :: rain_loc, ice_loc, aero_loc, vort_loc
    real(c_double) :: spd_ms, spd_kts, dir_deg, p_hpa, sat_q, rel_hum, dew_pt, cape_idx
    real(c_double) :: dtdx, dtdy, dqdx, dqdy, dhdx, dhdy, f_t, f_q, f_h, f_w, f_rain, eq_t
    character(len=32) :: compass, biome, risk_label
    character(len=512) :: fc_t_str, fc_p_str, fc_w_str, fc_r_str
    character(len=64) :: tmp
    character(len=4096) :: buf
    integer :: pt, pp, pw, pr, tl

    i = max(1, min(int(NX), int(px) + 1))
    j = max(1, min(int(NY), int(py) + 1))
    ip = i + 1; if (ip > NX) ip = 1
    im = i - 1; if (im < 1) im = NX
    jp = j + 1; if (jp > NY) jp = 1
    jm = j - 1; if (jm < 1) jm = NY

    lat_deg = 90.0_c_double - (real(j - 1, c_double) / real(NY - 1, c_double)) * 180.0_c_double
    lon_deg = -180.0_c_double + (real(i - 1, c_double) / real(NX - 1, c_double)) * 360.0_c_double

    h_loc = g_h(i, j)
    u_loc = g_u(i, j)
    v_loc = g_v(i, j)
    t_loc = g_t(i, j)
    q_loc = g_q(i, j)
    z_loc = g_z(i, j)
    rain_loc = g_rain(i, j)
    ice_loc = g_ice(i, j)
    aero_loc = g_aero(i, j)
    vort_loc = g_vort(i, j)

    p_hpa = 1013.25_c_double + (h_loc - 1.0_c_double) * 85.0_c_double
    spd_ms = sqrt(u_loc * u_loc + v_loc * v_loc) * 6.5_c_double
    spd_kts = spd_ms * 1.94384_c_double

    dir_deg = atan2(-u_loc, v_loc) * (180.0_c_double / PI)
    if (dir_deg < 0.0_c_double) dir_deg = dir_deg + 360.0_c_double

    if (dir_deg >= 337.5_c_double .or. dir_deg < 22.5_c_double) then
      compass = "N"
    else if (dir_deg < 67.5_c_double) then
      compass = "NE"
    else if (dir_deg < 112.5_c_double) then
      compass = "E"
    else if (dir_deg < 157.5_c_double) then
      compass = "SE"
    else if (dir_deg < 202.5_c_double) then
      compass = "S"
    else if (dir_deg < 247.5_c_double) then
      compass = "SW"
    else if (dir_deg < 292.5_c_double) then
      compass = "W"
    else
      compass = "NW"
    end if

    ! Saturation & Relative Humidity + Magnus Dew Point in Fortran
    sat_q = 0.55_c_double * exp(0.042_c_double * max(-30.0_c_double, min(45.0_c_double, t_loc)))
    rel_hum = min(100.0_c_double, max(5.0_c_double, (q_loc / max(0.05_c_double, sat_q)) * 100.0_c_double))
    dew_pt = t_loc - ((100.0_c_double - rel_hum) / 5.0_c_double)

    ! Beaufort scale (0..12)
    beaufort = min(12, max(0, int((spd_ms / 0.836_c_double)**0.666_c_double)))

    ! Convective Available Potential Energy (CAPE) & Storm Risk (0..100)
    cape_idx = min(100.0_c_double, max(0.0_c_double, &
               (max(0.0_c_double, t_loc - 12.0_c_double) * 1.6_c_double) + &
               (q_loc * 22.0_c_double) + (abs(vort_loc) * 35.0_c_double) + &
               max(0.0_c_double, (1010.0_c_double - p_hpa) * 0.8_c_double)))

    if (cape_idx > 75.0_c_double) then
      risk_label = "EXTREME CONVECTIVE / CYCLONIC"
    else if (cape_idx > 48.0_c_double) then
      risk_label = "HIGH STORM POTENTIAL"
    else if (cape_idx > 24.0_c_double) then
      risk_label = "MODERATE INSTABILITY"
    else
      risk_label = "STABLE AIR MASS"
    end if

    aqi = min(500, max(12, int(15.0_c_double + aero_loc * 110.0_c_double)))

    ! Biome / Surface classification in Fortran
    if (z_loc > 0.65_c_double) then
      biome = "Alpine Mountain Peak"
    else if (z_loc > 0.18_c_double) then
      if (ice_loc > 0.3_c_double) then
        biome = "Glaciated Highlands"
      else if (q_loc < 0.35_c_double .and. t_loc > 25.0_c_double) then
        biome = "Arid Continental Plateau"
      else
        biome = "Continental Uplands"
      end if
    else if (z_loc > 0.03_c_double) then
      if (t_loc > 24.0_c_double .and. q_loc > 1.1_c_double) then
        biome = "Tropical Rainforest Basin"
      else
        biome = "Coastal Lowlands"
      end if
    else
      if (ice_loc > 0.45_c_double) then
        biome = "Polar Pack Ice"
      else if (t_loc > 24.0_c_double) then
        biome = "Warm Tropical Ocean"
      else
        biome = "Open Marine Basin"
      end if
    end if

    ! Local 8-step (24h, every 3h) numerical forecast integrated in Fortran
    dtdx = 0.5_c_double * (g_t(ip, j) - g_t(im, j))
    dtdy = 0.5_c_double * (g_t(i, jp) - g_t(i, jm))
    dqdx = 0.5_c_double * (g_q(ip, j) - g_q(im, j))
    dqdy = 0.5_c_double * (g_q(i, jp) - g_q(i, jm))
    dhdx = 0.5_c_double * (g_h(ip, j) - g_h(im, j))
    dhdy = 0.5_c_double * (g_h(i, jp) - g_h(i, jm))

    f_t = t_loc
    f_q = q_loc
    f_h = h_loc
    f_w = spd_ms
    eq_t = (32.0_c_double * p_solar - 30.0_c_double * (abs(lat_deg) / 90.0_c_double)**1.35_c_double) &
           - 9.8_c_double * z_loc + 7.5_c_double * (p_co2 - 1.0_c_double)

    fc_t_str = "["; fc_p_str = "["; fc_w_str = "["; fc_r_str = "["
    pt = 2; pp = 2; pw = 2; pr = 2

    do step_k = 1, 8
      ! Advance 3-hour local prognostic step with diurnal solar cycle
      f_t = f_t - 0.18_c_double * (u_loc * dtdx + v_loc * dtdy) &
            + 0.08_c_double * (eq_t - f_t) + 1.8_c_double * sin(real(step_k, c_double) * PI / 4.0_c_double)
      f_q = max(0.02_c_double, min(4.0_c_double, f_q - 0.18_c_double * (u_loc * dqdx + v_loc * dqdy)))
      f_h = max(0.25_c_double, min(3.0_c_double, f_h - 0.15_c_double * (u_loc * dhdx + v_loc * dhdy) &
            + 0.05_c_double * (1.0_c_double - f_h)))
      f_w = max(0.2_c_double, min(85.0_c_double, f_w * 0.94_c_double + abs(1.0_c_double - f_h) * 8.5_c_double))
      f_rain = max(0.0_c_double, (f_q - 0.55_c_double * exp(0.042_c_double * max(-25.0_c_double, min(40.0_c_double, f_t)))) * 9.5_c_double)

      write(tmp, '(F7.2)') f_t
      tmp = adjustl(tmp); tl = len_trim(tmp)
      if (step_k > 1) then; fc_t_str(pt:pt) = ","; pt = pt + 1; end if
      fc_t_str(pt:pt+tl-1) = tmp(1:tl); pt = pt + tl

      write(tmp, '(F8.2)') 1013.25_c_double + (f_h - 1.0_c_double) * 85.0_c_double
      tmp = adjustl(tmp); tl = len_trim(tmp)
      if (step_k > 1) then; fc_p_str(pp:pp) = ","; pp = pp + 1; end if
      fc_p_str(pp:pp+tl-1) = tmp(1:tl); pp = pp + tl

      write(tmp, '(F7.2)') f_w
      tmp = adjustl(tmp); tl = len_trim(tmp)
      if (step_k > 1) then; fc_w_str(pw:pw) = ","; pw = pw + 1; end if
      fc_w_str(pw:pw+tl-1) = tmp(1:tl); pw = pw + tl

      write(tmp, '(F7.2)') f_rain
      tmp = adjustl(tmp); tl = len_trim(tmp)
      if (step_k > 1) then; fc_r_str(pr:pr) = ","; pr = pr + 1; end if
      fc_r_str(pr:pr+tl-1) = tmp(1:tl); pr = pr + tl
    end do

    fc_t_str(pt:pt) = "]"; fc_p_str(pp:pp) = "]"; fc_w_str(pw:pw) = "]"; fc_r_str(pr:pr) = "]"

    write(buf, '(A,I0,A,I0,A,F7.2,A,F7.2,A,F7.2,A,F7.2,A,F8.2,A,F7.2,A,F7.2,A,F6.1,A,' // &
               'A,A,I0,A,F6.1,A,F7.2,A,F7.2,A,F7.3,A,F6.2,A,F6.2,A,F7.3,A,F6.1,A,' // &
               'I0,A,A,A,A,A,A,A,A,A,A,A,A,A)') &
      '{"x":', i - 1, &
      ',"y":', j - 1, &
      ',"lat":', lat_deg, &
      ',"lon":', lon_deg, &
      ',"temp_c":', t_loc, &
      ',"dew_point_c":', dew_pt, &
      ',"pressure_hpa":', p_hpa, &
      ',"wind_ms":', spd_ms, &
      ',"wind_kts":', spd_kts, &
      ',"wind_deg":', dir_deg, &
      ',"wind_compass":"', trim(compass), &
      '","beaufort":', beaufort, &
      ',"rel_humidity":', rel_hum, &
      ',"moisture":', q_loc, &
      ',"rain_mmh":', rain_loc, &
      ',"elevation_km":', z_loc * 4.5_c_double, &
      ',"ice_cover":', ice_loc * 100.0_c_double, &
      ',"aerosol_od":', aero_loc, &
      ',"vorticity":', vort_loc, &
      ',"cape_risk":', cape_idx, &
      ',"aqi":', aqi, &
      ',"risk_label":"', trim(risk_label), &
      '","biome":"', trim(biome), &
      '","forecast_24h":{"temp_c":', fc_t_str(1:pt), &
      ',"pressure_hpa":', fc_p_str(1:pp), &
      ',"wind_ms":', fc_w_str(1:pw), &
      ',"rain_mmh":', fc_r_str(1:pr), '}}'

    call copy_str_to_c(buf, out_json, max_len, actual_len)
  end subroutine sim_probe_json

end module simulation
