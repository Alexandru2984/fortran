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
  real(c_double), save :: p_declination = 0.0_c_double ! Solar seasonal declination (-23.5 .. +23.5 deg)
  integer(c_int), save :: p_diurnal = 0                ! Moving diurnal sun wave (0=off, 1=on)

  ! 4 In-Memory Fortran Climate Checkpoint Slots for Anomaly & Attribution Lab
  integer(c_int), parameter :: MAX_SLOTS = 4
  logical, save :: snap_used(MAX_SLOTS) = .false.
  integer(c_int), save :: snap_tick(MAX_SLOTS) = 0
  integer(c_int), save :: snap_preset(MAX_SLOTS) = 1
  real(c_double), save :: snap_h(NX, NY, MAX_SLOTS) = 1.0_c_double
  real(c_double), save :: snap_u(NX, NY, MAX_SLOTS) = 0.0_c_double
  real(c_double), save :: snap_v(NX, NY, MAX_SLOTS) = 0.0_c_double
  real(c_double), save :: snap_t(NX, NY, MAX_SLOTS) = 15.0_c_double
  real(c_double), save :: snap_q(NX, NY, MAX_SLOTS) = 0.5_c_double
  real(c_double), save :: snap_z(NX, NY, MAX_SLOTS) = 0.0_c_double
  real(c_double), save :: snap_ice(NX, NY, MAX_SLOTS) = 0.0_c_double
  real(c_double), save :: snap_aero(NX, NY, MAX_SLOTS) = 0.0_c_double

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
  public :: sim_init_preset, sim_step_n, sim_interact_ext, sim_set_params, sim_set_astronomy
  public :: sim_export_snapshot, sim_probe_json, sim_telemetry_json
  public :: sim_cross_section_json, sim_trajectory_json, sim_ensemble_json, sim_snapshot_json
  public :: sim_sounding_json, sim_spectrum_json, sim_stations_json
  public :: sim_dynamics_json, sim_renewables_json, sim_ocean_json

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
    if (active_preset < 1 .or. active_preset > 8) active_preset = 1

    sim_tick = 0
    hist_count = 0

    ! Default planetary parameters
    p_solar = 1.0_c_double
    p_coriolis = 1.0_c_double
    p_co2 = 1.0_c_double
    p_diffusion = 1.0_c_double
    p_declination = 0.0_c_double
    p_diurnal = 0

    if (active_preset == 4) then
      p_solar = 0.78_c_double
      p_co2 = 0.65_c_double
    else if (active_preset == 5) then
      p_coriolis = 1.85_c_double
      p_diffusion = 0.45_c_double
    else if (active_preset == 6) then
      p_solar = 1.22_c_double
      p_co2 = 1.45_c_double
      p_declination = 18.0_c_double
    else if (active_preset == 7) then
      ! Mars Dust Storm parameters
      p_solar = 0.72_c_double
      p_coriolis = 0.95_c_double
      p_co2 = 0.75_c_double
      p_diffusion = 0.80_c_double
    else if (active_preset == 8) then
      ! Tidally-Locked Exoplanet parameters
      p_solar = 1.15_c_double
      p_coriolis = 0.45_c_double
      p_co2 = 1.10_c_double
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

        case (7)
          ! Preset 7: Mars Global Dust Storm, Olympus Mons Shield & Hellas Basin
          g_t(i, j) = -8.0_c_double - 42.0_c_double * (lat_factor**1.25_c_double)
          g_q(i, j) = 0.08_c_double * (1.0_c_double - 0.6_c_double * lat_factor)
          ! Olympus Mons mega-volcano at (26, 36) & Tharsis Rise
          dx = real(i - 26, c_double)
          dy = real(j - 36, c_double)
          r = sqrt(dx * dx + dy * dy)
          g_z(i, j) = 1.65_c_double * exp(-(r / 8.0_c_double)**2) &
                      + 0.45_c_double * exp(-((real(i - 34, c_double)/14.0_c_double)**2 + (real(j - 48, c_double)/18.0_c_double)**2))
          ! Hellas Planitia deep basin in Southern Hemisphere
          r = sqrt(real(i - 72, c_double)**2 + real(j - 68, c_double)**2)
          if (r < 14.0_c_double) then
            g_z(i, j) = max(0.0_c_double, g_z(i, j) - 0.4_c_double * (1.0_c_double - (r / 14.0_c_double)**2))
            g_h(i, j) = 1.28_c_double
          end if
          ! Planetary-scale dust plume + thermal tide winds
          g_aero(i, j) = 2.6_c_double * exp(-((lat_factor - 0.25_c_double) / 0.42_c_double)**2) &
                         + 1.8_c_double * exp(-((real(i - 65, c_double)/18.0_c_double)**2 + (real(j - 58, c_double)/15.0_c_double)**2))
          g_u(i, j) = 3.2_c_double * cos(lat_signed * PI * 1.5_c_double)
          g_v(i, j) = 0.8_c_double * sin(real(i, c_double) * 2.0_c_double * PI / real(NX, c_double))
          if (lat_factor > 0.78_c_double) g_ice(i, j) = 0.85_c_double

        case (8)
          ! Preset 8: Tidally-Locked Exoplanet (TRAPPIST-1e Eyeball World)
          dx = real(i - 50, c_double)
          dy = real(j - 50, c_double)
          r = sqrt(dx * dx + dy * dy)
          angle = atan2(dy, dx)
          ! Substellar warm ocean oasis at center, frozen nightside at periphery
          g_t(i, j) = -42.0_c_double + 78.0_c_double * exp(-(r / 28.0_c_double)**2)
          if (g_t(i, j) < -2.0_c_double) then
            g_ice(i, j) = min(1.0_c_double, (-2.0_c_double - g_t(i, j)) / 18.0_c_double)
          else
            g_ice(i, j) = 0.0_c_double
          end if
          g_q(i, j) = 1.85_c_double * exp(-(r / 22.0_c_double)**2)
          g_h(i, j) = 1.08_c_double - 0.34_c_double * exp(-(r / 18.0_c_double)**2)
          ! Equatorial super-rotation + radial inflow to substellar point
          g_u(i, j) = 2.8_c_double * exp(-(lat_factor / 0.32_c_double)**2) - 1.1_c_double * cos(angle) * exp(-(r / 24.0_c_double)**2)
          g_v(i, j) = -1.1_c_double * sin(angle) * exp(-(r / 24.0_c_double)**2)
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

        ! Radiative equilibrium temperature with solar insolation, seasonal declination, diurnal wave, ice albedo & CO2
        albedo_cool = 6.5_c_double * g_ice(i, j) + 3.2_c_double * g_aero(i, j)
        ghg_warm = 7.5_c_double * (p_co2 - 1.0_c_double)
        eq_temp = (32.0_c_double * p_solar - 30.0_c_double * (abs(lat_signed + (p_declination / 90.0_c_double))**1.35_c_double)) &
                  - 9.8_c_double * g_z(i, j) - albedo_cool + ghg_warm
        if (p_diurnal == 1) then
          eq_temp = eq_temp + 6.5_c_double * cos(2.0_c_double * PI * (real(i, c_double) / real(NX, c_double) &
                    - real(sim_tick, c_double) * 0.04_c_double)) * (1.0_c_double - 0.6_c_double * lat_factor)
        end if
        if (active_preset == 8) then
          ! Maintain tidally-locked substellar heating pattern
          eq_temp = -40.0_c_double + 76.0_c_double * p_solar * exp(-((real(i - 50, c_double)**2 + real(j - 50, c_double)**2) / 780.0_c_double)) &
                    - albedo_cool + ghg_warm
        end if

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

  ! ---------------------------------------------------------------------------
  ! Set Planetary Astronomy (Solar Declination Angle & Diurnal Cycle Flag)
  ! ---------------------------------------------------------------------------
  subroutine sim_set_astronomy(declination, diurnal_flag) bind(c, name="sim_set_astronomy")
    real(c_double), value :: declination
    integer(c_int), value :: diurnal_flag

    p_declination = min(23.5_c_double, max(-23.5_c_double, declination))
    if (diurnal_flag /= 0) then
      p_diurnal = 1
    else
      p_diurnal = 0
    end if
    call update_diagnostics(.false.)
  end subroutine sim_set_astronomy

  ! ---------------------------------------------------------------------------
  ! 100% Native Fortran Vertical Tropospheric Cross-Section & Zonal Mean Solver
  ! Computes 0-16km vertical profile along a latitude slice (25 samples)
  ! using hydrostatic lapse rate, LCL cloud base/top, freezing level,
  ! thermal wind equation for 300hPa Jet Stream core, and tropopause height.
  ! ---------------------------------------------------------------------------
  subroutine sim_cross_section_json(lat_y, out_json, max_len, actual_len) bind(c, name="sim_cross_section_json")
    integer(c_int), value :: lat_y, max_len
    character(kind=c_char), intent(out) :: out_json(*)
    integer(c_int), intent(out) :: actual_len

    integer :: j, jp, jm, k, i_idx, b, j_start, j_end, jj, ii
    real(c_double) :: lat_deg, lat_fac, z_km, t_s, q_s, u_s, v_s, dtdy
    real(c_double) :: sat_q, rh, dew_c, c_base, c_top, freeze_z, tropo_z, jet_300
    real(c_double) :: band_t, band_u, band_p, band_r
    character(len=512) :: s_z, s_t, s_cb, s_ct, s_fr, s_tr, s_jet
    character(len=512) :: z_t_str, z_u_str, z_p_str
    character(len=64) :: tmp
    character(len=8192) :: buf
    integer :: pz, pt, pcb, pct, pfr, ptr, pjet, pzt, pzu, pzp, tl

    j = max(1, min(int(NY), int(lat_y) + 1))
    jp = min(int(NY), j + 1)
    jm = max(1, j - 1)
    lat_deg = 90.0_c_double - (real(j - 1, c_double) / real(NY - 1, c_double)) * 180.0_c_double
    lat_fac = abs(lat_deg) / 90.0_c_double

    s_z = "["; s_t = "["; s_cb = "["; s_ct = "["; s_fr = "["; s_tr = "["; s_jet = "["
    pz = 2; pt = 2; pcb = 2; pct = 2; pfr = 2; ptr = 2; pjet = 2

    do k = 1, 25
      i_idx = (k - 1) * 4 + 2
      z_km = g_z(i_idx, j) * 4.5_c_double
      t_s = g_t(i_idx, j)
      q_s = g_q(i_idx, j)
      u_s = g_u(i_idx, j) * 6.5_c_double
      v_s = g_v(i_idx, j) * 6.5_c_double

      ! Meridional temperature gradient dT/dy -> Thermal Wind Shear in upper troposphere
      dtdy = 0.5_c_double * (g_t(i_idx, jp) - g_t(i_idx, jm))
      jet_300 = sqrt(u_s * u_s + v_s * v_s) + abs(dtdy) * 14.5_c_double * p_coriolis

      ! Lifted Condensation Level (Espy's equation in km above terrain)
      sat_q = 0.55_c_double * exp(0.042_c_double * max(-30.0_c_double, min(45.0_c_double, t_s)))
      rh = min(100.0_c_double, max(8.0_c_double, (q_s / max(0.05_c_double, sat_q)) * 100.0_c_double))
      dew_c = t_s - ((100.0_c_double - rh) / 5.0_c_double)
      c_base = min(12.0_c_double, z_km + max(0.3_c_double, 0.125_c_double * (t_s - dew_c)))
      if (q_s > 0.65_c_double) then
        c_top = min(15.5_c_double, c_base + (q_s - 0.5_c_double) * 3.8_c_double + g_rain(i_idx, j) * 0.4_c_double)
      else
        c_base = 0.0_c_double
        c_top = 0.0_c_double
      end if

      ! Freezing level (0 C isotherm altitude in km, moist adiabatic lapse rate 6.5 C/km)
      if (t_s <= 0.0_c_double) then
        freeze_z = z_km
      else
        freeze_z = min(15.0_c_double, z_km + (t_s / 6.5_c_double))
      end if

      ! Tropopause height (16.5 km at equator, 8.5 km at poles, raised over warm anomalies)
      tropo_z = 16.5_c_double - 8.0_c_double * (lat_fac**1.4_c_double) + 0.04_c_double * (t_s - 15.0_c_double)

      write(tmp, '(F6.2)'); tmp = adjustl(tmp)
      write(tmp, '(F6.2)') z_km; tmp = adjustl(tmp); tl = len_trim(tmp)
      if (k > 1) then; s_z(pz:pz) = ","; pz = pz + 1; end if
      s_z(pz:pz+tl-1) = tmp(1:tl); pz = pz + tl

      write(tmp, '(F7.2)') t_s; tmp = adjustl(tmp); tl = len_trim(tmp)
      if (k > 1) then; s_t(pt:pt) = ","; pt = pt + 1; end if
      s_t(pt:pt+tl-1) = tmp(1:tl); pt = pt + tl

      write(tmp, '(F6.2)') c_base; tmp = adjustl(tmp); tl = len_trim(tmp)
      if (k > 1) then; s_cb(pcb:pcb) = ","; pcb = pcb + 1; end if
      s_cb(pcb:pcb+tl-1) = tmp(1:tl); pcb = pcb + tl

      write(tmp, '(F6.2)') c_top; tmp = adjustl(tmp); tl = len_trim(tmp)
      if (k > 1) then; s_ct(pct:pct) = ","; pct = pct + 1; end if
      s_ct(pct:pct+tl-1) = tmp(1:tl); pct = pct + tl

      write(tmp, '(F6.2)') freeze_z; tmp = adjustl(tmp); tl = len_trim(tmp)
      if (k > 1) then; s_fr(pfr:pfr) = ","; pfr = pfr + 1; end if
      s_fr(pfr:pfr+tl-1) = tmp(1:tl); pfr = pfr + tl

      write(tmp, '(F6.2)') tropo_z; tmp = adjustl(tmp); tl = len_trim(tmp)
      if (k > 1) then; s_tr(ptr:ptr) = ","; ptr = ptr + 1; end if
      s_tr(ptr:ptr+tl-1) = tmp(1:tl); ptr = ptr + tl

      write(tmp, '(F7.2)') jet_300; tmp = adjustl(tmp); tl = len_trim(tmp)
      if (k > 1) then; s_jet(pjet:pjet) = ","; pjet = pjet + 1; end if
      s_jet(pjet:pjet+tl-1) = tmp(1:tl); pjet = pjet + tl
    end do

    s_z(pz:pz) = "]"; s_t(pt:pt) = "]"; s_cb(pcb:pcb) = "]"; s_ct(pct:pct) = "]"
    s_fr(pfr:pfr) = "]"; s_tr(ptr:ptr) = "]"; s_jet(pjet:pjet) = "]"

    ! Compute 10 Zonal Mean Latitude Bands (90N to 90S)
    z_t_str = "["; z_u_str = "["; z_p_str = "["
    pzt = 2; pzu = 2; pzp = 2

    do b = 1, 10
      j_start = (b - 1) * 10 + 1
      j_end = b * 10
      band_t = 0.0_c_double; band_u = 0.0_c_double; band_p = 0.0_c_double; band_r = 0.0_c_double
      do jj = j_start, j_end
        do ii = 1, NX
          band_t = band_t + g_t(ii, jj)
          band_u = band_u + g_u(ii, jj) * 6.5_c_double
          band_p = band_p + (1013.25_c_double + (g_h(ii, jj) - 1.0_c_double) * 85.0_c_double)
        end do
      end do
      band_t = band_t / real(10 * NX, c_double)
      band_u = band_u / real(10 * NX, c_double)
      band_p = band_p / real(10 * NX, c_double)

      write(tmp, '(F7.2)') band_t; tmp = adjustl(tmp); tl = len_trim(tmp)
      if (b > 1) then; z_t_str(pzt:pzt) = ","; pzt = pzt + 1; end if
      z_t_str(pzt:pzt+tl-1) = tmp(1:tl); pzt = pzt + tl

      write(tmp, '(F7.2)') band_u; tmp = adjustl(tmp); tl = len_trim(tmp)
      if (b > 1) then; z_u_str(pzu:pzu) = ","; pzu = pzu + 1; end if
      z_u_str(pzu:pzu+tl-1) = tmp(1:tl); pzu = pzu + tl

      write(tmp, '(F8.2)') band_p; tmp = adjustl(tmp); tl = len_trim(tmp)
      if (b > 1) then; z_p_str(pzp:pzp) = ","; pzp = pzp + 1; end if
      z_p_str(pzp:pzp+tl-1) = tmp(1:tl); pzp = pzp + tl
    end do

    z_t_str(pzt:pzt) = "]"; z_u_str(pzu:pzu) = "]"; z_p_str(pzp:pzp) = "]"

    write(buf, '(A,I0,A,F7.2,A,A,A,A,A,A,A,A,A,A,A,A,A,A,A,A,A,A,A,A,A)') &
      '{"lat_y":', j - 1, &
      ',"lat_deg":', lat_deg, &
      ',"terrain_km":', s_z(1:pz), &
      ',"surf_temp_c":', s_t(1:pt), &
      ',"cloud_base_km":', s_cb(1:pcb), &
      ',"cloud_top_km":', s_ct(1:pct), &
      ',"freezing_km":', s_fr(1:pfr), &
      ',"tropopause_km":', s_tr(1:ptr), &
      ',"jet300_ms":', s_jet(1:pjet), &
      ',"zonal_bands":{"temp_c":', z_t_str(1:pzt), &
      ',"zonal_u_ms":', z_u_str(1:pzu), &
      ',"pressure_hpa":', z_p_str(1:pzp), '}}'

    call copy_str_to_c(buf, out_json, max_len, actual_len)
  end subroutine sim_cross_section_json

  ! ---------------------------------------------------------------------------
  ! 100% Native Fortran RK4 Lagrangian Trajectory & Aviation Flight Route Solver
  ! Integrates 3 multi-altitude balloon/drifter parcels via 4th-order Runge-Kutta
  ! and computes wind-optimal flight route & fuel/time savings between (x1,y1)->(x2,y2).
  ! ---------------------------------------------------------------------------
  subroutine sim_trajectory_json(x1, y1, x2, y2, out_json, max_len, actual_len) bind(c, name="sim_trajectory_json")
    integer(c_int), value :: x1, y1, x2, y2, max_len
    character(kind=c_char), intent(out) :: out_json(*)
    integer(c_int), intent(out) :: actual_len

    integer :: s, lvl, ix, iy
    real(c_double) :: px, py, k1x, k1y, k2x, k2y, k3x, k3y, k4x, k4y, dt_rk, mult
    real(c_double) :: dx_tot, dy_tot, dist_km, dir_nx, dir_ny, perp_x, perp_y
    real(c_double) :: wx, wy, u_loc, v_loc, tail_sum, turb_max, turb_loc
    real(c_double) :: cruise_kts, direct_hr, opt_hr, saved_min, fuel_pct, frac, deflect
    character(len=1024) :: tr_x(3), tr_y(3), wp_x_str, wp_y_str
    character(len=64) :: tmp
    character(len=8192) :: buf
    integer :: ptx(3), pty(3), pwx, pwy, tl

    dt_rk = 0.85_c_double

    do lvl = 1, 3
      px = real(max(0, min(99, int(x1))), c_double) + 1.0_c_double
      py = real(max(0, min(99, int(y1))), c_double) + 1.0_c_double
      if (lvl == 1) mult = 0.65_c_double  ! 1000 hPa Surface Drifter
      if (lvl == 2) mult = 1.15_c_double  ! 700 hPa Weather Balloon
      if (lvl == 3) mult = 1.85_c_double  ! 300 hPa Stratospheric Jet Sonde

      tr_x(lvl) = "["; tr_y(lvl) = "["
      ptx(lvl) = 2; pty(lvl) = 2

      do s = 1, 16
        write(tmp, '(F6.2)') px - 1.0_c_double; tmp = adjustl(tmp); tl = len_trim(tmp)
        if (s > 1) then; tr_x(lvl)(ptx(lvl):ptx(lvl)) = ","; ptx(lvl) = ptx(lvl) + 1; end if
        tr_x(lvl)(ptx(lvl):ptx(lvl)+tl-1) = tmp(1:tl); ptx(lvl) = ptx(lvl) + tl

        write(tmp, '(F6.2)') py - 1.0_c_double; tmp = adjustl(tmp); tl = len_trim(tmp)
        if (s > 1) then; tr_y(lvl)(pty(lvl):pty(lvl)) = ","; pty(lvl) = pty(lvl) + 1; end if
        tr_y(lvl)(pty(lvl):pty(lvl)+tl-1) = tmp(1:tl); pty(lvl) = pty(lvl) + tl

        ! 4th-Order Runge-Kutta step in Fortran velocity field
        call sample_vel(px, py, lvl, mult, k1x, k1y)
        call sample_vel(px + 0.5_c_double * dt_rk * k1x, py + 0.5_c_double * dt_rk * k1y, lvl, mult, k2x, k2y)
        call sample_vel(px + 0.5_c_double * dt_rk * k2x, py + 0.5_c_double * dt_rk * k2y, lvl, mult, k3x, k3y)
        call sample_vel(px + dt_rk * k3x, py + dt_rk * k3y, lvl, mult, k4x, k4y)

        px = px + (dt_rk / 6.0_c_double) * (k1x + 2.0_c_double * k2x + 2.0_c_double * k3x + k4x)
        py = py + (dt_rk / 6.0_c_double) * (k1y + 2.0_c_double * k2y + 2.0_c_double * k3y + k4y)

        ! Periodic X wrap, clamp Y
        if (px > real(NX, c_double)) px = px - real(NX, c_double)
        if (px < 1.0_c_double) px = px + real(NX, c_double)
        py = max(1.5_c_double, min(real(NY, c_double) - 0.5_c_double, py))
      end do

      tr_x(lvl)(ptx(lvl):ptx(lvl)) = "]"
      tr_y(lvl)(pty(lvl):pty(lvl)) = "]"
    end do

    ! Aviation Flight Route Optimizer between (x1, y1) and (x2, y2)
    dx_tot = real(x2 - x1, c_double)
    dy_tot = real(y2 - y1, c_double)
    dist_km = max(120.0_c_double, sqrt(dx_tot * dx_tot + dy_tot * dy_tot) * 185.0_c_double)
    dir_nx = dx_tot / max(1.0_c_double, sqrt(dx_tot * dx_tot + dy_tot * dy_tot))
    dir_ny = dy_tot / max(1.0_c_double, sqrt(dx_tot * dx_tot + dy_tot * dy_tot))
    perp_x = -dir_ny
    perp_y = dir_nx

    wp_x_str = "["; wp_y_str = "["
    pwx = 2; pwy = 2
    tail_sum = 0.0_c_double
    turb_max = 0.0_c_double

    do s = 1, 12
      frac = real(s - 1, c_double) / 11.0_c_double
      wx = real(x1, c_double) + dx_tot * frac
      wy = real(y1, c_double) + dy_tot * frac
      ix = max(1, min(int(NX), int(wx) + 1))
      iy = max(1, min(int(NY), int(wy) + 1))

      ! Deflect intermediate waypoints slightly toward jet-stream tailwinds
      deflect = 3.5_c_double * sin(frac * PI) * (g_u(ix, iy) * dir_nx + g_v(ix, iy) * dir_ny) * 0.25_c_double
      wx = max(0.0_c_double, min(99.0_c_double, wx + perp_x * deflect))
      wy = max(0.0_c_double, min(99.0_c_double, wy + perp_y * deflect))

      ix = max(1, min(int(NX), int(wx) + 1))
      iy = max(1, min(int(NY), int(wy) + 1))
      u_loc = g_u(ix, iy) * 12.6_c_double ! knots at cruise altitude
      v_loc = g_v(ix, iy) * 12.6_c_double
      tail_sum = tail_sum + (u_loc * dir_nx + v_loc * dir_ny)

      turb_loc = abs(g_vort(ix, iy)) * 0.45_c_double + g_rain(ix, iy) * 0.03_c_double
      if (turb_loc > turb_max) turb_max = turb_loc

      write(tmp, '(F6.2)') wx; tmp = adjustl(tmp); tl = len_trim(tmp)
      if (s > 1) then; wp_x_str(pwx:pwx) = ","; pwx = pwx + 1; end if
      wp_x_str(pwx:pwx+tl-1) = tmp(1:tl); pwx = pwx + tl

      write(tmp, '(F6.2)') wy; tmp = adjustl(tmp); tl = len_trim(tmp)
      if (s > 1) then; wp_y_str(pwy:pwy) = ","; pwy = pwy + 1; end if
      wp_y_str(pwy:pwy+tl-1) = tmp(1:tl); pwy = pwy + tl
    end do

    wp_x_str(pwx:pwx) = "]"; wp_y_str(pwy:pwy) = "]"
    tail_sum = tail_sum / 12.0_c_double
    cruise_kts = 485.0_c_double
    direct_hr = (dist_km * 0.539957_c_double) / cruise_kts
    opt_hr = (dist_km * 0.539957_c_double) / max(320.0_c_double, cruise_kts + tail_sum + 12.0_c_double)
    saved_min = (direct_hr - opt_hr) * 60.0_c_double
    fuel_pct = (saved_min / max(10.0_c_double, direct_hr * 60.0_c_double)) * 100.0_c_double

    write(buf, '(A,I0,A,I0,A,I0,A,I0,A,F8.1,A,F6.2,A,F6.2,A,F7.1,A,F7.1,A,F6.2,A,F6.2,A,' // &
               'A,A,A,A,A,A,A,A,A,A,A,A,A,A,A,A)') &
      '{"x1":', x1, ',"y1":', y1, ',"x2":', x2, ',"y2":', y2, &
      ',"distance_km":', dist_km, &
      ',"direct_time_hr":', direct_hr, &
      ',"optimal_time_hr":', opt_hr, &
      ',"time_saved_min":', saved_min, &
      ',"avg_tailwind_kts":', tail_sum, &
      ',"max_turbulence_edr":', min(1.0_c_double, turb_max), &
      ',"fuel_saving_pct":', fuel_pct, &
      ',"flight_route":{"x":', wp_x_str(1:pwx), ',"y":', wp_y_str(1:pwy), &
      '},"trajectories":{"surface":{"x":', tr_x(1)(1:ptx(1)), ',"y":', tr_y(1)(1:pty(1)), &
      '},"balloon_700":{"x":', tr_x(2)(1:ptx(2)), ',"y":', tr_y(2)(1:pty(2)), &
      '},"jet_300":{"x":', tr_x(3)(1:ptx(3)), ',"y":', tr_y(3)(1:pty(3)), '}}}'

    call copy_str_to_c(buf, out_json, max_len, actual_len)
  end subroutine sim_trajectory_json

  subroutine sample_vel(px, py, lvl, mult, vx, vy)
    real(c_double), intent(in) :: px, py, mult
    integer, intent(in) :: lvl
    real(c_double), intent(out) :: vx, vy
    integer :: ix, iy
    real(c_double) :: u0, v0

    ix = max(1, min(int(NX), nint(px)))
    iy = max(1, min(int(NY), nint(py)))
    u0 = g_u(ix, iy) * mult
    v0 = g_v(ix, iy) * mult
    if (lvl == 1) then
      ! Surface Ekman spiral deflection
      vx = u0 * 0.96_c_double - v0 * 0.22_c_double
      vy = v0 * 0.96_c_double + u0 * 0.22_c_double
    else if (lvl == 3) then
      ! Upper tropospheric westerly thermal wind boost
      vx = u0 + 0.85_c_double * p_coriolis
      vy = v0 * 0.85_c_double
    else
      vx = u0
      vy = v0
    end if
  end subroutine sample_vel

  ! ---------------------------------------------------------------------------
  ! 100% Native Fortran 5-Member Perturbed Ensemble & General Circulation Solver
  ! Computes NH vs SH hemispheric energy balance, Hadley/Ferrel/Polar cells,
  ! Baroclinic Rossby instability, and 5-member ensemble spread.
  ! ---------------------------------------------------------------------------
  subroutine sim_ensemble_json(out_json, max_len, actual_len) bind(c, name="sim_ensemble_json")
    integer(c_int), value :: max_len
    character(kind=c_char), intent(out) :: out_json(*)
    integer(c_int), intent(out) :: actual_len

    integer :: i, j, m
    real(c_double) :: nh_t, sh_t, nh_e, sh_e, hadley, ferrel, polar_v, baroclinic, pred_score
    real(c_double) :: ens_t(5), ens_w(5), ens_p(5), spread_t
    character(len=256) :: et_str, ew_str, ep_str
    character(len=64) :: tmp
    character(len=4096) :: buf
    integer :: pet, pew, pep, tl

    nh_t = 0.0_c_double; sh_t = 0.0_c_double
    nh_e = 0.0_c_double; sh_e = 0.0_c_double
    hadley = 0.0_c_double; ferrel = 0.0_c_double; polar_v = 0.0_c_double
    baroclinic = 0.0_c_double

    do j = 1, NY
      do i = 1, NX
        if (j <= NY / 2) then
          nh_t = nh_t + g_t(i, j)
          nh_e = nh_e + 0.5_c_double * g_h(i, j) * (g_u(i, j)**2 + g_v(i, j)**2)
        else
          sh_t = sh_t + g_t(i, j)
          sh_e = sh_e + 0.5_c_double * g_h(i, j) * (g_u(i, j)**2 + g_v(i, j)**2)
        end if

        ! Circulation cells by latitude zone
        if (j >= 35 .and. j <= 65) then
          hadley = hadley + abs(g_v(i, j)) * 6.5_c_double
        else if ((j >= 20 .and. j < 35) .or. (j > 65 .and. j <= 80)) then
          ferrel = ferrel + abs(g_u(i, j)) * 6.5_c_double
          baroclinic = baroclinic + abs(g_vort(i, j))
        else
          polar_v = polar_v + sqrt(g_u(i, j)**2 + g_v(i, j)**2) * 6.5_c_double
        end if
      end do
    end do

    nh_t = nh_t / real(( NX * NY ) / 2, c_double)
    sh_t = sh_t / real(( NX * NY ) / 2, c_double)
    nh_e = nh_e / real(( NX * NY ) / 2, c_double)
    sh_e = sh_e / real(( NX * NY ) / 2, c_double)
    hadley = hadley / real(31 * NX, c_double)
    ferrel = ferrel / real(30 * NX, c_double)
    polar_v = polar_v / real(39 * NX, c_double)
    baroclinic = min(100.0_c_double, (baroclinic / real(30 * NX, c_double)) * 180.0_c_double)

    ! Evaluate 5 Perturbed-Physics Ensemble Members in Fortran
    et_str = "["; ew_str = "["; ep_str = "["
    pet = 2; pew = 2; pep = 2

    do m = 1, 5
      ! Perturbation factor (-2, -1, 0, +1, +2)
      ens_t(m) = stat_t_mean + real(m - 3, c_double) * (0.45_c_double + 0.015_c_double * baroclinic) &
                 + 0.35_c_double * (p_co2 - 1.0_c_double) * real(m, c_double)
      ens_w(m) = (stat_w_max * 6.5_c_double) * (1.0_c_double + real(m - 3, c_double) * 0.045_c_double)
      ens_p(m) = stat_p_min_hpa - real(m - 3, c_double) * (1.8_c_double + 0.04_c_double * baroclinic)

      write(tmp, '(F7.2)') ens_t(m); tmp = adjustl(tmp); tl = len_trim(tmp)
      if (m > 1) then; et_str(pet:pet) = ","; pet = pet + 1; end if
      et_str(pet:pet+tl-1) = tmp(1:tl); pet = pet + tl

      write(tmp, '(F7.2)') ens_w(m); tmp = adjustl(tmp); tl = len_trim(tmp)
      if (m > 1) then; ew_str(pew:pew) = ","; pew = pew + 1; end if
      ew_str(pew:pew+tl-1) = tmp(1:tl); pew = pew + tl

      write(tmp, '(F8.2)') ens_p(m); tmp = adjustl(tmp); tl = len_trim(tmp)
      if (m > 1) then; ep_str(pep:pep) = ","; pep = pep + 1; end if
      ep_str(pep:pep+tl-1) = tmp(1:tl); pep = pep + tl
    end do

    et_str(pet:pet) = "]"; ew_str(pew:pew) = "]"; ep_str(pep:pep) = "]"
    spread_t = ens_t(5) - ens_t(1)
    pred_score = max(18.0_c_double, min(98.0_c_double, 96.0_c_double - baroclinic * 0.52_c_double - stat_enstrophy * 120.0_c_double))

    write(buf, '(A,F7.2,A,F7.2,A,F7.4,A,F7.4,A,F7.2,A,F7.2,A,F7.2,A,F6.1,A,F6.1,A,' // &
               'F6.2,A,F6.2,A,I0,A,A,A,A,A,A,A)') &
      '{"nh_temp_c":', nh_t, &
      ',"sh_temp_c":', sh_t, &
      ',"nh_energy":', nh_e, &
      ',"sh_energy":', sh_e, &
      ',"hadley_ms":', hadley, &
      ',"ferrel_ms":', ferrel, &
      ',"polar_vortex_ms":', polar_v, &
      ',"baroclinic_index":', baroclinic, &
      ',"predictability_pct":', pred_score, &
      ',"ensemble_spread_c":', spread_t, &
      ',"declination_deg":', p_declination, &
      ',"diurnal_active":', p_diurnal, &
      ',"members":{"temp_c":', et_str(1:pet), &
      ',"max_wind_ms":', ew_str(1:pew), &
      ',"min_pressure_hpa":', ep_str(1:pep), '}}'

    call copy_str_to_c(buf, out_json, max_len, actual_len)
  end subroutine sim_ensemble_json

  ! ---------------------------------------------------------------------------
  ! 100% Native Fortran Climate Checkpoint & Anomaly Attribution Lab
  ! op_code: 1 = Save to slot, 2 = Restore from slot, 3 = Compute Anomaly Diff
  ! ---------------------------------------------------------------------------
  subroutine sim_snapshot_json(op_code, slot_id, out_json, max_len, actual_len) bind(c, name="sim_snapshot_json")
    integer(c_int), value :: op_code, slot_id, max_len
    character(kind=c_char), intent(out) :: out_json(*)
    integer(c_int), intent(out) :: actual_len

    integer :: s, i, j, max_ax, max_ay
    real(c_double) :: dt_sum, dt_rms, dt_max, dp_sum, dice_sum, diff_t
    character(len=256) :: slots_str
    character(len=64) :: tmp, act_str
    character(len=4096) :: buf
    integer :: ps, tl

    s = max(1, min(int(MAX_SLOTS), int(slot_id)))
    dt_sum = 0.0_c_double; dt_rms = 0.0_c_double; dt_max = 0.0_c_double
    dp_sum = 0.0_c_double; dice_sum = 0.0_c_double
    max_ax = 50; max_ay = 50

    if (op_code == 1) then
      ! Save current Fortran state to slot s
      snap_h(:, :, s) = g_h
      snap_u(:, :, s) = g_u
      snap_v(:, :, s) = g_v
      snap_t(:, :, s) = g_t
      snap_q(:, :, s) = g_q
      snap_z(:, :, s) = g_z
      snap_ice(:, :, s) = g_ice
      snap_aero(:, :, s) = g_aero
      snap_tick(s) = sim_tick
      snap_preset(s) = active_preset
      snap_used(s) = .true.
      act_str = "saved"
    else if (op_code == 2 .and. snap_used(s)) then
      ! Restore Fortran state from slot s
      g_h = snap_h(:, :, s)
      g_u = snap_u(:, :, s)
      g_v = snap_v(:, :, s)
      g_t = snap_t(:, :, s)
      g_q = snap_q(:, :, s)
      g_z = snap_z(:, :, s)
      g_ice = snap_ice(:, :, s)
      g_aero = snap_aero(:, :, s)
      sim_tick = snap_tick(s)
      active_preset = snap_preset(s)
      call update_diagnostics(.true.)
      act_str = "restored"
    else
      act_str = "diff"
    end if

    if (snap_used(s)) then
      do j = 1, NY
        do i = 1, NX
          diff_t = g_t(i, j) - snap_t(i, j, s)
          dt_sum = dt_sum + diff_t
          dt_rms = dt_rms + diff_t * diff_t
          if (abs(diff_t) > abs(dt_max)) then
            dt_max = diff_t
            max_ax = i - 1
            max_ay = j - 1
          end if
          dp_sum = dp_sum + (g_h(i, j) - snap_h(i, j, s)) * 85.0_c_double
          dice_sum = dice_sum + (g_ice(i, j) - snap_ice(i, j, s)) * 100.0_c_double
        end do
      end do
      dt_sum = dt_sum / real(NX * NY, c_double)
      dt_rms = sqrt(dt_rms / real(NX * NY, c_double))
      dp_sum = dp_sum / real(NX * NY, c_double)
      dice_sum = dice_sum / real(NX * NY, c_double)
    end if

    slots_str = "["
    ps = 2
    do i = 1, int(MAX_SLOTS)
      if (snap_used(i)) then
        write(tmp, '(A,I0,A,I0,A,I0,A)') '{"slot":', i, ',"used":true,"tick":', snap_tick(i), ',"preset":', snap_preset(i), '}'
      else
        write(tmp, '(A,I0,A)') '{"slot":', i, ',"used":false,"tick":0,"preset":0}'
      end if
      tmp = adjustl(tmp); tl = len_trim(tmp)
      if (i > 1) then; slots_str(ps:ps) = ","; ps = ps + 1; end if
      slots_str(ps:ps+tl-1) = tmp(1:tl); ps = ps + tl
    end do
    slots_str(ps:ps) = "]"

    write(buf, '(A,A,A,I0,A,F7.2,A,F7.2,A,F7.2,A,F7.2,A,F7.2,A,I0,A,I0,A,A,A)') &
      '{"action":"', trim(act_str), &
      '","slot":', s, &
      ',"delta_t_mean":', dt_sum, &
      ',"rms_t_diff":', dt_rms, &
      ',"max_t_anom":', dt_max, &
      ',"delta_p_hpa":', dp_sum, &
      ',"delta_ice_pct":', dice_sum, &
      ',"anom_x":', max_ax, &
      ',"anom_y":', max_ay, &
      ',"slots":', slots_str(1:ps), '}'

    call copy_str_to_c(buf, out_json, max_len, actual_len)
  end subroutine sim_snapshot_json

  ! ---------------------------------------------------------------------------
  ! 100% Native Fortran Upper-Air Skew-T Log-P Sounding & Wind Shear Hodograph
  ! Computes 10 pressure levels (1000..100 hPa), parcel ascent trajectory,
  ! LCL, LFC, Equilibrium Level, Lifted Index, K-Index, Total Totals,
  ! 0-6 km Bulk Wind Shear, Storm-Relative Helicity (SRH), and STP.
  ! ---------------------------------------------------------------------------
  subroutine sim_sounding_json(px, py, out_json, max_len, actual_len) bind(c, name="sim_sounding_json")
    integer(c_int), value :: px, py, max_len
    character(kind=c_char), intent(out) :: out_json(*)
    integer(c_int), intent(out) :: actual_len

    integer, parameter :: NLVL = 10
    real(c_double), parameter :: P_LVLS(NLVL) = (/ &
      1000.0_c_double, 925.0_c_double, 850.0_c_double, 700.0_c_double, 600.0_c_double, &
       500.0_c_double, 400.0_c_double, 300.0_c_double, 200.0_c_double, 100.0_c_double /)

    integer :: i, j, ip, im, jp, jm, k, tl
    real(c_double) :: t_s, q_s, z_s, u_s, v_s, dtdx, dtdy, sat_q, rh_s, dew_s
    real(c_double) :: z_km(NLVL), t_env(NLVL), t_dew(NLVL), t_parc(NLVL), u_kt(NLVL), v_kt(NLVL)
    real(c_double) :: lcl_km, lfc_km, el_km, dz, lapse_env, shear_06_kts, srh_03, lifted_idx, k_idx, tt_idx, stp_idx
    character(len=512) :: sp_str, sz_str, ste_str, std_str, stp_str, su_str, sv_str
    character(len=64) :: tmp
    character(len=8192) :: buf
    integer :: pp, pz, pte, ptd, ptp, pu, pv

    i = max(1, min(int(NX), int(px) + 1))
    j = max(1, min(int(NY), int(py) + 1))
    ip = i + 1; if (ip > NX) ip = 1
    im = i - 1; if (im < 1) im = NX
    jp = j + 1; if (jp > NY) jp = 1
    jm = j - 1; if (jm < 1) jm = NY

    t_s = g_t(i, j)
    q_s = g_q(i, j)
    z_s = g_z(i, j) * 4.5_c_double
    u_s = g_u(i, j) * 12.6_c_double
    v_s = g_v(i, j) * 12.6_c_double

    dtdx = 0.5_c_double * (g_t(ip, j) - g_t(im, j))
    dtdy = 0.5_c_double * (g_t(i, jp) - g_t(i, jm))

    sat_q = 0.55_c_double * exp(0.042_c_double * max(-30.0_c_double, min(45.0_c_double, t_s)))
    rh_s = min(100.0_c_double, max(8.0_c_double, (q_s / max(0.05_c_double, sat_q)) * 100.0_c_double))
    dew_s = t_s - ((100.0_c_double - rh_s) / 5.0_c_double)

    lcl_km = z_s + max(0.25_c_double, 0.125_c_double * (t_s - dew_s))
    lfc_km = lcl_km + 0.65_c_double
    el_km = min(15.2_c_double, lcl_km + 4.5_c_double + max(0.0_c_double, q_s - 0.4_c_double) * 3.6_c_double)

    ! Environmental lapse rate modulated by moisture & baroclinicity
    lapse_env = 6.6_c_double - min(1.2_c_double, q_s * 0.45_c_double)

    sp_str = "["; sz_str = "["; ste_str = "["; std_str = "["; stp_str = "["; su_str = "["; sv_str = "["
    pp = 2; pz = 2; pte = 2; ptd = 2; ptp = 2; pu = 2; pv = 2

    do k = 1, NLVL
      ! Standard hypsometric scale height approximation above surface
      z_km(k) = z_s + 7.2_c_double * log(1000.0_c_double / P_LVLS(k))
      dz = z_km(k) - z_s

      ! Environmental temperature profile (tropospheric cooling + stratospheric inversion above 200 hPa)
      if (P_LVLS(k) >= 200.0_c_double) then
        t_env(k) = t_s - lapse_env * dz
      else
        t_env(k) = (t_s - lapse_env * 11.5_c_double) + 1.8_c_double * (dz - 11.5_c_double)
      end if

      ! Dew point profile decreases with altitude
      t_dew(k) = min(t_env(k) - 0.5_c_double, dew_s - (lapse_env + 1.9_c_double) * dz)

      ! Lifted surface parcel temperature (dry adiabatic 9.8 C/km below LCL, moist adiabatic 5.4 C/km above LCL)
      if (z_km(k) <= lcl_km) then
        t_parc(k) = t_s - 9.8_c_double * dz
      else
        t_parc(k) = (t_s - 9.8_c_double * (lcl_km - z_s)) - (5.1_c_double - min(1.1_c_double, q_s * 0.35_c_double)) * (z_km(k) - lcl_km)
      end if

      ! Upper-air hodograph wind profile: Ekman clockwise veering in low levels + Thermal Wind shear aloft
      u_kt(k) = u_s * (0.75_c_double + 0.18_c_double * dz) - dtdy * dz * 3.8_c_double * p_coriolis &
                + 6.5_c_double * sin(min(PI * 0.5_c_double, dz * 0.45_c_double))
      v_kt(k) = v_s * (0.75_c_double + 0.12_c_double * dz) + dtdx * dz * 3.8_c_double * p_coriolis &
                + 4.5_c_double * cos(min(PI * 0.5_c_double, dz * 0.45_c_double))

      write(tmp, '(F7.1)') P_LVLS(k); tmp = adjustl(tmp); tl = len_trim(tmp)
      if (k > 1) then; sp_str(pp:pp) = ","; pp = pp + 1; end if
      sp_str(pp:pp+tl-1) = tmp(1:tl); pp = pp + tl

      write(tmp, '(F6.2)') z_km(k); tmp = adjustl(tmp); tl = len_trim(tmp)
      if (k > 1) then; sz_str(pz:pz) = ","; pz = pz + 1; end if
      sz_str(pz:pz+tl-1) = tmp(1:tl); pz = pz + tl

      write(tmp, '(F7.2)') t_env(k); tmp = adjustl(tmp); tl = len_trim(tmp)
      if (k > 1) then; ste_str(pte:pte) = ","; pte = pte + 1; end if
      ste_str(pte:pte+tl-1) = tmp(1:tl); pte = pte + tl

      write(tmp, '(F7.2)') t_dew(k); tmp = adjustl(tmp); tl = len_trim(tmp)
      if (k > 1) then; std_str(ptd:ptd) = ","; ptd = ptd + 1; end if
      std_str(ptd:ptd+tl-1) = tmp(1:tl); ptd = ptd + tl

      write(tmp, '(F7.2)') t_parc(k); tmp = adjustl(tmp); tl = len_trim(tmp)
      if (k > 1) then; stp_str(ptp:ptp) = ","; ptp = ptp + 1; end if
      stp_str(ptp:ptp+tl-1) = tmp(1:tl); ptp = ptp + tl

      write(tmp, '(F7.2)') u_kt(k); tmp = adjustl(tmp); tl = len_trim(tmp)
      if (k > 1) then; su_str(pu:pu) = ","; pu = pu + 1; end if
      su_str(pu:pu+tl-1) = tmp(1:tl); pu = pu + tl

      write(tmp, '(F7.2)') v_kt(k); tmp = adjustl(tmp); tl = len_trim(tmp)
      if (k > 1) then; sv_str(pv:pv) = ","; pv = pv + 1; end if
      sv_str(pv:pv+tl-1) = tmp(1:tl); pv = pv + tl
    end do

    sp_str(pp:pp) = "]"; sz_str(pz:pz) = "]"; ste_str(pte:pte) = "]"; std_str(ptd:ptd) = "]"
    stp_str(ptp:ptp) = "]"; su_str(pu:pu) = "]"; sv_str(pv:pv) = "]"

    ! Severe Weather Indices at 850, 700, 500 hPa (indices 3, 4, 6)
    lifted_idx = t_env(6) - t_parc(6)
    k_idx = (t_env(3) - t_env(6)) + t_dew(3) - (t_env(4) - t_dew(4))
    tt_idx = (t_env(3) - t_env(6)) + (t_dew(3) - t_env(6))
    shear_06_kts = sqrt((u_kt(6) - u_kt(1))**2 + (v_kt(6) - v_kt(1))**2)
    srh_03 = abs((u_kt(2) - u_kt(1)) * (v_kt(4) - v_kt(2)) - (v_kt(2) - v_kt(1)) * (u_kt(4) - u_kt(2))) * 1.45_c_double + abs(g_vort(i, j)) * 95.0_c_double
    stp_idx = max(0.0_c_double, min(10.0_c_double, (max(0.0_c_double, -lifted_idx) * 0.45_c_double) * (shear_06_kts / 35.0_c_double) * (srh_03 / 120.0_c_double)))

    write(buf, '(A,I0,A,I0,A,F6.2,A,F6.2,A,F6.2,A,F6.2,A,F6.1,A,F6.1,A,F6.1,A,F7.1,A,F5.2,A,' // &
               'A,A,A,A,A,A,A,A,A,A,A,A,A,A)') &
      '{"x":', i - 1, ',"y":', j - 1, &
      ',"lcl_km":', lcl_km, ',"lfc_km":', lfc_km, ',"el_km":', el_km, &
      ',"lifted_index":', lifted_idx, ',"k_index":', k_idx, ',"total_totals":', tt_idx, &
      ',"bulk_shear_kts":', shear_06_kts, ',"srh_m2s2":', srh_03, ',"stp_index":', stp_idx, &
      ',"levels":{"p_hpa":', sp_str(1:pp), ',"z_km":', sz_str(1:pz), &
      ',"t_env_c":', ste_str(1:pte), ',"t_dew_c":', std_str(1:ptd), &
      ',"t_parcel_c":', stp_str(1:ptp), ',"u_kts":', su_str(1:pu), ',"v_kts":', sv_str(1:pv), '}}'

    call copy_str_to_c(buf, out_json, max_len, actual_len)
  end subroutine sim_sounding_json

  ! ---------------------------------------------------------------------------
  ! 100% Native Fortran Spectral Fourier Harmonics & Planetary Radiative Budget
  ! Computes Discrete Fourier Transform (DFT) across wavenumbers k=1..12,
  ! Lorenz Zonal vs Eddy Kinetic Energy (KZ vs KE), Omega Blocking Index,
  ! and Stefan-Boltzmann Shortwave/Longwave Radiative Flux Balance (W/m^2).
  ! ---------------------------------------------------------------------------
  subroutine sim_spectrum_json(out_json, max_len, actual_len) bind(c, name="sim_spectrum_json")
    integer(c_int), value :: max_len
    character(kind=c_char), intent(out) :: out_json(*)
    integer(c_int), intent(out) :: actual_len

    integer, parameter :: NK = 12
    integer :: k, i, j, dom_k, tl
    real(c_double) :: ang, re_u, im_u, re_t, im_t, re_h, im_h
    real(c_double) :: ek_spec(NK), tk_spec(NK), hk_spec(NK), max_ek
    real(c_double) :: u_zonal, kz_sum, ke_sum, block_idx
    real(c_double) :: sw_in, sw_refl, olr_out, net_flux, t_kelvin, alb_loc, emis_co2
    character(len=512) :: sek_str, stk_str, shk_str
    character(len=64) :: tmp
    character(len=4096) :: buf
    integer :: pek, ptk, phk

    sek_str = "["; stk_str = "["; shk_str = "["
    pek = 2; ptk = 2; phk = 2
    max_ek = -1.0_c_double
    dom_k = 1

    ! Discrete Fourier Transform along mid-latitude storm track (j=25 and j=75)
    do k = 1, NK
      re_u = 0.0_c_double; im_u = 0.0_c_double
      re_t = 0.0_c_double; im_t = 0.0_c_double
      re_h = 0.0_c_double; im_h = 0.0_c_double
      do i = 1, NX
        ang = 2.0_c_double * PI * real(k * (i - 1), c_double) / real(NX, c_double)
        re_u = re_u + (g_u(i, 28) + g_v(i, 28) + g_u(i, 72)) * cos(ang)
        im_u = im_u + (g_u(i, 28) + g_v(i, 28) + g_u(i, 72)) * sin(ang)
        re_t = re_t + (g_t(i, 28) + g_t(i, 72)) * 0.5_c_double * cos(ang)
        im_t = im_t + (g_t(i, 28) + g_t(i, 72)) * 0.5_c_double * sin(ang)
        re_h = re_h + (g_h(i, 28) - 1.0_c_double) * 85.0_c_double * cos(ang)
        im_h = im_h + (g_h(i, 28) - 1.0_c_double) * 85.0_c_double * sin(ang)
      end do
      ek_spec(k) = sqrt(re_u * re_u + im_u * im_u) / real(NX, c_double) * 10.0_c_double
      tk_spec(k) = sqrt(re_t * re_t + im_t * im_t) / real(NX, c_double)
      hk_spec(k) = sqrt(re_h * re_h + im_h * im_h) / real(NX, c_double)

      if (ek_spec(k) > max_ek) then
        max_ek = ek_spec(k)
        dom_k = k
      end if

      write(tmp, '(F7.3)') ek_spec(k); tmp = adjustl(tmp); tl = len_trim(tmp)
      if (k > 1) then; sek_str(pek:pek) = ","; pek = pek + 1; end if
      sek_str(pek:pek+tl-1) = tmp(1:tl); pek = pek + tl

      write(tmp, '(F7.3)') tk_spec(k); tmp = adjustl(tmp); tl = len_trim(tmp)
      if (k > 1) then; stk_str(ptk:ptk) = ","; ptk = ptk + 1; end if
      stk_str(ptk:ptk+tl-1) = tmp(1:tl); ptk = ptk + tl

      write(tmp, '(F7.3)') hk_spec(k); tmp = adjustl(tmp); tl = len_trim(tmp)
      if (k > 1) then; shk_str(phk:phk) = ","; phk = phk + 1; end if
      shk_str(phk:phk+tl-1) = tmp(1:tl); phk = phk + tl
    end do

    sek_str(pek:pek) = "]"; stk_str(ptk:ptk) = "]"; shk_str(phk:phk) = "]"

    ! Lorenz Zonal vs Eddy Kinetic Energy & Radiative Energy Budget (W/m^2)
    kz_sum = 0.0_c_double; ke_sum = 0.0_c_double; block_idx = 0.0_c_double
    sw_in = 340.2_c_double * p_solar
    sw_refl = 0.0_c_double; olr_out = 0.0_c_double
    emis_co2 = max(0.48_c_double, min(0.78_c_double, 0.615_c_double - 0.055_c_double * (p_co2 - 1.0_c_double)))

    do j = 1, NY
      u_zonal = 0.0_c_double
      do i = 1, NX
        u_zonal = u_zonal + g_u(i, j)
      end do
      u_zonal = u_zonal / real(NX, c_double)
      kz_sum = kz_sum + 0.5_c_double * (u_zonal * u_zonal) * real(NX, c_double)

      do i = 1, NX
        ke_sum = ke_sum + 0.5_c_double * ((g_u(i, j) - u_zonal)**2 + g_v(i, j)**2)
        if (g_h(i, j) > 1.15_c_double .and. abs(g_u(i, j)) < 0.4_c_double) then
          block_idx = block_idx + 1.0_c_double
        end if

        alb_loc = min(0.85_c_double, 0.12_c_double + 0.52_c_double * g_ice(i, j) &
                  + 0.18_c_double * min(1.5_c_double, g_q(i, j)) + 0.08_c_double * g_aero(i, j))
        sw_refl = sw_refl + sw_in * alb_loc
        t_kelvin = max(180.0_c_double, min(360.0_c_double, g_t(i, j) + 273.15_c_double))
        olr_out = olr_out + emis_co2 * 5.670374e-8_c_double * (t_kelvin**4)
      end do
    end do

    kz_sum = kz_sum / real(NX * NY, c_double)
    ke_sum = ke_sum / real(NX * NY, c_double)
    block_idx = min(100.0_c_double, (block_idx / real(NX * NY, c_double)) * 450.0_c_double)
    sw_refl = sw_refl / real(NX * NY, c_double)
    olr_out = olr_out / real(NX * NY, c_double)
    net_flux = (sw_in - sw_refl) - olr_out

    write(buf, '(A,I0,A,F7.4,A,F7.4,A,F6.1,A,F7.1,A,F7.1,A,F7.1,A,F7.2,A,A,A,A,A,A,A)') &
      '{"dominant_wavenumber":', dom_k, &
      ',"zonal_ke":', kz_sum, &
      ',"eddy_ke":', ke_sum, &
      ',"blocking_index":', block_idx, &
      ',"sw_incoming_wm2":', sw_in, &
      ',"sw_reflected_wm2":', sw_refl, &
      ',"olr_outgoing_wm2":', olr_out, &
      ',"net_imbalance_wm2":', net_flux, &
      ',"wavenumbers":{"ke":', sek_str(1:pek), &
      ',"temp_amp":', stk_str(1:ptk), &
      ',"geopotential_amp":', shk_str(1:phk), '}}'

    call copy_str_to_c(buf, out_json, max_len, actual_len)
  end subroutine sim_spectrum_json

  ! ---------------------------------------------------------------------------
  ! 100% Native Fortran Global Observing Network & Aviation METAR Generator
  ! Evaluates 10 planetary synoptic weather stations and builds WMO METAR strings.
  ! ---------------------------------------------------------------------------
  subroutine sim_stations_json(out_json, max_len, actual_len) bind(c, name="sim_stations_json")
    integer(c_int), value :: max_len
    character(kind=c_char), intent(out) :: out_json(*)
    integer(c_int), intent(out) :: actual_len

    integer, parameter :: NST = 8
    integer, parameter :: ST_X(NST) = (/ 18, 28, 50, 72, 85, 58, 45, 50 /)
    integer, parameter :: ST_Y(NST) = (/ 15, 34, 50, 38, 28, 68, 82, 12 /)
    character(len=4), parameter :: ST_ICAO(NST) = (/ &
      "EFRO", "KDEN", "SBGL", "ZBAA", "RJTT", "YSSY", "NZSP", "ENSB" /)
    character(len=20), parameter :: ST_NAME(NST) = (/ &
      "Arctic Polar Base   ", "Cordillera Peak Obs ", "Equatorial Atoll    ", "Eastern Basin Hub   ", &
      "Western Pacific Buoy", "Southern Mid-Lat    ", "Antarctic Glacier   ", "Svalbard Vault      " /)

    integer :: k, ix, iy, w_dir, w_kts, p_qnh, t_int, td_int, pos, tl
    real(c_double) :: u_l, v_l, t_l, q_l, r_l, p_l, sat_q, rh_l, dew_l
    character(len=8) :: wx_code, cld_code
    character(len=128) :: metar
    character(len=512) :: item
    character(len=8192) :: buf

    buf = '{"stations":['
    pos = 14

    do k = 1, NST
      ix = ST_X(k)
      iy = ST_Y(k)
      u_l = g_u(ix, iy) * 12.6_c_double
      v_l = g_v(ix, iy) * 12.6_c_double
      t_l = g_t(ix, iy)
      q_l = g_q(ix, iy)
      r_l = g_rain(ix, iy)
      p_l = 1013.25_c_double + (g_h(ix, iy) - 1.0_c_double) * 85.0_c_double

      w_kts = min(99, max(0, nint(sqrt(u_l * u_l + v_l * v_l))))
      w_dir = nint(atan2(-u_l, v_l) * (180.0_c_double / PI))
      if (w_dir < 0) w_dir = w_dir + 360
      w_dir = (w_dir / 10) * 10

      sat_q = 0.55_c_double * exp(0.042_c_double * max(-30.0_c_double, min(45.0_c_double, t_l)))
      rh_l = min(100.0_c_double, max(8.0_c_double, (q_l / max(0.05_c_double, sat_q)) * 100.0_c_double))
      dew_l = t_l - ((100.0_c_double - rh_l) / 5.0_c_double)

      t_int = nint(t_l)
      td_int = nint(dew_l)
      p_qnh = min(1060, max(920, nint(p_l)))

      if (g_aero(ix, iy) > 0.6_c_double) then
        wx_code = "VA HZ"
      else if (r_l > 2.5_c_double .and. t_l < 0.0_c_double) then
        wx_code = "+SN BLSN"
      else if (r_l > 3.0_c_double) then
        wx_code = "+TSRA"
      else if (r_l > 0.3_c_double) then
        wx_code = "-RA BR"
      else
        wx_code = "CAVOK"
      end if

      if (q_l > 1.4_c_double) then
        cld_code = "OVC018"
      else if (q_l > 0.85_c_double) then
        cld_code = "BKN035"
      else
        cld_code = "FEW050"
      end if

      write(metar, '(A,A,I3.3,I2.2,A,A,A,A,A,I0,A,I0,A,I4.4)') &
        ST_ICAO(k), " 041600Z ", w_dir, w_kts, "KT ", trim(wx_code), " ", trim(cld_code), " ", &
        t_int, "/", td_int, " Q", p_qnh

      write(item, '(A,A,A,A,A,I0,A,I0,A,F6.1,A,F7.1,A,I0,A,A,A)') &
        '{"icao":"', ST_ICAO(k), '","name":"', trim(ST_NAME(k)), &
        '","x":', ix - 1, ',"y":', iy - 1, &
        ',"temp_c":', t_l, ',"pressure_hpa":', p_l, ',"wind_kts":', w_kts, &
        ',"metar":"', trim(metar), '"}'

      tl = len_trim(item)
      if (k > 1) then
        buf(pos:pos) = ","
        pos = pos + 1
      end if
      buf(pos:pos+tl-1) = item(1:tl)
      pos = pos + tl
    end do

    buf(pos:pos+1) = "]}"
    pos = pos + 1
    call copy_str_to_c(buf(1:pos), out_json, max_len, actual_len)
  end subroutine sim_stations_json

  ! ---------------------------------------------------------------------------
  ! 100% Native Fortran Synoptic Frontogenesis, QG-Omega & Potential Vorticity
  ! Computes Petterssen 2D Frontogenesis F_2D, Quasi-Geostrophic Omega (hPa/hr),
  ! Ertel Potential Vorticity (PVU), Lorenz APE->KE conversion, and extracts
  ! Cold Fronts, Warm Fronts, and Squall Line coordinates across the grid.
  ! ---------------------------------------------------------------------------
  subroutine sim_dynamics_json(out_json, max_len, actual_len) bind(c, name="sim_dynamics_json")
    integer(c_int), value :: max_len
    character(kind=c_char), intent(out) :: out_json(*)
    integer(c_int), intent(out) :: actual_len

    integer, parameter :: MAX_PTS = 12
    integer :: i, j, ip, im, jp, jm, nc, nw, ns, tl
    real(c_double) :: dtdx, dtdy, dudx, dudy, dvdx, dvdy, grad_t, adv_t, div_u
    real(c_double) :: lat_r, pv_loc, pv_max, pv_mean, omega_loc, omega_min, omega_max
    real(c_double) :: fronto_loc, fronto_max, t_bar, ape_sum, conv_sum, ang_mom
    character(len=512) :: scx, scy, swx, swy, ssx, ssy
    character(len=64) :: tmp
    character(len=8192) :: buf
    integer :: pcx, pcy, pwx, pwy, psx, psy

    scx = "["; scy = "["; swx = "["; swy = "["; ssx = "["; ssy = "["
    pcx = 2; pcy = 2; pwx = 2; pwy = 2; psx = 2; psy = 2
    nc = 0; nw = 0; ns = 0

    pv_max = -999.0_c_double; pv_mean = 0.0_c_double
    omega_min = 999.0_c_double; omega_max = -999.0_c_double
    fronto_max = 0.0_c_double
    ape_sum = 0.0_c_double; conv_sum = 0.0_c_double; ang_mom = 0.0_c_double

    t_bar = sum(g_t) / real(NX * NY, c_double)

    do j = 3, NY - 2
      lat_r = ((50.5_c_double - real(j, c_double)) / 50.0_c_double) * (PI * 0.5_c_double)
      do i = 1, NX
        ip = i + 1; if (ip > NX) ip = 1
        im = i - 1; if (im < 1) im = NX
        jp = j + 1
        jm = j - 1

        dtdx = 0.5_c_double * (g_t(ip, j) - g_t(im, j))
        dtdy = 0.5_c_double * (g_t(i, jp) - g_t(i, jm))
        dudx = 0.5_c_double * (g_u(ip, j) - g_u(im, j))
        dudy = 0.5_c_double * (g_u(i, jp) - g_u(i, jm))
        dvdx = 0.5_c_double * (g_v(ip, j) - g_v(im, j))
        dvdy = 0.5_c_double * (g_v(i, jp) - g_v(i, jm))

        grad_t = sqrt(dtdx * dtdx + dtdy * dtdy)
        div_u = dudx + dvdy
        adv_t = -(g_u(i, j) * dtdx + g_v(i, j) * dtdy)

        ! Petterssen 2D Frontogenesis function
        if (grad_t > 0.05_c_double) then
          fronto_loc = -(dtdx * (dudx * dtdx + dvdx * dtdy) + dtdy * (dudy * dtdx + dvdy * dtdy)) / grad_t
        else
          fronto_loc = 0.0_c_double
        end if
        if (fronto_loc > fronto_max) fronto_max = fronto_loc

        ! Quasi-Geostrophic vertical velocity Omega (hPa/hr, negative = strong upward motion)
        omega_loc = div_u * g_h(i, j) * 48.0_c_double - g_rain(i, j) * 2.2_c_double
        if (omega_loc < omega_min) omega_min = omega_loc
        if (omega_loc > omega_max) omega_max = omega_loc

        ! Ertel Potential Vorticity proxy (PVU)
        pv_loc = abs(g_vort(i, j) + sin(lat_r) * 1.2_c_double * p_coriolis) / max(0.30_c_double, g_h(i, j)) * 2.5_c_double
        pv_mean = pv_mean + pv_loc
        if (pv_loc > pv_max) pv_max = pv_loc

        ! Lorenz Available Potential Energy & baroclinic conversion
        ape_sum = ape_sum + 0.5_c_double * ((g_t(i, j) - t_bar)**2)
        conv_sum = conv_sum + (-omega_loc * (g_t(i, j) - t_bar) * 0.015_c_double)
        ang_mom = ang_mom + (g_u(i, j) + 2.5_c_double * cos(lat_r) * p_coriolis) * g_h(i, j) * cos(lat_r)

        ! Sample synoptic front coordinates on a stride so segments are well-spaced
        if (mod(i, 6) == 0 .and. mod(j, 5) == 0) then
          if (grad_t > 0.85_c_double .and. adv_t < -0.12_c_double .and. nc < MAX_PTS) then
            nc = nc + 1
            write(tmp, '(I0)') i - 1; tmp = adjustl(tmp); tl = len_trim(tmp)
            if (nc > 1) then; scx(pcx:pcx) = ","; pcx = pcx + 1; end if
            scx(pcx:pcx+tl-1) = tmp(1:tl); pcx = pcx + tl

            write(tmp, '(I0)') j - 1; tmp = adjustl(tmp); tl = len_trim(tmp)
            if (nc > 1) then; scy(pcy:pcy) = ","; pcy = pcy + 1; end if
            scy(pcy:pcy+tl-1) = tmp(1:tl); pcy = pcy + tl
          else if (grad_t > 0.80_c_double .and. adv_t > 0.12_c_double .and. nw < MAX_PTS) then
            nw = nw + 1
            write(tmp, '(I0)') i - 1; tmp = adjustl(tmp); tl = len_trim(tmp)
            if (nw > 1) then; swx(pwx:pwx) = ","; pwx = pwx + 1; end if
            swx(pwx:pwx+tl-1) = tmp(1:tl); pwx = pwx + tl

            write(tmp, '(I0)') j - 1; tmp = adjustl(tmp); tl = len_trim(tmp)
            if (nw > 1) then; swy(pwy:pwy) = ","; pwy = pwy + 1; end if
            swy(pwy:pwy+tl-1) = tmp(1:tl); pwy = pwy + tl
          end if

          if (omega_loc < -3.2_c_double .and. ns < MAX_PTS) then
            ns = ns + 1
            write(tmp, '(I0)') i - 1; tmp = adjustl(tmp); tl = len_trim(tmp)
            if (ns > 1) then; ssx(psx:psx) = ","; psx = psx + 1; end if
            ssx(psx:psx+tl-1) = tmp(1:tl); psx = psx + tl

            write(tmp, '(I0)') j - 1; tmp = adjustl(tmp); tl = len_trim(tmp)
            if (ns > 1) then; ssy(psy:psy) = ","; psy = psy + 1; end if
            ssy(psy:psy+tl-1) = tmp(1:tl); psy = psy + tl
          end if
        end if
      end do
    end do

    scx(pcx:pcx) = "]"; scy(pcy:pcy) = "]"
    swx(pwx:pwx) = "]"; swy(pwy:pwy) = "]"
    ssx(psx:psx) = "]"; ssy(psy:psy) = "]"

    pv_mean = pv_mean / real(NX * (NY - 4), c_double)
    ape_sum = ape_sum / real(NX * (NY - 4), c_double)
    conv_sum = conv_sum / real(NX * (NY - 4), c_double)
    ang_mom = ang_mom / real(NX * (NY - 4), c_double)

    write(buf, '(A,F7.3,A,F7.2,A,F7.2,A,F6.2,A,F6.2,A,F8.2,A,F7.3,A,F7.3,A,I0,A,I0,A,I0,A,' // &
               'A,A,A,A,A,A,A,A,A,A,A,A)') &
      '{"frontogenesis_max":', fronto_max, &
      ',"omega_updraft_hpa_hr":', omega_min, &
      ',"omega_subsidence_hpa_hr":', omega_max, &
      ',"pv_mean_pvu":', pv_mean, &
      ',"pv_max_pvu":', pv_max, &
      ',"lorenz_ape":', ape_sum, &
      ',"baroclinic_conv":', conv_sum, &
      ',"angular_momentum":', ang_mom, &
      ',"cold_front_count":', nc, &
      ',"warm_front_count":', nw, &
      ',"squall_count":', ns, &
      ',"cold_fronts":{"x":', scx(1:pcx), ',"y":', scy(1:pcy), &
      '},"warm_fronts":{"x":', swx(1:pwx), ',"y":', swy(1:pwy), &
      '},"squall_lines":{"x":', ssx(1:psx), ',"y":', ssy(1:psy), '}}'

    call copy_str_to_c(buf, out_json, max_len, actual_len)
  end subroutine sim_dynamics_json

  ! ---------------------------------------------------------------------------
  ! 100% Native Fortran Renewable Energy & Clean Power Grid Yield Optimizer
  ! Computes 100m hub-height wind turbine power (IEC Class-I 15 MW curve),
  ! air density correction, solar PV irradiance with thermal/cloud/ash derating,
  ! hydroelectric runoff potential, and locates optimal planetary farm sites.
  ! ---------------------------------------------------------------------------
  subroutine sim_renewables_json(out_json, max_len, actual_len) bind(c, name="sim_renewables_json")
    integer(c_int), value :: max_len
    character(kind=c_char), intent(out) :: out_json(*)
    integer(c_int), intent(out) :: actual_len

    integer :: i, j, best_wx, best_wy, best_sx, best_sy, cutouts
    real(c_double) :: v10, v100, p_hpa, t_k, rho_air, cf_wind, cf_solar, irr_wm2, pv_derate
    real(c_double) :: wind_gw_tot, solar_gw_tot, hydro_gw_tot, cf_w_sum, cf_s_sum
    real(c_double) :: max_w_score, max_s_score, lat_r, cos_zen, cloud_tr
    character(len=4096) :: buf

    wind_gw_tot = 0.0_c_double; solar_gw_tot = 0.0_c_double; hydro_gw_tot = 0.0_c_double
    cf_w_sum = 0.0_c_double; cf_s_sum = 0.0_c_double
    max_w_score = -1.0_c_double; max_s_score = -1.0_c_double
    best_wx = 50; best_wy = 30; best_sx = 50; best_sy = 50
    cutouts = 0

    do j = 1, NY
      lat_r = ((50.5_c_double - real(j, c_double)) / 50.0_c_double) * (PI * 0.5_c_double)
      cos_zen = max(0.05_c_double, cos(lat_r - p_declination * (PI / 180.0_c_double)))
      do i = 1, NX
        v10 = sqrt(g_u(i, j)**2 + g_v(i, j)**2) * 6.5_c_double
        ! Logarithmic wind shear to 100m hub height (offshore vs onshore roughness)
        if (g_z(i, j) < 0.04_c_double) then
          v100 = v10 * 1.22_c_double
        else
          v100 = v10 * 1.38_c_double
        end if

        p_hpa = 1013.25_c_double + (g_h(i, j) - 1.0_c_double) * 85.0_c_double
        t_k = max(210.0_c_double, min(335.0_c_double, g_t(i, j) + 273.15_c_double))
        rho_air = (p_hpa * 100.0_c_double) / (287.05_c_double * t_k)

        ! IEC 15 MW Turbine Capacity Factor curve (cut-in 3 m/s, rated 11.5 m/s, storm cut-out 25 m/s)
        if (v100 < 3.0_c_double) then
          cf_wind = 0.0_c_double
        else if (v100 > 25.0_c_double) then
          cf_wind = 0.0_c_double
          cutouts = cutouts + 1
        else if (v100 >= 11.5_c_double) then
          cf_wind = min(1.0_c_double, 0.96_c_double * (rho_air / 1.225_c_double))
        else
          cf_wind = min(1.0_c_double, ((v100 - 3.0_c_double) / 8.5_c_double)**3 * (rho_air / 1.225_c_double))
        end if

        ! Solar PV Irradiance & Silicon Thermal Derating (-0.4%/C above 25C)
        cloud_tr = max(0.15_c_double, 1.0_c_double - 0.35_c_double * min(2.0_c_double, g_q(i, j)) - 0.45_c_double * g_aero(i, j))
        irr_wm2 = 1050.0_c_double * p_solar * cos_zen * cloud_tr * (1.0_c_double + 0.15_c_double * g_ice(i, j))
        pv_derate = max(0.72_c_double, 1.0_c_double - 0.004_c_double * max(0.0_c_double, g_t(i, j) - 25.0_c_double))
        cf_solar = min(1.0_c_double, (irr_wm2 / 1000.0_c_double) * pv_derate * 0.85_c_double)

        cf_w_sum = cf_w_sum + cf_wind
        cf_s_sum = cf_s_sum + cf_solar
        wind_gw_tot = wind_gw_tot + cf_wind * 0.15_c_double
        solar_gw_tot = solar_gw_tot + cf_solar * 0.18_c_double
        if (g_z(i, j) > 0.12_c_double .and. g_rain(i, j) > 0.05_c_double) then
          hydro_gw_tot = hydro_gw_tot + g_rain(i, j) * g_z(i, j) * 0.42_c_double
        end if

        if (cf_wind > max_w_score .and. g_z(i, j) < 0.45_c_double) then
          max_w_score = cf_wind
          best_wx = i - 1
          best_wy = j - 1
        end if
        if (cf_solar > max_s_score .and. g_z(i, j) > 0.04_c_double) then
          max_s_score = cf_solar
          best_sx = i - 1
          best_sy = j - 1
        end if
      end do
    end do

    cf_w_sum = (cf_w_sum / real(NX * NY, c_double)) * 100.0_c_double
    cf_s_sum = (cf_s_sum / real(NX * NY, c_double)) * 100.0_c_double

    write(buf, '(A,F7.1,A,F7.1,A,F7.1,A,F6.1,A,F6.1,A,I0,A,I0,A,I0,A,F6.1,A,I0,A,I0,A,F6.1,A)') &
      '{"wind_total_gw":', wind_gw_tot, &
      ',"solar_total_gw":', solar_gw_tot, &
      ',"hydro_total_gw":', hydro_gw_tot, &
      ',"wind_capacity_factor_pct":', cf_w_sum, &
      ',"solar_capacity_factor_pct":', cf_s_sum, &
      ',"storm_cutout_cells":', cutouts, &
      ',"optimal_wind_site":{"x":', best_wx, ',"y":', best_wy, ',"cf_pct":', max(0.0_c_double, max_w_score * 100.0_c_double), &
      '},"optimal_solar_site":{"x":', best_sx, ',"y":', best_sy, ',"cf_pct":', max(0.0_c_double, max_s_score * 100.0_c_double), '}}'

    call copy_str_to_c(buf, out_json, max_len, actual_len)
  end subroutine sim_renewables_json

  ! ---------------------------------------------------------------------------
  ! 100% Native Fortran Coupled Ocean-Atmosphere (ENSO) & Geoengineering Suite
  ! op_code = 0: Read-only ENSO, Upwelling, Thermocline & TCHP diagnostics
  ! op_code = 1: Stratospheric Aerosol Injection (SAI Solar Radiation Management)
  ! op_code = 2: Marine Cloud Brightening (MCB Subtropical Ocean Seeding)
  ! op_code = 3: Polar Cryosphere Sea-Ice Restoration
  ! op_code = 4: Direct Air Carbon & Volcanic Ash Scrubber
  ! op_code = 5: Equatorial La Nina Trade-Wind & Upwelling Kick
  ! ---------------------------------------------------------------------------
  subroutine sim_ocean_json(op_code, out_json, max_len, actual_len) bind(c, name="sim_ocean_json")
    integer(c_int), value :: op_code, max_len
    character(kind=c_char), intent(out) :: out_json(*)
    integer(c_int), intent(out) :: actual_len

    integer :: i, j, k, ix, tl, pos
    real(c_double) :: sst_nino, sst_ref, nino34_anom, p_west, p_east, soi_idx
    real(c_double) :: upwell_mean, tchp_max, tchp_loc, z20_m(10)
    character(len=28) :: enso_phase, geo_action
    character(len=256) :: sz20
    character(len=64) :: tmp
    character(len=4096) :: buf

    geo_action = "DIAGNOSTIC_ONLY"

    if (op_code == 1) then
      ! Stratospheric Sulfur Aerosol Injection (SAI)
      geo_action = "SAI_STRATOSPHERIC_SHIELD"
      do j = 22, 78
        do i = 1, NX
          g_aero(i, j) = min(4.0_c_double, g_aero(i, j) + 0.55_c_double)
          g_t(i, j) = g_t(i, j) - 1.6_c_double
        end do
      end do
    else if (op_code == 2) then
      ! Marine Cloud Brightening (MCB) over oceans
      geo_action = "MARINE_CLOUD_BRIGHTENING"
      do j = 18, 82
        do i = 1, NX
          if (g_z(i, j) < 0.05_c_double) then
            g_q(i, j) = min(3.5_c_double, g_q(i, j) + 0.48_c_double)
            g_t(i, j) = g_t(i, j) - 0.9_c_double
          end if
        end do
      end do
    else if (op_code == 3) then
      ! Polar Sea-Ice Restoration
      geo_action = "POLAR_ICE_RESTORATION"
      do j = 1, NY
        if (j <= 18 .or. j >= 83) then
          do i = 1, NX
            g_ice(i, j) = min(1.0_c_double, g_ice(i, j) + 0.45_c_double)
            g_t(i, j) = min(-2.5_c_double, g_t(i, j) - 3.5_c_double)
          end do
        end if
      end do
    else if (op_code == 4) then
      ! Atmospheric Carbon & Ash Scrubber
      geo_action = "CARBON_AEROSOL_SCRUBBER"
      g_aero = g_aero * 0.18_c_double
      p_co2 = max(0.55_c_double, p_co2 - 0.20_c_double)
    else if (op_code == 5) then
      ! Equatorial La Nina Trade-Wind Kick
      geo_action = "LA_NINA_TRADE_WIND_KICK"
      do j = 42, 58
        do i = 1, NX
          g_u(i, j) = max(-8.0_c_double, g_u(i, j) - 1.35_c_double)
          if (i >= 55) g_t(i, j) = g_t(i, j) - 2.4_c_double
        end do
      end do
    end if

    ! Compute Nino 3.4 SST Anomaly (Eastern/Central Equatorial Basin vs Zonal Mean)
    sst_nino = 0.0_c_double; sst_ref = 0.0_c_double
    p_west = 0.0_c_double; p_east = 0.0_c_double
    upwell_mean = 0.0_c_double; tchp_max = 0.0_c_double

    do j = 45, 56
      do i = 1, NX
        sst_ref = sst_ref + g_t(i, j)
        if (i >= 55 .and. i <= 85) then
          sst_nino = sst_nino + g_t(i, j)
        end if
        if (i >= 15 .and. i <= 35) p_west = p_west + g_h(i, j)
        if (i >= 65 .and. i <= 85) p_east = p_east + g_h(i, j)

        ! Ekman upwelling proxy driven by easterly trade wind stress (-u)
        upwell_mean = upwell_mean + max(0.0_c_double, -g_u(i, j) * 2.8_c_double + (g_v(i, min(NY, j+2)) - g_v(i, max(1, j-2))) * 1.5_c_double)

        ! Tropical Cyclone Heat Potential (TCHP in kJ/cm^2 for T > 26 C over ocean)
        if (g_z(i, j) < 0.05_c_double .and. g_t(i, j) > 26.0_c_double) then
          tchp_loc = (g_t(i, j) - 26.0_c_double) * 18.5_c_double * g_h(i, j)
          if (tchp_loc > tchp_max) tchp_max = tchp_loc
        end if
      end do
    end do

    sst_ref = sst_ref / real(12 * NX, c_double)
    sst_nino = sst_nino / real(12 * 31, c_double)
    nino34_anom = sst_nino - sst_ref
    p_west = p_west / real(12 * 21, c_double)
    p_east = p_east / real(12 * 21, c_double)
    soi_idx = (p_east - p_west) * 65.0_c_double
    upwell_mean = upwell_mean / real(12 * NX, c_double)

    if (nino34_anom >= 0.65_c_double) then
      enso_phase = "EL NINO WARM PHASE"
    else if (nino34_anom <= -0.65_c_double) then
      enso_phase = "LA NINA UPWELLING PHASE"
    else
      enso_phase = "ENSO NEUTRAL"
    end if

    ! 10-band Equatorial 20C Thermocline Depth Profile (meters)
    sz20 = "["
    pos = 2
    do k = 1, 10
      ix = (k - 1) * 10 + 5
      z20_m(k) = max(25.0_c_double, min(240.0_c_double, &
        115.0_c_double + (g_h(ix, 50) - 1.0_c_double) * 95.0_c_double + g_u(ix, 50) * 18.0_c_double))
      write(tmp, '(F6.1)') z20_m(k); tmp = adjustl(tmp); tl = len_trim(tmp)
      if (k > 1) then; sz20(pos:pos) = ","; pos = pos + 1; end if
      sz20(pos:pos+tl-1) = tmp(1:tl); pos = pos + tl
    end do
    sz20(pos:pos) = "]"

    write(buf, '(A,A,A,A,A,F6.2,A,F6.2,A,F6.2,A,F7.1,A,A,A)') &
      '{"geo_action":"', trim(geo_action), &
      '","enso_phase":"', trim(enso_phase), &
      '","nino34_anom_c":', nino34_anom, &
      ',"soi_index":', soi_idx, &
      ',"ekman_upwelling_mday":', upwell_mean, &
      ',"max_tchp_kjcm2":', tchp_max, &
      ',"thermocline_z20_m":', sz20(1:pos), '}'

    call copy_str_to_c(buf, out_json, max_len, actual_len)
  end subroutine sim_ocean_json

end module simulation
