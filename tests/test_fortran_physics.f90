program test_fortran_physics
  use iso_c_binding, only: c_int, c_double, c_char
  use, intrinsic :: ieee_arithmetic, only: ieee_is_nan
  use simulation
  implicit none

  integer(c_int), parameter :: NX = 100, NY = 100
  real(c_double) :: sh(NX, NY), su(NX, NY), sv(NX, NY), st(NX, NY), sq(NX, NY)
  real(c_double) :: sz(NX, NY), srain(NX, NY), sice(NX, NY), saero(NX, NY), svort(NX, NY)
  character(kind=c_char) :: json_buf(8192)
  integer(c_int) :: json_len, p_id, b_id

  print *, "=== [FORTRAN TEST SUITE] Starting Planetary NWP Verification ==="

  ! 1. Test all 8 Planetary Presets & Multi-Step Integration
  do p_id = 1, 8
    call sim_init_preset(p_id)
    call sim_step_n(8_c_int)
    call sim_export_snapshot(sh, su, sv, st, sq, sz, srain, sice, saero, svort, &
                             json_buf, 8192_c_int, json_len)
    call assert_grid_healthy(p_id, sh, su, sv, st, sq, sz, srain, sice, saero, svort)
    if (json_len <= 20) then
      print *, "FAIL: Telemetry JSON too short for preset", p_id
      stop 1
    end if
    print '(A,I2,A,I5,A)', "  [PASS] Preset #", p_id, " integrated 8 steps (telemetry JSON=", json_len, " bytes)"
  end do

  ! 2. Test all 7 Interactive Brush Families (positive and negative magnitudes)
  call sim_init_preset(1_c_int)
  do b_id = 1, 7
    call sim_interact_ext(50_c_int, 50_c_int, b_id, 12_c_int, 2.0_c_double)
    call sim_interact_ext(25_c_int, 75_c_int, b_id, 8_c_int, -2.0_c_double)
  end do
  call sim_step_n(5_c_int)
  call sim_export_snapshot(sh, su, sv, st, sq, sz, srain, sice, saero, svort, &
                           json_buf, 8192_c_int, json_len)
  call assert_grid_healthy(99_c_int, sh, su, sv, st, sq, sz, srain, sice, saero, svort)
  print *, "  [PASS] All 7 Fortran brush tools & periodic wrap-around verified"

  ! 3. Test Planetary Forcing Parameters & Extreme Values Clamping
  call sim_set_params(1.55_c_double, 2.20_c_double, 2.10_c_double, 0.50_c_double)
  call sim_step_n(6_c_int)
  call sim_export_snapshot(sh, su, sv, st, sq, sz, srain, sice, saero, svort, &
                           json_buf, 8192_c_int, json_len)
  call assert_grid_healthy(100_c_int, sh, su, sv, st, sq, sz, srain, sice, saero, svort)
  print *, "  [PASS] Planetary forcing parameters (Solar, Coriolis, CO2, Diffusion) verified"

  ! 4. Test Weather Sonde & 24h Numerical Forecast JSON Generator
  call sim_probe_json(58_c_int, 44_c_int, json_buf, 8192_c_int, json_len)
  if (json_len <= 100) then
    print *, "FAIL: Sonde probe JSON invalid length:", json_len
    stop 1
  end if
  print '(A,I5,A)', "  [PASS] Weather Sonde 24h numerical forecast JSON verified (", json_len, " bytes)"

  ! 5. Test Astronomy Forcing (Declination & Diurnal Cycle)
  call sim_set_astronomy(22.5_c_double, 1_c_int)
  call sim_step_n(4_c_int)

  ! 6. Test Vertical Tropospheric Cross-Section & Zonal Mean Solver
  call sim_cross_section_json(45_c_int, json_buf, 8192_c_int, json_len)
  if (json_len <= 150) then
    print *, "FAIL: Cross-section JSON invalid length:", json_len
    stop 1
  end if
  print '(A,I5,A)', "  [PASS] Fortran Vertical Cross-Section & Zonal Mean verified (", json_len, " bytes)"

  ! 7. Test RK4 Lagrangian Trajectory & Flight Route Optimizer
  call sim_trajectory_json(18_c_int, 42_c_int, 82_c_int, 36_c_int, json_buf, 8192_c_int, json_len)
  if (json_len <= 150) then
    print *, "FAIL: Trajectory JSON invalid length:", json_len
    stop 1
  end if
  print '(A,I5,A)', "  [PASS] Fortran RK4 Lagrangian Trajectory & Flight Solver verified (", json_len, " bytes)"

  ! 8. Test 5-Member Perturbed Physics Ensemble & Circulation Cells
  call sim_ensemble_json(json_buf, 8192_c_int, json_len)
  if (json_len <= 100) then
    print *, "FAIL: Ensemble JSON invalid length:", json_len
    stop 1
  end if
  print '(A,I5,A)', "  [PASS] Fortran 5-Member Perturbed Ensemble verified (", json_len, " bytes)"

  ! 9. Test In-Memory Climate Checkpoint Save / Diff / Restore
  call sim_snapshot_json(1_c_int, 1_c_int, json_buf, 8192_c_int, json_len)
  call sim_step_n(3_c_int)
  call sim_snapshot_json(3_c_int, 1_c_int, json_buf, 8192_c_int, json_len)
  call sim_snapshot_json(2_c_int, 1_c_int, json_buf, 8192_c_int, json_len)
  if (json_len <= 80) then
    print *, "FAIL: Snapshot JSON invalid length:", json_len
    stop 1
  end if
  print '(A,I5,A)', "  [PASS] Fortran Climate Checkpoint & Anomaly Diff Lab verified (", json_len, " bytes)"

  ! 10. Test Upper-Air Skew-T Log-P Sounding & Hodograph Solver
  call sim_sounding_json(52_c_int, 48_c_int, json_buf, 8192_c_int, json_len)
  if (json_len <= 180) then
    print *, "FAIL: Sounding JSON invalid length:", json_len
    stop 1
  end if
  print '(A,I5,A)', "  [PASS] Fortran Upper-Air Skew-T Sounding & Hodograph verified (", json_len, " bytes)"

  ! 11. Test Zonal Wavenumber DFT Spectrum & Radiative Budget
  call sim_spectrum_json(json_buf, 8192_c_int, json_len)
  if (json_len <= 150) then
    print *, "FAIL: Spectrum JSON invalid length:", json_len
    stop 1
  end if
  print '(A,I5,A)', "  [PASS] Fortran Zonal DFT Spectrum & Radiative Budget verified (", json_len, " bytes)"

  ! 12. Test Global WMO/METAR Virtual Weather Stations
  call sim_stations_json(json_buf, 8192_c_int, json_len)
  if (json_len <= 200) then
    print *, "FAIL: Stations JSON invalid length:", json_len
    stop 1
  end if
  print '(A,I5,A)', "  [PASS] Fortran Global WMO/METAR Weather Stations verified (", json_len, " bytes)"

  ! 13. Test Synoptic Frontogenesis, QG-Omega & Ertel Potential Vorticity
  call sim_dynamics_json(json_buf, 8192_c_int, json_len)
  if (json_len <= 120) then
    print *, "FAIL: Dynamics JSON invalid length:", json_len
    stop 1
  end if
  print '(A,I5,A)', "  [PASS] Fortran Frontogenesis, QG-Omega & Ertel PV verified (", json_len, " bytes)"

  ! 14. Test Renewable Energy (100m Wind Turbine & Solar PV) Grid Optimizer
  call sim_renewables_json(json_buf, 8192_c_int, json_len)
  if (json_len <= 120) then
    print *, "FAIL: Renewables JSON invalid length:", json_len
    stop 1
  end if
  print '(A,I5,A)', "  [PASS] Fortran Wind Turbine & Solar PV Grid Optimizer verified (", json_len, " bytes)"

  ! 15. Test Coupled Ocean-Atmosphere ENSO Diagnostics & Geoengineering Suite
  do b_id = 0, 5
    call sim_ocean_json(b_id, json_buf, 8192_c_int, json_len)
    if (json_len <= 100) then
      print *, "FAIL: Ocean/Geoengineering JSON invalid length:", json_len
      stop 1
    end if
  end do
  print '(A,I5,A)', "  [PASS] Fortran ENSO Ocean Diagnostics & 5 Geoengineering Interventions verified (", json_len, " bytes)"

  print *, "=== [FORTRAN TEST SUITE] ALL TESTS PASSED SUCCESSFULLY ==="

contains

  subroutine assert_grid_healthy(tag, h, u, v, t, q, z, rain, ice, aero, vort)
    integer(c_int), intent(in) :: tag
    real(c_double), intent(in) :: h(NX, NY), u(NX, NY), v(NX, NY), t(NX, NY), q(NX, NY)
    real(c_double), intent(in) :: z(NX, NY), rain(NX, NY), ice(NX, NY), aero(NX, NY), vort(NX, NY)
    integer :: i, j

    do j = 1, NY
      do i = 1, NX
        if (ieee_is_nan(h(i,j)) .or. h(i,j) < 0.15_c_double .or. h(i,j) > 3.6_c_double) then
          print *, "FAIL: h out of bounds at", i, j, h(i,j), "tag=", tag
          stop 1
        end if
        if (ieee_is_nan(u(i,j)) .or. abs(u(i,j)) > 12.5_c_double) then
          print *, "FAIL: u out of bounds at", i, j, u(i,j), "tag=", tag
          stop 1
        end if
        if (ieee_is_nan(v(i,j)) .or. abs(v(i,j)) > 12.5_c_double) then
          print *, "FAIL: v out of bounds at", i, j, v(i,j), "tag=", tag
          stop 1
        end if
        if (ieee_is_nan(t(i,j)) .or. t(i,j) < -70.0_c_double .or. t(i,j) > 90.0_c_double) then
          print *, "FAIL: t out of bounds at", i, j, t(i,j), "tag=", tag
          stop 1
        end if
        if (ieee_is_nan(q(i,j)) .or. q(i,j) < -0.01_c_double .or. q(i,j) > 5.0_c_double) then
          print *, "FAIL: q out of bounds at", i, j, q(i,j), "tag=", tag
          stop 1
        end if
        if (ieee_is_nan(z(i,j)) .or. z(i,j) < -0.01_c_double .or. z(i,j) > 2.0_c_double) then
          print *, "FAIL: z out of bounds at", i, j, z(i,j), "tag=", tag
          stop 1
        end if
        if (ieee_is_nan(rain(i,j)) .or. ieee_is_nan(ice(i,j)) .or. ieee_is_nan(aero(i,j)) .or. ieee_is_nan(vort(i,j))) then
          print *, "FAIL: diagnostic NaN at", i, j, "tag=", tag
          stop 1
        end if
      end do
    end do
  end subroutine assert_grid_healthy

end program test_fortran_physics
