# Fortran Planetary & Atmospheric Weather Engine

A high-performance 2D Numerical Weather Prediction (NWP) and planetary climate simulation engine powered natively by **Modern Fortran (Fortran 2008/2018)** via `iso_c_binding`.

## Key Features

- **10-Layer Multi-Physics Fortran Solver (`src/sim.f90`):**
  - 2D Shallow-Water momentum & continuity equations with semi-implicit Crank-Nicolson Coriolis rotation.
  - Baroclinic temperature & moisture advection-diffusion, orographic upslope cooling/condensation, and Foehn warming.
  - Clausius-Clapeyron precipitation (`rain`), latent heat release, sea-ice / cryosphere albedo feedback (`ice`), and volcanic ash / aerosol dispersion & wet scavenging (`aero`).
  - Diagnostic relative vorticity ($\zeta = \partial v/\partial x - \partial u/\partial y$), kinetic energy, enstrophy, and automated cyclone eye & heat dome tracking.
- **8 Planetary Scenario Presets Generated in Fortran:**
  1. **Earth Mid-Latitude Dynamics** — Continental cordilleras, westerly jet streams & Rossby waves.
  2. **Category 5 Super-Typhoon** — Warm-core Rankine vortex with spiral rainbands.
  3. **Supervolcano Caldera Eruption** — Thermal plume, pressure shockwave ring & stratospheric ash cloud.
  4. **Snowball Earth Glaciation** — Ice-albedo feedback & polar vortex dynamics.
  5. **Jovian Gas Giant & Great Red Spot** — Alternating zonal jet streams & anticyclonic vortex.
  6. **Continental Heat Dome** — Blocking high-pressure ridge & extreme drought.
  7. **Mars Global Dust Storm** — Olympus Mons shield volcano, Hellas Planitia basin & planetary dust plume.
  8. **Tidally-Locked Eyeball Exoplanet** — Substellar convective oasis, frozen nightside & equatorial super-rotation.
- **Fortran Scientific Analysis Lab (`src/sim.f90`):**
  - **Weather Sonde & 24-Hour Numerical Forecast (`/api/probe`):** Surface pressure (hPa), temperature & Magnus dew point (°C), wind speed (m/s, knots, Beaufort scale, compass rose), relative humidity, CAPE storm risk index, Air Quality Index (AQI), biome classification, and an 8-step (+3h to +24h) numerical point forecast.
  - **Vertical Tropospheric Cross-Section & Zonal Mean (`/api/cross_section`):** 0–16 km vertical atmospheric slice computing Lifted Condensation Level (LCL) cloud base/top, $0^\circ\text{C}$ freezing isotherm, 300 hPa Jet Stream core via the thermal wind equation, tropopause altitude, and 10-band zonal mean profile.
  - **RK4 Lagrangian Trajectory & Aviation Route Optimizer (`/api/trajectory`):** 4th-order Runge-Kutta forward integration of 3 atmospheric tracers (1000 hPa Surface Drifter, 700 hPa Weather Balloon, 300 hPa Stratospheric Sonde) + wind-optimal flight route solver computing tailwinds, fuel/time savings, and turbulence EDR.
  - **5-Member Perturbed Physics Ensemble & Climate Checkpoint Lab (`/api/ensemble`, `/api/snapshot`):** Evaluates hemispheric energy balance (NH vs SH), Hadley/Ferrel/Polar cells, baroclinic Rossby index, 5-member ensemble spread, and 4 in-memory Fortran state slots with spatial anomaly attribution (`ΔT`, `RMS`, `ΔP`, `ΔIce`).
- **Responsive Workstation UI (`frontend/index.html`):**
  - Desktop 3-column scientific workstation + mobile-first touch navigation (`touchstart`/`touchmove` painting).
  - 8 visualization modes + 60 FPS animated wind streamline particles, pressure isobars, velocity vectors, and live telemetry charts.

## Build & Test Instructions

```bash
# Compile Fortran engine and C HTTP server
make

# Run Fortran unit tests and API/Security integration test suite
make test
```

## API Endpoints

| Endpoint | Description |
| :--- | :--- |
| `GET /api/status` | Server health & Fortran global telemetry snapshot |
| `GET /api/state` | Current 10-layer grid (`100x100`) + Fortran telemetry without advancing time |
| `GET /api/simulate?steps=1..20` | Advance `N` physics sub-steps in Fortran and return updated state |
| `GET /api/preset?id=1..6` | Initialize planetary scenario preset `1..6` in Fortran |
| `GET /api/interact?x=..&y=..&btype=..&radius=..&val=..` | Apply interactive weather/terrain brush in Fortran |
| `GET /api/params?solar=..&coriolis=..&co2=..&diffusion=..` | Update planetary forcing parameters in Fortran |
| `GET /api/probe?x=..&y=..` | Run Fortran Weather Sonde & 24-hour numerical forecast at `(x, y)` |
| `GET /api/cross_section?y=..` | Compute 0–16 km vertical tropospheric slice & 10-band zonal mean in Fortran |
| `GET /api/trajectory?x1=..&y1=..&x2=..&y2=..` | Integrate RK4 Lagrangian trajectories & wind-optimal aviation route in Fortran |
| `GET /api/ensemble` | Run 5-member perturbed physics ensemble & circulation cell diagnostics in Fortran |
| `GET /api/snapshot?op=1..3&slot=1..4` | Save, restore, or compute spatial climate anomaly diff across 4 Fortran memory slots |
| `GET /api/telemetry` | Fetch Fortran global telemetry, cyclone tracker & time-series ring buffer |
