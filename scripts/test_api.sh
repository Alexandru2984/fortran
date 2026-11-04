#!/usr/bin/env bash
set -euo pipefail

PORT="${FORTRAN_TEST_PORT:-18089}"
BASE_URL="http://127.0.0.1:${PORT}"

echo "=== [API & SECURITY TEST SUITE] Starting temporary server on port ${PORT} ==="
FORTRAN_PORT="${PORT}" ./build/fortran_server >/dev/null 2>&1 &
SERVER_PID=$!
trap 'kill ${SERVER_PID} 2>/dev/null || true' EXIT

sleep 0.5

echo "1. Verifying /api/status & security headers..."
HEADERS=$(curl -s -D - -o /dev/null "${BASE_URL}/api/status")
echo "${HEADERS}" | grep -qi "X-Content-Type-Options: nosniff"
echo "${HEADERS}" | grep -qi "X-Frame-Options: DENY"
echo "${HEADERS}" | grep -qi "Cache-Control: no-store"
if echo "${HEADERS}" | grep -qi "Access-Control-Allow-Origin: \*"; then
    echo "FAIL: Wildcard CORS header still present"
    exit 1
fi

echo "2. Verifying Cross-Site Request Forgery (Sec-Fetch-Site: cross-site) blocking..."
CSRF_CODE=$(curl -s -o /dev/null -w "%{http_code}" -H "Sec-Fetch-Site: cross-site" "${BASE_URL}/api/reset")
if [ "${CSRF_CODE}" != "403" ]; then
    echo "FAIL: Expected 403 for cross-site request, got ${CSRF_CODE}"
    exit 1
fi

echo "3. Verifying HTTP Method restriction (DELETE -> 405)..."
METHOD_CODE=$(curl -s -o /dev/null -w "%{http_code}" -X DELETE "${BASE_URL}/api/reset")
if [ "${METHOD_CODE}" != "405" ]; then
    echo "FAIL: Expected 405 for DELETE method, got ${METHOD_CODE}"
    exit 1
fi

echo "4. Verifying all 8 Fortran Scenario Presets & Telemetry..."
for p in 1 2 3 4 5 6 7 8; do
    curl -sf "${BASE_URL}/api/preset?id=${p}" | grep -q "\"preset\":${p}"
done

echo "5. Verifying Fortran Weather Sonde 24h numerical forecast (/api/probe)..."
curl -sf "${BASE_URL}/api/probe?x=55&y=42" | python3 -c "
import sys, json
d = json.load(sys.stdin)
assert d['x'] == 55 and d['y'] == 42
assert len(d['forecast_24h']['temp_c']) == 8
assert len(d['forecast_24h']['pressure_hpa']) == 8
assert 'biome' in d and 'cape_risk' in d
"

echo "6. Verifying multi-step Fortran simulation & 10-layer snapshot (/api/simulate?steps=4)..."
curl -sf "${BASE_URL}/api/simulate?steps=4" | python3 -c "
import sys, json
d = json.load(sys.stdin)
for k in ['h','u','v','t','q','z','rain','ice','aero','vort']:
    assert k in d and len(d[k]) == 10000, f'Missing or invalid layer {k}'
assert d['meta']['tick'] == 4
"

echo "7. Verifying extreme parameter bounds & header injection immunity..."
curl -sf -H "User-Agent: Mozilla/5.0 x=999 y=999 val=99999" \
    "${BASE_URL}/api/interact?x=-9999&y=99999&btype=7&radius=999&val=99999" | grep -q '"interacted"'

echo "8. Verifying Fortran Vertical Cross-Section (/api/cross_section)..."
curl -sf "${BASE_URL}/api/cross_section?y=45" | python3 -c "
import sys, json
d = json.load(sys.stdin)
assert len(d['terrain_km']) == 25 and len(d['jet300_ms']) == 25
assert len(d['zonal_bands']['temp_c']) == 10
"

echo "9. Verifying Fortran RK4 Lagrangian Trajectory & Flight Route (/api/trajectory)..."
curl -sf "${BASE_URL}/api/trajectory?x1=15&y1=45&x2=85&y2=35" | python3 -c "
import sys, json
d = json.load(sys.stdin)
assert len(d['flight_route']['x']) == 12
assert len(d['trajectories']['balloon_700']['x']) == 16
assert d['distance_km'] > 0
"

echo "10. Verifying Fortran 5-Member Ensemble & Snapshot Anomaly Lab (/api/ensemble, /api/snapshot)..."
curl -sf "${BASE_URL}/api/ensemble" | python3 -c "
import sys, json
d = json.load(sys.stdin)
assert len(d['members']['temp_c']) == 5
assert 'hadley_ms' in d and 'predictability_pct' in d
"
curl -sf "${BASE_URL}/api/snapshot?op=1&slot=2" | grep -q '"action":"saved"'
curl -sf "${BASE_URL}/api/snapshot?op=3&slot=2" | grep -q '"action":"diff"'
curl -sf "${BASE_URL}/api/snapshot?op=2&slot=2" | grep -q '"action":"restored"'

echo "11. Verifying Fortran Upper-Air Skew-T Sounding (/api/sounding)..."
curl -sf "${BASE_URL}/api/sounding?x=52&y=48" | python3 -c "
import sys, json
d = json.load(sys.stdin)
assert len(d['levels']['p_hpa']) == 10 and len(d['levels']['t_env_c']) == 10
assert len(d['levels']['t_parcel_c']) == 10 and len(d['levels']['u_kts']) == 10
assert 'lcl_km' in d and 'srh_m2s2' in d and 'stp_index' in d
"

echo "12. Verifying Fortran Zonal Wavenumber DFT & Energy Budget (/api/spectrum)..."
curl -sf "${BASE_URL}/api/spectrum" | python3 -c "
import sys, json
d = json.load(sys.stdin)
assert len(d['wavenumbers']['ke']) == 12 and len(d['wavenumbers']['temp_amp']) == 12
assert 'sw_incoming_wm2' in d and 'net_imbalance_wm2' in d
"

echo "13. Verifying Fortran Global WMO/METAR Weather Stations (/api/stations)..."
curl -sf "${BASE_URL}/api/stations" | python3 -c "
import sys, json
d = json.load(sys.stdin)
assert len(d['stations']) == 8
assert 'metar' in d['stations'][0] and 'icao' in d['stations'][0]
"

echo "14. Verifying Fortran Synoptic Frontogenesis & QG-Omega (/api/dynamics)..."
curl -sf "${BASE_URL}/api/dynamics" | python3 -c "
import sys, json
d = json.load(sys.stdin)
assert 'frontogenesis_max' in d and 'pv_max_pvu' in d
assert 'cold_fronts' in d and 'warm_fronts' in d
"

echo "15. Verifying Fortran Wind & Solar Renewable Grid Optimizer (/api/renewables)..."
curl -sf "${BASE_URL}/api/renewables" | python3 -c "
import sys, json
d = json.load(sys.stdin)
assert 'wind_total_gw' in d and 'solar_total_gw' in d
assert 'optimal_wind_site' in d and 'optimal_solar_site' in d
"

echo "16. Verifying Fortran Coupled Ocean ENSO & Geoengineering Suite (/api/ocean)..."
curl -sf "${BASE_URL}/api/ocean?op=1" | python3 -c "
import sys, json
d = json.load(sys.stdin)
assert d['geo_action'] == 'SAI_STRATOSPHERIC_SHIELD'
assert len(d['thermocline_z20_m']) == 10 and 'nino34_anom_c' in d
"

echo "=== [API & SECURITY TEST SUITE] ALL CHECKS PASSED ==="
