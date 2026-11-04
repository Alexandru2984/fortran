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

echo "4. Verifying all 6 Fortran Scenario Presets & Telemetry..."
for p in 1 2 3 4 5 6; do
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

echo "=== [API & SECURITY TEST SUITE] ALL CHECKS PASSED ==="
