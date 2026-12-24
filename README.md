# Fortran Weather

A whole planet's weather, computed live in Fortran, that visitors can change: drop a storm, raise a
mountain, stop the rotation, and see what the weather does. It runs at
[fortran.micutu.com](https://fortran.micutu.com), and in Romanian at
[fortran.micutu.com/ro/](https://fortran.micutu.com/ro/).

The model, the web server, the JSON, the shipping forecast and the encoders for PNG and GIF are all
Fortran, with no libraries besides the compiler's own. The browser client is plain JavaScript and WebGL 2
without a build step.

## What it does

- **A public planet** that never stops, one model hour every two seconds, with its own calendar and seasons.
- **Private planets** that start from ten scenarios (Earth in January and July, a typhoon season, a
  supervolcano, Snowball Earth, Mars, Jupiter, a tidally locked world, an ocean planet and the
  Rossby-Haurwitz test wave) or as a copy of the public one.
- **Thirteen tools and five dials:** lows, highs, jets, heat, cold, moisture, volcanoes, ice, mountains,
  balloons and a butterfly; rotation, sunlight, carbon dioxide, season and storminess.
- **Reading the weather:** contours, fronts, named storms with tracks, place reports with a recorder,
  ensemble forecasts, energy spectrum and budget, wind-aware flight routes, and a shipping forecast.
- **A daily challenge:** say where a storm will be in three days. Everybody gets the same one, and the ten best
  forecasts of the day make the board.
- **Seven missions:** turn a typhoon away, bring rain to the Sahara or a tailwind to New York, in as few moves as
  possible. The server applies the rules and measures the result.
- **Shared moments:** a link to a planet exactly as it is now. Everybody who opens it gets a copy with the same future.
- **Charts and films** drawn by the server, and an [open HTTP API](https://fortran.micutu.com/developers).
- **A live map for other sites**, put together on [the widget page](https://fortran.micutu.com/widget) and pasted as one
  line of HTML.
- **English and Romanian**, down to the shipping forecast and the letters on the charts.

## The model

One layer of air around 500 hPa on a sphere. The dry core solves the shallow-water equations in
vorticity-divergence form with spherical harmonics (T42, 128 by 64 Gaussian grid) and a semi-implicit
leapfrog step of 20 minutes. On top sit a sunlight and long-wave budget, evaporation and rain, sea ice and
snow, ash, relief, and random stirring that stands in for the storms a single layer cannot start by itself.

The core passes Williamson cases 2 and 6. Heat and water transport are corrected to conserve their global
totals. [How it works](https://fortran.micutu.com/how-it-works) explains the physics and lists what the
model gets wrong. The most important limits: one layer has no vertical structure, tropical cyclones are fed by
a rule, winter continents are too mild, and none of this is a forecast for the real Earth.

## Build and run

You need GNU Fortran 14 or later, GNU make, and Python 3 for the HTTP tests. The default build targets
x86-64-v3 processors (AVX2); use `make MARCH=x86-64` or `MARCH=native` for others.

```sh
make            # server, chart renderer and data/scenarios.bin (climates spun up once, about a minute)
make run        # http://127.0.0.1:8080
make test       # all suites
build/render jupiter vort 48 1200 jupiter.png     # draw a chart; .gif makes a film, a last `ro` Romanian labels
```

| Variable | Default | Meaning |
| --- | --- | --- |
| `FORTRAN_BIND_ADDR` | `127.0.0.1` | IPv4 address to listen on |
| `FORTRAN_PORT` | `8080` | Port |
| `FORTRAN_WORKERS` | half the cores, 2 to 6 | Compute threads |
| `FORTRAN_BUDGET` | `12` | Seconds of computing a visitor can save up |
| `FORTRAN_STATE` | `$STATE_DIRECTORY` | Directory that keeps the public planet, the board and shared planets (up to 0.5 GB); empty turns this off |
| `FORTRAN_STATIC` | empty | Serve the site from this directory (for development) |
| `FORTRAN_LIBRARY` | `data/scenarios.bin` | Scenario file |

## Layout

| Path | Content |
| --- | --- |
| `src/engine/` | Spectral transforms, dynamical core, planet physics, scenarios, missions, analysis, charts, bulletin |
| `src/server/` | POSIX bindings, HTTP parser, event loop, sessions and budgets, shared planets, API |
| `src/tools/`, `tools/` | Scenario spin-up, mission starts, chart renderer, generator of the coast and relief tables |
| `data/missions.bin` | Starting points of the missions |
| `frontend/` | The site: pages, styles, ES modules, fonts, images |
| `tests/` | Unit, dynamics, planet and HTTP suites, site checks |
| `deploy/` | nginx virtual host and systemd unit |

The server has one thread that owns all sockets and never computes, a few compute threads behind a queue that
is fair between visitors, and one thread for the public planet and the daily challenge.

## Languages

English is the default. Whatever the server writes itself (scenario and mission texts, bulletin, charts, pages of
shared planets) stands in both languages side by side in the Fortran tables and is chosen with `lang=ro`. The pages
in `frontend/ro/` are separate files with their own addresses. In the scripts every text goes through `tr()` with
the English text as its key, and `frontend/js/ro.js` holds the Romanian ones. `make test-site` fails when a text or a
message of the server has no translation, or when the two start pages stop having the same structure.

## Tests

| Command | Covers |
| --- | --- |
| `make test-units` | HTTP parser, parameters, PNG and GIF encoders, text buffer |
| `make test-dynamics` | Transforms, Williamson cases 2 and 6 |
| `make test-planet` | Climate, water and heat conservation, cyclones, extreme tool use, ensemble, flights |
| `make test-missions` | Every mission is lost by doing nothing and won by a known solution |
| `make test-http` | Every endpoint, sessions, malformed requests, slow and idle connections, budgets |
| `make test-site` | Links, metadata, translations, and nothing the content security policy forbids |

The weather is chaotic, and the climates in `data/scenarios.bin` depend on the compiler that spun them up. A
mission has to be the same puzzle everywhere, so its starting point is kept in the repository. After a change to
the model or to a mission, remake the file with `make levels` and run `make test-missions`.

CI runs all suites with gfortran 14, and runs the unit and HTTP suites again with the address and undefined
behaviour sanitizers.

Latency on a shared Xeon E5-2680 v4, one client on the loopback interface, gfortran 15.2, `-O3`:

| Request | Median | p95 | Samples |
| --- | --- | --- | --- |
| Frame of the public planet | 0.8 ms | 1.1 ms | 200 |
| One model hour and its frame | 11 ms | 14 ms | 100 |
| Chart, 1200 by 625 PNG | 360 ms | 401 ms | 8 |
| Forecast, 6 runs of 5 days | 2.2 s | 2.3 s | 8 |

## Deployment

`deploy/fortran-canary.service` runs the server as a throw-away user in a sandbox and keeps the public planet
in `/var/lib/fortran-canary`. `deploy/nginx.conf` serves `frontend/` directly and proxies `/api/`.
No page may be shown in a frame on another site except `/embed` and `/ro/embed`, the live map. Nothing can be changed
from there.

```sh
make && make test
sudo install -m 644 deploy/fortran-canary.service /etc/systemd/system/
sudo install -m 644 deploy/nginx.conf /etc/nginx/sites-available/fortran.micutu.com-canary
sudo systemctl daemon-reload && sudo systemctl restart fortran-canary
sudo nginx -t && sudo systemctl reload nginx
curl -fsS https://fortran.micutu.com/api/health
```

## Data and fonts

Relief from NOAA ETOPO5 and NASA MOLA, coastlines from Natural Earth, all in the public domain. The typefaces
Archivo and B612 Mono are under the SIL Open Font License.
