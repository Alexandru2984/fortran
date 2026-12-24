#!/usr/bin/env python3
"""End-to-end tests: start the server on a private port and talk to it over raw sockets.

Only the standard library is used. Groups that do not depend on each other run in
parallel, each as a different visitor (X-Real-IP), so budgets do not interfere.
"""
import concurrent.futures as cf
import json
import os
import pathlib
import re
import signal
import socket
import struct
import subprocess
import sys
import tempfile
import time
import traceback
import zlib

ROOT = pathlib.Path(__file__).resolve().parent.parent
BINARY = os.environ.get("SERVER", str(ROOT / "build" / "fortran_server"))
failures = []
passed = 0
shared = {}                                     # what the restart test looks for


def check(ok, what):
    global passed
    if ok:
        passed += 1
    else:
        failures.append(what)
        print("FAILED:", what, flush=True)


def free_port():
    with socket.socket() as s:
        s.bind(("127.0.0.1", 0))
        return s.getsockname()[1]


PORT = free_port()


def start(state, port=PORT, **extra):
    env = {**os.environ, "FORTRAN_PORT": str(port), "FORTRAN_STATE": state, "FORTRAN_STATIC": "frontend",
           "FORTRAN_WORKERS": "4", **extra}
    p = subprocess.Popen([BINARY], cwd=ROOT, env=env, stdout=subprocess.PIPE, stderr=subprocess.STDOUT, text=True)
    for _ in range(100):
        try:
            socket.create_connection(("127.0.0.1", port), 1).close()
            return p
        except OSError:
            if p.poll() is not None:
                break
            time.sleep(0.05)
    raise SystemExit("server did not start: " + (p.stdout.read() if p.poll() is not None else "timeout"))


def connect(timeout=30, port=None):
    s = socket.create_connection(("127.0.0.1", port or PORT), timeout)
    s.setsockopt(socket.IPPROTO_TCP, socket.TCP_NODELAY, 1)
    return s


def read_response(s, head_only=False):
    buf = b""
    while b"\r\n\r\n" not in buf:
        d = s.recv(65536)
        if not d:
            return None
        buf += d
    head, body = buf.split(b"\r\n\r\n", 1)
    lines = head.decode().split("\r\n")
    headers = {}
    for line in lines[1:]:
        k, v = line.split(": ", 1)
        assert k.lower() not in headers, "duplicate header " + k
        headers[k.lower()] = v
    n = 0 if head_only else int(headers["content-length"])
    while len(body) < n:
        d = s.recv(65536)
        if not d:
            break
        body += d
    return int(lines[0].split()[1]), headers, body[:n], body[n:]


def raw(data, port=None, **kw):
    with connect(port=port) as s:
        s.sendall(data)
        return read_response(s, **kw)


class Visitor:
    def __init__(self, ip, port=None):
        self.ip, self.port, self.world = ip, port, None

    def ask(self, method, path, world=True, **params):
        q = "&".join(f"{k}={v}" for k, v in params.items())
        head = [f"{method} {path}{'?' + q if q and method != 'POST' else ''} HTTP/1.1", "Host: t",
                f"X-Real-IP: {self.ip}", "Connection: close"]
        if world is True and (self.world or method == "POST"):
            head.append("X-World: " + (self.world or "none"))
        elif isinstance(world, str):
            head.append("X-World: " + world)
        body = q if method == "POST" else ""
        if method == "POST":
            head.append(f"Content-Length: {len(body)}")
        status, headers, data, _ = raw(("\r\n".join(head) + "\r\n\r\n" + body).encode(), port=self.port,
                                       head_only=method == "HEAD")
        return status, headers, data

    def get(self, path, **params):
        return self.ask("GET", path, **params)

    def post(self, path, **params):
        return self.ask("POST", path, **params)

    def new(self, scenario="earth-january", seed=7):
        status, _, body = self.ask("POST", "/api/world", world="none", scenario=scenario, seed=seed)
        assert status == 200, body
        self.world = json.loads(body)["world"]
        return self.world


def frame(data):
    assert data[:4] == b"FWX1"
    n = struct.unpack("<i", data[4:8])[0]
    meta, pos, layers = json.loads(data[8:8 + n]), 8 + n, {}
    cells = 128 * 64
    for layer in meta["layers"]:
        wide = layer["t"] == "i16"
        q = struct.unpack(f"<{cells}{'h' if wide else 'b'}", data[pos:pos + cells * (2 if wide else 1)])
        layers[layer["id"]] = [layer["a"] + layer["b"] * v for v in q]
        pos += cells * (2 if wide else 1)
    assert pos == len(data), "frame length"
    return meta, layers


def reads():
    v = Visitor("198.51.100.1")
    s, h, b = v.get("/api/health")
    check(s == 200 and json.loads(b)["status"] == "ok", "health")
    check(h.get("x-content-type-options") == "nosniff" and h.get("cache-control") == "no-store", "API headers")
    cat = json.loads(v.get("/api/catalogue")[2])
    check(len(cat["scenarios"]) == 10 and len(cat["fields"]) == 8 and len(cat["cities"]) == 24, "catalogue")
    for f in cat["fields"]:
        meta, layers = frame(v.get("/api/frame", field=f["key"])[2])
        check(meta["field"] == f["key"] and len(layers) == 4, "public frame: " + f["key"])
    check(4000 < min(layers["z"]) < max(layers["z"]) < 6500, "heights are plausible")
    check(v.get("/api/frame", field="nope")[0] == 400, "unknown field")
    p = json.loads(v.get("/api/point", lat=44.4, lon=26.1)[2])
    check(-40 < p["air"] < 35 and 0 <= p["from"] <= 360 and p["land"] > 0.5, "point report")
    check(v.get("/api/point", lat=95, lon=0)[0] == 400 and v.get("/api/point", lat=1)[0] == 400, "point validation")
    a = json.loads(v.get("/api/analysis")[2])
    check(len(a["spectrum"]["rotational"]) == 42 and len(a["zonal"]["wind"]) == 64, "analysis")
    check(abs(a["energy"]["incoming"] - 340) < 6 and 0.2 < a["energy"]["reflected"] / a["energy"]["incoming"] < 0.4,
          "energy budget")
    f = json.loads(v.get("/api/flight", lat1=51.5, lon1=-0.5, lat2=40.6, lon2=-73.8)[2])
    check(abs(f["distance_km"] - 5540) < 80 and f["best_hours"] <= f["direct_hours"] + 1e-6, "flight")
    check(v.get("/api/flight", lat1=0, lon1=0, lat2=0, lon2=180)[0] == 400, "flight between antipodes")
    check(v.get("/api/flight", lat1=10, lon1=10, lat2=10, lon2=10)[0] == 400, "flight to the same place")
    w = json.loads(v.get("/api/bulletin")[2])
    check(len(w["areas"]) == 18 and w["synopsis"].endswith("."), "bulletin")
    s, h, b = v.ask("HEAD", "/api/catalogue")
    check(s == 200 and int(h["content-length"]) > 1000, "HEAD")
    check(v.ask("DELETE", "/api/world")[0] == 405 and v.ask("OPTIONS", "/api/world")[0] == 405, "other methods")
    check(v.get("/api/nope")[0] == 404 and v.get("/api/world")[0] == 405, "unknown route, wrong method")


def images():
    v = Visitor("198.51.100.2")
    s, h, b = v.get("/api/chart.png")
    pos, idat, size = 8, b"", None
    while pos < len(b):
        n, kind = struct.unpack(">I4s", b[pos:pos + 8])
        data = b[pos + 8:pos + 8 + n]
        check(zlib.crc32(kind + data) == struct.unpack(">I", b[pos + 8 + n:pos + 12 + n])[0], f"PNG CRC of {kind}")
        if kind == b"IHDR":
            size = struct.unpack(">II", data[:8])
        if kind == b"IDAT":
            idat += data
        pos += 12 + n
    check(h["content-type"] == "image/png" and size == (1200, 625), "PNG size")
    check(len(zlib.decompress(idat)) == 625 * (1 + 3 * 1200), "PNG data inflates to every row")
    v.new()
    s, h, b = v.post("/api/film.gif", field="synoptic")
    check(s == 200 and h["content-type"] == "image/gif" and len(b) < 4_000_000, "film")
    frames, w, hgt = gif_frames(b)
    check(frames == 19 and (w, hgt) == (600, 290), f"GIF decodes to 19 full frames ({frames}, {w}x{hgt})")


def gif_frames(b):
    """Decode every frame with a plain LZW decoder and count the pixels."""
    w, h = struct.unpack("<HH", b[6:10])
    pos, frames = 13 + 768, 0
    while b[pos] != 0x3B:
        if b[pos] == 0x21:
            pos += 2
            while b[pos]:
                pos += 1 + b[pos]
            pos += 1
            continue
        assert b[pos] == 0x2C
        fw, fh = struct.unpack("<HH", b[pos + 5:pos + 9])
        pos += 11
        data = bytearray()
        while b[pos]:
            data += b[pos + 1:pos + 1 + b[pos]]
            pos += 1 + b[pos]
        pos += 1
        length, acc, nbits, width, prev, count = {}, 0, 0, 9, None, 0
        nxt = 258
        for byte in data:
            acc |= byte << nbits
            nbits += 8
            if nbits < width:
                continue
            code = acc & ((1 << width) - 1)
            acc >>= width
            nbits -= width
            if code == 256:
                length, width, nxt, prev = {}, 9, 258, None
                continue
            if code == 257:
                break
            n = 1 if code < 256 else length.get(code, (length.get(prev, 1) + 1) if code == nxt else None)
            assert n is not None, "bad LZW code"
            count += n
            if prev is not None and nxt < 4096:
                length[nxt] = length.get(prev, 1) + 1
                nxt += 1
                if nxt == 1 << width and width < 12:
                    width += 1
            prev = code
        assert count == fw * fh, (count, fw * fh)
        frames += 1
    return frames, w, h


def planets():
    a, b = Visitor("198.51.100.3"), Visitor("198.51.100.4")
    a.new("earth-january", 1)
    b.new("mars", 1)
    fa, fb = frame(a.post("/api/world/step", n=2)[2])[0], frame(b.get("/api/frame")[2])[0]
    check(fa["scenario"] == "earth-january" and fa["tick"] == 2, "own planet steps")
    check(fb["scenario"] == "mars" and fb["tick"] == 0, "another visitor's planet is untouched")
    check(frame(b.ask("GET", "/api/frame", world=False)[2])[0]["scenario"].startswith("earth"), "no token: public planet")

    c = Visitor("198.51.100.5")
    c.new("typhoon", 99)
    x = frame(c.post("/api/world/step", n=6)[2])[1]["z"]
    c.new("typhoon", 99)
    check(x == frame(c.post("/api/world/step", n=6)[2])[1]["z"], "same seed, same weather")
    c.new("typhoon", 100)
    check(x != frame(c.post("/api/world/step", n=6)[2])[1]["z"], "other seed, other weather")

    for tool in ("low", "high", "jet", "heat", "cold", "wet", "dry", "raise", "sink", "volcano", "ice"):
        s, _, d = a.post("/api/world/brush", tool=tool, lat=50, lon=-160, radius=1200, strength=0.7)
        check(s == 200, "brush " + tool)
    for lat, lon in ((90, 0), (-90, 180), (0, -180)):
        check(a.post("/api/world/brush", tool="low", lat=lat, lon=lon, radius=20000, strength=1)[0] == 200, "brush at the edge")
    check(a.post("/api/world/brush", tool="nuke", lat=0, lon=0)[0] == 400, "unknown brush")
    check(a.post("/api/world/brush", tool="low", lat=0, lon=0, radius=1)[0] == 400, "tiny brush")
    d = json.loads(a.post("/api/world/dials", co2=1120, rotation=0.5, decl=-10)[2])
    check(d["co2"] == 1120 and d["rotation"] == 0.5 and d["decl"] == -10 and d["sun"] == 1, "dials")
    check(a.post("/api/world/dials", rotation=99)[0] == 400, "dial out of range")
    check(json.loads(a.get("/api/point", lat=1, lon=1)[2])["lat"] == 1, "point on a private planet")
    a.post("/api/world/pin", lat=44.4, lon=26.1)
    m, z = frame(a.post("/api/world/step", n=24)[2])
    check(m["dials"]["co2"] == 1120 and all(-1e5 < v < 1e5 for v in z["z"]), "planet survives extreme dials and brushes")
    p = json.loads(a.get("/api/point")[2])
    check(len(p["history"]["air"]) == 25 and p["lat"] == 44.4, "barograph records every hour")
    check(json.loads(a.post("/api/world/balloon", lat=30, lon=0)[2])["id"] > 0, "balloon")
    m, _ = frame(a.post("/api/world/step", n=12)[2])
    check(m["balloons"][0]["km"] > 100, "balloon drifts")

    b.new("earth-january", 5)
    b.post("/api/world/butterfly", lat=40, lon=-60)
    r1 = frame(b.post("/api/world/step", n=24)[2])[0]["twin_rms"]
    for _ in range(15):
        m = frame(b.post("/api/world/step", n=24)[2])[0]
    check(0 < r1 < 5 and m["twin_rms"] > 3 * r1, f"the butterfly matters ({r1} m, then {m['twin_rms']} m)")
    b.post("/api/world/butterfly", off=1)
    check("twin_rms" not in frame(b.get("/api/frame")[2])[0], "butterfly off")
    for scenario, absent in (("mars", {"rain", "ice", "dew"}), ("jupiter", {"rain", "air", "surface"})):
        b.new(scenario, 5)
        p = json.loads(b.get("/api/point", lat=10, lon=20)[2])
        check(not absent & p.keys() and {"wind", "height", "ash"} <= p.keys(), f"{scenario} reports only what it has")
    s, _, t = a.get("/api/terrain")
    check(s == 200 and t[:4] == b"FWX1", "terrain")


def scenarios():
    keys = [s["key"] for s in json.loads(Visitor("198.51.100.6").get("/api/catalogue")[2])["scenarios"]]

    def one(k):
        v = Visitor(f"198.51.101.{keys.index(k) + 1}")
        v.new(k)
        m, z = frame(v.post("/api/world/step", n=12)[2])
        return k, m["scenario"] == k and all(-1e5 < x < 1e5 for x in z["z"])
    with cf.ThreadPoolExecutor(3) as pool:
        for k, ok in pool.map(one, keys):
            check(ok, "scenario runs: " + k)


def missions():
    a, b = Visitor("198.51.104.1"), Visitor("198.51.104.2")
    known = json.loads(a.get("/api/catalogue")[2])["missions"]
    keys = [m["key"] for m in known]
    check(len(keys) == len(set(keys)) == 7 and all(m["title"] and m["brief"] and 0 < m["par"] <= m["moves"] for m in known), "missions are listed")
    records = lambda: {r["key"]: r for r in json.loads(a.get("/api/missions")[2])}
    check(list(records()) == keys and records()["typhoon"]["played"] == 0, "mission records start empty")

    def begin(v, key):
        s, _, d = v.ask("POST", "/api/world", world="none", scenario="mission", id=key)
        assert s == 200, d
        v.world = json.loads(d)["world"]
        return frame(v.get("/api/frame")[2])

    def refused(v, path, why, **params):
        s, _, d = v.post(path, **params)
        return s == 403 and json.loads(d)["error"] == why

    for bad in ("", "nonsense", "typhoon%20", "x" * 200):
        check(a.ask("POST", "/api/world", world="none", scenario="mission", id=bad)[0] == 400, "unknown mission: " + bad[:20])
    m, z = begin(a, "typhoon")
    check(begin(b, "typhoon") == (m, z), "a mission starts the same for everybody")
    check(m["mission"]["state"] == "running" and m["mission"]["moves"] == m["mission"]["hour"] == 0, "a mission starts at zero")
    check(refused(a, "/api/world/brush", "mission", tool="volcano", lat=1, lon=1), "a tool that is not part of the mission")
    check(refused(a, "/api/world/brush", "mission", tool="low", lat=1, lon=1, radius=1600), "a brush too large for the mission")
    check(refused(a, "/api/world/balloon", "mission", lat=1, lon=1), "a balloon that is not part of the mission")
    check(refused(a, "/api/world/dials", "mission", sun=1.2), "dials are fixed during a mission")
    check(refused(a, "/api/world/butterfly", "mission", lat=1, lon=1), "no butterfly during a mission")
    check(frame(a.get("/api/frame")[2]) == (m, z), "refused moves change nothing")
    a.post("/api/world/step", n=6)
    m = frame(a.post("/api/world/brush", tool="low", lat=29.5, lon=143.4, radius=1138, strength=1)[2])[0]["mission"]
    check(m["moves"] == 1 and m["hour"] == 6, "a move is counted")
    for _ in range(5):
        m = frame(a.post("/api/world/step", n=24)[2])[0]["mission"]
    check(m["state"] == "won" and m["hour"] == 120 and m["value"] < 40, f"the typhoon can be turned away ({m})")
    check(a.post("/api/world/brush", tool="volcano", lat=1, lon=1)[0] == 200 and a.post("/api/world/dials", sun=1.2)[0] == 200, "the planet is free afterwards")
    m = frame(a.get("/api/frame")[2])[0]["mission"]
    check(m["state"] == "won" and m["moves"] == 1, "moves after the end do not count")
    for _ in range(5):
        m = frame(b.post("/api/world/step", n=24)[2])[0]["mission"]
    check(m["state"] == "lost" and m["value"] > 40 and m["hour"] < 120, f"the typhoon hits when nobody acts ({m})")
    check(records()["typhoon"] == {"key": "typhoon", "played": 2, "won": 1, "best": 1}, "mission records")

    begin(a, "london")
    for k in range(3):
        check(a.post("/api/world/brush", tool="high", lat=-60, lon=100 + k, radius=500, strength=0.1)[0] == 200, "a move")
    check(refused(a, "/api/world/brush", "moves", tool="high", lat=-60, lon=100, radius=500), "no moves are left")
    begin(b, "balloon")
    check(b.post("/api/world/balloon", lat=50, lon=90)[0] == 200 and refused(b, "/api/world/balloon", "mission", lat=50, lon=90), "one balloon only")
    check(begin(a, "london")[0]["mission"]["moves"] == 0, "a mission can be started over")
    a.new("mars", 1)
    check("mission" not in frame(a.get("/api/frame")[2])[0], "other planets have no mission")
    shared["missions"] = records()


def forecast():
    v = Visitor("198.51.100.7")
    v.new()
    s, _, d = v.post("/api/forecast", lat=44, lon=26, days=2, members=4)
    n = struct.unpack("<i", d[4:8])[0]
    m = json.loads(d[8:8 + n])
    check(s == 200 and m["members"] == 4 and len(m["plume"]["air"]) == 4 and len(m["plume"]["air"][0]) == 9, "ensemble")
    check(all(-60 < v < 45 for p in m["plume"]["air"] for v in p) and any(m["plume"]["air"][0])
          and m["plume"]["air"][0] != m["plume"]["air"][1], "plumes hold real and different values")
    check(m["growth"][0] == 0 and m["growth"][-1] > m["growth"][1] > 0, "ensemble spread grows")
    check(v.post("/api/forecast", lat=44, lon=26, days=99)[0] == 400, "forecast validation")
    check(frame(v.get("/api/frame")[2])[0]["tick"] == 0, "a forecast does not move the planet")


def daily():
    v = Visitor("198.51.100.8")
    for _ in range(300):
        s, _, d = v.get("/api/daily")
        if s == 200:
            break
        time.sleep(0.1)
    d = json.loads(d)
    check(s == 200 and d["frames"] == 9 and len(d["lat"]) == 9, "daily challenge")
    check("key" not in d and "persistence_km" not in d, "the daily page does not leak the answer")
    check(frame(v.get("/api/daily/frame", n=9)[2])[0]["tick"] > 0, "daily frame")
    check(v.get("/api/daily/frame", n=10)[0] == 403, "future frames are closed")
    check(v.get("/api/daily/frame", n=10, key="0" * 32)[0] == 403, "wrong key")
    g = json.loads(v.post("/api/daily/guess", lat=d["lat"][-1], lon=d["lon"][-1])[2])
    check(g["counted"] == 1 and g["km"] > 500 and len(g["lat"]) == 21 and sum(g["histogram"]) == g["guesses"], "guess")
    again = json.loads(v.post("/api/daily/guess", lat=g["lat"][-1], lon=g["lon"][-1])[2])
    check(again["counted"] == 0 and again["km"] < 60 and again["guesses"] == g["guesses"], "second guess is not counted")
    check(v.get("/api/daily/frame", n=21, key=g["key"])[0] == 200, "future opens after the guess")
    # The board: the first forecast of each visitor, best first, ten places, names only by number.
    lat, lon = g["lat"][-1], g["lon"][-1]
    ranks = []
    for k in range(12):
        ranks.append(json.loads(Visitor(f"198.51.103.{k}").post("/api/daily/guess", lat=max(-89, lat - 12 + k), lon=lon, name=k)[2]))
    top = json.loads(v.get("/api/daily")[2])["top"]
    km = [t["km"] for t in top]
    check(len(top) == 10 and km == sorted(km) and km[0] == ranks[11]["km"], f"board is sorted: {km}")
    check([r["rank"] for r in ranks[1:]] == [1] * 11 and ranks[11]["name"] == "Able Cumulus" == top[0]["name"], "rank and name")
    check(again["rank"] == 0 and again["km"] not in km[:1], "a repeated guess stays off the board")
    for bad in ("-1", "2304", "Bob", "1.5", "%3Cb%3E"):
        check(Visitor("198.51.104.1").post("/api/daily/guess", lat=1, lon=1, name=bad)[0] == 400, "name must be a number: " + bad)
    shared["top"] = top


def sharing():
    a = Visitor("198.51.105.1")
    a.new("typhoon", 11)
    a.post("/api/world/step", n=6)
    a.post("/api/world/brush", tool="raise", lat=40, lon=-40, radius=1500)
    s, _, b = a.post("/api/share")
    card = json.loads(b)
    check(s == 200 and re.fullmatch(r"[0-9a-f]{12}", card["id"]) and card["path"] == "/p/" + card["id"], "share")
    own = a.post("/api/world/step", n=12, field="temp")[2]
    copies = []
    for k in (2, 3):
        c = Visitor(f"198.51.105.{k}")
        c.new("card&id=" + card["id"])
        copies.append(c.post("/api/world/step", n=12, field="temp")[2])
    check(copies[0] == copies[1] == own, "every copy of a shared planet has the same future")
    s, h, page = a.get(card["path"])
    page = page.decode()
    check(s == 200 and h["content-type"].startswith("text/html") and "unsafe" not in h["content-security-policy"], "card page")
    check(f'/api/card.png?id={card["id"]}"' in page and f'href="/?card={card["id"]}"' in page and "Typhoon season" in page
          and "noindex" in page and ", ," not in page and page.count("<h1>") == 1, "card page content")
    s, h, b = a.get("/api/card.png", id=card["id"])
    check(s == 200 and b[:8] == b"\x89PNG\r\n\x1a\n" and h["cache-control"].startswith("public"), "card chart")
    for bad in ("", "0" * 12, card["id"][:-1], card["id"] + "0", "card-0001", "..%2flive", "*" * 12):
        s, h, b = a.get("/p/" + bad)
        check(s == 404 and h["content-type"].startswith("text/html") and b"is gone" in b, "unknown card page: " + bad)
        check(a.get("/api/card.png", id=bad)[0] == 404, "unknown card chart: " + bad)
        check(a.ask("POST", "/api/world", world="none", scenario="card", id=bad)[0] == 404, "unknown card: " + bad)
    check(a.get("/p/../../etc/passwd")[0] == 404 and a.ask("POST", card["path"])[0] == 405, "card routes")
    check(a.ask("POST", "/api/share", world=False)[0] == 403 and a.get("/api/share")[0] == 405, "sharing needs POST and the header")
    check(a.ask("POST", "/api/share", world="0" * 32)[0] == 410, "an unknown planet cannot be shared")
    p = Visitor("198.51.105.4")
    codes = [p.post("/api/share")[0] for _ in range(11)]
    check(codes == [200] * 10 + [429], f"ten cards a day, also of the public planet: {codes}")
    shared["card"] = card


def languages():
    v = Visitor("198.51.106.1")
    en, ro = (json.loads(v.get("/api/catalogue", lang=k)[2]) for k in ("en", "ro"))
    check(json.loads(v.get("/api/catalogue")[2]) == en, "English is the default")
    words = {"scenarios": ("title", "blurb"), "missions": ("title", "brief", "place"), "cities": ("name",)}
    for kind, texts in words.items():
        bare = [[{k: x for k, x in e.items() if k not in texts} for e in c[kind]] for c in (en, ro)]
        check(bare[0] == bare[1] and all(e.get(t) or t == "place" for e in ro[kind] for t in texts), f"{kind} in Romanian")
    titles = [s["title"] for s in ro["scenarios"]]
    check(titles[0] == "Pământ, ianuarie" and ro["cities"][0]["name"] == "București", f"Romanian letters: {titles[0]}")
    v.new("typhoon", 5)
    v.post("/api/world/step", n=6)
    a, b = (json.loads(v.get("/api/bulletin", lang=k)[2]) for k in ("en", "ro"))
    check([(x["lat"], x["lon"]) for x in a["areas"]] == [(x["lat"], x["lon"]) for x in b["areas"]]
          and [w["force"] for w in a["warnings"]] == [w["force"] for w in b["warnings"]], "both bulletins tell the same weather")
    where = [re.findall(p, x["synopsis"]) for p, x in ((r"\b(\d+) (?:north|south) (\d+) (?:east|west)\b", a),
                                                        (r"\b(\d+)° (?:nord|sud) (\d+)° (?:est|vest)\b", b))]
    check(where[0] == where[1] and len(where[0]) > 1, f"positions in the synopsis: {a['synopsis']} / {b['synopsis']}")
    text = " ".join([b["issued"], b["synopsis"], *(x["text"] for x in b["areas"])])
    check(b["issued"].startswith("Emis de Fortran la ora ") and not re.search(
        r"\b(later|good|poor|moderate|fair|rain|showers|High|Low|north|south|west|gale|moving|Visibility)\b", text), "Romanian bulletin: " + text)
    public = [json.loads(v.ask("GET", "/api/bulletin", world=False, lang=k)[2])["issued"] for k in ("ro", "en", "ro")]
    check(public[0] == public[2] and public[1].startswith("Issued"), f"the public bulletin is kept once per language: {public}")
    charts = [v.ask("GET", "/api/chart.png", world=False, lang=k)[2] for k in ("ro", "en", "ro")]
    check(charts[0] == charts[2] != charts[1] and charts[0][:4] == b"\x89PNG", "the public chart is kept once per language")
    check(v.get("/api/chart.png", lang="ro", field="ice")[2] != v.get("/api/chart.png", field="ice")[2], "own chart in Romanian")
    for path in ("catalogue", "bulletin", "chart.png"):
        check(v.get("/api/" + path, lang="xx")[0] == 400, f"unknown language: {path}")
    card = json.loads(v.post("/api/share")[2])
    s, h, page = v.get("/ro" + card["path"])
    page = page.decode()
    check(s == 200 and '<html lang="ro">' in page and "Sezonul taifunurilor" in page and f'href="/ro/?card={card["id"]}"' in page
          and f'id={card["id"]}&amp;lang=ro"' in page and f'href="{card["path"]}" lang="en"' in page and page.count("<h1>") == 1,
          "Romanian card page")
    check(f'href="/ro{card["path"]}" lang="ro"' in v.get(card["path"])[2].decode(), "card page links to the Romanian one")
    check(v.get("/api/card.png", id=card["id"], lang="ro")[2] != v.get("/api/card.png", id=card["id"])[2], "card chart in Romanian")
    s, h, b = v.get("/ro/p/000000000000")
    check(s == 404 and "nu mai există" in b.decode(), "unknown card in Romanian")
    with cf.ThreadPoolExecutor(8) as pool:              # pages of different lengths at the same moment
        answers = list(pool.map(lambda n: Visitor(f"198.51.107.{n}").get("/ro/p/0" if n % 2 else "/p/0")[2], range(160)))
    check(len(set(answers[::2])) == 1 == len(set(answers[1::2])), "requests at the same time do not mix their texts")
    check(v.get("/ro/p/../../etc/passwd")[0] == 404 and v.ask("POST", "/ro" + card["path"])[0] == 405, "Romanian card routes")
    for path, words in (("/ro/", "Planeta publică"), ("/ro/scenarii", "Zece planete"), ("/ro/cum-functioneaza", "Cum se face vremea")):
        s, h, b = v.get(path)
        check(s == 200 and words in b.decode(), "page " + path)
    for path in ("/", "/ro/", "/widget", "/ro/widget", "/nope", "/ro/p/0", "/embed", "/ro/embed", "/embed.html", "/embed/", "/js/embed.js"):
        policy, open_to_all = v.get(path)[1]["content-security-policy"], path in ("/embed", "/ro/embed", "/embed.html")
        check(("frame-ancestors 'none'" in policy) != open_to_all, f"{path}: only the live map may be framed by other sites")
    check([v.get(p)[0] for p in ("/ro/nope", "/nope")] == [404, 404] and "marginea hărții" in v.get("/ro/nope")[2].decode(), "wrong address")


def protocol():
    ip = b"X-Real-IP: 198.51.100.9\r\n"
    get = b"GET /api/health HTTP/1.1\r\nHost: t\r\n" + ip + b"\r\n"
    with connect() as s:                                   # one byte at a time
        for k in range(len(get)):
            s.sendall(get[k:k + 1])
            if k % 16 == 0:
                time.sleep(0.002)
        r = read_response(s)
        check(r[0] == 200, "request in many packets")
        s.sendall(get + get + get)                         # keep-alive and pipelining
        rest = b""
        count = 0
        while count < 3:
            rest += s.recv(65536)
            count = rest.count(b"HTTP/1.1 200 OK")
        check(count == 3, "pipelined requests")
    for what, data, want in (
            ("both length and chunked", b"POST /api/world HTTP/1.1\r\nHost: t\r\nContent-Length: 4\r\nTransfer-Encoding: chunked\r\n\r\n0\r\n\r\n", 501),
            ("garbage", b"\x16\x03\x01\x02\x00\x01\x00\r\n\r\n", 400),
            ("header bomb", b"GET / HTTP/1.1\r\n" + b"A: b\r\n" * 2000, 431),
            ("null in path", b"GET /api/\x00 HTTP/1.1\r\nHost: t\r\n\r\n", 400),
            ("large body", b"POST /api/world HTTP/1.1\r\nHost: t\r\nContent-Length: 50000\r\n\r\n", 413)):
        s, h, _, _ = raw(data)
        check(s == want and h["connection"] == "close", f"{what}: {s}")
    v = Visitor("198.51.100.9")
    check(v.ask("POST", "/api/world", world=False, scenario="mars")[0] == 403, "form from another site is refused")
    check(v.ask("POST", "/api/world/step", world="0" * 32)[0] == 410, "unknown planet")
    check(v.ask("POST", "/api/world/step", world="none")[0] == 410, "the public planet cannot be stepped")
    check(v.ask("POST", "/api/world/brush", world="none", tool="low", lat=0, lon=0)[0] == 410, "nor painted on")
    for path in ("/../Makefile", "/..%2fMakefile", "/.git/HEAD", "/%2e%2e/README.md", "//etc/passwd", "/data/../../Makefile"):
        check(v.get(path)[0] == 404, "traversal: " + path)
    s, h, b = v.get("/")
    check(s == 200 and h["content-type"].startswith("text/html") and "unsafe" not in h["content-security-policy"], "site")
    check(v.get("/no-such-page")[0] == 404, "missing page is a real 404")


def exhaustion():
    """A second server with a tiny budget: idle connections, slow ones and a greedy visitor."""
    port = free_port()
    with tempfile.TemporaryDirectory() as state:
        p = start(state, port, FORTRAN_BUDGET="1.5")
        idle = []
        try:
            for _ in range(300):
                idle.append(connect(port=port))
            for s in idle[250:]:
                s.sendall(b"GET /api/health HTTP/1.1\r\nHost: t\r\nX-Slow: ")
            t = time.time()
            ok = all(Visitor(f"198.51.102.{k}", port).get("/api/health")[0] == 200 for k in range(20))
            check(ok and time.time() - t < 5, f"idle connections do not lock others out ({time.time() - t:.1f} s)")
            for s in idle:
                s.close()
            greedy = [Visitor("198.51.100.11", port) for _ in range(3)]     # one planet alone may cost less than what is refilled
            for g in greedy:
                g.new()
            seen, codes = set(), set()
            for _ in range(60):
                with cf.ThreadPoolExecutor(9) as pool:
                    answers = [j.result() for j in [pool.submit(greedy[k % 3].post, "/api/world/step", n=24) for k in range(9)]]
                seen |= {a[0] for a in answers}
                codes |= {json.loads(a[2])["error"] for a in answers if a[0] == 429}
                if "budget" in codes:
                    break
            check("budget" in codes and seen <= {200, 409, 429}, f"compute budget runs out politely: {seen} {codes}")
            v = Visitor("198.51.100.12", port)
            check(v.get("/api/health")[0] == 200, "others keep working")
            with cf.ThreadPoolExecutor(12) as pool:
                got = [j.result()[0] for j in [pool.submit(v.get, "/api/frame", field="temp") for _ in range(12)]]
            check(got == [200] * 12, f"a burst from one page is queued, not refused: {got}")
            v = Visitor("198.51.100.13", port)
            tokens = [v.new() for _ in range(4)]
            check([v.ask("GET", "/api/frame", world=x)[0] for x in tokens] == [410, 200, 200, 200], "planets per visitor")
        finally:
            p.kill()
            p.communicate()


def restart(p, state):
    """SIGTERM stops cleanly and the public planet continues where it was."""
    before = json.loads(Visitor("198.51.100.14").get("/api/health")[2])["live_tick"]
    t = time.time()
    p.send_signal(signal.SIGTERM)
    out = p.communicate(timeout=20)[0]
    check(p.returncode == 0 and "stopped" in out and time.time() - t < 8, f"clean stop ({p.returncode}, {out[-300:]!r})")
    q = start(state)
    v = Visitor("198.51.100.15")
    check(v.get(shared["card"]["path"])[0] == 200, "shared planets survive a restart")
    for _ in range(300):
        s, _, d = v.get("/api/daily")
        if s == 200:
            break
        time.sleep(0.1)
    check(json.loads(d).get("top") == shared["top"], "the board survives a restart")
    check({r["key"]: r for r in json.loads(v.get("/api/missions")[2])} == shared["missions"], "mission records survive a restart")
    g = json.loads(Visitor("198.51.103.3").post("/api/daily/guess", lat=10, lon=10)[2])
    check(g["counted"] == 0, "a restart does not give a second try")
    after = json.loads(Visitor("198.51.100.14").get("/api/health")[2])["live_tick"]
    check(before <= after <= before + 10 and after > 0, f"public planet persists ({before}, {after})")
    q.send_signal(signal.SIGTERM)
    q.communicate(timeout=20)
    # Broken configuration must fail loudly.
    for env in ({"FORTRAN_PORT": "0"}, {"FORTRAN_BIND_ADDR": "localhost"}, {"FORTRAN_LIBRARY": "/nonexistent"}):
        r = subprocess.run([BINARY], cwd=ROOT, env={**os.environ, "FORTRAN_PORT": str(PORT), **env}, capture_output=True,
                           text=True, timeout=20)
        check(r.returncode != 0 and "error:" in r.stderr, f"bad configuration: {env}")


def main():
    t = time.time()
    with tempfile.TemporaryDirectory() as state:
        p = start(state)
        try:
            groups = (exhaustion, reads, images, planets, scenarios, missions, forecast, daily, sharing, languages, protocol)
            with cf.ThreadPoolExecutor(4) as pool:
                for g, job in [(g, pool.submit(g)) for g in groups]:
                    try:
                        job.result()
                    except Exception:
                        check(False, g.__name__ + "\n" + traceback.format_exc())
            restart(p, state)
        finally:
            if p.poll() is None:
                p.kill()
                print(p.communicate()[0][-2000:])
    print(f"http: {passed} of {passed + len(failures)} checks passed in {time.time() - t:.0f} s")
    sys.exit(bool(failures))


main()
