#!/usr/bin/env python3
"""Static checks of the pages: links, metadata, and nothing the content security policy forbids."""
import json
import re
import sys
from html.parser import HTMLParser
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent / "frontend"
SITE = "https://fortran.micutu.com"
# The same page in English and in Romanian. The API description exists in English only.
PAIRS = {"/": "/ro/", "/how-it-works": "/ro/cum-functioneaza", "/scenarios": "/ro/scenarii",
         "/widget": "/ro/widget"}
FRAMES = {"/embed": "/ro/embed"}          # the map inside pages of other sites, not a page of its own
VOID = {"area", "base", "br", "col", "embed", "hr", "img", "input", "link", "meta", "source", "track", "wbr"}
problems, count = [], 0


def check(ok, what):
    global count
    count += 1
    if not ok:
        problems.append(what)


class Page(HTMLParser):
    def __init__(self, path):
        super().__init__(convert_charrefs=True)
        self.tags, self.stack, self.ids, self.text, self.name = [], [], [], {}, path.name
        self.feed(path.read_text(encoding="utf-8"))
        check(not self.stack, f"{self.name}: unclosed {self.stack}")

    def handle_starttag(self, tag, attrs):
        a = dict(attrs)
        self.tags.append((tag, a))
        if "id" in a:
            self.ids.append(a["id"])
        if tag not in VOID:
            self.stack.append(tag)

    def handle_startendtag(self, tag, attrs):
        self.tags.append((tag, dict(attrs)))

    def handle_endtag(self, tag):
        if tag in VOID:
            return
        check(self.stack and self.stack[-1] == tag, f"{self.name}: </{tag}> closes {self.stack[-1:]}")
        if tag in self.stack:
            while self.stack.pop() != tag:
                pass

    def handle_data(self, data):
        if self.stack:
            self.text[self.stack[-1]] = self.text.get(self.stack[-1], "") + data

    def all(self, tag, **want):
        return [a for t, a in self.tags if t == tag and all(a.get(k) == v for k, v in want.items())]


def exists(url):
    path = re.split(r"[?#]", url)[0]
    if path.startswith("/api/"):
        return True
    if path.endswith("/"):
        path += "index.html"
    f = ROOT / path.lstrip("/")
    return f.is_file() or f.with_name(f.name + ".html").is_file()


def address(name):
    return "/" + name.removesuffix("index")


pages = {str(p.relative_to(ROOT).with_suffix("")): Page(p) for p in sorted([*ROOT.glob("*.html"), *ROOT.glob("ro/*.html")])}
titles, descriptions = set(), set()
for name, page in pages.items():
    title = page.text.get("title", "")
    description = (page.all("meta", name="description") or [{}])[0].get("content", "")
    check(10 < len(title) <= 70 and title not in titles, f"{name}: title of {len(title)} characters")
    check(20 < len(description) <= 185 and description not in descriptions, f"{name}: description of {len(description)} characters")
    titles.add(title), descriptions.add(description)
    check(len(page.all("h1")) == 1, f"{name}: one h1")
    lang = "ro" if name.startswith("ro/") else "en"
    check(page.all("html", lang=lang) and page.all("meta", name="viewport"), f"{name}: lang and viewport")
    check(len(page.ids) == len(set(page.ids)), f"{name}: duplicate ids")
    unlisted = name.endswith(("404", "embed"))
    check(bool(page.all("meta", name="robots", content="noindex")) == unlisted, f"{name}: robots")
    if not unlisted:
        want = SITE + address(name)
        check([a.get("href") for a in page.all("link", rel="canonical")] == [want], f"{name}: canonical")
        check(page.all("meta", property="og:url", content=want) and page.all("meta", property="og:image"), f"{name}: Open Graph")
        json.loads(page.text["script"])
        pair = next((p for p in PAIRS.items() if address(name) in p), None)
        links = {a["hreflang"]: a["href"] for a in page.all("link", rel="alternate")}
        check(links == ({"en": SITE + pair[0], "ro": SITE + pair[1], "x-default": SITE + pair[0]} if pair else {}), f"{name}: alternates")
        other = "en" if lang == "ro" else "ro"
        check(page.all("a", hreflang=other, href=pair[lang == "en"] if pair else "/ro/"), f"{name}: link to the other language")
    for tag, a in page.tags:
        check("style" not in a and not any(k.startswith("on") for k in a), f"{name}: inline style or handler on <{tag}>")
        if tag == "script":
            check("src" in a or a.get("type") == "application/ld+json", f"{name}: inline script")
        if tag == "img":
            check(a.get("alt") and a.get("width") and a.get("height"), f"{name}: image without alt or size: {a.get('src')}")
        for key in ("href", "src"):
            url = a.get(key) or ""
            if url.startswith("/"):
                check(exists(url), f"{name}: broken link {url}")
        for key in ("aria-controls", "aria-labelledby", "for"):
            if key in a:
                check(a[key] in page.ids, f"{name}: {key} points to missing #{a[key]}")

urls = re.findall(r"<loc>(.*?)</loc>", (ROOT / "sitemap.xml").read_text())
check(sorted(urls) == sorted(SITE + address(n) for n in pages if not n.endswith(("404", "embed"))), "sitemap lists every page")
for en, ro in (PAIRS | FRAMES).items():
    a, b = pages[en[1:] or "index"], pages[ro[1:] + "index" if ro.endswith("/") else ro[1:]]
    # Same elements in the same order with the same ids: whatever is added to one page is missed in the other.
    # Links may differ in number (h2, p and li may not), scripts too: only Romanian pages load the table.
    shape = [[(t, k.get("id"), k.get("value"), k.get("data-tab")) for t, k in p.tags if t not in ("a", "link", "script")] for p in (a, b)]
    check(shape[0] == shape[1], f"{ro} has another structure than {en}: {next((x for x in zip(*shape) if x[0] != x[1]), 'length')}")
for start, file in (("/", "manifest.json"), ("/ro/", "ro/manifest.json")):
    manifest = json.loads((ROOT / file).read_text())
    check(manifest["start_url"] == start and all(exists(i["src"]) for i in manifest["icons"]), file)
for sheet in ROOT.glob("*.css"):
    for url in re.findall(r"url\((/[^)]+)\)", sheet.read_text()):
        check(exists(url), f"{sheet.name}: {url}")
keys, plurals = set(), set()
for script in (ROOT / "js").glob("*.js"):
    source = script.read_text()
    if script.name not in ("ro.js", "lang.js"):
        keys |= set(re.findall(r"\btr\('((?:[^'\\]|\\.)*)'", source))
        # The text of a call must be written out, or this test cannot see it. Messages of the server are checked below.
        check(len(re.findall(r"\btr\((?!')", source)) == (script.name == "net.js"), f"{script.name}: tr() without a literal text")
        check(not re.search(r"toLocale|en-GB", source), f"{script.name}: formats numbers or dates past lang.js")
        plurals |= set(re.findall(r"\bcount\([^']*?, '(\w+)'\)", source))
    for module in re.findall(r"from '\./([\w.]+)'", source):
        check((ROOT / "js" / module).is_file(), f"{script.name} imports missing {module}")
    check(not re.search(r"innerHTML|outerHTML|insertAdjacentHTML|\beval\(|new Function|document\.write", source), f"{script.name}: writes HTML from strings")

# Every text of the interface and every message of the server has a Romanian entry, and nothing else has.
table = (ROOT / "js" / "ro.js").read_text()
entries = {(a or b): c for a, b, c in re.findall(r"^  (?:'((?:[^'\\]|\\.)*)'|(\w+)): (?:'((?:[^'\\]|\\.)*)'|\{.*\}),$", table, re.M)}
server = "".join((ROOT.parent / "src" / "server" / f).read_text() for f in ("api.f90", "main.f90"))
messages = {m.replace("''", "\\'") for m in re.findall(r"call fail\([^,]+, \d+, '\w+', '((?:[^']|'')*)'\)", server)}
# What only a program of somebody else can cause; their authors read the English page.
messages -= {m for m in messages if re.search("X-World|No such|GET|buffer", m)}
check(len(keys) > 180 and len(messages) > 15 and plurals == {"move", "attempt", "hour", "day"}, f"texts found: {len(keys)}, {len(messages)}, {plurals}")
for missing in (keys | messages | {f"#{w}" for w in plurals}) - set(entries):
    check(False, f"ro.js: no entry for {missing!r}")
for unused in set(entries) - keys - messages - {f"#{w}" for w in plurals}:
    check(False, f"ro.js: nothing uses {unused!r}")
for key, value in entries.items():
    if not key.startswith("#"):
        check(sorted(re.findall(r"\{\d\}", key)) == sorted(re.findall(r"\{\d\}", value)), f"ro.js: placeholders of {key!r}")
    check(not re.search("[şţŞŢ]", value), f"ro.js: cedilla instead of comma below in {key!r}")
for script in ("index", "cum-functioneaza", "widget", "embed"):
    sources = [a["src"] for a in pages[f"ro/{script}"].all("script") if "src" in a]
    check(sources[0] == "/js/ro.js", f"ro/{script}: the table loads first")

# See say() in textbuf.f90: such a result is not safe when several threads call the function.
for source in (ROOT.parent / "src").glob("*/*.f90"):
    code = source.read_text()
    for name, result in re.findall(r"^ *(?:pure |elemental |recursive )*function (\w+)\([^)]*\) result\((\w+)\)", code, re.M):
        body = re.search(rf"function {name}\(.*?end function {name}\b", code, re.S).group(0)
        check(not re.search(rf"character\(:\)[^\n]*:: [^\n]*\b{result}\b", body), f"{source.name}: {name}() returns text of deferred length")

# nginx lets other sites show the map of the widget and nothing else, and keeps the bot check out of it.
conf = (ROOT.parent / "deploy" / "nginx.conf").read_text()
rules = re.findall(r"^map \$uri \$fortran_\w+ \{\n    default (.+);\n    ~(\S+) \"\";\n\}", conf, re.M)
check([d for d, _ in rules] == ["DENY", "\"; frame-ancestors 'none'\"", "\" 'nonce-$request_id'\""], "nginx.conf: pages are not shown in frames by default")
for _, exempt in rules:
    check({n for n in pages if re.search(exempt, f"/{n}.html")} == {"embed", "ro/embed"}, f"nginx.conf: {exempt} is for the widget only")

for p in problems:
    print("FAILED:", p)
print(f"site: {count - len(problems)} of {count} checks passed")
sys.exit(bool(problems))
