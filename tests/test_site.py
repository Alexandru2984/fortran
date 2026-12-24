#!/usr/bin/env python3
"""Static checks of the pages: links, metadata, and nothing the content security policy forbids."""
import json
import re
import sys
from html.parser import HTMLParser
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent / "frontend"
SITE = "https://fortran.micutu.com"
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
    if path.startswith("/api/") or path == "/":
        return True
    f = ROOT / path.lstrip("/")
    return f.is_file() or f.with_name(f.name + ".html").is_file()


pages = {p.stem: Page(p) for p in sorted(ROOT.glob("*.html"))}
titles, descriptions = set(), set()
for name, page in pages.items():
    title = page.text.get("title", "")
    description = (page.all("meta", name="description") or [{}])[0].get("content", "")
    check(10 < len(title) <= 70 and title not in titles, f"{name}: title of {len(title)} characters")
    check(20 < len(description) <= 185 and description not in descriptions, f"{name}: description of {len(description)} characters")
    titles.add(title), descriptions.add(description)
    check(len(page.all("h1")) == 1, f"{name}: one h1")
    check(page.all("html", lang="en") and page.all("meta", name="viewport"), f"{name}: lang and viewport")
    check(len(page.ids) == len(set(page.ids)), f"{name}: duplicate ids")
    if name != "404":
        want = SITE + ("/" if name == "index" else "/" + name)
        check([a.get("href") for a in page.all("link", rel="canonical")] == [want], f"{name}: canonical")
        check(page.all("meta", property="og:url", content=want) and page.all("meta", property="og:image"), f"{name}: Open Graph")
        json.loads(page.text["script"])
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
check(sorted(urls) == sorted(SITE + ("/" if n == "index" else "/" + n) for n in pages if n != "404"), "sitemap lists every page")
for icon in json.loads((ROOT / "manifest.json").read_text())["icons"]:
    check(exists(icon["src"]), f"manifest: {icon['src']}")
for sheet in ROOT.glob("*.css"):
    for url in re.findall(r"url\((/[^)]+)\)", sheet.read_text()):
        check(exists(url), f"{sheet.name}: {url}")
for script in (ROOT / "js").glob("*.js"):
    source = script.read_text()
    for module in re.findall(r"from '\./([\w.]+)'", source):
        check((ROOT / "js" / module).is_file(), f"{script.name} imports missing {module}")
    check(not re.search(r"innerHTML|outerHTML|insertAdjacentHTML|\beval\(|new Function|document\.write", source), f"{script.name}: writes HTML from strings")

for p in problems:
    print("FAILED:", p)
print(f"site: {count - len(problems)} of {count} checks passed")
sys.exit(bool(problems))
