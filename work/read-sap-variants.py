"""Fetch SAP 7.58 statement pages and extract local audit inputs, with resumable caching."""
import argparse
import concurrent.futures
import html
import json
import re
import urllib.request
from pathlib import Path

base = "https://help.sap.com/doc/abapdocu_758_index_htm/7.58/en-US/"
arguments = argparse.ArgumentParser(description=__doc__)
arguments.add_argument("cache", type=Path)
arguments.add_argument("--cached-only", action="store_true")
args = arguments.parse_args()
cache = args.cache
cache.mkdir(parents=True, exist_ok=True)
links = re.compile(r"call_link\('(abap[\w-]+\.htm)'\)", re.I)
heading = re.compile(r'<p>\s*<span class="h[234]">(.*?)</span>\s*</p>', re.I | re.S)
example = re.compile(r'<p class="qtextml1">\s*<span class="qtext">(.*?)</span>\s*</p>', re.S | re.I)

def page(name):
    file = cache / name
    if not file.exists():
        if args.cached_only:
            raise OSError("Page unavailable in local snapshot")
        for attempt in range(3):
            try:
                with urllib.request.urlopen(base + name, timeout=25) as response:
                    data = response.read()
                file.write_bytes(data)
                break
            except urllib.error.HTTPError:
                raise
            except OSError:
                if attempt == 2:
                    raise
    return file.read_text(encoding="utf8")

def clean(markup):
    # HTML source line wraps represent spaces; explicit BRs delimit ABAP source lines.
    markup = re.sub(r'\s+', ' ', markup)
    markup = re.sub(r'<br\s*/?>', '\n', markup, flags=re.I)
    markup = re.sub(r'</?(?:a|b|i|em|span|strong|p|sub|sup|u)\b[^>]*>', '', markup, flags=re.I)
    return html.unescape(markup).replace('\xa0',' ').strip()

def extract(name):
    try:
        source = page(name)
    except OSError as error:
        return {"page":name,"error":str(error),"samples":[],"options":[]}, set()
    title = re.search(r'<meta name="description" content="([^"]+)', source, re.I)
    sections = list(heading.finditer(source))
    samples = []
    options = []
    active_option = None
    for ix, match in enumerate(sections):
        label = clean(match[1])
        content = source[match.end():sections[ix+1].start() if ix+1<len(sections) else len(source)]
        if re.fullmatch(r'Examples?(?: \d+)?', label, re.I):
            samples.extend({"code":clean(block),"section":active_option} for block in example.findall(content))
        option = re.match(r'(Addition|Variant|Alternative)\s+\d+', label, re.I)
        if option:
            fragment = re.search(r'<p>\s*(.*?)</p>', content, re.I | re.S)
            signature = clean(fragment[1]).split("<!--")[0].strip() if fragment else ""
            active_option = option[0]
            options.append({"section":active_option,"signature":" ".join(signature.split())})
    return {'page':name,'title':html.unescape(title[1]) if title else name,'options':options,'samples':samples},set(links.findall(source))

seen = set()
todo = set(links.findall(page("abenabap_index.htm")))
rows = []
with concurrent.futures.ThreadPoolExecutor(max_workers=8) as pool:
    while todo:
        batch = sorted(todo)
        seen.update(batch)
        todo = set()
        for result, references in pool.map(extract, batch):
            rows.append(result)
            todo.update(references - seen)
        print('Read', len(rows), 'pages;',len(todo),'linked pages pending',flush=True)
(cache / "inputs.json").write_text(json.dumps(sorted(rows,key=lambda r:r["page"]),ensure_ascii=False),encoding="utf8")
