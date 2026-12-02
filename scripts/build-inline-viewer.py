#!/usr/bin/env python3
from __future__ import annotations

import argparse
import base64
import html as html_lib
import re
import sys
from pathlib import Path


ATTR_RE = re.compile(
    r"""(?ix)
    (?P<key>[a-z_:][-a-z0-9_:.]*)
    \s*=\s*
    (?:
      "(?P<dq>[^"]*)"
      |
      '(?P<sq>[^']*)'
      |
      (?P<bare>[^\s"'<>=`]+)
    )
    """
)

LINK_TAG_RE = re.compile(r"(?is)<link\b[^>]*>")
SCRIPT_BLOCK_RE = re.compile(r"(?is)<script\b[^>]*>.*?</script>")
SCRIPT_OPEN_RE = re.compile(r"(?is)<script\b[^>]*>")
REMOTE_URL_RE = re.compile(r"^(?:https?:)?//", re.IGNORECASE)
SRC_OR_HREF_RE = re.compile(r"\b(?:src|href)\s*=\s*[\"']([^\"']+)[\"']", re.IGNORECASE)
CSS_URL_RE = re.compile(r"\burl\(\s*([\"']?)([^\"')]+)\1\s*\)", re.IGNORECASE)
CSS_IMPORT_RE = re.compile(
    r'''@import\s+(?:url\(\s*(?P<urlq>["']?)(?P<url>[^)"']+)(?P=urlq)\s*\)|(?P<strq>["'])(?P<str>[^"']+)(?P=strq))(?P<media>[^;]*);''',
    re.IGNORECASE,
)


def _read_text(path: Path) -> str:
    text = path.read_bytes().decode("utf-8")
    return text.replace("\r\n", "\n").replace("\r", "\n")


def _write_text_if_changed(path: Path, text: str, *, check_only: bool) -> bool:
    current = path.read_bytes().decode("utf-8") if path.exists() else None
    if current == text:
        return False
    if check_only:
        raise RuntimeError(f"Inline viewer is stale: {path}")
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_bytes(text.encode("utf-8"))
    return True


def _parse_attrs(open_tag: str) -> dict[str, str]:
    attrs: dict[str, str] = {}
    for match in ATTR_RE.finditer(open_tag):
        key = (match.group("key") or "").strip().lower()
        value = match.group("dq")
        if value is None:
            value = match.group("sq")
        if value is None:
            value = match.group("bare")
        if key:
            attrs[key] = value or ""
    return attrs


def _is_remote_url(url: str) -> bool:
    return bool(REMOTE_URL_RE.match(str(url or "").strip()))


def _is_safe_data_url(url: str) -> bool:
    return bool(re.match(r"^data:(?:font/woff2|image/(?:gif|jpeg|png|webp));base64,[A-Za-z0-9+/=\s]+$", url, re.IGNORECASE))


def _resolve_local_asset(base_dir: Path, rel_path: str, kind: str, root_dir: Path | None = None) -> Path:
    href = str(rel_path or "").strip()
    if not href:
        raise RuntimeError(f"Missing {kind} path.")
    if _is_remote_url(href):
        raise RuntimeError(f"Remote {kind} is forbidden for offline viewer: {href}")
    asset_path = (base_dir / href).resolve()
    root_path = (root_dir or base_dir).resolve()
    try:
        asset_path.relative_to(root_path)
    except ValueError as error:
        raise RuntimeError(f"{kind} escapes the repository: {href}") from error
    if not asset_path.exists():
        raise RuntimeError(f"Missing {kind}: {href}")
    return asset_path


def _escape_inline_script(js: str) -> str:
    return js.replace("</script>", "<\\/script>")


def _display_path(path: Path, root_dir: Path) -> str:
    return f"./{path.resolve().relative_to(root_dir.resolve()).as_posix()}"


def _inline_css_asset_url(url: str, css_path: Path, root_dir: Path) -> str:
    value = str(url or "").strip()
    if value.startswith("#") or value.lower().startswith("data:"):
        if value.startswith("#") or _is_safe_data_url(value):
            return value
        raise RuntimeError(f"Unsafe CSS data URL: {value[:80]}")
    if _is_remote_url(value) or re.match(r"^[A-Za-z][A-Za-z0-9+.-]*:", value):
        raise RuntimeError(f"Remote CSS asset is forbidden for offline viewer: {value}")
    asset_path = _resolve_local_asset(css_path.parent, value, "CSS asset", root_dir)
    if asset_path.suffix.lower() != ".woff2":
        raise RuntimeError(f"Unsupported CSS asset for offline inlining: {value}")
    encoded = base64.b64encode(asset_path.read_bytes()).decode("ascii")
    return f"data:font/woff2;base64,{encoded}"


def _inline_css_file(css_path: Path, root_dir: Path, stack: tuple[Path, ...] = ()) -> str:
    css_path = css_path.resolve()
    if css_path in stack:
        cycle = " -> ".join(_display_path(path, root_dir) for path in (*stack, css_path))
        raise RuntimeError(f"CSS @import cycle: {cycle}")
    css = _read_text(css_path)

    def import_repl(match: re.Match[str]) -> str:
        if (match.group("media") or "").strip():
            raise RuntimeError(f"CSS @import media query is unsupported for offline inlining: {match.group(0).strip()}")
        href = (match.group("url") or match.group("str") or "").strip()
        imported_path = _resolve_local_asset(css_path.parent, href, "stylesheet", root_dir)
        imported_css = _inline_css_file(imported_path, root_dir, (*stack, css_path))
        return f"/* inlined from: {_display_path(imported_path, root_dir)} */\n{imported_css}"

    css = CSS_IMPORT_RE.sub(import_repl, css)

    def url_repl(match: re.Match[str]) -> str:
        embedded = _inline_css_asset_url(match.group(2), css_path, root_dir)
        return f"url({embedded})"

    return CSS_URL_RE.sub(url_repl, css)


def inline_stylesheet_links(html: str, base_dir: Path, root_dir: Path | None = None) -> str:
    root = (root_dir or base_dir).resolve()

    def repl(match: re.Match[str]) -> str:
        tag = match.group(0)
        attrs = _parse_attrs(tag)
        rel = (attrs.get("rel") or "").strip().lower()
        href = (attrs.get("href") or "").strip()
        if rel != "stylesheet" or not href:
            return tag

        css_path = _resolve_local_asset(base_dir, href, "stylesheet", root)
        css = _inline_css_file(css_path, root).rstrip()
        return "\n".join([
            "<style>",
            f"/* inlined from: {href} */",
            css,
            "</style>",
        ])

    return LINK_TAG_RE.sub(repl, html)


def inline_script_src(html: str, base_dir: Path, root_dir: Path | None = None) -> str:
    root = (root_dir or base_dir).resolve()

    def repl(match: re.Match[str]) -> str:
        block = match.group(0)
        open_match = SCRIPT_OPEN_RE.match(block)
        if not open_match:
            return block

        attrs = _parse_attrs(open_match.group(0))
        src = (attrs.get("src") or "").strip()
        if not src:
            return block

        script_path = _resolve_local_asset(base_dir, src, "script", root)
        js = _escape_inline_script(_read_text(script_path).rstrip())
        return "\n".join([
            "<script>",
            f"// inlined from: {src}",
            js,
            "</script>",
        ])

    return SCRIPT_BLOCK_RE.sub(repl, html)


def collect_remote_asset_urls(html: str) -> list[str]:
    found: list[str] = []
    for match in SRC_OR_HREF_RE.finditer(html):
        url = (match.group(1) or "").strip()
        if _is_remote_url(url):
            found.append(url)
    for match in CSS_URL_RE.finditer(html):
        url = (match.group(2) or "").strip()
        if _is_remote_url(url):
            found.append(url)
    return found


def collect_disallowed_css_urls(html: str) -> list[str]:
    found: list[str] = []
    for match in CSS_URL_RE.finditer(html):
        url = (match.group(2) or "").strip()
        if not url:
            continue
        if url.startswith("#") or _is_safe_data_url(url):
            continue
        found.append(url)
    return found


def _embedded_font_license_block(html: str, base_dir: Path) -> str:
    if "data:font/woff2;base64," not in html:
        return ""
    license_dir = base_dir / "assets" / "field-console" / "fonts"
    license_paths = sorted(license_dir.glob("OFL-*.txt"))
    if not license_paths:
        return ""
    lines = ["<template data-embedded-font-licenses>"]
    for license_path in license_paths:
        lines.append(f"  {_display_path(license_path, base_dir)}")
        for line in _read_text(license_path).rstrip().split("\n"):
            lines.append(f"  {html_lib.escape(line, quote=False)}".rstrip())
    lines.extend(["</template>", ""])
    return "\n".join(lines)


def assert_self_contained_inline_html(html: str) -> None:
    remote = collect_remote_asset_urls(html)
    if remote:
        raise RuntimeError(f"Inline viewer must stay offline-only. Remote refs: {', '.join(remote)}")
    if re.search(r"<script\b[^>]*\bsrc=", html, re.IGNORECASE):
        raise RuntimeError("Inline viewer must not retain <script src=...> tags.")
    if re.search(r"<link\b[^>]*rel=[\"']stylesheet[\"'][^>]*href=", html, re.IGNORECASE):
        raise RuntimeError("Inline viewer must not retain stylesheet link tags.")
    disallowed_css_urls = collect_disallowed_css_urls(html)
    if disallowed_css_urls:
        raise RuntimeError(
            "Inline viewer must not retain CSS url() assets: " + ", ".join(disallowed_css_urls)
        )


def build_inline_html(input_path: Path, repo_root: Path) -> str:
    html = _read_text(input_path)
    base_dir = input_path.resolve().parent
    inlined = inline_script_src(
        inline_stylesheet_links(html, base_dir, repo_root),
        base_dir,
        repo_root,
    )
    license_block = _embedded_font_license_block(inlined, base_dir)
    if license_block:
        body_end = re.search(r"</body\s*>", inlined, re.IGNORECASE)
        if body_end:
            inlined = inlined[:body_end.start()] + license_block + inlined[body_end.start():]
        else:
            inlined = inlined.rstrip("\n") + "\n" + license_block
    assert_self_contained_inline_html(inlined)

    try:
        source_label = input_path.resolve().relative_to(repo_root.resolve()).as_posix()
    except ValueError:
        source_label = input_path.name

    banner = "\n".join(
        [
            "<!--",
            "  AUTO-GENERATED FILE",
            f"  Source: {source_label}",
            "  Generator: scripts/build-inline-viewer.py",
            "  Do not edit this file directly. Regenerate instead.",
            "-->",
            "",
        ]
    )
    return banner + inlined


def parse_cli_args(argv: list[str]) -> argparse.Namespace:
    parser = argparse.ArgumentParser(description="Inline viewer HTML into a single self-contained offline file.")
    repo_root = Path(__file__).resolve().parent.parent
    parser.add_argument("--input", type=Path, default=repo_root / "viewer" / "index.html")
    parser.add_argument("--output", type=Path, default=repo_root / "viewer" / "index.inline.html")
    parser.add_argument("--check", action="store_true", help="Fail if output is stale instead of rewriting it.")
    return parser.parse_args(argv)


def main(argv: list[str] | None = None) -> int:
    args = parse_cli_args(sys.argv[1:] if argv is None else argv)
    repo_root = Path(__file__).resolve().parent.parent
    input_path = args.input.resolve()
    output_path = args.output.resolve()

    if not input_path.exists():
        raise RuntimeError(f"Input not found: {input_path}")

    inline_html = build_inline_html(input_path, repo_root)
    changed = _write_text_if_changed(output_path, inline_html, check_only=bool(args.check))

    if args.check:
        print("Inline viewer is up to date.")
        return 0

    if changed:
        print(f"Generated: {output_path}")
    else:
        print("Inline viewer already up to date.")
    return 0


if __name__ == "__main__":
    try:
        raise SystemExit(main())
    except RuntimeError as error:
        print(str(error), file=sys.stderr)
        raise SystemExit(1)
