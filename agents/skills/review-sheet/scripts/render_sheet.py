#!/usr/bin/env python3
"""Render a self-contained HTML review sheet from a JSON specification."""

from __future__ import annotations

import argparse
import contextlib
import html
import json
import os
import re
import sys
import tempfile
from pathlib import Path
from typing import Any

TEMPLATE_PATH = (
    Path(__file__).resolve().parent.parent / "assets" / "template.html"
)
HEX_COLOR_RE = re.compile(r"#(?:[0-9a-fA-F]{3}|[0-9a-fA-F]{6})")
CARD_ID_RE = re.compile(r"[A-Za-z0-9_-]+")
HUNK_RE = re.compile(r"^@@ -(\d+)(?:,(\d+))? \+(\d+)(?:,(\d+))? @@")
TEMPLATE_TOKEN_RE = re.compile(r"__[A-Z0-9_]+__")
SAFE_HREF_PREFIXES = ("https://", "http://", "mailto:", "#")
VALID_TONES = {
    "high": "sev-high",
    "med": "sev-med",
    "low": "sev-low",
    "neutral": "badge-neutral",
}
VALID_THEMES = {"auto", "light", "dark"}

ALLOWED_SPEC_KEYS = {
    "title",
    "subtitle",
    "accent",
    "accent_ink_light",
    "accent_ink_dark",
    "default_theme",
    "top_bar",
    "top_bar_html",
    "footer",
    "footer_html",
    "cards",
}
ALLOWED_CARD_KEYS = {
    "id",
    "tab_label",
    "label",
    "badges",
    "title",
    "tldr",
    "layout",
    "panels",
    "panel",
    "columns",
    "rows",
}
ALLOWED_PANEL_KEYS = {"title", "tag", "meta", "blocks", "orientation"}
ALLOWED_BADGE_KEYS = {"text", "tone"}
ALLOWED_CELL_KEYS = {"text", "bold", "code", "href"}
ALLOWED_BLOCK_KEYS = {
    "code": {
        "type",
        "label",
        "button_label",
        "single_line",
        "text",
        "text_file",
    },
    "diff": {"type", "summary", "button_label", "open", "diff", "diff_file"},
    "rich_html": {"type", "label", "button_label", "html"},
}


def _esc(value: Any) -> str:
    return html.escape(str(value), quote=True)


def _check_keys(obj: dict[str, Any], allowed: set[str], ctx: str) -> None:
    unknown = sorted(set(obj.keys()) - allowed)
    if unknown:
        raise ValueError(f"{ctx} has unknown keys: {', '.join(unknown)}")


def _require_str(obj: dict[str, Any], key: str, ctx: str) -> str:
    if key not in obj or not isinstance(obj[key], str):
        raise ValueError(f"{ctx} requires string field {key!r}")
    return obj[key]


def _opt_str(obj: dict[str, Any], key: str, default: str, ctx: str) -> str:
    if key not in obj:
        return default
    val = obj[key]
    if not isinstance(val, str):
        raise ValueError(f"{ctx}.{key} must be a string")
    return val


def _validate_hex(color: Any, field_name: str) -> str:
    if not isinstance(color, str) or not HEX_COLOR_RE.fullmatch(color):
        raise ValueError(
            f"{field_name} must be a 3- or 6-digit hex color, got {color!r}"
        )
    return color


def _validate_href(href: Any) -> str:
    if not isinstance(href, str) or not href:
        raise ValueError(
            f"unsafe scoreboard href {href!r}: expected non-empty string"
        )
    if any(ord(ch) < 32 for ch in href) or "\\" in href:
        raise ValueError(f"unsafe scoreboard href {href!r}")
    if href.startswith(SAFE_HREF_PREFIXES):
        return href
    if href.startswith("/") and not href.startswith("//"):
        return href
    raise ValueError(
        f"unsafe scoreboard href {href!r}: must start with "
        f"{SAFE_HREF_PREFIXES} or single '/'"
    )


def _load_payload(
    block: dict[str, Any],
    inline_key: str,
    file_key: str,
    base_dir: Path | None,
    ctx: str,
) -> str:
    has_inline = inline_key in block
    has_file = file_key in block
    if has_inline == has_file:
        raise ValueError(
            f"{ctx} must set exactly one of {inline_key!r} or {file_key!r}"
        )
    if has_inline:
        return _require_str(block, inline_key, ctx)
    rel = _require_str(block, file_key, ctx)
    path = Path(rel)
    if not path.is_absolute():
        if base_dir is None:
            raise ValueError(
                f"{ctx}.{file_key} requires a file spec or absolute path"
            )
        path = base_dir / path
    return path.read_text(encoding="utf-8")


def _render_diff_lines(diff_text: str) -> str:
    """Color unified diff lines while tracking hunk line counts."""
    lines: list[str] = []
    old_rem = 0
    new_rem = 0
    raw_lines = diff_text.split("\n")
    if raw_lines and raw_lines[-1] == "":
        raw_lines = raw_lines[:-1]
    for raw in raw_lines:
        line = raw[:-1] if raw.endswith("\r") else raw
        in_hunk = old_rem > 0 or new_rem > 0
        if not in_hunk:
            m = HUNK_RE.match(line)
            if m:
                old_rem = int(m.group(2)) if m.group(2) is not None else 1
                new_rem = int(m.group(4)) if m.group(4) is not None else 1
                cls = "dl d-hunk"
            elif line.startswith(("diff --git ", "index ", "--- ", "+++ ")):
                cls = "dl d-file"
            else:
                cls = "dl"
        else:
            if line.startswith("diff --git "):
                old_rem = 0
                new_rem = 0
                cls = "dl d-file"
            elif line.startswith("+"):
                new_rem = max(0, new_rem - 1)
                cls = "dl d-add"
            elif line.startswith("-"):
                old_rem = max(0, old_rem - 1)
                cls = "dl d-del"
            elif line.startswith("\\"):
                cls = "dl"
            else:
                old_rem = max(0, old_rem - 1)
                new_rem = max(0, new_rem - 1)
                cls = "dl"
        lines.append(f'<span class="{cls}">{_esc(line)}</span>')
    return "\n".join(lines)


def _render_meta_table(rows: Any, ctx: str, extra_class: str = "") -> str:
    if rows is None:
        return ""
    if not isinstance(rows, list):
        raise ValueError(f"{ctx} must be a list of rows")
    if not rows:
        return ""
    cls = f"meta-table {extra_class}".strip()
    rendered_rows: list[str] = []
    for row in rows:
        if not isinstance(row, list) or len(row) not in (2, 4):
            raise ValueError(f"{ctx} row must have 2 or 4 items, got {row!r}")
        if not all(isinstance(item, (str, int, float)) for item in row):
            raise ValueError(f"{ctx} cells must be strings or numbers")
        if len(row) == 2:
            k, v = row
            rendered_rows.append(
                f'<tr><th>{_esc(k)}</th><td colspan="3">{_esc(v)}</td></tr>'
            )
        else:
            k1, v1, k2, v2 = row
            rendered_rows.append(
                f"<tr><th>{_esc(k1)}</th><td>{_esc(v1)}</td>"
                f"<th>{_esc(k2)}</th><td>{_esc(v2)}</td></tr>"
            )
    return f'<table class="{cls}">\n' + "\n".join(rendered_rows) + "\n</table>"


def _render_block(
    block: dict[str, Any],
    block_id: str,
    payloads: dict[str, str],
    base_dir: Path | None,
) -> str:
    btype = block.get("type")
    if not isinstance(btype, str) or btype not in ALLOWED_BLOCK_KEYS:
        raise ValueError(
            f"unsupported block type {btype!r} "
            "(expected code, diff, or rich_html)"
        )
    ctx = f"block({block_id})"
    _check_keys(block, ALLOWED_BLOCK_KEYS[btype], ctx)

    if btype == "code":
        label = _esc(_opt_str(block, "label", "Text", ctx))
        btn_label = _esc(_opt_str(block, "button_label", "Copy", ctx))
        raw_text = _load_payload(block, "text", "text_file", base_dir, ctx)
        payloads[block_id] = raw_text
        single_cls = " single-line" if block.get("single_line") else ""
        # Leading newline stops HTML from stripping an initial blank line.
        return (
            '<div class="field-block">\n'
            '  <div class="field-head">\n'
            f"    <label>{label}</label>\n"
            f'    <button type="button" class="copy-btn" '
            f'data-copy-id="{block_id}">{btn_label}</button>\n'
            "  </div>\n"
            f'  <pre class="code-box{single_cls}" id="{block_id}">\n'
            f"{_esc(raw_text)}</pre>\n"
            "</div>"
        )
    if btype == "diff":
        summary = _esc(_opt_str(block, "summary", "Unified Diff", ctx))
        btn_label = _esc(_opt_str(block, "button_label", "Copy Diff", ctx))
        raw_diff = _load_payload(block, "diff", "diff_file", base_dir, ctx)
        payloads[block_id] = raw_diff
        open_attr = " open" if block.get("open", True) else ""
        colored = _render_diff_lines(raw_diff)
        return (
            f'<details class="diff-details"{open_attr}>\n'
            "  <summary>\n"
            f"    <span>{summary}</span>\n"
            '    <button type="button" class="copy-btn" '
            f'data-copy-id="{block_id}">{btn_label}</button>\n'
            "  </summary>\n"
            f'  <div class="diff-box">{colored}</div>\n'
            "</details>"
        )
    label = _esc(_opt_str(block, "label", "Rich Content", ctx))
    btn_label = _esc(_opt_str(block, "button_label", "Copy Rich HTML", ctx))
    body_html = _require_str(block, "html", ctx)
    return (
        '<div class="field-block">\n'
        '  <div class="field-head">\n'
        f"    <label>{label}</label>\n"
        '    <button type="button" class="copy-btn copy-rich-btn" '
        f'data-rich-id="{block_id}">{btn_label}</button>\n'
        "  </div>\n"
        f'  <div class="rich-preview" id="{block_id}">'
        f"{body_html}</div>\n"
        "</div>"
    )


def _render_panel(
    panel: Any,
    id_prefix: str,
    payloads: dict[str, str],
    base_dir: Path | None,
) -> str:
    ctx = f"panel({id_prefix})"
    if not isinstance(panel, dict):
        raise ValueError(f"{ctx} must be an object")
    _check_keys(panel, ALLOWED_PANEL_KEYS, ctx)
    parts: list[str] = ['<div class="panel">']
    title = _opt_str(panel, "title", "", ctx)
    tag = _opt_str(panel, "tag", "", ctx)
    if title or tag:
        tag_html = f'<span class="panel-tag">{_esc(tag)}</span>' if tag else ""
        title_html = f"<h3>{_esc(title)}</h3>" if title else ""
        parts.append(f'  <div class="panel-head">{title_html}{tag_html}</div>')
    if "meta" in panel:
        meta_html = _render_meta_table(panel["meta"], f"{ctx}.meta")
        if meta_html:
            parts.append(meta_html)
    blocks = panel.get("blocks", [])
    if not isinstance(blocks, list):
        raise ValueError(f"{ctx}.blocks must be a list")
    for idx, block in enumerate(blocks):
        if not isinstance(block, dict):
            raise ValueError(f"{ctx}.blocks[{idx}] must be an object")
        parts.append(
            _render_block(block, f"{id_prefix}-b{idx}", payloads, base_dir)
        )
    if "orientation" in panel:
        orient_html = _render_meta_table(
            panel["orientation"],
            f"{ctx}.orientation",
            extra_class="orient-table",
        )
        if orient_html:
            parts.append(orient_html)
    parts.append("</div>")
    return "\n".join(parts)


def _render_cell(cell: Any, ctx: str) -> str:
    if isinstance(cell, dict):
        _check_keys(cell, ALLOWED_CELL_KEYS, ctx)
        text = _esc(_require_str(cell, "text", ctx))
        if cell.get("code"):
            inner = f"<code>{text}</code>"
        elif cell.get("bold"):
            inner = f"<strong>{text}</strong>"
        else:
            inner = text
        href = cell.get("href")
        if href is not None:
            safe = _esc(_validate_href(href))
            return (
                f'<a href="{safe}" target="_blank" rel="noopener">{inner}</a>'
            )
        return inner
    if not isinstance(cell, (str, int, float)):
        raise ValueError(f"{ctx} must be a string, number, or object")
    return _esc(cell)


def _render_scoreboard(card: dict[str, Any], card_id: str) -> str:
    columns = card.get("columns")
    rows = card.get("rows", [])
    if not isinstance(columns, list) or not columns:
        raise ValueError(
            f"scoreboard card {card_id!r} requires non-empty 'columns'"
        )
    if not isinstance(rows, list):
        raise ValueError(f"scoreboard card {card_id!r} 'rows' must be a list")
    th = "".join(f"<th>{_esc(col)}</th>" for col in columns)
    tr_list: list[str] = []
    for r_idx, row in enumerate(rows):
        if not isinstance(row, list):
            raise ValueError(
                f"scoreboard card {card_id!r} row {r_idx} must be a list"
            )
        if len(row) != len(columns):
            raise ValueError(
                f"scoreboard card {card_id!r} row {r_idx} has {len(row)} "
                f"cells, expected {len(columns)}"
            )
        tds = "".join(
            f"<td>{_render_cell(cell, f'card({card_id}).rows[{r_idx}]')}</td>"
            for cell in row
        )
        tr_list.append(f"<tr>{tds}</tr>")
    tbody = "\n".join(tr_list)
    return (
        '<div class="panel">\n'
        '  <div class="tbl-wrap">\n'
        '    <table class="data-table">\n'
        f"      <thead><tr>{th}</tr></thead>\n"
        f"      <tbody>\n{tbody}\n      </tbody>\n"
        "    </table>\n"
        "  </div>\n"
        "</div>"
    )


def _render_badges(badges: Any, ctx: str) -> str:
    if badges is None:
        return ""
    if not isinstance(badges, list):
        raise ValueError(f"{ctx} must be a list")
    out: list[str] = []
    for idx, badge in enumerate(badges):
        bctx = f"{ctx}[{idx}]"
        if not isinstance(badge, dict):
            raise ValueError(f"{bctx} must be an object")
        _check_keys(badge, ALLOWED_BADGE_KEYS, bctx)
        text = _require_str(badge, "text", bctx)
        tone = _opt_str(badge, "tone", "neutral", bctx)
        if tone not in VALID_TONES:
            raise ValueError(
                f"invalid badge tone {tone!r}; "
                f"expected one of {sorted(VALID_TONES)}"
            )
        cls = VALID_TONES[tone]
        out.append(f'<span class="badge {cls}">{_esc(text)}</span>')
    return "\n".join(out)


def _render_card(
    card: dict[str, Any],
    card_id: str,
    index: int,
    payloads: dict[str, str],
    base_dir: Path | None,
) -> str:
    ctx = f"card({card_id})"
    _check_keys(card, ALLOWED_CARD_KEYS, ctx)
    safe_id = _esc(card_id)
    dom_prefix = f"c{index}"
    label = _opt_str(card, "label", "", ctx)
    badges_html = _render_badges(card.get("badges", []), f"{ctx}.badges")
    label_html = f'<span class="bug-num">{_esc(label)}</span>' if label else ""
    title_html = f"<h2>{_esc(_require_str(card, 'title', ctx))}</h2>"
    tldr = _opt_str(card, "tldr", "", ctx)
    tldr_html = f'<p class="tldr-line">{_esc(tldr)}</p>' if tldr else ""

    layout = _opt_str(card, "layout", "single", ctx)
    if layout == "split":
        panels = card.get("panels")
        if not isinstance(panels, list) or len(panels) != 2:
            raise ValueError(f"split card {card_id!r} requires 2 panels")
        body = (
            '<div class="split-panel">\n'
            + _render_panel(panels[0], f"{dom_prefix}-p0", payloads, base_dir)
            + "\n"
            + _render_panel(panels[1], f"{dom_prefix}-p1", payloads, base_dir)
            + "\n</div>"
        )
    elif layout == "single":
        panel = card.get("panel")
        if not isinstance(panel, dict):
            raise ValueError(
                f"single card {card_id!r} requires a 'panel' object"
            )
        body = _render_panel(panel, f"{dom_prefix}-p0", payloads, base_dir)
    elif layout == "scoreboard":
        body = _render_scoreboard(card, card_id)
    else:
        raise ValueError(
            f"unsupported card layout {layout!r} for {card_id!r} "
            "(expected split, single, or scoreboard)"
        )

    return (
        f'<section class="bug-card" id="card-{safe_id}" '
        f'data-card="{safe_id}">\n'
        '  <div class="bug-header">\n'
        '    <div class="bug-title-row">\n'
        f"      {label_html}\n"
        f"      {badges_html}\n"
        "    </div>\n"
        f"    {title_html}\n"
        f"    {tldr_html}\n"
        "  </div>\n"
        f"  {body}\n"
        "</section>"
    )


def _safe_json_island(payloads: dict[str, str]) -> str:
    """Encode JSON safely for embedding inside a <script> element."""
    raw = json.dumps(payloads, ensure_ascii=False)
    return (
        raw.replace("&", "\\u0026")
        .replace("<", "\\u003c")
        .replace(">", "\\u003e")
        .replace("\u2028", "\\u2028")
        .replace("\u2029", "\\u2029")
    )


def render_sheet(spec: dict[str, Any], base_dir: Path | None = None) -> str:
    """Validate spec and render a self-contained HTML review sheet."""
    if not isinstance(spec, dict):
        raise ValueError("top-level spec must be a JSON object")
    _check_keys(spec, ALLOWED_SPEC_KEYS, "spec")
    raw_title = _require_str(spec, "title", "spec")
    if not raw_title.strip():
        raise ValueError("spec requires a non-empty 'title'")
    cards = spec.get("cards")
    if not isinstance(cards, list) or not cards:
        raise ValueError("spec requires a non-empty 'cards' list")

    accent = _validate_hex(spec.get("accent", "#76b900"), "accent")
    accent_ink_light = _validate_hex(
        spec.get("accent_ink_light", "#1b3100"), "accent_ink_light"
    )
    accent_ink_dark = _validate_hex(
        spec.get("accent_ink_dark", "#0a1400"), "accent_ink_dark"
    )
    default_theme = _opt_str(spec, "default_theme", "auto", "spec")
    if default_theme not in VALID_THEMES:
        raise ValueError(
            f"default_theme must be one of {sorted(VALID_THEMES)}, "
            f"got {default_theme!r}"
        )

    title = _esc(raw_title)
    subtitle = _opt_str(spec, "subtitle", "", "spec")
    subtitle_html = (
        f'<div class="sub">{_esc(subtitle)}</div>' if subtitle else ""
    )

    seen_ids: set[str] = {"all"}
    tab_buttons: list[str] = [
        '<button type="button" class="tab-btn active" data-filter="all">'
        f"All ({len(cards)})</button>"
    ]
    payloads: dict[str, str] = {}
    rendered_cards: list[str] = []
    for idx, card in enumerate(cards):
        if not isinstance(card, dict):
            raise ValueError(f"card at index {idx} must be an object")
        cid = _opt_str(card, "id", f"item-{idx}", f"cards[{idx}]")
        if not CARD_ID_RE.fullmatch(cid):
            raise ValueError(
                f"invalid card id {cid!r}: must match [A-Za-z0-9_-]+"
            )
        if cid in seen_ids:
            if cid == "all":
                raise ValueError("card id 'all' is reserved for the All tab")
            raise ValueError(f"duplicate card id {cid!r}")
        seen_ids.add(cid)
        tab_label = _esc(_opt_str(card, "tab_label", cid, f"card({cid})"))
        tab_buttons.append(
            f'<button type="button" class="tab-btn" '
            f'data-filter="{_esc(cid)}">{tab_label}</button>'
        )
        rendered_cards.append(_render_card(card, cid, idx, payloads, base_dir))

    top_bar_html = ""
    if "top_bar_html" in spec:
        top_bar_html = (
            f'<div class="top-bar">'
            f"{_require_str(spec, 'top_bar_html', 'spec')}</div>"
        )
    elif "top_bar" in spec:
        top_bar_html = (
            f'<div class="top-bar">'
            f"{_esc(_require_str(spec, 'top_bar', 'spec'))}</div>"
        )

    footer_html = ""
    if "footer_html" in spec:
        footer_html = (
            f"<footer>{_require_str(spec, 'footer_html', 'spec')}</footer>"
        )
    elif "footer" in spec:
        footer_html = (
            f"<footer>{_esc(_require_str(spec, 'footer', 'spec'))}</footer>"
        )

    html_theme_attr = (
        "" if default_theme == "auto" else f' data-theme="{default_theme}"'
    )
    replacements = {
        "__HTML_THEME_ATTR__": html_theme_attr,
        "__TITLE__": title,
        "__ACCENT__": accent,
        "__ACCENT_INK_LIGHT__": accent_ink_light,
        "__ACCENT_INK_DARK__": accent_ink_dark,
        "__SUBTITLE_HTML__": subtitle_html,
        "__TABS_HTML__": "\n    ".join(tab_buttons),
        "__TOP_BAR_HTML__": top_bar_html,
        "__CARDS_HTML__": "\n\n  ".join(rendered_cards),
        "__FOOTER_HTML__": footer_html,
        "__COPY_PAYLOADS_JSON__": _safe_json_island(payloads),
    }
    template = TEMPLATE_PATH.read_text(encoding="utf-8")
    template_tokens = set(TEMPLATE_TOKEN_RE.findall(template))
    missing = sorted(template_tokens - set(replacements))
    if missing:
        raise ValueError(
            f"template tokens without replacements: {', '.join(missing)}"
        )
    # Single-pass substitution so content carrying a literal token like
    # __FOOTER_HTML__ is never expanded by a later replace call.
    token_re = re.compile("|".join(re.escape(k) for k in replacements))
    return token_re.sub(lambda m: replacements[m.group(0)], template)


def _write_atomic(out_path: Path, content: str) -> None:
    out_path.parent.mkdir(parents=True, exist_ok=True)
    fd, tmp_name = tempfile.mkstemp(
        prefix=f".{out_path.name}.", dir=out_path.parent
    )
    try:
        with os.fdopen(fd, "w", encoding="utf-8") as handle:
            handle.write(content)
        os.replace(tmp_name, out_path)
    except Exception:
        with contextlib.suppress(OSError):
            os.unlink(tmp_name)
        raise


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(
        description="Render a self-contained HTML review sheet from JSON."
    )
    parser.add_argument(
        "input",
        help="Path to JSON spec file, or '-' to read from stdin.",
    )
    parser.add_argument(
        "-o",
        "--output",
        required=True,
        help="Path to write the rendered HTML file.",
    )
    args = parser.parse_args(argv)

    try:
        if args.input == "-":
            raw = sys.stdin.read()
            base_dir = None
        else:
            in_path = Path(args.input).resolve()
            raw = in_path.read_text(encoding="utf-8")
            base_dir = in_path.parent
        spec = json.loads(raw)
        rendered = render_sheet(spec, base_dir=base_dir)
        _write_atomic(Path(args.output), rendered)
    except (OSError, ValueError, json.JSONDecodeError) as exc:
        print(f"render_sheet: {exc}", file=sys.stderr)
        return 1
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
