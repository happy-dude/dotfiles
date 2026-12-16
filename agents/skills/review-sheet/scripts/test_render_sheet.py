#!/usr/bin/env python3
"""Unit tests for the review-sheet HTML renderer."""

from __future__ import annotations

import json
import re
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

import render_sheet

SKILL_MD = Path(__file__).resolve().parent.parent / "SKILL.md"


class RenderSheetTests(unittest.TestCase):
    def test_renders_all_three_layouts_escaping_and_copy_island(self) -> None:
        raw_code = "\nFix <tag> & quotes\r\nsecond line"
        raw_diff = (
            "diff --git a/a.lua b/a.lua\n"
            "--- a/a.lua\n"
            "+++ b/a.lua\n"
            "@@ -1,3 +1,3 @@\n"
            "--- lua comment\n"
            "-old </textarea><script>bad()</script> __FOOTER_HTML__\n"
            "+++ added plus-plus\n"
            "+new & clean\fstill one line\n"
            " context\n"
        )
        spec = {
            "title": "Sample <Review> & Sheet",
            "subtitle": "Repo · 3 items",
            "accent": "#0a8",
            "default_theme": "dark",
            "top_bar": "Plain provenance <safe>",
            "footer": "Nothing pushed",
            "cards": [
                {
                    "id": "bug-1",
                    "tab_label": "#1 bug",
                    "label": "Bug #1",
                    "badges": [
                        {"text": "HIGH", "tone": "high"},
                        {"text": "1 file", "tone": "neutral"},
                    ],
                    "title": "Fix <script> handling",
                    "tldr": "Escapes & validates inputs.",
                    "layout": "split",
                    "panels": [
                        {
                            "title": "1. Issue Draft",
                            "tag": "GitHub",
                            "meta": [
                                ["Repo", "org/repo", "Priority", "High"],
                                ["Related", "#42"],
                            ],
                            "blocks": [
                                {
                                    "type": "code",
                                    "label": "Title",
                                    "single_line": True,
                                    "text": raw_code,
                                }
                            ],
                        },
                        {
                            "title": "2. Patch",
                            "tag": "PR",
                            "blocks": [
                                {
                                    "type": "diff",
                                    "summary": "a.lua (+2 / -2)",
                                    "diff": raw_diff,
                                }
                            ],
                            "orientation": [["Verified", "unit tests"]],
                        },
                    ],
                },
                {
                    "id": "handoff",
                    "tab_label": "Email",
                    "label": "STEP 1",
                    "title": "QA Handoff",
                    "layout": "single",
                    "panel": {
                        "title": "Outlook block",
                        "blocks": [
                            {
                                "type": "rich_html",
                                "label": "Email",
                                "html": "<p>Hello <strong>QA</strong></p>",
                            }
                        ],
                    },
                },
                {
                    "id": "board",
                    "tab_label": "Board",
                    "label": "SUMMARY",
                    "title": "Scoreboard",
                    "layout": "scoreboard",
                    "columns": ["#", "Summary", "Link"],
                    "rows": [
                        [
                            {"text": "#1", "bold": True},
                            {"text": "a.lua", "code": True},
                            {
                                "text": "PR #1",
                                "href": "https://example.invalid/pr/1",
                            },
                        ]
                    ],
                },
            ],
        }

        out = render_sheet.render_sheet(spec)

        # Escaping, placeholder non-expansion, and default_theme.
        self.assertIn('data-theme="dark"', out)
        self.assertIn("Sample &lt;Review&gt; &amp; Sheet", out)
        self.assertIn("<h2>Fix &lt;script&gt; handling</h2>", out)
        self.assertIn("Escapes &amp; validates inputs.", out)
        self.assertIn("Fix &lt;tag&gt; &amp; quotes", out)
        self.assertIn("Plain provenance &lt;safe&gt;", out)
        self.assertNotIn("<script>bad()</script>", out)
        self.assertIn("<th>Repo</th><td>org/repo</td>", out)

        # Hunk-state diff coloring: ---/+++ inside a hunk stay del/add.
        self.assertIn('<span class="dl d-file">--- a/a.lua</span>', out)
        self.assertIn('<span class="dl d-file">+++ b/a.lua</span>', out)
        self.assertIn('<span class="dl d-hunk">@@ -1,3 +1,3 @@</span>', out)
        self.assertIn('<span class="dl d-del">--- lua comment</span>', out)
        self.assertIn('<span class="dl d-add">+++ added plus-plus</span>', out)
        self.assertIn(
            '<span class="dl d-add">+new &amp; clean\fstill one line</span>',
            out,
        )
        self.assertIn('<span class="dl"> context</span>', out)

        # Copy payload JSON island preserves leading \n and \r\n verbatim.
        m = re.search(
            r'<script type="application/json" id="copy-payloads">'
            r"(.*?)</script>",
            out,
            re.S,
        )
        self.assertIsNotNone(m)
        assert m is not None
        payloads = json.loads(m.group(1))
        self.assertEqual(payloads["c0-p0-b0"], raw_code)
        self.assertEqual(payloads["c0-p1-b0"], raw_diff)

        # Tabs, rich copy, scoreboard, and zero external script/link tags.
        self.assertIn('data-filter="all">All (3)</button>', out)
        self.assertIn('data-filter="bug-1">#1 bug</button>', out)
        self.assertIn('class="copy-btn copy-rich-btn"', out)
        self.assertIn("<p>Hello <strong>QA</strong></p>", out)
        self.assertIn('href="https://example.invalid/pr/1"', out)
        self.assertIsNone(
            re.search(r"<(?:script|link)\b[^>]+https?://", out, re.I)
        )

    def test_rejects_malformed_specs_and_unsafe_values(self) -> None:
        cases: list[tuple[str, dict[str, object]]] = [
            (
                "unsafe scoreboard href",
                {
                    "title": "T",
                    "cards": [
                        {
                            "id": "s",
                            "title": "B",
                            "layout": "scoreboard",
                            "columns": ["Link"],
                            "rows": [
                                [{"text": "x", "href": "javascript:alert(1)"}]
                            ],
                        }
                    ],
                },
            ),
            (
                "unsafe scoreboard href",
                {
                    "title": "T",
                    "cards": [
                        {
                            "id": "s",
                            "title": "B",
                            "layout": "scoreboard",
                            "columns": ["Link"],
                            "rows": [
                                [{"text": "x", "href": "//fileserver/share"}]
                            ],
                        }
                    ],
                },
            ),
            (
                "hex color",
                {
                    "title": "T",
                    "accent": "#fff\n",
                    "cards": [
                        {
                            "id": "a",
                            "title": "A",
                            "layout": "single",
                            "panel": {},
                        }
                    ],
                },
            ),
            (
                "reserved",
                {
                    "title": "T",
                    "cards": [
                        {
                            "id": "all",
                            "title": "A",
                            "layout": "single",
                            "panel": {},
                        }
                    ],
                },
            ),
            (
                "invalid card id",
                {
                    "title": "T",
                    "cards": [
                        {
                            "id": "bad id",
                            "title": "A",
                            "layout": "single",
                            "panel": {},
                        }
                    ],
                },
            ),
            (
                "duplicate card id",
                {
                    "title": "T",
                    "cards": [
                        {
                            "id": "dup",
                            "title": "A",
                            "layout": "single",
                            "panel": {},
                        },
                        {
                            "id": "dup",
                            "title": "B",
                            "layout": "single",
                            "panel": {},
                        },
                    ],
                },
            ),
            (
                "unknown keys",
                {
                    "title": "T",
                    "cards": [
                        {
                            "id": "a",
                            "title": "A",
                            "layout": "single",
                            "panel": {"orentation": [["Verified", "x"]]},
                        }
                    ],
                },
            ),
            (
                "must be an object",
                {
                    "title": "T",
                    "cards": [
                        {
                            "id": "a",
                            "title": "A",
                            "layout": "split",
                            "panels": [None, {}],
                        }
                    ],
                },
            ),
            (
                "invalid badge tone",
                {
                    "title": "T",
                    "cards": [
                        {
                            "id": "a",
                            "title": "A",
                            "badges": [{"text": "x", "tone": "urgent"}],
                            "layout": "single",
                            "panel": {},
                        }
                    ],
                },
            ),
            (
                "row must have 2 or 4",
                {
                    "title": "T",
                    "cards": [
                        {
                            "id": "a",
                            "title": "A",
                            "layout": "single",
                            "panel": {"meta": [["a", "b", "c"]]},
                        }
                    ],
                },
            ),
            (
                "expected 2",
                {
                    "title": "T",
                    "cards": [
                        {
                            "id": "s",
                            "title": "B",
                            "layout": "scoreboard",
                            "columns": ["A", "B"],
                            "rows": [["only-one"]],
                        }
                    ],
                },
            ),
            (
                "unsupported card layout",
                {
                    "title": "T",
                    "cards": [{"id": "a", "title": "A", "layout": "bogus"}],
                },
            ),
        ]
        for pattern, spec in cases:
            with (
                self.subTest(pattern=pattern),
                self.assertRaisesRegex(ValueError, pattern),
            ):
                render_sheet.render_sheet(spec)

    def test_cli_file_input_file_backed_blocks_and_error_preserves_output(
        self,
    ) -> None:
        script = Path(__file__).resolve().parent / "render_sheet.py"
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            patch_path = tmp_path / "fix.patch"
            patch_text = "--- a/f\n+++ b/f\n@@ -1 +1 @@\n-old\n+new\n"
            patch_path.write_text(patch_text, encoding="utf-8")
            spec_path = tmp_path / "spec.json"
            spec_path.write_text(
                json.dumps(
                    {
                        "title": "File Input Test",
                        "cards": [
                            {
                                "id": "c1",
                                "title": "Card 1",
                                "layout": "single",
                                "panel": {
                                    "blocks": [
                                        {
                                            "type": "diff",
                                            "summary": "fix.patch",
                                            "diff_file": "fix.patch",
                                        }
                                    ]
                                },
                            }
                        ],
                    }
                ),
                encoding="utf-8",
            )
            out_file = tmp_path / "nested" / "sheet.html"
            proc = subprocess.run(
                [
                    sys.executable,
                    str(script),
                    str(spec_path),
                    "-o",
                    str(out_file),
                ],
                text=True,
                capture_output=True,
                check=False,
            )
            self.assertEqual(proc.returncode, 0, proc.stderr)
            first_html = out_file.read_text(encoding="utf-8")
            self.assertIn("<title>File Input Test</title>", first_html)
            self.assertIn('<span class="dl d-add">+new</span>', first_html)

            # Invalid stdin input must fail cleanly and leave out_file intact.
            bad = subprocess.run(
                [sys.executable, str(script), "-", "-o", str(out_file)],
                input="{not json",
                text=True,
                capture_output=True,
                check=False,
            )
            self.assertNotEqual(bad.returncode, 0)
            self.assertIn("render_sheet:", bad.stderr)
            self.assertEqual(out_file.read_text(encoding="utf-8"), first_html)

    def test_skill_md_example_spec_renders_cleanly(self) -> None:
        text = SKILL_MD.read_text(encoding="utf-8")
        m = re.search(r"```json\n(.*?)\n```", text, re.S)
        self.assertIsNotNone(m, "SKILL.md missing JSON spec example")
        assert m is not None
        spec = json.loads(m.group(1))
        out = render_sheet.render_sheet(spec)
        self.assertTrue(out.lower().startswith("<!doctype html>"))


if __name__ == "__main__":
    unittest.main()
