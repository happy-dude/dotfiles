---
name: review-sheet
description: >-
  Present reviewed issue/ticket drafts alongside PR/Gerrit/Git patches, QA
  handoff action guides (with Outlook/Confluence rich-HTML copy), or ticket/PR
  scoreboards as a single self-contained local HTML review sheet. Use when the
  user asks for an HTML review sheet, side-by-side draft and patch presentation,
  rich-copy handoff guide, or interactive summary page.
---

# HTML review sheet

Build a single self-contained HTML file that opens directly over `file://` in a
local browser (zero external scripts, stylesheets, or fonts) so the user can
inspect, filter, copy, and verify reviewed artifacts in one place before filing
or pushing anything.

## When to use

- Reconciled bug/issue reports paired side by side with proposed patches or PRs.
- Multi-item QA handoff or action guides needing one-click **Copy Rich HTML**
  for Outlook, Confluence, or Slack alongside plain-text copy blocks.
- Ticket, CL, and PR scoreboards summarizing multi-repo status.

## Design contract

Every sheet shares one visual and interaction model:

- **Theme:** Light and dark CSS custom properties (`:root` +
  `[data-theme="dark"]`), honoring `prefers-color-scheme` and `localStorage`
  with a header `Theme` toggle. Accent defaults to `#76b900` (configurable via
  `accent` in the spec).
- **Sticky header:** Brand dot, title, concise subtitle, filter tabs (`All (N)`
  plus one tab per card), and theme button.
- **Provenance top bar (`.top-bar`):** Explicitly states AI assistance, review
  fleet status, and pre-submission checklist (e.g., nothing filed or pushed;
  fill in `<ISSUE_ID>` / add `Signed-off-by:` after review).
- **Cards:** One card per issue/PR pair, action step, or scoreboard, each with
  an optional label (`Issue #1`, `STEP 1`), severity/status badges (`high`,
  `med`, `low`, `neutral`), heading, and optional one-line TL;DR.
- **Three card layouts:**
  - `split`: Two-column layout — e.g. Issue or Ticket Draft on the left
    (metadata table + copyable title/body) and Patch or PR on the right
    (metadata table + copyable commit/PR text + collapsible colored unified diff
    - orientation/verification table).
  - `single`: Full-width panel supporting `meta`, `code` (plain-text copy),
    `diff` (collapsible colored unified diff + verbatim copy), and `rich_html`
    (rendered preview + **Copy Rich HTML** for Outlook/Confluence).
  - `scoreboard`: Full-width status table with safe links and bold/code cells.

## Review discipline and content standards

Follow `~/dotfiles/AGENTS.md` and `~/dotfiles/docs/software-design.md` so the
sheet enables focused, high-signal human review rather than passive
rubber-stamping:

### Orienting the reviewer (Patch / PR panels)

Include these rows in each patch panel's `orientation` table whenever applicable
(refs: Oxide RFD 801, _Looks Good to Me_, Mitchell Hashimoto):

- **Review tier** (strictest tier wins when a change spans tiers):
  - `Foundational` — kernel, drivers, shared libraries, materializers,
    security/login boundaries: flag exact hunks for line-by-line human review; a
    model pass never replaces it.
  - `Oracle-verified glue` — mechanical adapters backed by an independent oracle
    (not generated alongside the code): focus manual review on contracts,
    invariants, and test non-tautology.
  - `Prototype` — exploratory demo only; keep out of production until hardened.
- **Riskiest hunks** — point straight to the highest-risk files/lines and note
  which hunks are mechanical or refactored.
- **Ergonomics & cleanup** — note sibling doppelgangers checked, user-facing
  ergonomics ("works well", not merely "works"), and that one bounded
  simplification pass is complete (stop iterating unless a named defect, unmet
  constraint, or measured shortfall remains).
- **Reversibility & debug** — how to roll back and how failures would be
  diagnosed.
- **Prior review** — what already happened (self-review, multi-model fleet
  seats, accepted/rejected items). Never paste raw LLM review output onto a
  tracker or review thread; verify, prioritize, and write in the owner's voice.
- **Verified** vs **Not yet tested** — exact commands/results actually run
  versus explicit coverage gaps; never fabricate or imply an unrun check ran.
- **Open questions** — unresolved factual checks or priority calls needing a
  human decision before submission.
- **Pre-submission hygiene** — never invent `Signed-off-by:`, `Tested-by:`, or
  `Reviewed-by:`; record coding assistance with an accurate `Assisted-by:`
  trailer and state any placeholder (`<ISSUE_ID>`, Gerrit `Change-Id:`) in
  `.top-bar`.

### Bug and issue draft standards (Issue / Ticket panels)

Apply _How to Report Bugs Effectively_ and kernel `reporting-issues.html`
(`~/dotfiles/AGENTS.md`):

- **One report per distinct issue**; check existing upstream reports and the
  project's contribution/AI guidelines first.
- **Lead with symptom and impact**, not a proposed diagnosis; state expected
  versus actual behavior clearly.
- **Show verbatim evidence**: exact commands and raw output, versions, commit
  hashes, permalinks to source lines, and a minimal reproducer (for intermittent
  issues, state frequency and conditions). For regressions, name last known-good
  and first known-bad versions and tag `[REGRESSION]` where applicable.
- **Keep observations separate** from hypotheses, possible fixes, and
  workarounds; a patch does not replace the problem description.
- **Owner voice & attribution**: plain, friendly, concise, grounded in evidence.
  Never write "I" for model investigation, checks, or opinions in owner-signed
  drafts; reserve first person for what the owner did, wrote, offers, or
  discloses (such as the AI-assistance disclosure near the top).

### Safety and redaction rules

- Prefer `diff_file` / `text_file` (or script-built specs reading real patch
  files from disk) so copied diffs stay byte-identical to the patch on disk.
- Preserve evidence verbatim; when sharing externally, keep the full original
  log privately and make an explicitly redacted copy so credentials, tokens, and
  private host details do not leak (`~/dotfiles/AGENTS.md`).
- Never file tickets, push branches, or open PRs automatically — the sheet is a
  human review and copy surface.

## Generating a sheet

Run the bundled renderer with a JSON spec (file path or `-` for stdin; linked
under both `~/.claude/skills/review-sheet` and `~/.codex/skills/review-sheet`):

```bash
python3 ~/.claude/skills/review-sheet/scripts/render_sheet.py spec.json -o review.html
```

### Spec shape

```json
{
  "title": "Upstream Drafts & Patches (#1, #2)",
  "subtitle": "org/repo (main <rev>) · <review status> · Nothing filed or pushed",
  "accent": "#76b900",
  "accent_ink_light": "#1b3100",
  "accent_ink_dark": "#0a1400",
  "default_theme": "auto",
  "top_bar_html": "<strong>AI-assisted (<code>&lt;HARNESS&gt;</code>, <code>&lt;MODEL_ID&gt;:&lt;REASONING&gt;</code>):</strong> Review each draft and patch before filing or pushing.",
  "footer": "Patches in <patch-dir> · Nothing filed or pushed",
  "cards": [
    {
      "id": "issue-1",
      "tab_label": "#1 example",
      "label": "Issue & PR #1",
      "badges": [
        { "text": "Foundational", "tone": "high" },
        { "text": "1 file (+2 / -2)", "tone": "neutral" }
      ],
      "title": "Symptom-first issue title",
      "tldr": "One-line summary of the bug and fix.",
      "layout": "split",
      "panels": [
        {
          "title": "1. Issue Draft",
          "tag": "Bug Report",
          "meta": [["Repo", "org/repo", "Base", "<rev>"]],
          "blocks": [
            {
              "type": "code",
              "label": "Title",
              "single_line": true,
              "text": "..."
            },
            { "type": "code", "label": "Body", "text": "..." }
          ]
        },
        {
          "title": "2. Proposed Patch",
          "tag": "PR",
          "blocks": [
            { "type": "code", "label": "Commit Message", "text": "..." },
            {
              "type": "diff",
              "summary": "src/file (+2 / -2)",
              "open": true,
              "diff": "--- a/src/file\n+++ b/src/file\n@@ -1 +1 @@\n-old\n+new\n"
            }
          ],
          "orientation": [
            ["Review tier", "Foundational — line-by-line human review"],
            ["Riskiest hunks", "src/file:1"],
            ["Verified", "unit tests"],
            ["Not yet tested", "live host run"]
          ]
        }
      ]
    },
    {
      "id": "handoff",
      "tab_label": "Email",
      "label": "STEP 1",
      "title": "Rich-copy handoff",
      "layout": "single",
      "panel": {
        "title": "Outlook / Confluence block",
        "blocks": [
          {
            "type": "rich_html",
            "label": "Email Body",
            "button_label": "Copy Rich HTML",
            "html": "<p>Formatted <strong>HTML</strong></p>"
          }
        ]
      }
    },
    {
      "id": "scoreboard",
      "tab_label": "Scoreboard",
      "label": "SUMMARY",
      "title": "Status Scoreboard",
      "layout": "scoreboard",
      "columns": ["#", "Item", "Link", "Status"],
      "rows": [
        [
          { "text": "#1", "bold": true },
          { "text": "src/file", "code": true },
          { "text": "PR #1", "href": "https://example.invalid/pr/1" },
          "Ready"
        ]
      ]
    }
  ]
}
```

### Field rules

- Unknown keys are rejected by `render_sheet.py` so typos fail loudly.
- Top-level keys: `title` (required), `cards` (required, non-empty), `subtitle`,
  `accent`, `accent_ink_light`, `accent_ink_dark` (3- or 6-digit hex),
  `default_theme` (`auto`, `light`, `dark`), `top_bar` / `top_bar_html`,
  `footer` / `footer_html` (prefer the escaped plain variants unless markup is
  needed; `*_html` takes precedence if both are set).
- Card keys: `id` (`[A-Za-z0-9_-]+`, unique, `"all"` reserved), `tab_label`,
  `label`, `badges` (`text` + `tone` in `high|med|low|neutral`), `title`,
  `tldr`, `layout` (`split|single|scoreboard`), plus `panels` (2 items for
  `split`), `panel` (for `single`), or `columns` + `rows` (matching length, for
  `scoreboard`).
- Panel keys: `title`, `tag`, `meta`, `blocks`, `orientation`. `meta` and
  `orientation` rows have 2 items `[key, val]` or 4 items `[k1, v1, k2, v2]`.
- Block keys:
  - `code`: `label`, `button_label`, `single_line`, and either `text` or
    `text_file` (path relative to spec file or absolute).
  - `diff`: `summary`, `button_label`, `open` (default `true`), and either
    `diff` or `diff_file`.
  - `rich_html`: `label`, `button_label`, `html` (trusted static HTML with no
    `<script>` tags; use inline styles when pasting into Outlook/Confluence).
- Scoreboard cells accept strings, numbers, or objects with `text`, optional
  `bold` / `code`, and optional `href` (allowing `https://`, `http://`,
  `mailto:`, `#`, or single-slash `/` — rejecting `//`, `\`, and control
  characters).
