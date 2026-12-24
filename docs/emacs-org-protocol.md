# Emacs Org Protocol

Home Manager starts an Emacs daemon with the graphical session and registers a
dedicated `emacs-org-protocol.desktop` as the handler for `org-protocol://`
URLs. Its `%u` field passes the protocol URL to a non-blocking graphical
`emacsclient` after an option terminator; the ordinary Emacs desktop entry
remains responsible for opening files. Emacs loads `org-roam-protocol`, which
adds the `roam-ref` handler used to create or visit an Org Roam node for a web
page. The handler marks that client frame as the temporary capture frame instead
of splitting the capture into another window. Its display override takes
precedence over Org's explicit split-window capture action. The derived Org Roam
database and undo-tree history stay in the local XDG cache rather than the
synchronizable `~/org` tree.

The browser bookmark is intentionally manual state because Firefox owns and
syncs its bookmarks. Add a bookmark in Firefox and use the following single line
as its URL. This is the canonical bookmarklet; copy the line exactly because
missing spaces, periods, or regular-expression delimiters make it invalid:

<!-- prettier-ignore -->
```javascript
javascript:(()=>{const MAX_ENCODED_URL_CHARS=8000;const TRUNCATION_NOTICE='\n[truncated]';let ref;try{ref=new URL(document.querySelector('link[rel~="canonical" i][href]')?.href||location.href);if(!/^https?:$/.test(ref.protocol))ref=new URL(location.href)}catch{ref=new URL(location.href)}ref.username='';ref.password='';for(const key of [...ref.searchParams.keys()]){if(/^utm_/i.test(key)||/^(fbclid|gclid|dclid|gbraid|wbraid|msclkid|yclid|twclid|ttclid|igsh|igshid|mc_cid|mc_eid|mkt_tok|_hsenc|_hsmi|vero_id|oly_enc_id|oly_anon_id|srsltid|_bhlid|ck_subscriber_id|rb_clickid)$/i.test(key))ref.searchParams.delete(key)}ref.hash='';const title=document.title.replace(/\s+/g,' ').trim()||ref.hostname;let win=window;let active=document.activeElement;while(active){if(active.shadowRoot?.activeElement){active=active.shadowRoot.activeElement}else if(active.tagName?.toUpperCase()==='IFRAME'){try{if(!active.contentDocument)break;win=active.contentWindow||win;active=active.contentDocument.activeElement}catch{break}}else{break}}const tag=active?.tagName?.toUpperCase();const isPassword=tag==='INPUT'&&active.type?.toLowerCase()==='password';const isTextarea=tag==='TEXTAREA';const isTextInput=tag==='INPUT'&&!isPassword;const hasInputSelection=(isTextarea||isTextInput)&&typeof active.selectionStart==='number'&&typeof active.selectionEnd==='number'&&active.selectionStart!==active.selectionEnd;const selection=isPassword?'':hasInputSelection?active.value.slice(active.selectionStart,active.selectionEnd):(win.getSelection()?.toString()||window.getSelection()?.toString()||'');const buildUrl=(bodyText)=>'org-protocol://roam-ref?'+new URLSearchParams({template:'r',ref:ref.href,title,body:bodyText}).toString();let body=selection.trim();if(buildUrl(body).length>MAX_ENCODED_URL_CHARS){if(buildUrl('').length>MAX_ENCODED_URL_CHARS){alert('The page URL and title are too long for Org capture; no capture was sent.');return}const suffix=buildUrl(TRUNCATION_NOTICE).length<=MAX_ENCODED_URL_CHARS?TRUNCATION_NOTICE:'';const points=Array.from(body);let lo=0;let hi=points.length;while(lo<hi){const mid=Math.ceil((lo+hi)/2);if(buildUrl(points.slice(0,mid).join('')+suffix).length<=MAX_ENCODED_URL_CHARS){lo=mid}else{hi=mid-1}}body=points.slice(0,lo).join('')+suffix}location.href=buildUrl(body);void 0})()
```

Optionally assign the Firefox bookmark the keyword `org`. Typing `org` in the
address bar and pressing Enter then invokes the bookmarklet on the current page.
The JavaScript does not contain the keyword, and its URL deliberately has no
`%s` placeholder because it does not accept keyword-search text.

## How the bookmarklet works

The same code expanded for readability is:

```javascript
(() => {
  // Cap the whole encoded org-protocol URL, not just the raw body, so the
  // desktop handoff never receives a string longer than it accepts and then
  // silently drops the capture. Measured in characters of the encoded URI.
  const MAX_ENCODED_URL_CHARS = 8000;
  const TRUNCATION_NOTICE = "\n[truncated]";

  // Prefer the publisher's stable page identity. The token- and
  // case-insensitive selector matches rel="canonical" even inside a
  // multi-token rel value and requires an href to be present. Reading the DOM
  // element's .href resolves a relative canonical against the page, so it
  // arrives absolute; trust it only when that resolves to an http(s) URL, so a
  // javascript: or other-scheme canonical never reaches ROAM_REFS.
  let ref;
  try {
    ref = new URL(
      document.querySelector('link[rel~="canonical" i][href]')?.href ||
        location.href,
    );
    if (!/^https?:$/.test(ref.protocol)) {
      ref = new URL(location.href);
    }
  } catch {
    // A malformed canonical falls back to the current, always-parseable URL.
    ref = new URL(location.href);
  }

  // Clear any embedded basic-auth so credentials never enter ROAM_REFS.
  ref.username = "";
  ref.password = "";

  // Copy the keys because deleting entries while iterating a live URLSearchParams
  // iterator can otherwise skip subsequent parameters.
  for (const key of [...ref.searchParams.keys()]) {
    // Remove common campaign and click identifiers without discarding meaningful
    // parameters such as article, issue, or search IDs.
    if (
      /^utm_/i.test(key) ||
      /^(fbclid|gclid|dclid|gbraid|wbraid|msclkid|yclid|twclid|ttclid|igsh|igshid|mc_cid|mc_eid|mkt_tok|_hsenc|_hsmi|vero_id|oly_enc_id|oly_anon_id|srsltid|_bhlid|ck_subscriber_id|rb_clickid)$/i.test(
        key,
      )
    ) {
      ref.searchParams.delete(key);
    }
  }

  // Treat section links as references to the page rather than separate nodes.
  ref.hash = "";

  // Collapse tabs, newlines, and repeated spaces in browser-generated titles,
  // and fall back to the host when the page has no usable title.
  const title = document.title.replace(/\s+/g, " ").trim() || ref.hostname;

  // Descend into open shadow roots and same-origin iframes so focused form
  // controls and selections inside web components or frames are captured.
  let win = window;
  let active = document.activeElement;
  while (active) {
    if (active.shadowRoot?.activeElement) {
      active = active.shadowRoot.activeElement;
    } else if (active.tagName?.toUpperCase() === "IFRAME") {
      try {
        if (!active.contentDocument) break;
        win = active.contentWindow || win;
        active = active.contentDocument.activeElement;
      } catch {
        break;
      }
    } else {
      break;
    }
  }

  // getSelection() misses text highlighted inside form controls, so read a
  // non-empty selection from a focused textarea or textual input directly.
  // Exclude password inputs, fall back outward to the active and top window
  // selections when a control or frame has no selection, and tolerate null.
  const tag = active?.tagName?.toUpperCase();
  const isPassword =
    tag === "INPUT" && active.type?.toLowerCase() === "password";
  const isTextarea = tag === "TEXTAREA";
  const isTextInput = tag === "INPUT" && !isPassword;
  const hasInputSelection =
    (isTextarea || isTextInput) &&
    typeof active.selectionStart === "number" &&
    typeof active.selectionEnd === "number" &&
    active.selectionStart !== active.selectionEnd;
  const selection = isPassword
    ? ""
    : hasInputSelection
      ? active.value.slice(active.selectionStart, active.selectionEnd)
      : win.getSelection()?.toString() ||
        window.getSelection()?.toString() ||
        "";

  // Build the final org-protocol URL for a candidate body so the length check
  // measures the encoded whole rather than the raw selection.
  const buildUrl = (bodyText) =>
    "org-protocol://roam-ref?" +
    new URLSearchParams({
      // Select the matching key in org-roam-capture-ref-templates.
      template: "r",
      // Store the normalized page identity in the node's ROAM_REFS property.
      ref: ref.href,
      // Supply the node title after whitespace normalization.
      title,
      // Seed the capture with the selected page text.
      body: bodyText,
    }).toString();

  // Trim surrounding whitespace, then truncate by Unicode code point so a large
  // selection cannot overrun the handoff. Array.from iterates code points, so a
  // surrogate pair is never split. Binary-search the longest prefix that keeps
  // the whole encoded URL within budget.
  let body = selection.trim();
  if (buildUrl(body).length > MAX_ENCODED_URL_CHARS) {
    if (buildUrl("").length > MAX_ENCODED_URL_CHARS) {
      alert(
        "The page URL and title are too long for Org capture; no capture was sent.",
      );
      return;
    }
    const suffix =
      buildUrl(TRUNCATION_NOTICE).length <= MAX_ENCODED_URL_CHARS
        ? TRUNCATION_NOTICE
        : "";
    const points = Array.from(body);
    let lo = 0;
    let hi = points.length;
    while (lo < hi) {
      const mid = Math.ceil((lo + hi) / 2);
      if (
        buildUrl(points.slice(0, mid).join("") + suffix).length <=
        MAX_ENCODED_URL_CHARS
      ) {
        lo = mid;
      } else {
        hi = mid - 1;
      }
    }
    body = points.slice(0, lo).join("") + suffix;
  }

  // Navigating to the custom scheme delegates the encoded values to the desktop
  // handler, which forwards them to org-roam-protocol through emacsclient.
  location.href = buildUrl(body);

  // Ensure the bookmarklet itself does not return a renderable string.
  void 0;
})();
```

1. The `link[rel~="canonical" i][href]` selector uses the publisher's canonical
   URL when the page provides one. It matches `rel="canonical"` token- and
   case-insensitively, so a multi-token `rel` value still qualifies, and it
   requires an `href` to be present. Reading it through the DOM element's
   `.href` resolves a relative canonical against the page, so it arrives
   absolute; the value is accepted only when it is an `http` or `https` URL. A
   `javascript:` or other non-http(s) canonical falls back to the current
   browser URL so a broken tag never stores an unsafe scheme in `ROAM_REFS` (a
   blank canonical resolves to the current page).
2. Any parse failure also falls back to the current URL, which is always
   well-formed.
3. Any embedded basic-auth credentials are cleared from the reference URL so a
   username or password never enters `ROAM_REFS`.
4. Common advertising and campaign identifiers are removed, covering the `utm_`
   family and the click and campaign tokens of the major ad, social, and
   marketing platforms. Meaningful query parameters, such as an article ID,
   remain intact.
5. The fragment is removed so links to different sections of one page resolve to
   the same Org Roam reference.
6. The title is normalized by collapsing whitespace and, when it is then empty,
   falls back to the reference host so the node always has a title.
7. Active-element resolution descends into open shadow roots and same-origin
   `<iframe>` documents (ignoring `null` or cross-origin access errors). When
   the focused element is a `<textarea>` or non-password `<input>` with a
   non-empty selection range, that slice is used; otherwise it checks the
   descended window's selection and falls back to the top window's selection so
   an empty caret, an empty frame, or a `null` selection on a non-HTML viewer
   does not drop or crash the capture.
8. `URLSearchParams` encodes the capture parameters:
   - `template=r` selects the `r` entry in `org-roam-capture-ref-templates`.
   - `ref` becomes the node's `ROAM_REFS` value.
   - `title` supplies the node title after whitespace normalization.
   - `body` supplies the selected page text. The reference template inserts it
     inside an Org example block and leaves `%?` afterward for additional notes.

   Emacs inserts the title and body as text after expanding the template, so
   page text such as `%(...)` or `${title}` is stored, not run. Org reads no
   structure from them either. A title with line breaks is joined into one
   `#+TITLE` line. A body line that starts with `*` or `#+` gets a leading
   comma, the way `org-edit-special` escapes a block's contents, so it cannot
   end the block or start a heading or another block. The commas show in the
   note; Org drops them on export and in `org-edit-special`.

   Org protocol decodes the browser's query once. The configured Org Roam
   package preserves percent escapes in the page URL when storing and looking up
   `ROAM_REFS`; encoded separators are not new query parameters. Emacs rejects
   unsafe control characters before opening a capture frame.

9. If the reference URL and title alone exceed the 8000-character encoded-URI
   budget, the bookmarklet reports the problem and sends no capture. Otherwise,
   the body is truncated by Unicode code point to keep the whole URL within
   `MAX_ENCODED_URL_CHARS` and appends `\n[truncated]` when room permits so
   truncation is visible in the captured note. Iterating with `Array.from` never
   splits a surrogate pair, and a binary search keeps the longest prefix that
   fits.
10. Assigning the resulting URL to `location.href` asks Firefox to dispatch it
    through the desktop's registered `org-protocol` handler.
11. `void 0` prevents a returned string from replacing the current page in
    browsers that render bookmarklet return values. It does not cancel the
    explicit assignment to `location.href`.

Canonical URLs are occasionally incorrect, and removing fragments deliberately
collapses section-level links into one page-level reference. Use the current
page URL and retain `ref.hash` if either behavior is undesirable. When the
reference URL and title alone exceed the budget, use a manual capture with
suitable metadata.

Firefox normally hands the external scheme to the desktop handler without
replacing the source page. Opening the protocol URL through `window.open()` may
instead trigger popup blocking or leave a blank window, so the canonical
bookmarklet deliberately retains `location.href`.

### Comparison with the minimal bookmarklet

A common minimal bookmarklet constructs the protocol URL directly:

<!-- prettier-ignore -->
```javascript
javascript:location.href =
    'org-protocol://roam-ref?template=r&ref='
    + encodeURIComponent(location.href)
    + '&title='
    + encodeURIComponent(document.title)
    + '&body='
    + encodeURIComponent(window.getSelection())
```

That form correctly percent-encodes the current URL, page title, and selection.
The canonical dotfiles bookmarklet additionally:

- prefers a well-formed `http(s)` canonical URL and strips fragments, basic-auth
  credentials, and ad or campaign tracking parameters;
- normalizes title whitespace, falls back to the hostname for an empty title,
  and captures selections from `<textarea>`, textual `<input>`, open shadow
  roots, and same-origin `<iframe>` elements with outward/null fallbacks;
- caps the encoded URL at 8,000 characters, truncating the selection without
  splitting a UTF-16 surrogate pair and appending `\n[truncated]` when room
  permits; and
- encodes parameters with `URLSearchParams` and returns `undefined` so the
  bookmarklet has no renderable result.

Both forms assign the custom-scheme URL to `location.href`; neither prevents
that explicit navigation. The desktop handoff and popup tradeoffs therefore
apply equally to both. The configured `r` reference template quotes `body` and
leaves `%?` at the note insertion point.

## Activation and validation

After changing this configuration, activate the appropriate Home Manager
profile. Then verify the service and handler:

```bash
systemctl --user status emacs.service
xdg-mime query default x-scheme-handler/org-protocol
emacsclient --eval "(featurep 'org-roam-protocol)"
```

The expected handler is `emacs-org-protocol.desktop`, and the feature check
should return `t`. Clicking the bookmark should open the `r` Org Roam reference
capture template. Finalizing or aborting the capture closes its temporary frame.
The quoted selection and notes go under the note's `* Notes` heading. When a
node with that reference already exists, Org Roam files the capture at the end
of that node's `* Notes` heading instead of creating a new file.

### Browser dispatch and sandboxed Firefox troubleshooting

A host-side `xdg-open org-protocol://...` test validates the desktop entry and
Emacs, while clicking the bookmarklet in Firefox exercises the browser's own
handler lookup (and the desktop portal boundary on sandboxed browsers such as
Flatpak Firefox).

Use this temporary bookmarklet to confirm that Firefox can read the selection
before diagnosing external URL dispatch:

<!-- prettier-ignore -->
```javascript
javascript:(()=>{alert(JSON.stringify(String(window.getSelection())));void 0})()
```

If the selection test works and Emacs opens without receiving a capture, verify
the handler and refresh the desktop application cache:

```bash
pgrep -af firefox
xdg-mime query default x-scheme-handler/org-protocol
gio mime x-scheme-handler/org-protocol
update-desktop-database ~/.local/share/applications
kbuildsycoca6 --noincremental
systemctl --user list-units --type=service 'xdg-desktop-portal*'
```

Portal backend unit names vary by desktop and distribution. Restart only the
active portal units shown by the final command, fully exit Firefox, and relaunch
it before retesting. KDE may otherwise retain the previous desktop entry and
discard the protocol URL even though `xdg-mime` reports the new default.

Synchronize the authoritative `.org` files rather than `org-roam.db`. Org Roam
rebuilds its per-machine database at
`${XDG_CACHE_HOME:-$HOME/.cache}/emacs/org-roam.db`. Undo-tree history is
similarly stored below `${XDG_CACHE_HOME:-$HOME/.cache}/emacs/undo-tree/`.

The shell aliases provide related entry points:

- `et` attaches an Emacs client to the current terminal.
- `ef` opens a detached graphical Emacs frame.
- `ec` opens a detached Org capture frame without a browser reference.

See the [Org Roam protocol manual](https://www.orgroam.com/manual) and the
[Org protocol manual](https://orgmode.org/manual/Protocols.html) for the
protocol and capture semantics.
