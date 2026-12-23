import assert from "node:assert/strict";
import { readFileSync } from "node:fs";
import test from "node:test";
import { runInNewContext } from "node:vm";

const documentPath =
  process.env.DOTFILES_ORG_PROTOCOL_DOC ??
  new URL("../docs/emacs-org-protocol.md", import.meta.url);
const forms = Array.from(
  readFileSync(documentPath, "utf8").matchAll(
    /```javascript\n([\s\S]*?)\n```/g,
  ),
).slice(0, 2);
if (forms.length !== 2) {
  throw new Error("Both published bookmarklet forms are required");
}

function capture(
  code,
  {
    title,
    href,
    canonicalHref = null,
    selection = "",
    activeElement = null,
    nullSelection = false,
  },
) {
  const notices = [];
  const navigations = [];
  const location = {
    get href() {
      return href;
    },
    set href(value) {
      navigations.push(value);
    },
  };
  runInNewContext(
    code.replace(/^javascript:/, ""),
    {
      URL,
      URLSearchParams,
      location,
      document: {
        title,
        activeElement,
        querySelector: () => (canonicalHref ? { href: canonicalHref } : null),
      },
      window: {
        getSelection: () =>
          nullSelection ? null : { toString: () => selection },
      },
      alert: (message) => notices.push(message),
    },
    { timeout: 1000 },
  );
  return { notices, navigations };
}

for (const [index, [, code]] of forms.entries()) {
  const form = index === 0 ? "bookmark URL" : "expanded code";

  test(`${form}: preserve canonical page identity and focused text without credentials or tracking`, () => {
    const tracking = [
      "utm_source=mail",
      "srsltid=abc",
      "igsh=xyz",
      "_bhlid=1",
      "ck_subscriber_id=2",
      "rb_clickid=3",
    ].join("&");
    const { notices, navigations } = capture(code, {
      title: "  A\n  title ",
      href: "https://ignored.example/page",
      canonicalHref: `https://name:password@example.org/article?id=42&${tracking}#section`,
      selection: "not the focused selection",
      activeElement: {
        tagName: "TEXTAREA",
        value: "skip 選んだ文 end",
        selectionStart: 5,
        selectionEnd: 9,
      },
    });
    assert.deepEqual(notices, []);
    assert.equal(navigations.length, 1);
    const result = new URL(navigations[0]);
    assert.equal(result.protocol, "org-protocol:");
    assert.equal(result.hostname, "roam-ref");
    assert.deepEqual(Object.fromEntries(result.searchParams), {
      template: "r",
      ref: "https://example.org/article?id=42",
      title: "A title",
      body: "選んだ文",
    });
  });

  test(`${form}: truncate selected Unicode text at exact and over-budget URI boundaries`, () => {
    const baseHref = "https://example.org/article";
    const emptyLen =
      "org-protocol://roam-ref?" +
      new URLSearchParams({
        template: "r",
        ref: baseHref,
        title: "Title",
        body: "",
      }).toString();

    // Exact 8000-char fit: no truncation and no notice.
    const exactBody = "a".repeat(8000 - emptyLen.length);
    const exact = capture(code, {
      title: "Title",
      href: baseHref,
      selection: exactBody,
    });
    assert.equal(exact.navigations.length, 1);
    assert.equal(exact.navigations[0].length, 8000);
    assert.equal(
      new URL(exact.navigations[0]).searchParams.get("body"),
      exactBody,
    );

    // 8001 chars: triggers truncation with \n[truncated] inside budget.
    const overOne = capture(code, {
      title: "Title",
      href: baseHref,
      selection: exactBody + "b",
    });
    assert.equal(overOne.navigations.length, 1);
    assert.ok(overOne.navigations[0].length <= 8000);
    assert.ok(
      new URL(overOne.navigations[0]).searchParams
        .get("body")
        .endsWith("\n[truncated]"),
    );

    // Multi-byte Unicode maximality without splitting surrogate pairs.
    const { notices, navigations } = capture(code, {
      title: "Title",
      href: baseHref,
      selection: "😀".repeat(1000),
    });
    assert.deepEqual(notices, []);
    assert.equal(navigations.length, 1);
    assert.ok(navigations[0].length <= 8000);
    const result = new URL(navigations[0]);
    const body = result.searchParams.get("body");
    assert.match(body, /^(?:😀)+\n\[truncated\]$/u);
    const prefix = body.slice(0, -"\n[truncated]".length);
    result.searchParams.set("body", prefix + "😀\n[truncated]");
    assert.ok(result.href.length > 8000);

    // Encoded "\n[truncated]" is 18 chars (%0A%5Btruncated%5D): check both sides
    // of that boundary (17 chars left -> bare prefix; 18 chars left -> notice).
    const emptyUrl =
      "org-protocol://roam-ref?" +
      new URLSearchParams({
        template: "r",
        ref: "https://example.org/",
        title: "Title",
        body: "",
      }).toString();
    const room17Href =
      "https://example.org/" + "x".repeat(8000 - emptyUrl.length - 17);
    const room17 = capture(code, {
      title: "Title",
      href: room17Href,
      selection: "a".repeat(30),
    });
    assert.deepEqual(room17.notices, []);
    assert.equal(room17.navigations.length, 1);
    assert.equal(room17.navigations[0].length, 8000);
    assert.equal(
      new URL(room17.navigations[0]).searchParams.get("body"),
      "a".repeat(17),
    );

    const room18Href =
      "https://example.org/" + "x".repeat(8000 - emptyUrl.length - 18);
    const room18 = capture(code, {
      title: "Title",
      href: room18Href,
      selection: "a".repeat(30),
    });
    assert.deepEqual(room18.notices, []);
    assert.equal(room18.navigations.length, 1);
    assert.equal(room18.navigations[0].length, 8000);
    assert.equal(
      new URL(room18.navigations[0]).searchParams.get("body"),
      "\n[truncated]",
    );
  });

  test(`${form}: never capture selections from password inputs`, () => {
    for (const activeElement of [
      {
        tagName: "INPUT",
        type: "password",
        value: "super-secret",
        selectionStart: 0,
        selectionEnd: 12,
      },
      {
        tagName: "DIV",
        shadowRoot: {
          activeElement: {
            tagName: "input",
            type: "PASSWORD",
            value: "shadow-secret",
            selectionStart: 0,
            selectionEnd: 13,
          },
        },
      },
    ]) {
      const res = capture(code, {
        title: "Login",
        href: "https://example.org/login",
        selection: "should-not-leak",
        activeElement,
      });
      assert.equal(new URL(res.navigations[0]).searchParams.get("body"), "");
    }
  });

  test(`${form}: descend into open shadow DOM and same-origin iframes with outward fallback`, () => {
    const shadow = capture(code, {
      title: "Shadow",
      href: "https://example.org/shadow",
      activeElement: {
        tagName: "DIV",
        shadowRoot: {
          activeElement: {
            tagName: "textarea",
            value: "hello shadow world",
            selectionStart: 6,
            selectionEnd: 12,
          },
        },
      },
    });
    assert.equal(
      new URL(shadow.navigations[0]).searchParams.get("body"),
      "shadow",
    );

    const iframe = capture(code, {
      title: "Frame",
      href: "https://example.org/frame",
      selection: "outer",
      activeElement: {
        tagName: "IFRAME",
        contentDocument: { activeElement: { tagName: "BODY" } },
        contentWindow: { getSelection: () => ({ toString: () => "inner" }) },
      },
    });
    assert.equal(
      new URL(iframe.navigations[0]).searchParams.get("body"),
      "inner",
    );

    const iframeEmptyInner = capture(code, {
      title: "FrameEmpty",
      href: "https://example.org/frame-empty",
      selection: "outer preserved",
      activeElement: {
        tagName: "IFRAME",
        contentDocument: { activeElement: { tagName: "BODY" } },
        contentWindow: { getSelection: () => ({ toString: () => "" }) },
      },
    });
    assert.equal(
      new URL(iframeEmptyInner.navigations[0]).searchParams.get("body"),
      "outer preserved",
    );
  });

  test(`${form}: tolerate cross-origin iframes, empty carets, and null selections`, () => {
    const crossOriginNull = capture(code, {
      title: "CrossNull",
      href: "https://example.org/cross-null",
      selection: "outer fallback",
      activeElement: {
        tagName: "IFRAME",
        contentDocument: null,
      },
    });
    assert.equal(
      new URL(crossOriginNull.navigations[0]).searchParams.get("body"),
      "outer fallback",
    );

    const crossOriginThrow = capture(code, {
      title: "CrossThrow",
      href: "https://example.org/cross-throw",
      selection: "outer fallback",
      activeElement: {
        tagName: "IFRAME",
        get contentDocument() {
          throw new Error("SecurityError");
        },
      },
    });
    assert.equal(
      new URL(crossOriginThrow.navigations[0]).searchParams.get("body"),
      "outer fallback",
    );

    const emptyCaret = capture(code, {
      title: "Caret",
      href: "https://example.org/caret",
      selection: "page selection",
      activeElement: {
        tagName: "INPUT",
        type: "search",
        value: "query",
        selectionStart: 2,
        selectionEnd: 2,
      },
    });
    assert.equal(
      new URL(emptyCaret.navigations[0]).searchParams.get("body"),
      "page selection",
    );

    const nullSel = capture(code, {
      title: "PDF",
      href: "https://example.org/file.pdf",
      nullSelection: true,
    });
    assert.equal(new URL(nullSel.navigations[0]).searchParams.get("body"), "");
  });

  test(`${form}: refuse metadata that cannot fit without changing page identity`, () => {
    for (const metadata of [
      { title: "測".repeat(1000), href: "https://example.org/article" },
      { title: "Title", href: "https://example.org/" + "x".repeat(8000) },
    ]) {
      const { notices, navigations } = capture(code, metadata);
      assert.deepEqual(navigations, []);
      assert.equal(notices.length, 1);
    }
  });
}
