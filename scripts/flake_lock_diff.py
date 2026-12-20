#!/usr/bin/env python3
"""Render a concise diff between two version-7 Nix flake.lock files.

Inputs are keyed by their logical path from the root node (for example
``nixpkgs`` or ``firefox-nightly/flake-compat``) rather than Nix's positional
node keys (such as ``flake-compat_2``), so node renumbering produces no diff.
"""

from __future__ import annotations

import json
import sys
from dataclasses import dataclass
from datetime import UTC, datetime
from pathlib import Path
from typing import Any


@dataclass(frozen=True)
class FollowsEntry:
    target: str


@dataclass(frozen=True)
class LockedEntry:
    locked: dict[str, Any]
    metadata: dict[str, Any]


Entry = FollowsEntry | LockedEntry


def load_lock(source: str) -> dict[str, Any]:
    try:
        if source == "-":
            raw = sys.stdin.read()
        else:
            raw = Path(source).read_text(encoding="utf-8")
    except UnicodeDecodeError as exc:
        raise ValueError(f"{source}: invalid UTF-8: {exc.reason}") from exc
    try:
        data = json.loads(raw)
    except json.JSONDecodeError as exc:
        raise ValueError(f"{source}: invalid JSON: {exc.msg}") from exc
    if not isinstance(data, dict):
        raise ValueError(f"{source}: expected a JSON object")
    if data.get("version") != 7:
        version = data.get("version")
        raise ValueError(
            f"{source}: unsupported flake.lock version: {version!r}"
        )
    root = data.get("root")
    nodes = data.get("nodes")
    if not isinstance(root, str) or not isinstance(nodes, dict):
        raise ValueError(f"{source}: missing root or nodes mapping")
    if root not in nodes or not isinstance(nodes[root], dict):
        raise ValueError(f"{source}: root node {root!r} not found in nodes")
    return data


def extract_entries(data: dict[str, Any]) -> dict[str, Entry]:
    nodes: dict[str, Any] = data["nodes"]
    root: str = data["root"]
    entries: dict[str, Entry] = {}

    def walk(node_id: str, prefix: str, ancestors: frozenset[str]) -> None:
        node = nodes[node_id]
        raw_inputs = node.get("inputs", {})
        if not isinstance(raw_inputs, dict):
            raise ValueError(
                f"node {node_id!r} has non-mapping inputs: {raw_inputs!r}"
            )
        for name in sorted(raw_inputs):
            if not isinstance(name, str) or not name:
                raise ValueError(
                    f"node {node_id!r} has invalid input name: {name!r}"
                )
            target = raw_inputs[name]
            path = f"{prefix}/{name}" if prefix else name
            if isinstance(target, list):
                if not all(isinstance(p, str) and p for p in target):
                    raise ValueError(
                        f"input {path!r} has invalid follows target:"
                        f" {target!r}"
                    )
                entries[path] = FollowsEntry("/".join(target))
            elif isinstance(target, str):
                if target in ancestors:
                    raise ValueError(
                        f"cycle detected at input {path!r} (node {target!r})"
                    )
                child = nodes.get(target)
                if not isinstance(child, dict):
                    raise ValueError(
                        f"input {path!r} references missing node {target!r}"
                    )
                locked = child.get("locked")
                if not isinstance(locked, dict):
                    raise ValueError(
                        f"input {path!r} (node {target!r}) lacks locked"
                        " metadata"
                    )
                metadata = {k: v for k, v in child.items() if k != "inputs"}
                entries[path] = LockedEntry(locked=locked, metadata=metadata)
                walk(target, path, ancestors | {target})
            else:
                raise ValueError(
                    f"input {path!r} has unexpected target: {target!r}"
                )

    walk(root, "", frozenset({root}))
    return entries


def format_date(timestamp: Any) -> str | None:
    if isinstance(timestamp, bool) or not isinstance(timestamp, (int, float)):
        return None
    try:
        dt = datetime.fromtimestamp(timestamp, tz=UTC)
    except (OverflowError, OSError, ValueError):
        return None
    return dt.strftime("%Y-%m-%d")


def format_entry(entry: Entry) -> str:
    if isinstance(entry, FollowsEntry):
        if not entry.target:
            return "follows (none)"
        return f"follows {entry.target}"
    locked = entry.locked
    rev = locked.get("rev")
    nar_hash = locked.get("narHash")
    url = locked.get("url")
    local_path = locked.get("path")
    if isinstance(rev, str) and rev:
        ident = rev[:8]
    elif isinstance(nar_hash, str) and nar_hash:
        ident = nar_hash[:19]
    elif isinstance(url, str) and url:
        ident = url
    elif isinstance(local_path, str) and local_path:
        ident = local_path
    else:
        ident = "<locked>"
    date_str = format_date(locked.get("lastModified"))
    if date_str is not None:
        return f"{ident} ({date_str})"
    return ident


def changed_metadata_fields(
    old_meta: dict[str, Any], new_meta: dict[str, Any]
) -> list[str]:
    fields: list[str] = []
    for key in sorted(old_meta.keys() | new_meta.keys()):
        old_val = old_meta.get(key)
        new_val = new_meta.get(key)
        if old_val == new_val:
            continue
        if (
            key in {"locked", "original"}
            and isinstance(old_val, dict)
            and isinstance(new_val, dict)
        ):
            for subkey in sorted(old_val.keys() | new_val.keys()):
                if old_val.get(subkey) != new_val.get(subkey):
                    name = subkey if key == "locked" else f"{key}.{subkey}"
                    fields.append(name)
        else:
            fields.append(key)
    return fields


def format_diff(
    old_entries: dict[str, Entry], new_entries: dict[str, Entry]
) -> str:
    all_paths = sorted(
        old_entries.keys() | new_entries.keys(),
        key=lambda p: ("/" in p, p),
    )
    rows: list[tuple[str, str, str]] = []
    for path in all_paths:
        old = old_entries.get(path)
        new = new_entries.get(path)
        if old == new:
            continue
        if old is None:
            assert new is not None
            rows.append(("+", path, format_entry(new)))
        elif new is None:
            rows.append(("-", path, format_entry(old)))
        else:
            old_text = format_entry(old)
            new_text = format_entry(new)
            if (
                old_text == new_text
                and isinstance(old, LockedEntry)
                and isinstance(new, LockedEntry)
            ):
                changed = changed_metadata_fields(old.metadata, new.metadata)
                detail = f"{old_text} ({', '.join(changed)} changed)"
            else:
                detail = f"{old_text} -> {new_text}"
            rows.append(("~", path, detail))

    if not rows:
        return ""

    width = max(len(path) for _, path, _ in rows)
    return (
        "\n".join(
            f"  {marker} {path:<{width}}  {detail}"
            for marker, path, detail in rows
        )
        + "\n"
    )


def main(arguments: list[str]) -> int:
    if len(arguments) != 2:
        print(
            "usage: flake_lock_diff.py <old-lock|-> <new-lock|->",
            file=sys.stderr,
        )
        return 2
    old_src, new_src = arguments
    if old_src == "-" and new_src == "-":
        print(
            "error: cannot read both lock files from stdin",
            file=sys.stderr,
        )
        return 2
    try:
        old_entries = extract_entries(load_lock(old_src))
        new_entries = extract_entries(load_lock(new_src))
    except (OSError, ValueError) as exc:
        print(f"error: {exc}", file=sys.stderr)
        return 1

    output = format_diff(old_entries, new_entries)
    if output:
        sys.stdout.write(output)
    return 0


if __name__ == "__main__":
    raise SystemExit(main(sys.argv[1:]))
