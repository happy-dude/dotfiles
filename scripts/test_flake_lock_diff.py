#!/usr/bin/env python3
"""Unit tests for scripts/flake_lock_diff.py."""

from __future__ import annotations

import json
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path
from typing import Any

SCRIPT_DIR = Path(__file__).resolve().parent
sys.path.insert(0, str(SCRIPT_DIR))

import flake_lock_diff  # noqa: E402


def make_lock(nodes: dict[str, Any], root: str = "root") -> dict[str, Any]:
    return {"version": 7, "root": root, "nodes": nodes}


def github_node(
    rev: str,
    last_modified: int | None,
    *,
    owner: str = "org",
    repo: str = "repo",
    nar_hash: str = "sha256-aaaaaaaaaaaaaaaaaaaaaaaa",
    inputs: dict[str, Any] | None = None,
    flake: bool | None = None,
    original: dict[str, Any] | None = None,
) -> dict[str, Any]:
    locked: dict[str, Any] = {
        "type": "github",
        "owner": owner,
        "repo": repo,
        "rev": rev,
        "narHash": nar_hash,
    }
    if last_modified is not None:
        locked["lastModified"] = last_modified
    node: dict[str, Any] = {"locked": locked}
    if inputs is not None:
        node["inputs"] = inputs
    if flake is not None:
        node["flake"] = flake
    if original is not None:
        node["original"] = original
    return node


class FlakeLockDiffTests(unittest.TestCase):
    def test_direct_and_transitive_changes_and_ordering(self) -> None:
        old = make_lock(
            {
                "root": {
                    "inputs": {
                        "nixpkgs": "nixpkgs",
                        "removed-in": "removed-in",
                        "wrapper": "wrapper",
                    }
                },
                "nixpkgs": github_node(
                    "1111111100000000000000000000000000000000", 1765843200
                ),
                "removed-in": github_node(
                    "2222222200000000000000000000000000000000", 1765756800
                ),
                "wrapper": github_node(
                    "3333333300000000000000000000000000000000",
                    1765756800,
                    inputs={
                        "nixpkgs": ["nixpkgs"],
                        "helper": "helper_2",
                    },
                ),
                "helper_2": github_node(
                    "4444444400000000000000000000000000000000", 1765756800
                ),
            }
        )
        new = make_lock(
            {
                "root": {
                    "inputs": {
                        "added-in": "added-in",
                        "nixpkgs": "nixpkgs",
                        "wrapper": "wrapper",
                    }
                },
                "added-in": github_node(
                    "5555555500000000000000000000000000000000", 1765929600
                ),
                "nixpkgs": github_node(
                    "6666666600000000000000000000000000000000", 1765929600
                ),
                "wrapper": github_node(
                    "3333333300000000000000000000000000000000",
                    1765756800,
                    inputs={
                        "nixpkgs": ["nixpkgs"],
                        "helper": "helper_9",
                    },
                ),
                "helper_9": github_node(
                    "7777777700000000000000000000000000000000", 1765929600
                ),
            }
        )
        diff = flake_lock_diff.format_diff(
            flake_lock_diff.extract_entries(old),
            flake_lock_diff.extract_entries(new),
        )
        lines = diff.splitlines()
        self.assertEqual(len(lines), 4)
        # Direct root inputs appear before transitive paths.
        self.assertIn("+ added-in", lines[0])
        self.assertIn("55555555 (2025-12-17)", lines[0])
        self.assertIn("~ nixpkgs", lines[1])
        self.assertIn(
            "11111111 (2025-12-16) -> 66666666 (2025-12-17)", lines[1]
        )
        self.assertIn("- removed-in", lines[2])
        self.assertIn("22222222 (2025-12-15)", lines[2])
        self.assertIn("~ wrapper/helper", lines[3])
        self.assertIn(
            "44444444 (2025-12-15) -> 77777777 (2025-12-17)", lines[3]
        )
        self.assertNotIn("wrapper/nixpkgs", diff)

    def test_positional_node_renumbering_and_diamond_dag(self) -> None:
        old = make_lock(
            {
                "root": {"inputs": {"left": "left", "right": "right"}},
                "left": github_node(
                    "1111111100000000000000000000000000000000",
                    1765843200,
                    inputs={"shared": "shared_2"},
                ),
                "right": github_node(
                    "3333333300000000000000000000000000000000",
                    1765843200,
                    inputs={"shared": "shared_2"},
                ),
                "shared_2": github_node(
                    "2222222200000000000000000000000000000000", 1765843200
                ),
            }
        )
        new = make_lock(
            {
                "root": {"inputs": {"left": "left", "right": "right"}},
                "left": github_node(
                    "1111111100000000000000000000000000000000",
                    1765843200,
                    inputs={"shared": "shared"},
                ),
                "right": github_node(
                    "3333333300000000000000000000000000000000",
                    1765843200,
                    inputs={"shared": "shared"},
                ),
                "shared": github_node(
                    "2222222200000000000000000000000000000000", 1765843200
                ),
            }
        )
        diff = flake_lock_diff.format_diff(
            flake_lock_diff.extract_entries(old),
            flake_lock_diff.extract_entries(new),
        )
        self.assertEqual(diff, "")

    def test_follows_empty_and_metadata_only_changes(self) -> None:
        old = make_lock(
            {
                "root": {
                    "inputs": {
                        "alpha": "alpha",
                        "beta": ["alpha"],
                        "dropped": [],
                        "old-alias": ["alpha"],
                        "tarball-only": "tarball-only",
                        "nodate": "nodate",
                    }
                },
                "alpha": github_node(
                    "aaaaaaaa00000000000000000000000000000000",
                    1765843200,
                    nar_hash="sha256-1111111111111111",
                    flake=False,
                    original={"type": "github", "ref": "main"},
                ),
                "tarball-only": {
                    "locked": {
                        "type": "tarball",
                        "url": "https://example.invalid/a.tar.gz",
                        "narHash": "sha256-OLDHASH000000000",
                    }
                },
                "nodate": github_node(
                    "dddddddd00000000000000000000000000000000", None
                ),
            }
        )
        new = make_lock(
            {
                "root": {
                    "inputs": {
                        "alpha": "alpha",
                        "beta": "beta",
                        "dropped": [],
                        "new-alias": [],
                        "tarball-only": "tarball-only",
                        "nodate": "nodate",
                    }
                },
                "alpha": github_node(
                    "aaaaaaaa00000000000000000000000000000000",
                    1765843200,
                    nar_hash="sha256-2222222222222222",
                    original={"type": "github", "ref": "release"},
                ),
                "beta": github_node(
                    "bbbbbbbb00000000000000000000000000000000", 1765929600
                ),
                "tarball-only": {
                    "locked": {
                        "type": "tarball",
                        "url": "https://example.invalid/b.tar.gz",
                        "narHash": "sha256-NEWHASH000000000",
                    }
                },
                "nodate": github_node(
                    "eeeeeeee00000000000000000000000000000000", None
                ),
            }
        )
        diff = flake_lock_diff.format_diff(
            flake_lock_diff.extract_entries(old),
            flake_lock_diff.extract_entries(new),
        )
        self.assertIn(
            "aaaaaaaa (2025-12-16) (flake, narHash, original.ref changed)",
            diff,
        )
        self.assertIn("follows alpha -> bbbbbbbb (2025-12-17)", diff)
        self.assertIn("+ new-alias", diff)
        self.assertIn("follows (none)", diff)
        self.assertIn("- old-alias", diff)
        self.assertIn("follows alpha", diff)
        self.assertIn("sha256-OLDHASH00000 -> sha256-NEWHASH00000", diff)
        self.assertIn("dddddddd -> eeeeeeee", diff)
        self.assertNotIn("dropped", diff)

    def test_rejects_cycles_and_invalid_schemas(self) -> None:
        cyclic = make_lock(
            {
                "root": {"inputs": {"a": "a"}},
                "a": github_node(
                    "1111111100000000000000000000000000000000",
                    1765843200,
                    inputs={"b": "a"},
                ),
            }
        )
        with self.assertRaises(ValueError):
            flake_lock_diff.extract_entries(cyclic)

        missing_node = make_lock({"root": {"inputs": {"a": "missing"}}})
        with self.assertRaises(ValueError):
            flake_lock_diff.extract_entries(missing_node)

        missing_locked = make_lock({"root": {"inputs": {"a": "a"}}, "a": {}})
        with self.assertRaises(ValueError):
            flake_lock_diff.extract_entries(missing_locked)

        bad_inputs = make_lock({"root": {"inputs": ["not-a-dict"]}})
        with self.assertRaises(ValueError):
            flake_lock_diff.extract_entries(bad_inputs)

        bad_follows = make_lock({"root": {"inputs": {"a": [""]}}})
        with self.assertRaises(ValueError):
            flake_lock_diff.extract_entries(bad_follows)

    def test_cli_stdin_and_error_exits(self) -> None:
        old = make_lock(
            {
                "root": {"inputs": {"pkg": "pkg"}},
                "pkg": github_node(
                    "1111111100000000000000000000000000000000", 1765843200
                ),
            }
        )
        new = make_lock(
            {
                "root": {"inputs": {"pkg": "pkg"}},
                "pkg": github_node(
                    "9999999900000000000000000000000000000000", 1765929600
                ),
            }
        )
        script = str(SCRIPT_DIR / "flake_lock_diff.py")
        with tempfile.TemporaryDirectory() as tmp:
            new_path = Path(tmp) / "flake.lock"
            new_path.write_text(json.dumps(new), encoding="utf-8")

            ok = subprocess.run(
                [sys.executable, script, "-", str(new_path)],
                input=json.dumps(old),
                text=True,
                capture_output=True,
                check=False,
            )
            self.assertEqual(ok.returncode, 0, ok.stderr)
            self.assertIn("~ pkg", ok.stdout)
            self.assertIn(
                "11111111 (2025-12-16) -> 99999999 (2025-12-17)", ok.stdout
            )

            bad_json = subprocess.run(
                [sys.executable, script, "-", str(new_path)],
                input="not-json",
                text=True,
                capture_output=True,
                check=False,
            )
            self.assertEqual(bad_json.returncode, 1)
            self.assertIn("invalid JSON", bad_json.stderr)

            wrong_ver = subprocess.run(
                [sys.executable, script, "-", str(new_path)],
                input=json.dumps({"version": 6, "root": "root", "nodes": {}}),
                text=True,
                capture_output=True,
                check=False,
            )
            self.assertEqual(wrong_ver.returncode, 1)
            self.assertIn("unsupported flake.lock version", wrong_ver.stderr)

            bad_utf8_path = Path(tmp) / "bad-utf8.lock"
            bad_utf8_path.write_bytes(b"\xff\xfe\xfd")
            bad_utf8 = subprocess.run(
                [sys.executable, script, str(bad_utf8_path), str(new_path)],
                text=True,
                capture_output=True,
                check=False,
            )
            self.assertEqual(bad_utf8.returncode, 1)
            self.assertIn("invalid UTF-8", bad_utf8.stderr)

            both_stdin = subprocess.run(
                [sys.executable, script, "-", "-"],
                text=True,
                capture_output=True,
                check=False,
            )
            self.assertEqual(both_stdin.returncode, 2)


if __name__ == "__main__":
    unittest.main()
