{
  homes,
  lib,
  pkgs,
}: let
  mkCheck = import ../lib/mkCheck.nix {inherit pkgs;};
  expectedSkills = [
    "socratic-tutor"
    "teach"
  ];
  skillLinkSpec =
    lib.mapAttrs (
      _: home:
        lib.genAttrs expectedSkills (name: {
          claude = builtins.toString home.config.home.file.".claude/skills/${name}".source;
          codex = builtins.toString home.config.home.file.".codex/skills/${name}".source;
        })
    )
    homes;
in {
  agent-skills = mkCheck {
    name = "agent-skills-check";
    tools = [pkgs.python3];
    script = ''
      python3 - ${pkgs.writeText "agent-skills-spec.json" (builtins.toJSON skillLinkSpec)} <<'PYTHON'
      import json
      import re
      import sys
      from pathlib import Path

      spec = json.loads(Path(sys.argv[1]).read_text(encoding="utf-8"))
      assert spec, "expected at least one home profile"
      teach_companions = (
          "MISSION-FORMAT.md",
          "RESOURCES-FORMAT.md",
          "LEARNING-RECORD-FORMAT.md",
      )

      for profile, skills in sorted(spec.items()):
          for skill_name, targets in sorted(skills.items()):
              claude_dir = Path(targets["claude"])
              codex_dir = Path(targets["codex"])
              assert claude_dir == codex_dir, (
                  f"{profile}: .claude/skills/{skill_name} ({claude_dir}) != "
                  f".codex/skills/{skill_name} ({codex_dir})"
              )
              skill_md = claude_dir / "SKILL.md"
              assert skill_md.is_file(), f"{profile}: missing {skill_md}"
              text = skill_md.read_text(encoding="utf-8")
              m = re.match(r"^---\n(.*?)\n---\n", text, re.S)
              assert m, f"{profile}: {skill_md} missing YAML frontmatter"
              name_match = re.search(
                  r'^name:\s*"?([A-Za-z0-9_-]+)"?\s*$', m.group(1), re.M
              )
              assert name_match and name_match.group(1) == skill_name, (
                  f"{profile}: {skill_md} frontmatter name mismatch: "
                  f"{name_match.group(1) if name_match else None!r} != {skill_name!r}"
              )
              if skill_name == "teach":
                  for rel in teach_companions:
                      companion = claude_dir / rel
                      assert companion.is_file(), (
                          f"{profile}: missing teach companion {companion}"
                      )

      print(f"verified {len(spec)} profiles x {len(next(iter(spec.values())))} skills")
      PYTHON
    '';
  };

  # review-sheet uses an out-of-store liveLink (so edits apply without a switch),
  # which points outside the Nix build sandbox and cannot be inspected through
  # expectedSkills in agent-skills above; verify link parity here and validate
  # frontmatter + unit tests from the store copy of ./skills/review-sheet.
  review-sheet = assert lib.all (
    name: let
      files = homes.${name}.config.home.file;
    in
      assert lib.assertMsg (files ? ".claude/skills/review-sheet" && files ? ".codex/skills/review-sheet")
      "${name}: missing .claude/skills/review-sheet or .codex/skills/review-sheet link";
      assert lib.assertMsg (toString files.".claude/skills/review-sheet".source == toString files.".codex/skills/review-sheet".source)
      "${name}: .claude/skills/review-sheet and .codex/skills/review-sheet sources differ"; true
  ) (builtins.attrNames homes);
    mkCheck {
      name = "review-sheet-check";
      tools = [pkgs.python3];
      script = ''
        python3 - ${./skills/review-sheet}/SKILL.md <<'PYTHON'
        import re
        import sys
        from pathlib import Path

        text = Path(sys.argv[1]).read_text(encoding="utf-8")
        m = re.match(r"^---\n(.*?)\n---\n", text, re.S)
        assert m, "review-sheet/SKILL.md missing YAML frontmatter"
        name = re.search(r'^name:\s*"?([A-Za-z0-9_-]+)"?\s*$', m.group(1), re.M)
        assert name and name.group(1) == "review-sheet", (
            f"unexpected review-sheet skill name: {name.group(1) if name else None!r}"
        )
        PYTHON
        python3 -m unittest discover -s ${./skills/review-sheet}/scripts -p 'test_*.py' -v
      '';
    };
  kagi-prompt-budget = mkCheck {
    name = "kagi-prompt-budget-check";
    tools = [pkgs.python3];
    script = ''
      python3 - ${./prompts} <<'PYTHON'
      import sys
      from pathlib import Path

      # The Kagi assistant field accepts this many characters. Report every
      # prompt that overruns, and how much room the rest have left, so that a
      # prompt approaching the limit is visible before it crosses it.
      limit = 20_000
      report = []
      over = []
      for path in sorted(Path(sys.argv[1]).glob("kagi-*.md")):
          label = path.name
          length = len(path.read_text(encoding="utf-8"))
          report.append(f"{label}: {length} of {limit} characters")
          if length > limit:
              over.append(f"{label}: {length - limit} characters over")
      if not report:
          raise SystemExit("no kagi-*.md prompts found")
      print("\n".join(report))
      if over:
          raise SystemExit("\n".join(over))
      PYTHON
    '';
  };

  agents-md-budget = mkCheck {
    name = "agents-md-budget-check";
    tools = [pkgs.python3];
    script = ''
      python3 - ${../AGENTS.md} <<'PYTHON'
      import sys
      from pathlib import Path

      # Codex's default project_doc_max_bytes is 32,768 bytes. Fail before
      # AGENTS.md reaches that ceiling and report remaining headroom.
      limit = 32_768
      size = Path(sys.argv[1]).stat().st_size
      remaining = limit - size
      print(f"AGENTS.md: {size} of {limit} bytes ({remaining} remaining)")
      if size >= limit:
          raise SystemExit(
              f"AGENTS.md is {size} bytes (must stay strictly below {limit})"
          )
      PYTHON
    '';
  };
}
