"""Check Kwi's packaged desktop entry and its GUI/PTY environment boundary."""

import configparser
import json
import os
import shlex
import socket
import subprocess
import sys
from collections.abc import Iterator
from contextlib import contextmanager
from pathlib import Path


def desktop(file: Path) -> configparser.ConfigParser:
    config = configparser.ConfigParser(interpolation=None, delimiters=("=",))
    config.optionxform = str
    with file.open(encoding="utf-8") as contents:
        config.read_file(contents)
    return config


def check_desktop(package: Path, upstream_desktop: Path) -> None:
    binary = str(package / "bin/kwi")
    assert os.access(binary, os.X_OK) and package.is_absolute(), binary
    applications = package / "share/applications"
    installed = applications / "org.kde.kwi.desktop"
    assert set(applications.glob("*.desktop")) == {installed}
    entry, original = desktop(installed), desktop(upstream_desktop)
    for group, key, flags in (
        ("Desktop Entry", "TryExec", []),
        ("Desktop Entry", "Exec", []),
        ("Desktop Action NewWindow", "Exec", []),
        ("Desktop Action NewTab", "Exec", ["--new-tab"]),
    ):
        value = entry[group].pop(key)
        tokens = [value] if key == "TryExec" else shlex.split(value)
        assert tokens == [binary, *flags], (group, key, tokens)
        del original[group][key]
    assert entry == original, "non-launch desktop metadata differs"
    actions = entry["Desktop Entry"]["Actions"].split(";")
    assert {"NewWindow", "NewTab"}.issubset(actions), actions
    services = (
        "share/dbus-1/services",
        "lib/systemd/user",
        "share/systemd/user",
    )
    for relative in services:
        assert not any((package / relative).glob("*.service")), relative


def probe(args: list[str]) -> None:
    env = os.environ
    report = {
        "args": args,
        "cwd": os.getcwd(),
        "graphics": {
            k: env[k] for k in env["KWI_TEST_GL"].split() if k in env
        },
        "ordinary": env.get("KWI_TEST_KEEP"),
        "pty": all(os.isatty(fd) for fd in range(3)),
        "session": env["KWI_SESSION_ID"],
    }
    with socket.socket(socket.AF_UNIX) as conn:
        conn.settimeout(30)
        conn.connect(env["KWI_TEST_SOCKET"])
        conn.sendall(json.dumps(report).encode())
        conn.shutdown(socket.SHUT_WR)
        # Closing the connection releases this PTY after inspection or a split.
        conn.recv(1)


@contextmanager
def expect_pane(
    listener: socket.socket, expected: dict[str, object]
) -> Iterator[str]:
    conn, _ = listener.accept()
    with conn, conn.makefile("rb") as message:
        conn.settimeout(5)
        report = json.load(message)
        session = report.pop("session")
        assert report == expected, (report, expected)
        yield session


def main(
    package: Path, upstream_desktop: Path, drivers: str, graphics: list[str]
) -> None:
    check_desktop(package, upstream_desktop)
    cwd = Path.cwd() / "working directory"
    path = str(Path(os.environ["XDG_RUNTIME_DIR"]) / "probe.sock")
    ordinary = "ordinary host value"
    env = os.environ | dict.fromkeys(graphics, "/missing-graphics-path")
    env.update(
        LIBGL_ALWAYS_SOFTWARE="1",
        KWI_TEST_SOCKET=path,
        KWI_TEST_GL=" ".join(graphics),
        KWI_TEST_KEEP=ordinary,
    )
    shell = env["SHELL"]
    arg = "one argument with spaces"
    presets = Path(env["XDG_DATA_HOME"]) / "kwi/presets"
    presets.mkdir(parents=True)
    (presets / "check.preset").write_text(
        "[General]\nFormat=KwiLaunchPreset\nVersion=1\nName=Check\n"
        f"[Launch]\nCommand={shell},{arg}\n"
        "Environment=LIBGL_ALWAYS_SOFTWARE=0\n"
    )
    kwi = package / "bin/kwi"
    command_args = ["command", arg, ""]
    direct = ["-e", sys.executable, __file__, "--probe", *command_args]
    preset = ["--preset", "Check"]
    preset_environment = {"LIBGL_ALWAYS_SOFTWARE": "0"}
    cases = (
        ([], ["shell"], {}),
        (direct, command_args, {}),
        (preset, ["shell", arg], preset_environment),
        # Last: from here on the default preset is the one written below.
        ([], ["shell", arg], preset_environment),
    )
    settings = Path(env["XDG_CONFIG_HOME"]) / "kwiterminalrc"
    default_preset = (presets / "check.preset").as_uri()
    with socket.socket(socket.AF_UNIX) as listener:
        listener.bind(path)
        listener.listen(1)
        listener.settimeout(60)
        for case, (options, args, overrides) in enumerate(cases):
            if case == len(cases) - 1:
                settings.write_text(
                    f"[Presets]\nDefaultPreset={default_preset}\n"
                )
            expected = {
                "args": args,
                "cwd": str(cwd),
                "graphics": overrides,
                "ordinary": ordinary,
                "pty": True,
            }
            with subprocess.Popen([kwi, *options], env=env, cwd=cwd) as gui:
                try:
                    with expect_pane(listener, expected) as target:
                        environ = Path(f"/proc/{gui.pid}/environ").read_bytes()
                        driver = f"LIBGL_DRIVERS_PATH={drivers}".encode()
                        assert drivers and driver in environ.split(b"\0"), (
                            "Kwi did not receive the configured Mesa drivers"
                        )
                        if options == preset:
                            # Override the command, not the target's preset.
                            split = ["--split", "right", "--target", target]
                            subprocess.run(
                                [kwi, *split, *direct],
                                env=env,
                                cwd=cwd,
                                check=True,
                                timeout=30,
                            )
                            with expect_pane(
                                listener, expected | {"args": command_args}
                            ) as pane:
                                assert pane and pane != target, (target, pane)
                    assert gui.wait(timeout=30) == 0, options
                finally:
                    gui.kill()


if __name__ == "__main__":
    if sys.argv[1] == "--probe":
        probe(sys.argv[2:])
    else:
        main(Path(sys.argv[1]), Path(sys.argv[2]), sys.argv[3], sys.argv[4:])
