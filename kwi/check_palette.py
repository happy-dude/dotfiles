"""Keep Kwi's native scheme in sync with Ghostty's bundled theme."""

import configparser
import sys
from pathlib import Path


def check_palette(ghostty: Path, kwi: Path) -> None:
    colors: dict[str, str] = {}
    for line in ghostty.read_text(encoding="utf-8").splitlines():
        key, _, value = line.partition("=")
        key = key.strip()
        if key == "palette":
            key, value = value.split("=", 1)
        elif key not in {"foreground", "background"}:
            continue
        colors[key.strip()] = value.strip().removeprefix("#").lower()

    scheme = configparser.ConfigParser(interpolation=None, delimiters=("=",))
    scheme.optionxform = str
    with kwi.open(encoding="utf-8") as file:
        scheme.read_file(file)

    def compare(group: str, key: str) -> None:
        actual = bytes(map(int, scheme[group]["Color"].split(","))).hex()
        assert actual == colors[key], f"[{group}]: #{actual} != #{colors[key]}"

    compare("Foreground", "foreground")
    compare("Background", "background")
    for index in range(8):
        compare(f"Color{index}", str(index))
        compare(f"Color{index}Intense", str(index + 8))


if __name__ == "__main__":
    check_palette(Path(sys.argv[1]), Path(sys.argv[2]))
