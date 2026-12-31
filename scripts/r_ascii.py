"""Escapa (--fix) o detecta caracteres no ASCII en cadenas de código R (R CMD check los rechaza).

Los comentarios y la documentación roxygen pueden llevar tildes; las cadenas literales usan \\uXXXX.
"""

import re
import sys
from pathlib import Path

STRING = re.compile(r'"(?:[^"\\]|\\.)*"')


def escape(line: str) -> str:
    if line.lstrip().startswith("#"):
        return line
    return STRING.sub(lambda m: "".join(c if ord(c) < 128 else f"\\u{ord(c):04x}" for c in m.group(0)), line)


def main() -> int:
    fix = "--fix" in sys.argv
    bad = []
    for f in sorted(Path("engine/R").glob("*.R")):
        text = f.read_text(encoding="utf-8")
        new = "\n".join(escape(ln) for ln in text.split("\n"))
        if new != text:
            if fix:
                f.write_text(new, encoding="utf-8")
            else:
                bad.append(str(f))
    if bad:
        print("Cadenas R con caracteres no ASCII (make fix-r-ascii):", ", ".join(bad))
        return 1
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
