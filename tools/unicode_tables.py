#!/usr/bin/env python3
"""Writes src/fortsearch_unicode_tables.f90 from the Unicode data of Python."""
import sys
import unicodedata as u

DROPPED = [(0x0300, 0x036F), (0x0591, 0x05C7), (0x0640, 0x0640), (0x064B, 0x065F), (0x0670, 0x0670),
           (0x1AB0, 0x1AFF), (0x1DC0, 0x1DFF), (0x20D0, 0x20FF), (0xFE00, 0xFE0F), (0xFE20, 0xFE2F)]
JOINERS = {0x00AD, 0x200C, 0x200D, 0x2060}
KEPT = {0xE4, 0xF6, 0xFC, 0xDF, 0x439}
SPECIAL = {0x1E9E: [0xDF], 0xC4: [0xE4], 0xD6: [0xF6], 0xDC: [0xFC], 0x419: [0x439], 0x3C2: [0x3C3],
           0xF8: [111], 0xD8: [111], 0x111: [100], 0x110: [100], 0x142: [108], 0x141: [108], 0x131: [105],
           0x130: [105], 0xE6: [97, 101], 0xC6: [97, 101], 0x153: [111, 101], 0x152: [111, 101],
           0xFE: [116, 104], 0xDE: [116, 104], 0xF0: [100], 0xD0: [100], 0x2BC: [39], 0x2019: [39], 0xFF07: [39]}
UNSPACED = [(0x0E00, 0x0EFF), (0x1000, 0x109F), (0x1780, 0x17FF), (0x3040, 0x30FF), (0x31F0, 0x31FF),
            (0x3400, 0x4DBF), (0x4E00, 0x9FFF), (0xAC00, 0xD7A3), (0xF900, 0xFAFF), (0xFF66, 0xFF9F),
            (0x20000, 0x323AF)]

# ideographs and signs in squares, which have rare counterparts for compatibility only
AS_THEY_ARE = [(0x2E80, 0x2FDF), (0x3130, 0x33FF), (0xF900, 0xFAFF), (0xFB50, 0xFDFF), (0x1F100, 0x1F2FF), (0x2F800, 0x2FA1F),
              (0xFE70, 0xFEFF)]


def is_dropped(c):
    return any(a <= c <= b for a, b in DROPPED)


def is_word(c):
    return u.category(chr(c))[0] in "LNM"


def fold(c):
    if c in KEPT:
        return [c]
    if c in SPECIAL:
        return SPECIAL[c]
    if c in JOINERS or is_dropped(c):
        return []
    if not is_word(c) or any(a <= c <= b for a, b in AS_THEY_ARE):
        return [c]
    parts = u.normalize("NFKD", u.normalize("NFKD", chr(c)).casefold())
    kept = "".join(x for x in parts if not is_dropped(ord(x)))
    result = [ord(x) for x in u.normalize("NFC", kept) if is_word(ord(x))]
    return result if 0 < len(result) <= 3 else [c]


def runs(pairs):
    """Runs (first, last, step, delta) of code points that move by the same distance."""
    out = []
    for c, t in pairs:
        if out:
            r = out[-1]
            if t - c == r[3] and (c - r[1] == r[2] or (r[0] == r[1] and c - r[1] <= 2)):
                r[2] = c - r[1]
                r[1] = c
                continue
        out.append([c, c, 1, t - c])
    return out


def ranges(test):
    out = []
    for c in range(0x80, 0x110000):
        if 0xD800 <= c <= 0xDFFF or not test(c):
            continue
        if out and out[-1][1] == c - 1:
            out[-1][1] = c
        else:
            out.append([c, c])
    return out


def write(name, values, out):
    """A parameter array, in pieces since a statement has at most 255 lines."""
    pieces = [values[i:i + 1500] for i in range(0, len(values), 1500)]
    names = [name if len(pieces) == 1 else f"{name}_{i + 1}" for i in range(len(pieces))]
    for n, piece in zip(names, pieces):
        access = "public" if len(pieces) == 1 else "private"
        text = f"    integer, parameter, {access} :: {n}({len(piece)}) = ["
        line = text
        for i, v in enumerate(piece):
            item = f"{v}" + (", " if i < len(piece) - 1 else "]")
            if len(line) + len(item) > 130:
                out.append(line.rstrip() + " &")
                line = "        "
            line += item
        out.append(line)
    if len(pieces) > 1:
        out.append(f"    integer, parameter, public :: {name}({len(values)}) = [{', '.join(names)}]")


def main():
    single, multiple = [], []
    for c in range(0x80, 0x110000):
        if 0xD800 <= c <= 0xDFFF:
            continue
        t = fold(c)
        if len(t) == 1 and t[0] != c:
            single.append((c, t[0]))
        elif len(t) != 1:
            multiple.append((c, t))
    r = runs(single)
    out = ["module fortsearch_unicode_tables",
           f"    !! Written by tools/unicode_tables.py from Unicode {u.unidata_version}. Not to be edited.",
           "    implicit none", "    private", "",
           "    ! runs of code points, `RUN_STEP` apart, that fold to one `RUN_MOVE` further"]
    for k, name in enumerate(["RUN_FIRST", "RUN_LAST", "RUN_STEP", "RUN_MOVE"]):
        write(name, [x[k] for x in r], out)
    out.append("    ! code points that fold to none, two or three others. 0: none")
    write("MANY_FROM", [c for c, _ in multiple], out)
    for k in range(3):
        write(f"MANY_TO{k + 1}", [(t + [0, 0, 0])[k] for _, t in multiple], out)
    out.append("    ! letters, digits and marks")
    w = ranges(lambda c: is_word(c) or c in JOINERS)
    write("WORD_FIRST", [a for a, _ in w], out)
    write("WORD_LAST", [b for _, b in w], out)
    out.append("    ! scripts without spaces between words, and Hangul")
    write("UNSPACED_FIRST", [a for a, _ in UNSPACED], out)
    write("UNSPACED_LAST", [b for _, b in UNSPACED], out)
    out += ["", "end module fortsearch_unicode_tables", ""]
    open(sys.argv[1], "w").write("\n".join(out))
    print(len(single), len(r), len(multiple), len(w), len(out))


main()
