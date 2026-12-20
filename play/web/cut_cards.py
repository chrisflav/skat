"""Cuts the 32 Skat cards and one back out of the CC0 deck "English pattern playing cards deck
PLUS CC0" (Loren Osborn, after Dmitry Fomin and Guy vandegrift; Wikimedia Commons,
https://commons.wikimedia.org/wiki/File:English_pattern_playing_cards_deck_PLUS_CC0.svg).

    python web/cut_cards.py web/deck/English_pattern_playing_cards_deck_PLUS_CC0.svg web/play/cards

Writes one SVG per card, named in our notation (`CJ.svg`, `S10.svg`, `HA.svg`, ...), plus
`back.svg`. Each file holds the card's group and only the definitions it refers to.

The deck is a grid (5109 × 2883 user units): rows ♠ ♥ ♦ ♣ and a row of extras, columns
A 2 … 10 J Q K, cells 390 apart horizontally and 570 vertically, cards 359 × 539. The group
of every cell was measured once (bounding boxes in a browser) and is listed below; the
script checks that each group sits in its column.
"""

import argparse
import copy
import re
import sys
import xml.etree.ElementTree as ET
from pathlib import Path

SVG = "http://www.w3.org/2000/svg"
NS = {
    "": SVG,
    "svg": SVG,
    "rdf": "http://www.w3.org/1999/02/22-rdf-syntax-ns#",
    "cc": "http://creativecommons.org/ns#",
    "dc": "http://purl.org/dc/elements/1.1/",
    "xlink": "http://www.w3.org/1999/xlink",
}

# Top-level groups of layer2 per row (♠ ♥ ♦ ♣), columns A 2 3 4 5 6 7 8 9 10 J Q K.
GRID = {
    "S": "g81759 g3033 g3035-5 g3079 g3088 g3062-9 g3071 g3102 g3089 g3113 g3772 g3687 g3568",
    "H": "g3028 g3026-3 g3035 g3044-9 g3053 g3062-5 g3071-5 g3087-0 g3089-8 g3113-5 g3725 g3761-1 g3914",
    "D": "g3197 g3026-1 g3042 g3044 g3053-3 g3015 g3092 g2996 g3089-86 g3106-7 g3581 g3589 g4750",
    "C": "g3035-04 g3026 g3035-0 g3044-2 g3053-0 g3062 g3078 g3087 g3089-3 g3106 g9009 g3761 g3760",
}
ROWS = "SHDC"
# Skat ranks and their columns (A is column 0).
RANKS = {"7": 6, "8": 7, "9": 8, "10": 9, "J": 10, "Q": 11, "K": 12, "A": 0}
BACK = ("g9871", 40.5658, 2309.2791)  # the plain blue back, 1st card of the extras row

# Card box of row r, column c (stroke excluded) in document units.
X0, Y0, DX, DY, W, H = 39.6856, 30.5, 390.0, 570.0, 359.0, 539.0
LAYER_SHIFT = "translate(9.1856127,0)"  # transform of layer2
MARGIN = 1.0  # the card outline's stroke

URL = re.compile(r"url\(#([^)]+)\)")
LONG = re.compile(r"(-?\d+\.\d{3,})(e-?\d+)?")
GEOMETRY = {"d", "transform", "points", "x", "y", "width", "height", "cx", "cy", "r", "rx", "ry",
            "x1", "y1", "x2", "y2", "fx", "fy", "offset", "stdDeviation", "style"}


def refs(el):
    """Ids referred to by `url(#id)` anywhere in `el`."""
    out = set()
    for e in el.iter():
        for v in e.attrib.values():
            out.update(URL.findall(v))
    return out


def shorten(value):
    """Numbers to 2 decimals (a card is drawn at most a few hundred pixels high)."""
    return LONG.sub(lambda m: f"{float(m.group(0)):.2f}".rstrip("0").rstrip("."), value)


def minify(el, keep):
    """Drops ids nobody refers to and over-precise numbers, in place."""
    for e in el.iter():
        if e.get("id") not in keep:
            e.attrib.pop("id", None)
        for k, v in list(e.attrib.items()):
            if k.split("}")[-1] in GEOMETRY:
                e.set(k, shorten(v))


def translate_of(el):
    m = re.fullmatch(r"\s*translate\(([-\d.e]+)[ ,]+([-\d.e]+)\)\s*", el.get("transform", ""))
    return (float(m.group(1)), float(m.group(2))) if m else None


def card_svg(group, defs_by_id, x, y):
    needed, todo = set(), refs(group)
    while todo:
        i = todo.pop()
        if i in needed or i not in defs_by_id:
            continue
        needed.add(i)
        todo |= refs(defs_by_id[i])
    vb = f"{x - MARGIN:.4f} {y - MARGIN:.4f} {W + 2 * MARGIN:g} {H + 2 * MARGIN:g}"
    root = ET.Element(f"{{{SVG}}}svg", {"viewBox": vb, "width": "361", "height": "541"})
    if needed:
        defs = ET.SubElement(root, f"{{{SVG}}}defs")
        for i in sorted(needed):
            defs.append(copy.deepcopy(defs_by_id[i]))
    layer = ET.SubElement(root, f"{{{SVG}}}g", {"transform": LAYER_SHIFT})
    layer.append(copy.deepcopy(group))
    minify(root, needed)
    return ET.tostring(root, encoding="unicode")


def main():
    ap = argparse.ArgumentParser(description=__doc__.split("\n\n")[0])
    ap.add_argument("deck", type=Path)
    ap.add_argument("out", type=Path)
    a = ap.parse_args()
    for k, v in NS.items():
        if k not in ("", "svg"):
            ET.register_namespace(k, v)
    ET.register_namespace("", SVG)
    root = ET.parse(a.deck).getroot()
    defs = root.find(f"{{{SVG}}}defs")
    defs_by_id = {d.get("id"): d for d in defs.iter() if d.get("id")}
    layer2 = next(g for g in root if g.get("id") == "layer2")
    groups = {g.get("id"): g for g in layer2}
    a.out.mkdir(parents=True, exist_ok=True)
    jobs = []
    for suit, ids in GRID.items():
        ids = ids.split()
        assert len(ids) == 13
        r = ROWS.index(suit)
        for rank, col in RANKS.items():
            jobs.append((f"{suit}{rank}", ids[col], X0 + col * DX, Y0 + r * DY))
    jobs.append(("back", *BACK))
    for name, gid, x, y in jobs:
        g = groups[gid]
        t = translate_of(g)
        # groups with a plain translate start their card outline at x = 0.5 locally
        if t is not None and abs(t[0] + 9.1856 + 0.5 - x) > 0.5:
            sys.exit(f"{name}: group {gid} is not in its cell")
        (a.out / f"{name}.svg").write_text(card_svg(g, defs_by_id, x, y) + "\n")
    total = sum((a.out / f"{n}.svg").stat().st_size for n, *_ in jobs)
    print(f"wrote {len(jobs)} cards to {a.out} ({total / 1e6:.2f} MB)")


if __name__ == "__main__":
    main()
