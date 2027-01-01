"""Check assumed readings of the ROM 3.1-99 Table 4.2 C_CT graph (p. 134) from the free PDF (#7718).

Reproduce:
    curl -o rom31.pdf "https://www.puertos.es/system/files/2024-04/ROM%203.1-99.pdf"
    pdfimages -f 136 -l 136 -png rom31.pdf cct      # PDF page 136 = printed p. 134
    python scripts/tug/digitise_rom31_cct.py cct-000.png

PDF sha256 used on 25 Dec 2026: 77a5d9643b3efe17e94ef2b02da79cfcb09e31aeed7a1dd61ad4b9ed075a8d88.
The figure is a 532 x 450 px 1-bit image. Grid lines are found as columns and
rows with long ink runs; axis values 1 to 7 are fitted to them. With the grid
masked, the stroke centre is read per row on the steep part (C_CT >= 2.6) and
per column elsewhere, then linearly interpolated at the tabulated abscissae.
Outside the sampled stroke the result is None. The value 1.06 at 7.0 is
an assumed endpoint. From 5.8 the stroke may overlap the C_CT = 1 grid
line, leaving only its upper edge (the assumed range is between 1.00
and the read). Needs numpy and Pillow; neither is a package dependency.
"""

from __future__ import annotations

import sys

import numpy as np
from PIL import Image

ABSCISSAE = (1.2, 1.3, 1.4, 1.5, 1.6, 1.7, 1.8, 1.9, 2.0, 2.2, 2.5, 3.0, 3.5, 4.0,
             4.5, 5.0, 5.5, 6.0, 7.0)


def _lines(counts: np.ndarray, threshold: float) -> list[float]:
    idx = np.where(counts > threshold)[0]
    groups: list[list[int]] = []
    for i in idx:
        if groups and i - groups[-1][-1] <= 1:
            groups[-1].append(int(i))
        else:
            groups.append([int(i)])
    return [float(np.mean(g)) for g in groups]


def digitise(path: str) -> list[tuple[float, float | None]]:
    ink = np.array(Image.open(path).convert("L")) < 128
    h, w = ink.shape
    vx = _lines(ink.sum(0), 0.25 * h)
    hy = _lines(ink.sum(1), 0.25 * w)
    if len(vx) != 7 or len(hy) != 7:
        raise SystemExit(f"expected a 7 x 7 grid, found {len(vx)} x {len(hy)}")
    fx = np.polyfit(vx, range(1, 8), 1)
    fy = np.polyfit(hy, range(7, 0, -1), 1)
    m = ink.copy()
    for x in vx:
        m[:, int(x - 3):int(x + 4)] = False
    for y in hy:
        m[int(y - 3):int(y + 4), :] = False
    m[:, :int(vx[0] - 3)] = False
    m[:, int(vx[-1] + 4):] = False
    m[:int(hy[0] - 3), :] = False
    m[int(hy[-1] + 4):, :] = False
    pts = []
    for r in range(h):
        c = np.where(m[r])[0]
        if len(c) and np.polyval(fy, r) >= 2.6:
            pts.append((float(np.polyval(fx, c.mean())), float(np.polyval(fy, r))))
    for c in range(w):
        r = np.where(m[:, c])[0]
        if len(r):
            x, y = float(np.polyval(fx, c)), float(np.polyval(fy, r.mean()))
            if y < 2.6 and x >= 1.9:
                pts.append((x, y))
    pts.sort()
    xs = np.array([p[0] for p in pts])
    ys = np.array([p[1] for p in pts])
    if not pts:
        raise ValueError("no stroke samples")
    return [(a, float(np.interp(a, xs, ys)) if xs[0] <= a <= xs[-1] else None)
            for a in ABSCISSAE]


if __name__ == "__main__":
    for ratio, cct in digitise(sys.argv[1]):
        label = "outside sampled range" if cct is None else f"{cct:.3f}"
        print(f"{ratio:4.1f}  {label}")
