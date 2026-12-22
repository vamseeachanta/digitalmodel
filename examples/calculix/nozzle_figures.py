"""Redraw the two report figures from the saved four-mesh study, without a solver."""

from math import log2, pi
from pathlib import Path

DOCS = Path(__file__).resolve().parents[2] / "docs/domains/asset-integrity"


def table(text, column):
    """Find a mesh table by its header and read the printed numeric columns."""
    lines = iter(text.splitlines())

    def cells(line):
        return [cell.strip() for cell in line.strip("|").split("|")]

    for line in lines:
        if line.startswith("| h (mm) |") and column in cells(line):
            headers = cells(line)
            break
    else:
        raise ValueError(f"Missing mesh table with {column}")
    next(lines)  # Markdown alignment
    rows = []
    for line in lines:
        if not line.startswith("|"):
            break
        values = (
            float(s.replace("−", "-").replace(",", "").rstrip("%")) for s in cells(line)
        )
        rows.append(dict(zip(headers, values, strict=True)))
    return rows


def chart(title, h, ticks, series):
    """Equal horizontal intervals represent successive halvings of the corner size."""
    x = [46 + 250 * log2(h[0] / size) / log2(h[0] / h[-1]) for size in h]

    def y(value):
        return 177 - 146 * (value - ticks[0]) / (ticks[-1] - ticks[0])

    parts = [
        '<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 396 230" role="img">',
        f"<title>{title}</title>",
        '<rect width="396" height="230" fill="white"/>',
        '<g font-family="Arial, sans-serif" font-size="13" fill="#344863">',
        f'<text x="46" y="15" font-weight="bold">{title}</text>',
    ]
    for tick in ticks:
        parts.extend(
            [
                f'<path d="M46 {y(tick):.2f}h250" stroke="#d4deea"/>',
                f'<text x="36" y="{y(tick) + 4:.2f}" text-anchor="end">{tick:g}</text>',
            ]
        )
    for pos, size in zip(x, h, strict=True):
        parts.append(
            f'<text x="{pos:.2f}" y="198" text-anchor="middle">{size:g}</text>'
        )
    parts.append(
        '<text x="171" y="220" text-anchor="middle">Corner spacing h (mm)</text>'
    )
    for label, color, values in series:
        points = list(zip(x, map(y, values), strict=True))
        coords = " ".join(f"{a:.2f},{b:.2f}" for a, b in points)
        parts.append(f'<g fill="{color}">')
        dash = ' stroke-dasharray="5 4"' if label == "Nominal" else ""
        parts.append(
            f'<polyline points="{coords}" fill="none" stroke="{color}" stroke-width="2.5"{dash}/>'
        )
        if dash:
            parts.append(
                f'<text x="46" y="{points[0][1] - 6:.2f}" font-weight="bold">{label}</text></g>'
            )
            continue
        for a, b in points:
            parts.append(f'<circle cx="{a:.2f}" cy="{b:.2f}" r="3.8"/>')
        parts.append(
            f'<text x="306" y="{points[-1][1] + 4:.2f}" font-weight="bold">{label}</text></g>'
        )
    return "\n".join([*parts, "</g>", "</svg>", ""])


def figures():
    saved = (DOCS / "calculix-nozzle-vessel.md").read_text(encoding="utf-8")
    pressure = table(saved, "Edge maximum")
    torque = table(saved, "Local xy (MPa)")
    h = [row["h (mm)"] for row in pressure]
    if h != [row["h (mm)"] for row in torque] or len(h) != 4:
        raise ValueError("Expected matching four-level pressure and torque studies")
    # Moment balance on a cylindrical cut, N mm and mm.
    nominal = 1_000_000 / (2 * pi * 50**2 * 10)
    return {
        "nozzle-pressure.svg": chart(
            "Pressure case · von Mises stress (MPa)",
            h,
            [120, 160, 200, 240, 280],
            [
                ("Edge max", "#ae481b", [row["Edge maximum"] for row in pressure]),
                ("M + B", "#225b9c", [row["M+B"] for row in pressure]),
                ("M", "#007568", [row["M"] for row in pressure]),
            ],
        ),
        "nozzle-torsion.svg": chart(
            "Torque case · shear magnitude (MPa)",
            h,
            [5, 5.4, 5.8, 6.2, 6.6],
            [
                ("Nominal", "#344863", [nominal] * len(h)),
                ("Ring", "#007568", [row["Ring shear (MPa)"] for row in torque]),
                ("Local", "#225b9c", [abs(row["Local xy (MPa)"]) for row in torque]),
            ],
        ),
    }


if __name__ == "__main__":
    for filename, svg in figures().items():
        (DOCS / filename).write_text(svg, encoding="utf-8", newline="\n")
