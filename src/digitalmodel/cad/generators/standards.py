"""Dimension tables for standard part families, copied from cited public pages.

Every value below was read from the page named in its table's ``SOURCE`` entry
(fetched 19 Dec 2026). Values are in inches, as printed. Nothing is filled from
memory; sizes or fields a page does not give are absent, and the generators take
them as inputs.

Weld neck columns, mapped from the page letters:

- ``od`` (page D): flange outside diameter.
- ``thickness`` (page B): flange thickness. The source states its thickness and
  height values include the raised face.
- ``hub_base_d`` (page A): hub diameter at the flange back face.
- ``hub_weld_d`` (page OD): hub diameter at the weld end, equal to the pipe OD.
- ``length_thru_hub`` (page H): length through hub, raised face included.
- ``bolt_circle`` (page K), ``bolt_hole_d`` (page L), ``n_bolts``, ``stud_d``.

The page does not name A, OD and H in its table header. The mapping is inferred
from the geometry (base > weld end = pipe OD for every row) and from the second
source, which agrees on D, K, L and bolt count. The raised-face diameter is not
given, so it is an input.
"""

from __future__ import annotations

INCH = 25.4

WELD_NECK_SOURCE = {
    150: "https://www.wermac.org/flanges/dimensions_weldneck_in_asme-b16-5.html",
    300: "https://www.wermac.org/flanges/dimensions_weldneck_in_asme-b16-5_300.html",
}
WELD_NECK_CROSSCHECK = "https://www.engineeringtoolbox.com/flanges-bolts-dimensions-d_464.html"
WELD_NECK_STANDARD = "ASME B16.5 (source page cites the 2013 edition for tolerances)"

_WN_FIELDS = ("od", "thickness", "hub_base_d", "hub_weld_d", "length_thru_hub", "bolt_circle",
              "bolt_hole_d", "n_bolts", "stud_d")

# NPS: D, B, A, OD, H, K, L, holes, stud dia
_WN_150 = {
    "1/2": (3.5, 0.38, 1.19, 0.84, 1.81, 2.38, 0.625, 4, 0.5),
    "3/4": (3.88, 0.44, 1.5, 1.05, 2.0, 2.75, 0.625, 4, 0.5),
    "1": (4.25, 0.5, 1.94, 1.32, 2.12, 3.12, 0.625, 4, 0.5),
    "1-1/4": (4.62, 0.56, 2.31, 1.66, 2.19, 3.5, 0.625, 4, 0.5),
    "1-1/2": (5.0, 0.62, 2.56, 1.9, 2.38, 3.88, 0.625, 4, 0.5),
    "2": (6.0, 0.69, 3.06, 2.38, 2.44, 4.75, 0.75, 4, 0.625),
    "2-1/2": (7.0, 0.81, 3.56, 2.88, 2.69, 5.5, 0.75, 4, 0.625),
    "3": (7.5, 0.88, 4.25, 3.5, 2.69, 6.0, 0.75, 4, 0.625),
    "3-1/2": (8.5, 0.88, 4.81, 4.0, 2.75, 7.0, 0.75, 8, 0.625),
    "4": (9.0, 0.88, 5.31, 4.5, 2.94, 7.5, 0.75, 8, 0.625),
    "5": (10.0, 0.88, 6.44, 5.56, 3.44, 8.5, 0.875, 8, 0.75),
    "6": (11.0, 0.94, 7.56, 6.63, 3.44, 9.5, 0.875, 8, 0.75),
    "8": (13.5, 1.06, 9.69, 8.63, 3.94, 11.75, 0.875, 8, 0.75),
    "10": (16.0, 1.12, 12.0, 10.75, 3.94, 14.25, 1.0, 12, 0.875),
    "12": (19.0, 1.19, 14.38, 12.75, 4.44, 17.0, 1.0, 12, 0.875),
    "14": (21.0, 1.31, 15.75, 14.0, 4.94, 18.75, 1.125, 12, 1.0),
    "16": (23.5, 1.38, 18.0, 16.0, 4.94, 21.25, 1.125, 16, 1.0),
    "18": (25.0, 1.5, 19.88, 18.0, 5.44, 22.75, 1.25, 16, 1.125),
    "20": (27.5, 1.62, 22.0, 20.0, 5.62, 25.0, 1.25, 20, 1.125),
    "24": (32.0, 1.81, 26.12, 24.0, 5.94, 29.5, 1.375, 20, 1.25),
}
_WN_300 = {
    "1/2": (3.75, 0.5, 1.5, 0.84, 2.0, 2.62, 0.625, 4, 0.5),
    "3/4": (4.62, 0.56, 1.88, 1.05, 2.19, 3.25, 0.75, 4, 0.625),
    "1": (4.88, 0.62, 2.12, 1.32, 2.38, 3.5, 0.75, 4, 0.625),
    "1-1/4": (5.25, 0.69, 2.5, 1.66, 2.5, 3.88, 0.75, 4, 0.625),
    "1-1/2": (6.12, 0.75, 2.75, 1.9, 2.63, 4.5, 0.875, 4, 0.75),
    "2": (6.5, 0.81, 3.31, 2.38, 2.69, 5.0, 0.75, 8, 0.625),
    "2-1/2": (7.5, 0.94, 3.94, 2.88, 2.94, 5.88, 0.875, 8, 0.75),
    "3": (8.25, 1.06, 4.62, 3.5, 3.06, 6.62, 0.875, 8, 0.75),
    "3-1/2": (9.0, 1.12, 5.25, 4.0, 3.13, 7.25, 0.875, 8, 0.75),
    "4": (10.0, 1.19, 5.75, 4.5, 3.32, 7.88, 0.875, 8, 0.75),
    "5": (11.0, 1.31, 7.0, 5.56, 3.82, 9.25, 0.875, 8, 0.75),
    "6": (12.5, 1.38, 8.12, 6.63, 3.82, 10.62, 0.875, 12, 0.75),
    "8": (15.0, 1.56, 10.25, 8.63, 4.32, 13.0, 1.0, 12, 0.875),
    "10": (17.5, 1.81, 12.62, 10.75, 4.56, 15.25, 1.125, 16, 1.0),
    "12": (20.5, 1.94, 14.75, 12.75, 5.06, 17.75, 1.25, 16, 1.125),
    "14": (23.0, 2.06, 16.75, 14.0, 5.56, 20.25, 1.25, 20, 1.125),
    "16": (25.5, 2.19, 19.0, 16.0, 5.69, 22.5, 1.375, 20, 1.25),
    "18": (28.0, 2.31, 21.0, 18.0, 6.19, 24.75, 1.375, 24, 1.25),
    "20": (30.5, 2.44, 23.12, 20.0, 6.32, 27.0, 1.375, 24, 1.25),
    "24": (36.0, 2.69, 27.62, 24.0, 6.56, 32.0, 1.625, 24, 1.5),
}
_WN = {150: _WN_150, 300: _WN_300}

HEAVY_HEX_NUT_SOURCE = (
    "https://www.wermac.org/bolts/dimensions_heavy-hex-nuts_asme-B18-2-2_used-with-stud-bolts-asme-B16-5.html"
)
HEAVY_HEX_NUT_STANDARD = "ASME B18.2.2 heavy hex nuts (edition not stated on the source page)"
# size: width across flats F (basic), width across corners C (max), thickness T (basic)
_HEAVY_HEX_NUT = {
    "1/2": (0.875, 1.010, 0.4844),
    "5/8": (1.0625, 1.227, 0.6094),
    "3/4": (1.25, 1.443, 0.7344),
    "7/8": (1.4375, 1.660, 0.8594),
    "1": (1.625, 1.876, 0.9844),
    "1-1/8": (1.8125, 2.093, 1.1094),
    "1-1/4": (2.0, 2.309, 1.2188),
    "1-3/8": (2.1875, 2.526, 1.3438),
    "1-1/2": (2.375, 2.742, 1.4688),
    "1-5/8": (2.5625, 2.959, 1.5938),
    "1-3/4": (2.75, 3.175, 1.7188),
    "1-7/8": (2.9375, 3.392, 1.8438),
    "2": (3.125, 3.608, 1.9688),
    "2-1/4": (3.5, 4.041, 2.2031),
    "2-1/2": (3.875, 4.474, 2.4531),
    "2-3/4": (4.25, 4.907, 2.7031),
    "3": (4.625, 5.340, 2.9531),
    "3-1/4": (5.0, 5.774, 3.1875),
    "3-1/2": (5.375, 6.207, 3.4375),
    "3-3/4": (5.75, 6.640, 3.6875),
    "4": (6.125, 7.073, 3.9375),
}


def _frac(size: str) -> float:
    """'1-1/4' -> 1.25, '3/4' -> 0.75, '2' -> 2.0."""
    whole, _, rest = size.partition("-") if "-" in size else ("", "", size)
    if "/" in rest:
        n, d = rest.split("/")
        part = float(n) / float(d)
    else:
        part, whole = float(rest), whole
    return (float(whole) if whole else 0.0) + part


def weld_neck_dims(nps: str, pressure_class: int, unit: str = "mm") -> dict:
    """ASME B16.5 weld neck flange dimensions for one NPS and class (150 or 300).

    Returns the table row in ``unit`` ('mm' or 'in') plus the source URL. The bore
    is not in the table (it depends on the pipe schedule): pass it to the generator.
    """
    try:
        row = _WN[int(pressure_class)][str(nps)]
    except KeyError as exc:
        raise KeyError(f"no tabulated weld neck flange for NPS {nps} class {pressure_class}; "
                       f"classes {sorted(_WN)}, NPS {list(_WN_150)}") from exc
    if unit not in ("mm", "in"):
        raise ValueError("unit must be 'mm' or 'in'")
    k = INCH if unit == "mm" else 1.0
    out = {f: (v if f == "n_bolts" else v * k) for f, v in zip(_WN_FIELDS, row)}
    out.update(unit=unit, source=WELD_NECK_SOURCE[int(pressure_class)], standard=WELD_NECK_STANDARD)
    return out


def heavy_hex_nut_dims(size: str, unit: str = "mm") -> dict:
    """ASME B18.2.2 heavy hex nut: across flats (basic), across corners (max), thickness (basic)."""
    try:
        f, c, t = _HEAVY_HEX_NUT[str(size)]
    except KeyError as exc:
        raise KeyError(f"no tabulated heavy hex nut for size {size}; sizes {list(_HEAVY_HEX_NUT)}") from exc
    if unit not in ("mm", "in"):
        raise ValueError("unit must be 'mm' or 'in'")
    k = INCH if unit == "mm" else 1.0
    return {"across_flats": f * k, "across_corners_max": c * k, "thickness": t * k,
            "thread_d": _frac(size) * k, "unit": unit, "source": HEAVY_HEX_NUT_SOURCE,
            "standard": HEAVY_HEX_NUT_STANDARD}


def weld_neck_sizes(pressure_class: int) -> list[str]:
    return list(_WN[int(pressure_class)])


def heavy_hex_nut_sizes() -> list[str]:
    return list(_HEAVY_HEX_NUT)
