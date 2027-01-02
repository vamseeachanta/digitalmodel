"""Single-body AQWA input blocks in SI units.

Ansys (2025 R2), Aqwa Reference Manual, ch. 3, data categories 3, 4, 5
and 10. Formatting follows an independent in-house calculation, including
the unpadded positive drag coefficients and empty fields on END records.
"""

from __future__ import annotations

import csv
from decimal import ROUND_HALF_UP, Decimal, localcontext
from functools import lru_cache
from importlib.resources import files

from .aqwa_deck_basis import AqwaBasis

_HEADINGS = tuple(range(-180, 181, 15))


def _positive(value: float | None, name: str) -> Decimal:
    if value is None:
        raise ValueError(f"Missing {name}")
    number = Decimal(str(value))
    if not number.is_finite() or number <= 0:
        raise ValueError(f"{name} must be finite and positive")
    return number


def _scientific(value: Decimal) -> str:
    if not value:
        return "0.000E+00"
    with localcontext() as ctx:
        ctx.rounding = ROUND_HALF_UP
        mantissa, exponent = format(value, ".3E").split("E")
    if abs(int(exponent)) > 99:
        raise ValueError("Exponent exceeds the AQWA field width")
    return f"{mantissa}E{int(exponent):+03d}"


def _constant(value: float | None, name: str) -> str:
    number = _positive(value, name)
    field = format(number.normalize(), "f")
    if len(field) > 9:  # round, leaving a blank between the keyword and the value
        places = 8 - len(str(int(number)))
        if places > 0:
            field = f"{number:.{places}f}".rstrip("0").rstrip(".")
    if len(field) > 9 or not float(field):
        raise ValueError(f"{name} exceeds the AQWA field width")
    return field.rjust(10)


def write_decks_3_4_5(basis: AqwaBasis) -> str:
    """Render MATE, GEOM and GLOB for one mass in principal axes.

    Supply kg, kg m², m, kg/m³ and m/s². The reference gravity is 9.8065
    when omitted. Returns LF-terminated ASCII text for insertion into a deck.
    """
    node = basis.cog_node
    if type(node) is not int or not 1 <= node <= 99999:
        raise ValueError("A positive five-column mass node is required")
    structure = basis.structure if basis.structure is not None else 1
    if type(structure) is not int or not 1 <= structure <= 999999:
        raise ValueError("Invalid structure number")
    if basis.inertia is None:
        raise ValueError("Missing inertia")
    xx, xy, xz, yy, yz, zz = basis.inertia
    if xy or xz or yz:
        raise ValueError("Principal axes required (zero products of inertia)")
    principal = [_positive(v, "inertia") for v in (xx, yy, zz)]
    low, middle, high = sorted(principal)
    if low + middle < high:
        raise ValueError("Principal inertia violates the triangle inequality")
    moments = [_scientific(v) for v in principal]
    mass = _scientific(_positive(basis.mass, "mass"))
    depth = _scientific(_positive(basis.water_depth, "water depth"))
    density = _constant(basis.water_density, "water density")
    gravity = _constant(9.8065 if basis.gravity is None else basis.gravity, "gravity")
    return (
        f"          {'MATE':<15}\n"
        f"{structure:6d}{node:14d} {mass}\n"
        f"{' END':<14}\n"
        "          GEOM\n"
        f"{structure:6d}PMAS{node:10d} {moments[0]}        0.        0."
        f" {moments[1]}        0. {moments[2]}\n"
        f"{' END':<36}\n"
        "          GLOB\n"
        f"      DPTH {depth}\n"
        f"      DENS{density}\n"
        f"      ACCG{gravity}\n"
        " END\n"
    )


@lru_cache(maxsize=4)
def _curves(loading: str, bow: str) -> dict[int, dict[str, Decimal]]:
    resource = files("digitalmodel").joinpath(
        "data/marine_engineering/aqwa/ocimf_aqwa.csv"
    )
    curves = {}
    with resource.open(encoding="ascii", newline="") as stream:
        for row in csv.DictReader(stream):
            if (row.pop("loading"), row.pop("bow")) == (loading, bow):
                angle = int(row.pop("heading_deg"))
                curves[angle] = {k: Decimal(v) for k, v in row.items()}
    if sorted(curves) != list(_HEADINGS):
        raise ValueError(
            "Expected full or ballast loading and conventional or cylindrical bow"
        )
    return curves


def _interpolate(curves, column: str, angle: float) -> Decimal:
    if not -180 <= angle <= 180:
        raise ValueError("AQWA headings must lie between -180 and 180 degrees")
    lower = int(angle // 15) * 15
    a = curves[lower][column]
    if angle == lower:
        return a
    b = curves[lower + 15][column]
    return a + (b - a) * (Decimal(str(angle)) - lower) / 15


def _band(ratio: Decimal, levels: tuple[str, ...]) -> str:
    # Step down to the tabulated WD/T. Surge starts at 1.1 even in shallower water.
    return next((v for v in reversed(levels) if ratio >= Decimal(v)), levels[0])


def write_ocimf_blocks(
    basis: AqwaBasis,
    *,
    length_m: float,
    beam_m: float,
    depth_m: float,
    draft_m: float,
    loading: str = "full",
    bow: str = "conventional",
    air_density: float = 1.225,
    cog_from_midships_m: float = 0.0,
) -> str:
    """Render six Deck 10 blocks per squared m/s, in N and N m.

    OCIMF (1994), Prediction of Wind and Current Loads on VLCCs, 2nd ed.,
    §§A3 and B3. See also OCIMF MEG3 (2008) §A1 and MEG4 (2018) §§A2, A5.
    Zero means flow from stern to bow, positive angles are anticlockwise.
    The generator uses estimated tanker curves and a rectangular deckhouse
    (20% length, 80% beam and 80% moulded depth). Treat these as screening
    assumptions for a barge.

    The curves give yaw moments about midships, while Deck 10 takes them about
    the centre of gravity. Give its distance forward of midships as
    cog_from_midships_m; both yaw blocks then subtract that arm times F_y.

    Order matches basis.headings_deg, defaulting to -180 to 180 every 15
    degrees. Deck 10 takes at most 41 headings in ascending order. Use matching DIRN cards in the enclosing HLD block. The lookup
    interpolates heading only. WD/T selects separate surge and sway/yaw bands.
    """
    length = _positive(length_m, "length")
    beam = _positive(beam_m, "beam")
    depth = _positive(depth_m, "moulded depth")
    draft = _positive(draft_m, "draft")
    ratio = _positive(basis.water_depth, "water depth") / draft
    if draft > depth or ratio <= 1:
        raise ValueError(
            "Draft must fit the hull and leave positive under-keel clearance"
        )
    air = _positive(air_density, "air density") / 2
    water = _positive(basis.water_density, "water density") / 2
    transverse = beam * (depth - draft + Decimal("0.64") * depth)
    lateral = length * (depth - draft + Decimal("0.16") * depth)
    current = water * length * draft
    surge = _band(ratio, ("1.1", "1.2", "1.5", "3.0", "4.4"))
    sway = _band(ratio, ("1.05", "1.1", "1.2", "1.5", "3.0", "6.0"))
    curves = _curves(loading, bow)
    headings = basis.headings_deg or _HEADINGS
    if len(headings) > 41 or any(a >= b for a, b in zip(headings, headings[1:])):
        raise ValueError("AQWA headings must be distinct, ascending and at most 41")
    arm = Decimal(str(cog_from_midships_m))
    if not arm.is_finite() or abs(arm) > length / 2:
        raise ValueError("The centre of gravity must lie within the hull length")
    lines = []
    for column, scale, side in (
        ("WIFX", air * transverse, None),
        ("WIFY", air * lateral, None),
        ("WIRZ", air * lateral * length, ("WIFY", air * lateral)),
        (f"CUFX_{surge}", current, None),
        (f"CUFY_{sway}", current, None),
        (f"CURZ_{sway}", current * length, (f"CUFY_{sway}", current)),
    ):
        keyword = column[:4]
        fluid = "WIND" if keyword.startswith("WI") else "CURRENT"
        axis = keyword[-1]
        kind = "YAW MOMENT" if axis == "Z" else "FORCE"
        direction = "AXIS" if axis == "Z" else "DIRECTION"
        lines.append(f"* {fluid} {kind} COEFFICIENTS FOR THE {axis} {direction}")
        for index, angle in enumerate(headings, 1):
            value = _interpolate(curves, column, angle) * scale
            if side is not None:
                value -= arm * _interpolate(curves, side[0], angle) * side[1]
            lines.append(f"      {keyword}{index:5d}{index:5d}{_scientific(value)}")
    return "\n".join(lines) + "\n"
