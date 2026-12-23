# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Indicative scantlings, part count and lightship steel weight of a box deck barge.

Screening estimate for early design (#5908). Rule values and clause numbers are
cited from the public ABS *Rules for Building and Classing Steel Barges*, 2021
edition (Part 3, Chapter 2 and Part 5, Chapter 1, Section 1). No rule text is
reproduced. Everything the rule does not give is listed in ``ASSUMPTIONS`` and
in each result. The scantlings are indicative until checked against the rules
by a qualified engineer.

Hull model: single-skin, flat-top deck cargo barge, box form (no rakes),
longitudinally framed bottom, side and deck, ring web frames at the frame
spacing, ``n_long_bulkheads`` longitudinal bulkheads and watertight transverse
bulkheads. Units are SI: metres, millimetres for thickness and spacing, tonnes.
"""

from __future__ import annotations

import math
from dataclasses import asdict, dataclass, field

RULE = "ABS Rules for Building and Classing Steel Barges, 2021"
STEEL_DENSITY_T_M3 = 7.85
SEAWATER_DENSITY_T_M3 = 1.025
GRAVITY_M_S2 = 9.80665

# Q factor, 3-2-1/11.3; yield point in N/mm2 for q = 235/Y, 3-2-6/5.1
# (grade yields as specified in ABS Rules for Materials and Welding, Part 2).
GRADES = {
    "A": {"Q": 1.00, "yield_n_mm2": 235.0},
    "AH32": {"Q": 0.78, "yield_n_mm2": 315.0},
    "AH36": {"Q": 0.72, "yield_n_mm2": 355.0},
    "AH40": {"Q": 0.68, "yield_n_mm2": 390.0},
}

ASSUMPTIONS = {
    "form": "Box hull with no rakes or bilge radius (assumed; rakes reduce weight).",
    "spaces": "All compartments are void; no ballast or deep-tank heads (assumed).",
    "deck_longitudinal_c": "c from 5-1-1/3.1 evaluated with k = 1, the upper bound when the hull "
                           "girder section modulus is just met (assumed).",
    "side_longitudinal_head": "All side longitudinals sized for the lowest row (assumed).",
    "effective_plate": "Attached plating width equal to the stiffener spacing for longitudinals and "
                       "min(frame spacing, span/3) for web frames (assumed).",
    "sections": "Longitudinals from a nominal unequal-angle list, square corners, no root radii "
                "(assumed geometry, not a mill catalogue).",
    "rounding": "Plate thickness rounded up to 0.5 mm (assumed).",
    "transverse_bulkheads": "One watertight transverse bulkhead per 12 m of length plus the two end "
                            "plates, at least four in total (assumed spacing).",
    "minor_steel": "Brackets, collars, chocks and weld metal add 8 % of the structural steel (assumed).",
    "outfit": "Lightship = steel x 1.05 for bitts, fenders, coating and fittings (assumed).",
    "stock_plate": "Plates are cut from 2.5 m x 10 m stock and longitudinals from 12 m bars (assumed).",
    "uncertainty_band": "Indicative band -10 % / +40 % around the estimate, set after the weight check so that "
                        "it encloses the four public lightship weights (calibrated, not independent).",
}

MINOR_STEEL_FACTOR = 1.08
OUTFIT_FACTOR = 1.05
BAND = (-0.10, 0.40)
STOCK_PLATE_M = (2.5, 10.0)
STOCK_BAR_M = 12.0

# Nominal unequal angles (web depth, flange width, thickness) in mm (assumed list).
ANGLES_MM = [
    (65, 50, 6), (75, 50, 7), (100, 65, 7), (100, 75, 8), (125, 75, 8), (150, 90, 9),
    (150, 90, 12), (200, 100, 10), (200, 100, 12), (250, 90, 10), (250, 90, 12),
    (300, 100, 12), (350, 100, 14), (400, 100, 15),
]


@dataclass(frozen=True)
class BargeInput:
    """Main dimensions and framing of a box deck barge."""

    length_m: float
    beam_m: float
    depth_m: float
    draft_m: float
    frame_spacing_m: float = 2.4
    longitudinal_spacing_mm: float = 610.0
    grade: str = "A"
    n_long_bulkheads: int = 2
    deck_load_kpa: float | None = None

    def validate(self):
        for name in ("length_m", "beam_m", "depth_m", "draft_m", "frame_spacing_m",
                     "longitudinal_spacing_mm"):
            value = getattr(self, name)
            if not isinstance(value, (int, float)) or not math.isfinite(value) or value <= 0:
                raise ValueError(f"{name} must be a finite positive number")
        if self.draft_m >= self.depth_m:
            raise ValueError("draft_m must be less than depth_m")
        if not 30.0 <= self.length_m <= 150.0:
            raise ValueError("length_m outside the 30-150 m range of the cited L <= 150 m equations")
        if self.grade not in GRADES:
            raise ValueError(f"grade must be one of {sorted(GRADES)}")
        if not isinstance(self.n_long_bulkheads, int) or self.n_long_bulkheads < 0:
            raise ValueError("n_long_bulkheads must be a non-negative integer")
        if self.frame_spacing_m * 1000 <= self.longitudinal_spacing_mm:
            raise ValueError("frame_spacing_m must exceed the longitudinal spacing")
        if self.deck_load_kpa is not None and not (math.isfinite(self.deck_load_kpa) and self.deck_load_kpa > 0):
            raise ValueError("deck_load_kpa must be positive when given")


@dataclass
class Member:
    """A stiffener or web frame with attached plating."""

    name: str
    clause: str
    required_sm_cm3: float
    section: str
    provided_sm_cm3: float
    area_cm2: float


@dataclass
class StructureEstimate:
    inputs: dict
    plates_mm: dict
    plate_clauses: dict
    members: list
    hull_girder: dict
    weights_t: dict
    weight_band_t: tuple
    steel_kg_above_base_m: float
    part_count: dict
    plate_list: list
    assumptions: dict = field(default_factory=lambda: dict(ASSUMPTIONS))
    rule: str = RULE

    def to_dict(self):
        return asdict(self)


def _round_up(value, step=0.5):
    return math.ceil(value / step - 1e-9) * step


def _hts_plate(t_ms, q, side=False):
    """Higher-strength plate, 3-2-2/13.3 (bottom, deck 3-2-3/19.1) and 3-2-2/13.5 (side)."""
    c = min(0.3 * t_ms, 4.3)
    factor = (q + 2 * math.sqrt(q)) / 3 if side else q
    return (t_ms - c) * factor + c


def plate_thicknesses(inp: BargeInput):
    """Indicative plate thicknesses in mm, ordinary steel then grade-corrected."""
    L, s = inp.length_m, inp.longitudinal_spacing_mm
    grade = GRADES[inp.grade]
    q = grade["Q"]
    side = 0.07 * L + 0.007 * s  # 3-2-2/3.1, L <= 150 m
    bottom = 0.045 * L + 0.007 * s + 1.8 if L <= 123 else 0.08 * L + 0.007 * s - 2.5  # 3-2-2/3.5.1
    deck_a = 0.009 * s + 2.4 if s <= 760 else 0.006 * s + 4.7  # 3-2-3/1.1.2(a)
    deck_b = s * (L + 48.76) / (26 * L + 8681)  # 3-2-3/1.1.2(b), L <= 183 m
    # 3-2-3/19.1: (a) corrected with Q; (b) with 0.92/sqrt(Q), not less than 1.0.
    deck = max(_hts_plate(deck_a, q), _hts_plate(deck_b, max(0.92 / math.sqrt(q), 1.0)))
    # Watertight bulkhead plating, 3-2-6/5.1, k = 1 (a > 2), h = depth, c = 290.
    q_bhd = 235.0 / grade["yield_n_mm2"]
    bulkhead = max(s * math.sqrt(q_bhd * inp.depth_m) / 290 + 1.5, 6.0, s / 200 + 2.5)
    plates = {
        "bottom": _round_up(_hts_plate(bottom, q)),
        "side": _round_up(_hts_plate(side, q, side=True)),
        "deck": _round_up(deck),
        "bulkhead": _round_up(bulkhead),
    }
    clauses = {"bottom": "3-2-2/3.5.1, 3-2-2/13.3", "side": "3-2-2/3.1, 3-2-2/13.5",
               "deck": "3-2-3/1.1.2(a)(b), 3-2-3/19.1", "bulkhead": "3-2-6/5.1"}
    return plates, clauses


def _section_props(parts):
    """Area (cm2), neutral axis and SM to the extreme fibres for stacked rectangles in mm."""
    area = sum(b * h for b, h, _ in parts)
    na = sum(b * h * (z + h / 2) for b, h, z in parts) / area
    inertia = sum(b * h ** 3 / 12 + b * h * (z + h / 2 - na) ** 2 for b, h, z in parts)
    top = max(z + h for _, h, z in parts)
    return area / 100, inertia / max(top - na, na) / 1000  # cm2, cm3 (min SM)


def angle_with_plate(web, flange, thick, plate_width, plate_t):
    """Area of the angle alone (cm2) and SM with attached plate (cm3, min of plate and toe)."""
    parts = [(plate_width, plate_t, 0.0), (thick, web - thick, plate_t),
             (flange, thick, plate_t + web - thick)]
    _, sm = _section_props(parts)
    return (web * thick + (flange - thick) * thick) / 100, sm


def tee_with_plate(web, tw, flange, tf, plate_width, plate_t):
    parts = [(plate_width, plate_t, 0.0), (tw, web, plate_t), (flange, tf, plate_t + web)]
    _, sm = _section_props(parts)
    return (web * tw + flange * tf) / 100, sm


def select_angle(required_sm, plate_width, plate_t):
    for web, flange, thick in ANGLES_MM:
        area, sm = angle_with_plate(web, flange, thick, plate_width, plate_t)
        if sm >= required_sm:
            return f"L{web}x{flange}x{thick}", sm, area, web
    raise ValueError(f"No listed angle reaches {required_sm:.0f} cm3; reduce the spacing")


def select_web(required_sm, span_m, depth_per_m, min_depth, t_min, plate_width, plate_t):
    """Lightest built-up tee meeting SM, 3-2-4/3.9 depth and 3-2-4/3.11 thickness."""
    depth = _round_up(max(depth_per_m * span_m, min_depth, 200.0), 25.0)
    best = None
    while best is None:
        tw = _round_up(max(t_min, min(depth / 100 + 3, 11.5)))
        for flange in range(100, 501, 25):
            for tf in sorted({tw, 10.0, 12.0, 15.0, 20.0, 25.0}):
                if tf < tw:
                    continue
                area, sm = tee_with_plate(depth, tw, flange, tf, plate_width, plate_t)
                if sm >= required_sm and (best is None or area < best[2]):
                    best = (f"T{depth:.0f}x{tw:g}+{flange}x{tf:g}", sm, area)
        depth += 50.0
        if depth > 3000:
            raise ValueError("No web frame found below 3 m depth")
    return best


def framing(inp: BargeInput, plates):
    """Stiffener and web-frame sizes, ABS 5-1-1 and 3-2-6."""
    L, D, T = inp.length_m, inp.depth_m, inp.draft_m
    s = inp.longitudinal_spacing_mm / 1000
    l_web = inp.frame_spacing_m
    q = GRADES[inp.grade]["Q"]
    p = inp.deck_load_kpa if inp.deck_load_kpa is not None else 10.05 * T * 1.0  # 5-1-1/3.3, Cb = 1
    h_deck = max(0.02 * L + 0.76 if L < 107 else 2.9, p / 7.07)  # 5-1-1/3.1, 3.3
    c_deck = max(1 / (1.709 - 0.651 * 1.0), 0.585)  # 5-1-1/3.1, k = 1 (assumed)
    sm = {
        "deck_longitudinal": (7.8 * c_deck * h_deck * s * l_web ** 2 * q, "5-1-1/3.1, 3.3, 13", plates["deck"]),
        "bottom_longitudinal": (7.8 * 1.34 * D * s * l_web ** 2 * q, "5-1-1/9, 13", plates["bottom"]),
        "side_longitudinal": (7.8 * 1.25 * (D - s) * s * l_web ** 2 * q, "5-1-1/9, 13", plates["side"]),
    }
    h_bhd = D / 2 if D / 2 >= 6.1 else 0.8 * D / 2 + 1.22  # 3-2-6/5.3
    sm["bulkhead_stiffener"] = (7.8 * 0.70 * h_bhd * s * l_web ** 2 * q, "3-2-6/5.3", plates["bulkhead"])
    h_tbhd = 0.8 * D / 2 + 1.22 if D / 2 < 6.1 else D / 2
    sm["transverse_bulkhead_stiffener"] = (7.8 * 0.56 * h_tbhd * s * D ** 2 * q, "3-2-6/5.3", plates["bulkhead"])
    members = {}
    for name, (req, clause, t_plate) in sm.items():
        section, prov, area, web = select_angle(req, inp.longitudinal_spacing_mm, t_plate)
        members[name] = Member(name, clause, round(req, 1), section, round(prov, 1), round(area, 2))
    span_t = inp.beam_m / (inp.n_long_bulkheads + 1)
    L1 = max(L, 29.0)
    t_web_min = L1 / 60 + 6.35 if L < 75 else L1 / 36 + 5.5  # 3-2-4/3.11.2, clear of tanks
    cutout = max(int(members[n].section[1:].split("x")[0]) for n in members)
    webs = {
        "bottom_transverse": (4.74 * 1.5 * D * l_web * span_t ** 2 * q, span_t, 125.0, plates["bottom"]),
        "deck_transverse": (4.74 * 1.0 * h_deck * l_web * span_t ** 2 * q, span_t, 58.5, plates["deck"]),
        "side_transverse": (4.74 * 1.75 * D / 2 * l_web * D ** 2 * q, D, 125.0, plates["side"]),
    }
    clauses = {"bottom_transverse": "5-1-1/11, 3-2-4/3.9, 3.11", "deck_transverse": "5-1-1/7, 3-2-4/3.9, 3.11",
               "side_transverse": "5-1-1/11, 3-2-4/3.9, 3.11"}
    for name, (req, span, per_m, t_plate) in webs.items():
        width = min(l_web, span / 3) * 1000
        section, prov, area = select_web(req, span, per_m, 2 * cutout, t_web_min, width, t_plate)
        members[name] = Member(name, clauses[name], round(req, 1), section, round(prov, 1), round(area, 2))
    return members, h_deck


def _counts(inp: BargeInput):
    s = inp.longitudinal_spacing_mm / 1000
    n_bottom = max(math.ceil(inp.beam_m / s) - 1 - inp.n_long_bulkheads, 0)
    n_deck = n_bottom
    n_side = max(math.ceil(inp.depth_m / s) - 1, 0)  # per side
    n_lbhd_stiff = n_side  # per longitudinal bulkhead
    n_tbhd = max(4, math.floor(inp.length_m / 12.0) + 2)  # includes both end plates
    n_rings = max(math.ceil(inp.length_m / inp.frame_spacing_m) - 1 - (n_tbhd - 2), 0)
    return n_bottom, n_deck, n_side, n_lbhd_stiff, n_tbhd, n_rings


def hull_girder(inp: BargeInput, plates, members, counts):
    """Midship section modulus against SMR = C1 C2 L^2 B (Cb + 0.7), 3-2-1/3.1 and 11.3 (K = 1)."""
    L, B, D = inp.length_m, inp.beam_m, inp.depth_m
    n_bottom, n_deck, n_side, n_lbhd_stiff, *_ = counts
    if L < 45:
        c1 = 4.11
    elif L < 95:
        c1 = 16.33 * (L / 100) ** 2 - 15.47 * (L / 100) + 7.77
    else:
        c1 = 10.75 - ((300 - L) / 100) ** 1.5
    smr = c1 * 0.01 * L ** 2 * B * (1.0 + 0.7) * GRADES[inp.grade]["Q"]  # cm2-m
    # Elements: (area m2, z m, own inertia m4)
    t = {k: v / 1000 for k, v in plates.items()}
    a = lambda name: members[name].area_cm2 / 1e4  # noqa: E731
    elems = [
        (B * t["bottom"], 0.0, 0.0),
        (B * t["deck"], D, 0.0),
        (2 * D * t["side"], D / 2, 2 * t["side"] * D ** 3 / 12),
        (inp.n_long_bulkheads * D * t["bulkhead"], D / 2, inp.n_long_bulkheads * t["bulkhead"] * D ** 3 / 12),
        (n_bottom * a("bottom_longitudinal"), 0.08, 0.0),
        (n_deck * a("deck_longitudinal"), D - 0.08, 0.0),
        (2 * n_side * a("side_longitudinal"), D / 2, 2 * n_side * a("side_longitudinal") * D ** 2 / 12),
        (inp.n_long_bulkheads * n_lbhd_stiff * a("bulkhead_stiffener"), D / 2,
         inp.n_long_bulkheads * n_lbhd_stiff * a("bulkhead_stiffener") * D ** 2 / 12),
    ]
    area = sum(e[0] for e in elems)
    na = sum(e[0] * e[1] for e in elems) / area
    inertia = sum(e[2] + e[0] * (e[1] - na) ** 2 for e in elems)
    sm_deck = inertia / (D - na) * 1e4
    sm_bottom = inertia / na * 1e4
    return {"clause": "3-2-1/3.1, 3-2-1/11.3 (K = 1, Cb = 1)", "c1": round(c1, 4),
            "smr_cm2_m": round(smr, 1), "sm_deck_cm2_m": round(sm_deck, 1),
            "sm_bottom_cm2_m": round(sm_bottom, 1), "neutral_axis_m": round(na, 3),
            "area_m2": area, "utilisation": round(smr / min(sm_deck, sm_bottom), 3)}


def estimate(inp: BargeInput) -> StructureEstimate:
    """Indicative scantlings, BOM part count and lightship steel weight."""
    inp.validate()
    L, B, D = inp.length_m, inp.beam_m, inp.depth_m
    plates, plate_clauses = plate_thicknesses(inp)
    members, h_deck = framing(inp, plates)
    counts = _counts(inp)
    girder = hull_girder(inp, plates, members, counts)
    # Hull girder short of SMR: thicken deck and bottom in 0.5 mm steps (3-2-2/1).
    while girder["utilisation"] > 1.0:
        plates["deck"] += 0.5
        plates["bottom"] += 0.5
        girder = hull_girder(inp, plates, members, counts)
    n_bottom, n_deck, n_side, n_lbhd_stiff, n_tbhd, n_rings = counts
    rho = STEEL_DENSITY_T_M3
    a = lambda name: members[name].area_cm2 / 1e4  # noqa: E731
    t = {k: v / 1000 for k, v in plates.items()}
    # (weight t, vertical centre above base m)
    items = {
        "bottom_plating": (L * B * t["bottom"] * rho, 0.0),
        "deck_plating": (L * B * t["deck"] * rho, D),
        "side_plating": (2 * L * D * t["side"] * rho, D / 2),
        "longitudinal_bulkheads": (inp.n_long_bulkheads * L * D * t["bulkhead"] * rho, D / 2),
        "bottom_longitudinals": (n_bottom * L * a("bottom_longitudinal") * rho, 0.08),
        "deck_longitudinals": (n_deck * L * a("deck_longitudinal") * rho, D - 0.08),
        "side_longitudinals": (2 * n_side * L * a("side_longitudinal") * rho, D / 2),
        "long_bulkhead_stiffeners": (inp.n_long_bulkheads * n_lbhd_stiff * L * a("bulkhead_stiffener") * rho, D / 2),
        "web_frames": _web_ring(n_rings, B, D, a("bottom_transverse"), a("deck_transverse"),
                                a("side_transverse")),
        "transverse_bulkheads": (n_tbhd * (B * D * max(t["bulkhead"], 0)
                                           + (n_bottom + 1) * D * a("transverse_bulkhead_stiffener")) * rho, D / 2),
    }
    # End plates carry side-shell thickness (assumed); correct the two end bulkheads.
    items["transverse_bulkheads"] = (items["transverse_bulkheads"][0]
                                     + 2 * B * D * (t["side"] - t["bulkhead"]) * rho, D / 2)
    structural = sum(w for w, _ in items.values())
    kg = sum(w * z for w, z in items.values()) / structural
    steel = structural * MINOR_STEEL_FACTOR
    lightship = steel * OUTFIT_FACTOR
    weights = {k: round(w, 2) for k, (w, _) in items.items()}
    weights.update({"structural": round(structural, 2), "minor_steel": round(steel - structural, 2),
                    "steel": round(steel, 2), "outfit": round(lightship - steel, 2),
                    "lightship": round(lightship, 2)})
    band = (round(lightship * (1 + BAND[0]), 1), round(lightship * (1 + BAND[1]), 1))
    plate_list, n_plates = _plate_list(inp, plates, n_tbhd)
    bars = math.ceil(L / STOCK_BAR_M)
    n_long = (n_bottom + n_deck + 2 * n_side + inp.n_long_bulkheads * n_lbhd_stiff) * bars
    n_web_parts = n_rings * (2 * 2 * (inp.n_long_bulkheads + 1) + 2 * 2 + 4)
    n_tbhd_stiff = n_tbhd * (n_bottom + 1)
    parts = {"plates": n_plates, "longitudinals": n_long, "web_frame_parts": n_web_parts,
             "bulkhead_stiffeners": n_tbhd_stiff,
             "total": n_plates + n_long + n_web_parts + n_tbhd_stiff,
             "counting_rule": "plates from stock-size panels; longitudinals in 12 m bars; per web ring a web "
                              "and a face per bay of bottom and deck transverse, two side transverses and "
                              "four corner brackets; one vertical stiffener per longitudinal on each "
                              "transverse bulkhead (assumed rule)"}
    return StructureEstimate(inputs=asdict(inp), plates_mm=plates, plate_clauses=plate_clauses,
                             members=[asdict(m) for m in members.values()], hull_girder=girder,
                             weights_t=weights, weight_band_t=band, steel_kg_above_base_m=round(kg, 3),
                             part_count=parts, plate_list=plate_list)


def _web_ring(n_rings, beam, depth, a_bottom, a_deck, a_side):
    """Weight (t) and VCG (m) of the ring web frames: bottom at 0, deck at D, sides at D/2."""
    parts = [(beam * a_bottom, 0.0), (beam * a_deck, depth), (2 * depth * a_side, depth / 2)]
    weight = n_rings * sum(v for v, _ in parts) * STEEL_DENSITY_T_M3
    vcg = sum(v * z for v, z in parts) / sum(v for v, _ in parts)
    return weight, vcg


def _plate_list(inp: BargeInput, plates, n_tbhd):
    """Simple BOM: count of stock-size plates per panel (nesting left for a later step)."""
    pw, pl = STOCK_PLATE_M
    L, B, D = inp.length_m, inp.beam_m, inp.depth_m

    def n(a, b):
        return math.ceil(a / pl - 1e-9) * math.ceil(b / pw - 1e-9)

    rows = [
        ("bottom", plates["bottom"], 1, n(L, B), L * B),
        ("deck", plates["deck"], 1, n(L, B), L * B),
        ("side", plates["side"], 2, n(L, D), L * D),
        ("end_plate", plates["side"], 2, n(B, D), B * D),
        ("longitudinal_bulkhead", plates["bulkhead"], inp.n_long_bulkheads, n(L, D), L * D),
        ("transverse_bulkhead", plates["bulkhead"], n_tbhd - 2, n(B, D), B * D),
    ]
    out, total = [], 0
    for name, t, qty, per, area in rows:
        if qty <= 0:
            continue
        out.append({"panel": name, "thickness_mm": t, "panels": qty, "plates_per_panel": per,
                    "plates": qty * per, "area_m2": round(qty * area, 1),
                    "weight_t": round(qty * area * t / 1000 * STEEL_DENSITY_T_M3, 2)})
        total += qty * per
    return out, total


# ---------------------------------------------------------------------------
# Hydrostatics


def box_hydrostatics_closed_form(length, beam, draft):
    """Closed-form box values: V, KB, BMt, BMl and waterplane area."""
    volume = length * beam * draft
    return {"volume_m3": volume, "kb_m": draft / 2, "bmt_m": beam ** 2 / (12 * draft),
            "bml_m": length ** 2 / (12 * draft), "awp_m2": length * beam}


def mesh_hydrostatics(vertices, panels):
    """Numerical V, KB, BMt, BMl and Awp from a wetted panel mesh closed at z = 0.

    Volume and centroid use the pilot's tetrahedral integral; the waterplane
    second moments come from the z = 0 boundary polygon (Green's theorem).
    """
    import numpy as np

    from .parametric_rao_pilot import homogeneous_mass_properties

    mass, centroid, _ = homogeneous_mass_properties(vertices, panels, 1.0)
    vertices = np.asarray(vertices, float)
    faces = np.asarray(panels)
    # Waterline edges: directed edges lying on z = 0 that are not shared.
    edges = {}
    for face in faces:
        for i in range(len(face)):
            a, b = int(face[i]), int(face[(i + 1) % len(face)])
            if a == b:
                continue
            edges[(a, b)] = edges.get((a, b), 0) + 1
    boundary = [(a, b) for (a, b) in edges if (b, a) not in edges
                and abs(vertices[a, 2]) < 1e-9 and abs(vertices[b, 2]) < 1e-9]
    area = ix = iy = sx = sy = 0.0
    for a, b in boundary:
        # The wetted surface is outward; its z = 0 boundary runs clockwise seen
        # from above, so the waterplane (lid) integrals take the opposite sign.
        x0, y0 = vertices[b, :2]
        x1, y1 = vertices[a, :2]
        cross = x0 * y1 - x1 * y0
        area += cross / 2
        sx += (x0 + x1) * cross / 6
        sy += (y0 + y1) * cross / 6
        ix += (y0 ** 2 + y0 * y1 + y1 ** 2) * cross / 12
        iy += (x0 ** 2 + x0 * x1 + x1 ** 2) * cross / 12
    xf, yf = sx / area, sy / area
    it = ix - area * yf ** 2
    il = iy - area * xf ** 2
    volume = mass
    draft = -vertices[:, 2].min()
    return {"volume_m3": float(volume), "kb_m": float(draft + centroid[2]), "bmt_m": float(it / volume),
            "bml_m": float(il / volume), "awp_m2": float(area)}


def loading_condition(inp: BargeInput, est: StructureEstimate, cargo_vcg_above_deck_m=2.0):
    """GM at the stated loading: draft T, deck cargo makes up the displacement.

    Lightship VCG is the computed steel centroid (outfit assumed at the same height).
    The deck cargo centroid is ``cargo_vcg_above_deck_m`` above deck (stated input).
    No free-surface correction: all compartments are void.
    """
    hs = box_hydrostatics_closed_form(inp.length_m, inp.beam_m, inp.draft_m)
    displacement = hs["volume_m3"] * SEAWATER_DENSITY_T_M3
    lightship = est.weights_t["lightship"]
    cargo = displacement - lightship
    if cargo < 0:
        raise ValueError("Lightship exceeds displacement at the stated draft")
    kg = (lightship * est.steel_kg_above_base_m
          + cargo * (inp.depth_m + cargo_vcg_above_deck_m)) / displacement
    km = hs["kb_m"] + hs["bmt_m"]
    return {"draft_m": inp.draft_m, "displacement_t": round(displacement, 1), "lightship_t": lightship,
            "deck_cargo_t": round(cargo, 1), "cargo_vcg_above_deck_m": cargo_vcg_above_deck_m,
            "kg_m": round(kg, 3), "kb_m": hs["kb_m"], "bmt_m": round(hs["bmt_m"], 3),
            "km_m": round(km, 3), "gm_m": round(km - kg, 3),
            "gml_m": round(hs["kb_m"] + hs["bml_m"] - kg, 2)}
