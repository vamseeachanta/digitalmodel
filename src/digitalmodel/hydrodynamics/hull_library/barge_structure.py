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
import numbers
from dataclasses import asdict, dataclass, field, replace

from digitalmodel.common import validate

RULE = "ABS Rules for Building and Classing Steel Barges, 2021"
STEEL_DENSITY_T_M3 = 7.85
SEAWATER_DENSITY_T_M3 = 1.025
GRAVITY_M_S2 = 9.80665

# Q factor, 3-2-1/11.3. Minimum yield point and minimum tensile strength in N/mm2
# from ABS Rules for Materials and Welding (Part 2), 2-1-2 and 2-1-3 Table 2
# (January 2023 volume; tables dated 1 July 2021). 3-2-6/5.1 takes Y as the
# lesser of the yield point and 72 % of the minimum tensile strength.
GRADES = {
    "A": {"Q": 1.00, "yield_n_mm2": 235.0, "tensile_min_n_mm2": 400.0},
    "AH32": {"Q": 0.78, "yield_n_mm2": 315.0, "tensile_min_n_mm2": 440.0},
    "AH36": {"Q": 0.72, "yield_n_mm2": 355.0, "tensile_min_n_mm2": 490.0},
    "AH40": {"Q": 0.68, "yield_n_mm2": 390.0, "tensile_min_n_mm2": 510.0},
}
RULE_LENGTH_FACTOR = 0.96  # 3-1-1/3: L = 96 % of the waterline length at 85 % of D

ASSUMPTIONS = {
    "form": "Box hull with no rakes or bilge radius (assumed; rakes reduce weight).",
    "rule_length": "Rule length L = 0.96 x the box length (3-1-1/3; a box has the same length at every waterline). "
                   "Rule equations use L; volume, weight and part counts use the box length.",
    "block_coefficient": "Cb = box displacement / (L B d) = box length / L = 1/0.96 (3-1-1/31).",
    "spaces": "All compartments are void; no ballast or deep-tank heads (assumed).",
    "deck_longitudinal_c": "c from 5-1-1/3.1 with k = SMR Y / I_A of the final midship section (SMR of "
                           "3-2-1/3.1, before Q), taken not less than 1 (k < 1 lowers c). Deck longitudinals "
                           "and hull girder are iterated together. 5-1-1/3.1 (its own c and h) and 5-1-1/3.3 "
                           "(c = 0.585, h = p/7.07) are checked separately; the larger governs.",
    "side_longitudinal_head": "Side longitudinals and longitudinal-bulkhead stiffeners lie in rows at j D / (n + 1), "
                              "j = 1..n, which is also how the midship inertia counts them. All rows are sized for "
                              "the lowest row's head, with the nominal spacing (not less than the row pitch).",
    "long_bulkhead_webs": "Each ring web frame carries a vertical web on every longitudinal bulkhead, so the "
                          "bulkhead stiffeners span the frame spacing; web sized by 3-2-6/5.5.1 (c = 1.0, h from "
                          "mid-depth, s = frame spacing, l = D) and 5.5.2 (depth 83.5 mm per m of l).",
    "longitudinal_layout": "Longitudinals are counted per bay between longitudinal bulkheads: "
                           "ceil(bay / spacing) - 1 per bay, so no gap exceeds the nominal spacing.",
    "collision_bulkhead": "One internal transverse bulkhead is the collision bulkhead of 3-2-6/3.1 (c = 254 "
                          "plating, +25 % stiffener modulus, 3-2-6/5.1 and 5.3); its location is not modelled.",
    "material_yield": "Y = min(yield point, 0.72 x minimum tensile strength) for 3-2-6/5.1 and 3-2-7/3.1; "
                      "values from ABS Part 2, 2-1-2 Table 2 (grade A) and 2-1-3 Table 2 (AH32, AH36, AH40) "
                      "(January 2023 volume, tables dated 1 July 2021).",
    "shell_tank_check": "3-2-2/1 final shell check: bottom and side plating, after the higher-strength "
                        "correction, not less than 3-2-7/3.1 tank bulkhead plating with h = depth (deck at "
                        "side above the base, so the lowest side strake is covered).",
    "deck_cargo": "3-2-3/1.5: deck plating not less than 3-2-3/1.1.4 with h = p/7.07, p the deck load of "
                  "5-1-1/3.3 (given, or 10.05 T Cb); corrected by 3-2-3/19.1 like 1.1.2(a).",
    "sheer_strake": "3-2-2/3.3: the sheer strake is not thinner than the required deck stringer at the same "
                    "section. Deck and side are each one thickness, so the side is not thinner than the final "
                    "deck (3-2-3/1.1.2, 1.5, 1.7 ends, 19.1 and the hull-girder steps of 3-2-1/3.1 and /5); "
                    "the whole side and the end plates carry it (conservative; no separate strake width).",
    "deck_ends": "3-2-3/1.7: 0.01 mm per mm of longitudinal spacing beyond 0.1L and 0.03L + 0.0036s + 2.8 mm "
                 "forward of 0.05L, ordinary steel, applied to the whole deck (conservative; ends not taken "
                 "off separately).",
    "girder_section": "Midship inertia: bottom and deck longitudinals as web and flange rectangles measured "
                      "inward from the plate lines at 0 and D; side and longitudinal-bulkhead rows as point "
                      "areas; unrounded section areas (rounded only for output). The weight centre of bottom "
                      "and deck longitudinals uses the same angle centroids; the ring web frames are weighed "
                      "at plate level (bottom at 0, deck at D, sides and bulkhead webs at D/2), not at the "
                      "tee centroids (approximation: at 40 m the tee centroids add about 1.9 t m and 0.001 m "
                      "to the loaded KG).",
    "web_depth":"Web frames take the shallowest depth meeting 3-2-4/3.9 that reaches the modulus, then the "
                 "lightest flange at that depth (depth preferred to weight; a deeper web can be lighter).",
    "effective_plate": "Attached plating width equal to the stiffener spacing for longitudinals and "
                       "min(frame spacing, 0.33 x span) for web frames (3-1-2/13.1).",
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
    "estimate_status": "Indicative screening estimate of total lightship (steel plus outfit), not a set of "
                       "verified rule minima.",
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
        """Check the inputs with digitalmodel.common.validate.

        Accepted: real finite positive dimensions (Python or NumPy int/float, e.g. int32), a
        non-negative whole bulkhead count, a grade in GRADES, and a finite positive deck load or
        None. Refused with ValueError (as on main): bool, NumPy bool, NaN, inf, None, masked,
        complex, timedelta, datetime and text values.
        """
        try:
            self._validate()
        except TypeError as exc:
            raise ValueError(str(exc)) from exc

    def _validate(self):
        for name in ("length_m", "beam_m", "depth_m", "draft_m", "frame_spacing_m",
                     "longitudinal_spacing_mm"):
            validate.positive(name, getattr(self, name))
        if self.draft_m >= self.depth_m:
            raise ValueError("draft_m must be less than depth_m")
        if not 30.0 <= RULE_LENGTH_FACTOR * self.length_m <= 150.0:
            raise ValueError("rule length 0.96 x length_m outside the 30-150 m range of the cited equations")
        if not isinstance(self.grade, str) or self.grade not in GRADES:
            raise ValueError(f"grade must be one of {sorted(GRADES)}")
        n_lb = self.n_long_bulkheads
        validate.non_negative("n_long_bulkheads", n_lb)
        if not isinstance(n_lb, numbers.Integral):
            raise ValueError("n_long_bulkheads must be a non-negative integer")
        if self.frame_spacing_m * 1000 <= self.longitudinal_spacing_mm:
            raise ValueError("frame_spacing_m must exceed the longitudinal spacing")
        load = self.deck_load_kpa
        if load is not None:
            validate.positive("deck_load_kpa", load)

    def cleaned(self):
        """Validated copy with plain Python float and int fields (JSON-safe)."""
        self.validate()
        floats = {name: float(getattr(self, name)) for name in
                  ("length_m", "beam_m", "depth_m", "draft_m", "frame_spacing_m", "longitudinal_spacing_mm")}
        load = None if self.deck_load_kpa is None else float(self.deck_load_kpa)
        return replace(self, **floats, n_long_bulkheads=int(self.n_long_bulkheads), deck_load_kpa=load)

    @property
    def rule_length_m(self):
        """ABS rule length, 3-1-1/3: 96 % of the box waterline length at 85 % of D."""
        return RULE_LENGTH_FACTOR * self.length_m

    @property
    def block_coefficient(self):
        """Cb = V / (L B d), 3-1-1/31, with the box displacement and the rule length L."""
        return self.length_m / self.rule_length_m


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
    warnings: list = field(default_factory=list)
    weight_band_exact_t: tuple = ()  # unrounded band limits; weight_band_t is rounded for display
    lightship_exact_t: float = math.nan  # unrounded; weights_t["lightship"] is rounded for display
    steel_kg_exact_m: float = math.nan  # unrounded; steel_kg_above_base_m is rounded for display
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


def yield_for_bulkheads(grade):
    """Y for q = 235/Y in 3-2-6/5.1: lesser of yield point and 72 % of minimum tensile strength."""
    return min(grade["yield_n_mm2"], 0.72 * grade["tensile_min_n_mm2"])


def shell_minimum_mm(L, s):
    """Minimum shell thickness at the ends, 3-2-2/5.1 (L = rule length, s in mm)."""
    return 0.055 * L + 0.007 * s + 1.0 if L <= 76 else 0.015 * L + 0.01 * s + 2.2


def deck_load_kpa(inp: BargeInput):
    """Deck load p in kN/m2: the stated load, else 10.05 T Cb of 5-1-1/3.3."""
    return inp.deck_load_kpa if inp.deck_load_kpa is not None else 10.05 * inp.draft_m * inp.block_coefficient


def tank_bulkhead_k(aspect):
    """k of 3-2-7/3.1: (3.075 sqrt(a) - 2.077)/(a + 0.272) for 1 <= a <= 2, else 1.0."""
    return 1.0 if aspect > 2 else (3.075 * math.sqrt(aspect) - 2.077) / (aspect + 0.272)


def shell_tank_minimum_mm(inp: BargeInput):
    """3-2-2/1 final shell check: 3-2-7/3.1 tank bulkhead plating with h to the deck at side (h = D)."""
    s = inp.longitudinal_spacing_mm
    k = tank_bulkhead_k(inp.frame_spacing_m * 1000 / s)  # longitudinal framing: panel long edge = frame spacing
    q = 235.0 / yield_for_bulkheads(GRADES[inp.grade])
    return max(s * k * math.sqrt(q * inp.depth_m) / 254 + 2.5, 6.5, s / 150 + 2.5)


def plate_thicknesses(inp: BargeInput):
    """Indicative plate thicknesses in mm, ordinary steel then grade-corrected."""
    inp = inp.cleaned()
    L, s = inp.rule_length_m, inp.longitudinal_spacing_mm
    grade = GRADES[inp.grade]
    q = grade["Q"]
    # 3-2-2/3.1 and 3.5 are not less than 3-2-2/5.1; the floor is applied in ordinary steel
    # before the higher-strength correction. It also covers the end plates (side thickness).
    floor = shell_minimum_mm(L, s)
    side = max(0.07 * L + 0.007 * s, floor)  # 3-2-2/3.1, L <= 150 m
    bottom = max(0.045 * L + 0.007 * s + 1.8 if L <= 123 else 0.08 * L + 0.007 * s - 2.5, floor)  # 3-2-2/3.5.1
    # 3-2-2/1: after all corrections, shell not less than 3-2-7/3.1 with h to the deck at side.
    tank = shell_tank_minimum_mm(inp)
    deck_a = 0.009 * s + 2.4 if s <= 760 else 0.006 * s + 4.7  # 3-2-3/1.1.2(a)
    deck_b = s * (L + 48.76) / (26 * L + 8681)  # 3-2-3/1.1.2(b), L <= 183 m
    # 3-2-3/1.5 cargo on deck: not less than 3-2-3/1.1.4 with h = p/7.07, at least 5.0 mm.
    deck_c = max(0.00395 * s * math.sqrt(deck_load_kpa(inp) / 7.07) + 1.5, 5.0)
    # 3-2-3/19.1: (a) and 1.1.4 corrected with Q; (b) with 0.92/sqrt(Q), not less than 1.0.
    deck_mid = max(_hts_plate(deck_a, q), _hts_plate(deck_c, q), _hts_plate(deck_b, max(0.92 / math.sqrt(q), 1.0)))
    # 3-2-3/1.7 at the ends, ordinary steel (not reduced for grade): 0.01 mm per mm of spacing beyond 0.1L,
    # and 0.03L + 0.0036s + 2.8 on the exposed deck forward of 0.05L. One deck thickness is taken off, so
    # the larger value is applied to the whole deck (conservative).
    deck_end = max(0.01 * s, 0.03 * L + 0.0036 * s + 2.8)
    # Watertight bulkhead plating, 3-2-6/5.1, k = 1 (a > 2), h = depth; c = 290, collision c = 254.
    q_bhd = 235.0 / yield_for_bulkheads(grade)
    head = s * math.sqrt(q_bhd * inp.depth_m)
    minimum = max(6.0, s / 200 + 2.5)
    deck = _round_up(max(deck_mid, deck_end))
    plates = {
        "bottom": _round_up(max(_hts_plate(bottom, q), tank)),
        # 3-2-2/3.3: the sheer strake is not thinner than the required deck stringer at the same section.
        # Deck and side are each one thickness over the whole hull, so the side is not thinner than the
        # deck (midship, ends and, in ``estimate``, the hull-girder steps).
        "side": max(_round_up(max(_hts_plate(side, q, side=True), tank)), deck),
        "deck": deck,
        "bulkhead": _round_up(max(head / 290 + 1.5, minimum)),
        "collision_bulkhead": _round_up(max(head / 254 + 1.5, minimum)),
    }
    clauses = {"bottom": "3-2-2/1, 3.5.1, 5.1, 13.3; 3-2-7/3.1",
               "side": "3-2-2/1, 3.1, 3.3 (sheer strake), 5.1, 13.5; 3-2-7/3.1",
               "deck": "3-2-3/1.1.2(a)(b), 1.1.4, 1.5, 1.7 (ends), 19.1", "bulkhead": "3-2-6/5.1 (c = 290)",
               "collision_bulkhead": "3-2-6/3.1, 5.1 (c = 254)"}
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


def angle_rectangles(web, flange, thick):
    """Web (t x (H - t)) and flange (F x t) of an angle: [(area mm2, centroid from the foot mm, own I mm4)]."""
    h = web - thick
    return [(thick * h, h / 2, thick * h ** 3 / 12),
            (flange * thick, h + thick / 2, flange * thick ** 3 / 12)]


def section_area_cm2(geometry_entry):
    """Unrounded area (cm2) of a member from its geometry; ``Member.area_cm2`` is rounded for display."""
    kind, dims, _, _ = geometry_entry
    if kind == "angle":
        return sum(a for a, _, _ in angle_rectangles(*dims)) / 100
    depth, tw, flange, tf = dims
    return (depth * tw + flange * tf) / 100


def angle_centroid_m(dims):
    """Height (m) of an angle's centroid above its foot (the plate line)."""
    rects = angle_rectangles(*dims)
    return sum(a * z for a, z, _ in rects) / sum(a for a, _, _ in rects) / 1000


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
    """Built-up tee meeting SM, 3-2-4/3.9 depth and 3-2-4/3.11 thickness.

    The shallowest feasible depth is taken first, then the lightest flange at that
    depth. This prefers depth to weight: a deeper web can be lighter, so the
    result is not the minimum-weight section over all depths.
    """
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


def bulkhead_head_m(distance_m):
    """3-2-6/5.3 head: the distance to the deck, or 0.8 x distance + 1.22 m below 6.10 m."""
    return distance_m if distance_m >= 6.1 else 0.8 * distance_m + 1.22


def deck_beam_demands(inp: BargeInput, k=1.0):
    """5-1-1/3.1 and 5-1-1/3.3 deck-longitudinal moduli (cm3), each with its own c and h.

    ``k`` is SMR Y / I_A of 5-1-1/3.1; values below 1 are raised to 1 (assumption).
    """
    L = inp.rule_length_m
    s = inp.longitudinal_spacing_mm / 1000
    l_web = inp.frame_spacing_m
    q = GRADES[inp.grade]["Q"]
    p = deck_load_kpa(inp)  # 5-1-1/3.3
    h_31 = 0.02 * L + 0.76 if L < 107 else 2.9  # 5-1-1/3.1
    h_33 = p / 7.07  # 5-1-1/3.3
    k = max(float(k), 1.0)
    c_31 = 1 / (1.709 - 0.651 * k)  # 5-1-1/3.1, longitudinal beams of the strength deck
    return {"p_kpa": p, "k": k, "h_31_m": h_31, "h_33_m": h_33, "c_31": c_31,
            "sm_31_cm3": 7.8 * c_31 * h_31 * s * l_web ** 2 * q,
            "sm_33_cm3": 7.8 * 0.585 * h_33 * s * l_web ** 2 * q}


def lowest_row_m(inp: BargeInput):
    """Height above base of the lowest side / longitudinal-bulkhead row: D / (n + 1)."""
    n_side = _counts(inp)[2]
    return inp.depth_m / (n_side + 1)


def framing(inp: BargeInput, plates, k=1.0):
    """Stiffener and web-frame sizes, ABS 5-1-1 and 3-2-6.

    Returns the members, the deck head for the transverses and the section
    geometry of each member (used to refresh moduli after plate changes).
    """
    L, D = inp.rule_length_m, inp.depth_m
    s = inp.longitudinal_spacing_mm / 1000
    l_web = inp.frame_spacing_m
    q = GRADES[inp.grade]["Q"]
    deck = deck_beam_demands(inp, k)
    z1 = lowest_row_m(inp)
    h_deck = max(deck["h_31_m"], deck["h_33_m"])  # greater head for the deck transverse, 5-1-1/7
    sm = {
        "deck_longitudinal": (max(deck["sm_31_cm3"], deck["sm_33_cm3"]), "5-1-1/3.1, 3.3 (greater of), 13",
                              "deck"),
        "bottom_longitudinal": (7.8 * 1.34 * D * s * l_web ** 2 * q, "5-1-1/9, 13", "bottom"),
        "side_longitudinal": (7.8 * 1.25 * (D - z1) * s * l_web ** 2 * q, "5-1-1/9, 13", "side"),
    }
    # Horizontal stiffeners on longitudinal bulkheads: head from the lowest row (middle of l at its
    # own level, D / (n + 1) above base) to the deck, 3-2-6/5.3, c = 0.70. Span l = frame spacing,
    # supported by the bulkhead webs below.
    sm["bulkhead_stiffener"] = (7.8 * 0.70 * bulkhead_head_m(D - z1) * s * l_web ** 2 * q,
                                "3-2-6/5.3 (c = 0.70, lowest row)", "bulkhead")
    # Vertical stiffeners on transverse bulkheads: middle of l at D/2, c = 0.56; collision +25 %.
    tbhd = 7.8 * 0.56 * bulkhead_head_m(D / 2) * s * D ** 2 * q
    sm["transverse_bulkhead_stiffener"] = (tbhd, "3-2-6/5.3 (c = 0.56)", "bulkhead")
    sm["collision_bulkhead_stiffener"] = (1.25 * tbhd, "3-2-6/5.3 (collision, +25 %)", "collision_bulkhead")
    members, geometry = {}, {}
    for name, (req, clause, plate_key) in sm.items():
        section, prov, area, web = select_angle(req, inp.longitudinal_spacing_mm, plates[plate_key])
        members[name] = Member(name, clause, round(req, 1), section, round(prov, 1), round(area, 2))
        dims = tuple(int(v) for v in section[1:].split("x"))
        geometry[name] = ("angle", dims, plate_key, inp.longitudinal_spacing_mm)
    span_t = inp.beam_m / (inp.n_long_bulkheads + 1)
    L1 = max(L, 29.0)
    t_web_min = L1 / 60 + 6.35 if L < 75 else L1 / 36 + 5.5  # 3-2-4/3.11.2, clear of tanks
    cutout = max(int(members[n].section[1:].split("x")[0]) for n in members)
    webs = {
        "bottom_transverse": (4.74 * 1.5 * D * l_web * span_t ** 2 * q, span_t, 125.0, "bottom"),
        "deck_transverse": (4.74 * 1.0 * h_deck * l_web * span_t ** 2 * q, span_t, 58.5, "deck"),
        "side_transverse": (4.74 * 1.75 * D / 2 * l_web * D ** 2 * q, D, 125.0, "side"),
    }
    clauses = {"bottom_transverse": "5-1-1/11, 3-2-4/3.9, 3.11", "deck_transverse": "5-1-1/7, 3-2-4/3.9, 3.11",
               "side_transverse": "5-1-1/11, 3-2-4/3.9, 3.11",
               "long_bulkhead_web": "3-2-6/5.5.1 (c = 1.0, h from mid-depth), 5.5.2, 3-2-4/3.11"}
    if inp.n_long_bulkheads > 0:
        # Vertical web on each longitudinal bulkhead at every ring: supports the bulkhead stiffeners.
        webs["long_bulkhead_web"] = (4.74 * 1.0 * bulkhead_head_m(D / 2) * l_web * D ** 2 * q, D, 83.5,
                                     "bulkhead")
    for name, (req, span, per_m, plate_key) in webs.items():
        width = min(l_web, 0.33 * span) * 1000  # 3-1-2/13.1: half the spacing each side or 33 % of span
        section, prov, area = select_web(req, span, per_m, 2 * cutout, t_web_min, width, plates[plate_key])
        members[name] = Member(name, clauses[name], round(req, 1), section, round(prov, 1), round(area, 2))
        web_part, flange_part = section[1:].split("+")
        depth, tw = (float(v) for v in web_part.split("x"))
        flange, tf = (float(v) for v in flange_part.split("x"))
        geometry[name] = ("tee", (depth, tw, flange, tf), plate_key, width)
    bottom, deck = (geometry[key][1] for key in ("bottom_transverse", "deck_transverse"))
    required = bottom[0] + bottom[3] + deck[0] + deck[3]
    if required > D * 1000:
        raise ValueError(f"bottom and deck transverses overlap: {required:g} mm exceeds {D*1000:g} mm")
    return members, h_deck, geometry


def refresh_moduli(members, geometry, plates):
    """Recompute each provided modulus with the final attached plate thickness."""
    for name, (kind, dims, plate_key, width) in geometry.items():
        if kind == "angle":
            _, sm = angle_with_plate(*dims, width, plates[plate_key])
        else:
            _, sm = tee_with_plate(dims[0], dims[1], dims[2], dims[3], width, plates[plate_key])
        members[name].provided_sm_cm3 = round(sm, 1)


def _counts(inp: BargeInput):
    """Longitudinals per face counted per bay, so no gap exceeds the nominal spacing."""
    s = inp.longitudinal_spacing_mm / 1000
    bays = inp.n_long_bulkheads + 1
    per_bay = max(math.ceil(inp.beam_m / bays / s - 1e-9) - 1, 0)
    n_bottom = bays * per_bay
    n_deck = n_bottom
    n_side = max(math.ceil(inp.depth_m / s - 1e-9) - 1, 0)  # per side
    n_lbhd_stiff = n_side  # per longitudinal bulkhead
    n_tbhd = max(4, math.floor(inp.length_m / 12.0) + 2)  # includes both end plates
    n_rings = max(math.ceil(inp.length_m / inp.frame_spacing_m) - 1 - (n_tbhd - 2), 0)
    return n_bottom, n_deck, n_side, n_lbhd_stiff, n_tbhd, n_rings


def hull_girder(inp: BargeInput, plates, geometry, counts):
    """Midship section modulus against SMR = C1 C2 L^2 B (Cb + 0.7), 3-2-1/3.1 and 11.3 (K = 1).

    L is the rule length (3-1-1/3) and Cb the box block coefficient on it (3-1-1/31).
    ``geometry`` is the third value returned by ``framing``; areas are unrounded. Bottom and deck
    longitudinals enter as their web and flange rectangles measured inward from the plate lines at
    0 and D (own inertia included); side and bulkhead rows are point areas.
    """
    L, B, D = inp.rule_length_m, inp.beam_m, inp.depth_m
    cb = inp.block_coefficient
    n_bottom, n_deck, n_side, n_lbhd_stiff, *_ = counts
    n_lb = inp.n_long_bulkheads
    if L < 45:
        c1 = 4.11
    elif L < 95:
        c1 = 16.33 * (L / 100) ** 2 - 15.47 * (L / 100) + 7.77
    else:
        c1 = 10.75 - ((300 - L) / 100) ** 1.5
    smr_31 = c1 * 0.01 * L ** 2 * B * (cb + 0.7)  # cm2-m, 3-2-1/3.1 (ordinary steel)
    smr = smr_31 * GRADES[inp.grade]["Q"]  # 3-2-1/11.3
    # Elements: (area m2, z m, own inertia m4)
    t = {k: v / 1000 for k, v in plates.items()}
    a = lambda name: section_area_cm2(geometry[name]) / 1e4  # noqa: E731
    elems = [
        (B * t["bottom"], 0.0, B * t["bottom"] ** 3 / 12),
        (B * t["deck"], D, B * t["deck"] ** 3 / 12),
        (2 * D * t["side"], D / 2, 2 * t["side"] * D ** 3 / 12),
        (inp.n_long_bulkheads * D * t["bulkhead"], D / 2, inp.n_long_bulkheads * t["bulkhead"] * D ** 3 / 12),
    ]
    for name, n, base, sign in (("bottom_longitudinal", n_bottom, 0.0, 1), ("deck_longitudinal", n_deck, D, -1)):
        for area_mm2, z_mm, own_mm4 in angle_rectangles(*geometry[name][1]):
            elems.append((n * area_mm2 / 1e6, base + sign * z_mm / 1000, n * own_mm4 / 1e12))
    # Side longitudinals and bulkhead stiffeners as discrete rows at j D / (n + 1), 3-2-1/3.3.
    elems += [(2 * a("side_longitudinal"), j * D / (n_side + 1), 0.0) for j in range(1, n_side + 1)]
    if n_lb:
        elems += [(n_lb * a("bulkhead_stiffener"), j * D / (n_lbhd_stiff + 1), 0.0)
                  for j in range(1, n_lbhd_stiff + 1)]
    area = sum(e[0] for e in elems)
    na = sum(e[0] * e[1] for e in elems) / area
    inertia = sum(e[2] + e[0] * (e[1] - na) ** 2 for e in elems)
    sm_deck = inertia / (D - na) * 1e4
    sm_bottom = inertia / na * 1e4
    utilisation = smr / min(sm_deck, sm_bottom)
    # 3-2-1/5: I >= 0.03 SMR L (cm2-m2), SMR the 3-2-1/3.1 value (ordinary steel, before the Q of 11.3).
    inertia_cm2_m2 = inertia * 1e4
    inertia_req = 0.03 * smr_31 * L
    inertia_utilisation = inertia_req / inertia_cm2_m2
    return {"clause": "3-2-1/3.1, 3-2-1/5, 3-2-1/11.3 (K = 1, Cb on rule length)", "rule_length_m": round(L, 3),
            "cb": round(cb, 5), "c1": round(c1, 4),
            "smr_cm2_m": round(smr, 1), "sm_deck_cm2_m": round(sm_deck, 1),
            "sm_bottom_cm2_m": round(sm_bottom, 1), "neutral_axis_m": round(na, 3),
            "area_m2": area, "utilisation": round(utilisation, 3), "utilisation_exact": utilisation,
            "inertia_required_cm2_m2": round(inertia_req, 1), "inertia_cm2_m2": round(inertia_cm2_m2, 1),
            "inertia_utilisation": round(inertia_utilisation, 3),
            "inertia_utilisation_exact": inertia_utilisation,
            # 5-1-1/3.1: k = SMR Y / I_A, SMR of 3-2-1/3.1, Y from the neutral axis to the deck.
            "deck_k": round(smr_31 * (D - na) / inertia_cm2_m2, 5),
            "deck_k_exact": smr_31 * (D - na) / inertia_cm2_m2}


def estimate(inp: BargeInput) -> StructureEstimate:
    """Indicative scantlings, BOM part count and lightship steel weight."""
    inp = inp.cleaned()
    L, B, D = inp.length_m, inp.beam_m, inp.depth_m
    plates, plate_clauses = plate_thicknesses(inp)
    counts = _counts(inp)
    k = 1.0
    for _ in range(20):
        members, h_deck, geometry = framing(inp, plates, k)
        girder = hull_girder(inp, plates, geometry, counts)
        # Hull girder short of SMR (3-2-1/3.1) or of I (3-2-1/5): thicken deck and bottom in 0.5 mm
        # steps (3-2-2/1). Both unrounded ratios are compared so that a 0.05 % shortfall is not
        # rounded away and the loop does not stop on the modulus while the inertia is short.
        while max(girder["utilisation_exact"], girder["inertia_utilisation_exact"]) > 1.0:
            plates["deck"] += 0.5
            plates["bottom"] += 0.5
            plates["side"] = max(plates["side"], plates["deck"])  # sheer strake, 3-2-2/3.3
            girder = hull_girder(inp, plates, geometry, counts)
        refresh_moduli(members, geometry, plates)
        # 5-1-1/3.1: c depends on k of the final section; recheck the deck longitudinal (unrounded)
        # and resize it with the girder until both hold.
        k = max(girder["deck_k_exact"], 1.0)
        demand = deck_beam_demands(inp, k)
        _, dims, _, width = geometry["deck_longitudinal"]
        provided = angle_with_plate(*dims, width, plates["deck"])[1]
        required = max(demand["sm_31_cm3"], demand["sm_33_cm3"])
        if provided >= required:
            members["deck_longitudinal"].required_sm_cm3 = round(required, 1)  # at the final k
            break
    else:
        raise ValueError("deck longitudinals and hull girder did not converge in 20 passes")
    n_bottom, n_deck, n_side, n_lbhd_stiff, n_tbhd, n_rings = counts
    rho = STEEL_DENSITY_T_M3
    a = lambda name: section_area_cm2(geometry[name]) / 1e4 if name in geometry else 0.0  # noqa: E731
    t = {k: v / 1000 for k, v in plates.items()}
    z_bottom = angle_centroid_m(geometry["bottom_longitudinal"][1])
    z_deck = D - angle_centroid_m(geometry["deck_longitudinal"][1])
    # (weight t, vertical centre above base m)
    items = {
        "bottom_plating": (L * B * t["bottom"] * rho, 0.0),
        "deck_plating": (L * B * t["deck"] * rho, D),
        "side_plating": (2 * L * D * t["side"] * rho, D / 2),
        "longitudinal_bulkheads": (inp.n_long_bulkheads * L * D * t["bulkhead"] * rho, D / 2),
        "bottom_longitudinals": (n_bottom * L * a("bottom_longitudinal") * rho, z_bottom),
        "deck_longitudinals": (n_deck * L * a("deck_longitudinal") * rho, z_deck),
        "side_longitudinals": (2 * n_side * L * a("side_longitudinal") * rho, D / 2),
        "long_bulkhead_stiffeners": (inp.n_long_bulkheads * n_lbhd_stiff * L * a("bulkhead_stiffener") * rho, D / 2),
        "web_frames": _web_ring(n_rings, B, D, a("bottom_transverse"), a("deck_transverse"),
                                a("side_transverse"),
                                inp.n_long_bulkheads * a("long_bulkhead_web")),
        # Ordinary internal bulkheads, then the two end plates at side-shell thickness (assumed);
        # one vertical stiffener per bottom longitudinal on each.
        "transverse_bulkheads": (((n_tbhd - 3) * (B * D * t["bulkhead"]) + 2 * B * D * t["side"]
                                  + (n_tbhd - 1) * n_bottom * D * a("transverse_bulkhead_stiffener")) * rho, D / 2),
        "collision_bulkhead": ((B * D * t["collision_bulkhead"]
                                + n_bottom * D * a("collision_bulkhead_stiffener")) * rho, D / 2),
    }
    # ABS 2021 3-2-4/3.15. Depth/thickness > 80: one aligned bar per crossing. Depth/thickness
    # > 200: also one bar parallel to the flange at 25 % of the web depth from the flange, counted
    # as one piece per bay of each web (span B / (n + 1) for bottom and deck, D for side and
    # longitudinal-bulkhead webs). 100 x 10 mm flat stock assumed for mass only.
    web_bars = 0
    aligned = {}
    bar_mass = bar_moment = 0.0
    n_bays = inp.n_long_bulkheads + 1
    for name, crossings, pieces, span in (
            ("bottom_transverse", n_bottom, n_bays, B / n_bays),
            ("deck_transverse", n_deck, n_bays, B / n_bays),
            ("side_transverse", 2 * n_side, 2, D),
            ("long_bulkhead_web", inp.n_long_bulkheads * n_lbhd_stiff, inp.n_long_bulkheads, D)):
        if not pieces or name not in geometry:
            continue
        depth, tw, _, _ = geometry[name][1]
        entry = {}
        if crossings and depth > 80 * tw:
            count = crossings * n_rings
            mass = count * depth / 1000 * 0.100 * 0.010 * rho
            z = {"bottom_transverse": depth / 2000, "deck_transverse": D - depth / 2000}.get(name, D / 2)
            bar_mass += mass
            bar_moment += mass * z
            web_bars += count
            entry.update(count=count, section_mm=[100, 10], length_mm=depth)
        if depth > 200 * tw:
            count = pieces * n_rings
            mass = count * span * 0.100 * 0.010 * rho
            # Flange at the inner edge of the web: 75 % of the depth from the plating.
            z = {"bottom_transverse": 0.75 * depth / 1000,
                 "deck_transverse": D - 0.75 * depth / 1000}.get(name, D / 2)
            bar_mass += mass
            bar_moment += mass * z
            web_bars += count
            entry["flange_parallel"] = {"count": count, "section_mm": [100, 10], "length_mm": span * 1000}
        if entry:
            aligned[name] = entry
    if web_bars:
        items["web_stiffeners"] = (bar_mass, bar_moment / bar_mass)
    structural = sum(w for w, _ in items.values())
    kg = sum(w * z for w, z in items.values()) / structural
    steel = structural * MINOR_STEEL_FACTOR
    lightship = steel * OUTFIT_FACTOR
    weights = {k: round(w, 2) for k, (w, _) in items.items()}
    weights.update({"structural": round(structural, 2), "minor_steel": round(steel - structural, 2),
                    "steel": round(steel, 2), "outfit": round(lightship - steel, 2),
                    "lightship": round(lightship, 2)})
    band_exact = (lightship * (1 + BAND[0]), lightship * (1 + BAND[1]))  # compare with these
    band = (round(band_exact[0], 1), round(band_exact[1], 1))  # display only
    plate_list, n_plates = _plate_list(inp, plates, n_tbhd)
    bars = math.ceil(L / STOCK_BAR_M)
    n_long = (n_bottom + n_deck + 2 * n_side + inp.n_long_bulkheads * n_lbhd_stiff) * bars
    # Per ring: web + face per bay of bottom and deck, two side transverses, two parts per
    # longitudinal-bulkhead web, four corner brackets.
    n_web_parts = n_rings * (2 * 2 * (inp.n_long_bulkheads + 1) + 2 * 2 + 2 * inp.n_long_bulkheads + 4)
    n_tbhd_stiff = n_tbhd * n_bottom
    parts = {"plates": n_plates, "longitudinals": n_long, "web_frame_parts": n_web_parts,
             "bulkhead_stiffeners": n_tbhd_stiff,
             "total": n_plates + n_long + n_web_parts + n_tbhd_stiff,
             "counting_rule": "plates from stock-size panels; longitudinals in 12 m bars; per web ring a web "
                              "and a face per bay of bottom and deck transverse, two side transverses, a web "
                              "and a face per longitudinal-bulkhead web and four corner brackets; one vertical stiffener per bottom longitudinal on each "
                              "transverse bulkhead, the collision bulkhead and the end plates (assumed rule); "
                              "longitudinals counted per bay"}
    assumptions = dict(ASSUMPTIONS)
    if web_bars:
        parts["web_stiffeners_by_member"] = aligned
        parts["web_stiffeners"] = web_bars
        parts["total"] += web_bars
        parts["counting_rule"] += ("; one aligned stiffener per crossing for web depth/thickness > 80 and one "
                                   "flange-parallel stiffener per bay of web for depth/thickness > 200")
        assumptions["web_stiffeners"] = (
            "3-2-4/3.15. Full-depth aligned bars and, above depth/thickness 200, one bay-length bar "
            "parallel to the flange; 100 x 10 mm flat bars assumed for weight. "
            "Stiffener section adequacy is not established."
        )
    warnings = []
    # Material screen after all girder thickness increments. The estimator
    # uses a single grade and a single side thickness including the sheer strake.
    # The side is screened as sheer strake class IV at every rule length (Table 1 note 4
    # allows class III below 90 m; class V above 250 m is outside the 30-150 m range).
    for plate, material_class in (("bottom", "III"), ("deck", "III"), ("side", "IV")):
        thickness = plates[plate]
        bands = _ORDINARY_GRADE_BANDS[material_class]
        if thickness <= bands[0][0]:
            continue
        location = "sheer strake" if plate == "side" else plate
        basis = f"3-1-2/3 Tables 1-2: {location} {thickness:.3f} mm"
        minimum = next((g for upper, g in bands if thickness <= upper), None)
        if inp.grade == "A" and minimum is not None:
            warnings.append(f"{basis}, screened as amidships class {material_class}, requires grade {minimum} or better, "
                            "selected grade A is inadequate.")
        else:
            warnings.append(f"{basis}, grade {inp.grade} suitability is not established. "
                            "Verify material class and grade.")
    if B / D > 4.0:
        warnings.append(f"B/D = {B / D:.2f} exceeds the approximately 4 of 3-2-1/1 accepted with longitudinal "
                        "bulkheads and trusses; a greater ratio is specially considered by ABS.")
    return StructureEstimate(inputs=asdict(inp), assumptions=assumptions, plates_mm=plates, plate_clauses=plate_clauses,
                             members=[asdict(m) for m in members.values()], hull_girder=girder,
                             weights_t=weights, weight_band_t=band, steel_kg_above_base_m=round(kg, 3),
                             part_count=parts, plate_list=plate_list, warnings=warnings,
                             weight_band_exact_t=band_exact, lightship_exact_t=lightship,
                             steel_kg_exact_m=kg)


# ABS Steel Barges 2021, 3-1-2/3 Table 2, ordinary-strength column: (upper t in mm, grade).
# Grade A holds up to the first limit; thicker plates beyond the last band are not screened.
_ORDINARY_GRADE_BANDS = {
    "III": ((20.0, "A"), (25.0, "B")),
    "IV": ((15.0, "A"), (20.0, "B"), (25.0, "D")),
}


def _web_ring(n_rings, beam, depth, a_bottom, a_deck, a_side, a_lbhd=0.0):
    """Weight (t) and VCG (m) of the ring web frames: bottom at 0, deck at D, sides and
    longitudinal-bulkhead webs (``a_lbhd`` = total area of all of them per ring) at D/2."""
    parts = [(beam * a_bottom, 0.0), (beam * a_deck, depth), (2 * depth * a_side, depth / 2),
             (depth * a_lbhd, depth / 2)]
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
        ("transverse_bulkhead", plates["bulkhead"], n_tbhd - 3, n(B, D), B * D),
        ("collision_bulkhead", plates["collision_bulkhead"], 1, n(B, D), B * D),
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
    length = validate.positive("length", length)
    beam = validate.positive("beam", beam)
    draft = validate.positive("draft", draft)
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
    Operating draft may differ from the estimate draft. The original design deck load governs.
    The deck cargo centroid is ``cargo_vcg_above_deck_m`` above deck (stated input).
    No free-surface correction: all compartments are void. The check and the moments use the
    unrounded lightship and KG; only the returned values are rounded. The input is cleaned first,
    as in ``estimate``, so NumPy scalars (float16, float32, int32) give the same volume as their
    Python float values instead of rounding it in their own precision.
    """
    inp = inp.cleaned()
    design = BargeInput(**est.inputs)
    # Operating draft can differ from the design draft. Keep the as-built
    # scantlings and the pressure limit from the original design.
    if replace(inp, draft_m=design.draft_m) != design:
        raise ValueError("estimate inputs do not match the supplied barge")
    cargo_vcg_above_deck_m = validate.non_negative("cargo_vcg_above_deck_m", cargo_vcg_above_deck_m)
    hs = box_hydrostatics_closed_form(inp.length_m, inp.beam_m, inp.draft_m)
    displacement = hs["volume_m3"] * SEAWATER_DENSITY_T_M3
    lightship, steel_kg = est.lightship_exact_t, est.steel_kg_exact_m
    if not (math.isfinite(lightship) and math.isfinite(steel_kg)):
        raise ValueError("estimate lacks the unrounded lightship or KG; build it with estimate()")
    cargo = displacement - lightship
    if cargo < 0:
        raise ValueError("Lightship exceeds displacement at the stated draft")
    pressure = cargo * GRAVITY_M_S2 / hs["awp_m2"]
    limit = deck_load_kpa(design)
    if pressure > limit:
        raise ValueError(f"deck cargo pressure {pressure:.3f} kPa exceeds design load {limit:g} kPa")
    kg = (lightship * steel_kg
          + cargo * (inp.depth_m + cargo_vcg_above_deck_m)) / displacement
    km = hs["kb_m"] + hs["bmt_m"]
    return {"draft_m": inp.draft_m, "displacement_t": round(displacement, 1), "lightship_t": est.weights_t["lightship"],
            "deck_cargo_t": round(cargo, 1), "cargo_vcg_above_deck_m": cargo_vcg_above_deck_m,
            "kg_m": round(kg, 3), "kb_m": hs["kb_m"], "bmt_m": round(hs["bmt_m"], 3),
            "km_m": round(km, 3), "gm_m": round(km - kg, 3),
            "gml_m": round(hs["kb_m"] + hs["bml_m"] - kg, 2)}
