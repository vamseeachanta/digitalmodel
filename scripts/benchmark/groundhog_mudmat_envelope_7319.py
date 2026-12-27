"""Write groundhog 0.15.0 reference values for the mudmat V-H envelope (#7319).

The fixture `tests/geotechnical/fixtures/mudmat_groundhog_envelope_7319.json`
holds, for four generic mudmats on clay with su increasing with depth (one
surface base, D = 0, and three skirted bases),
the API RP 2GEO undrained vertical capacity that groundhog 0.15.0
(`shallowfoundations.capacity.verticalcapacity_undrained_api`, GPL-3.0) gives
at the horizontal loads where `mudmat_vhm.vh_envelope` puts its points, and
groundhog's sliding capacity (`slidingcapacity_undrained_api`).

groundhog is a second implementation of the same equations: agreement checks
the wiring of `vh_envelope` (root search, effective area, skirt term), not the
method against tests or the standard. Run from the repository root:

    uv run --no-sources --extra test --with groundhog==0.15.0 \
        python scripts/benchmark/groundhog_mudmat_envelope_7319.py
"""

from __future__ import annotations

import json
import warnings
from pathlib import Path

from groundhog.shallowfoundations.capacity import (
    slidingcapacity_undrained_api,
    verticalcapacity_undrained_api,
)

from digitalmodel.geotechnical.mudmat_vhm import vh_envelope

OUT = Path(__file__).resolve().parents[2] / "tests/geotechnical/fixtures/mudmat_groundhog_envelope_7319.json"
K_RU = 4.0  # groundhog 0.15.0 default skirt reaction coefficient (full contact)

# Generic examples, not sites. su(z) = su_mudline + gradient z.
CASES = [
    {"name": "surface-6x10", "width_b_m": 6.0, "length_l_m": 10.0, "embedment_depth_m": 0.0,
     "su_mudline_kpa": 5.0, "su_gradient_kpa_per_m": 1.5, "skirt": False, "moment_knm": 0.0},
    {"name": "skirted-6x10-d1", "width_b_m": 6.0, "length_l_m": 10.0, "embedment_depth_m": 1.0,
     "su_mudline_kpa": 5.0, "su_gradient_kpa_per_m": 1.5, "skirt": False, "moment_knm": 0.0},
    {"name": "skirted-6x10-d1-side", "width_b_m": 6.0, "length_l_m": 10.0,
     "embedment_depth_m": 1.0, "su_mudline_kpa": 5.0, "su_gradient_kpa_per_m": 1.5,
     "skirt": True, "moment_knm": 0.0},
    {"name": "skirted-4x8-d0.5-moment", "width_b_m": 4.0, "length_l_m": 8.0,
     "embedment_depth_m": 0.5, "su_mudline_kpa": 8.0, "su_gradient_kpa_per_m": 2.0,
     "skirt": False, "moment_knm": 300.0},
]


def _groundhog(case: dict, horizontal: float, vertical: float) -> dict:
    depth = case["embedment_depth_m"]
    su_base = case["su_mudline_kpa"] + case["su_gradient_kpa_per_m"] * depth
    su_above = case["su_mudline_kpa"] + 0.5 * case["su_gradient_kpa_per_m"] * depth
    skirt = K_RU * su_above * depth * case["length_l_m"] if case["skirt"] else 0.0
    b_eff = case["width_b_m"] - 2.0 * case["moment_knm"] / vertical
    small, large = sorted((b_eff, case["length_l_m"]))
    v = verticalcapacity_undrained_api(
        effective_length=large, effective_width=small, su_base=su_base,
        su_increase=case["su_gradient_kpa_per_m"], su_above_base=su_above,
        # Omit the depth correction while the skirts carry horizontal load.
        base_depth=0.0 if skirt and horizontal else depth,
        horizontal_load=max(horizontal - skirt, 0.0), roughness=0.67)
    s = slidingcapacity_undrained_api(
        su_base=su_base, foundation_area=case["width_b_m"] * case["length_l_m"],
        su_above_base=su_above, embedded_section_area=depth * case["length_l_m"] if case["skirt"] else 0.0)
    return {"effective_width_m": b_eff,
            "groundhog_vertical_capacity_kn": float(v["vertical_capacity [kN]"]),
            "groundhog_sliding_full_area_kn": float(s["sliding_capacity [kN]"])}


def main() -> None:
    warnings.simplefilter("ignore")
    rows = []
    for case in CASES:
        base = {"width_b_m": case["width_b_m"], "length_l_m": case["length_l_m"],
                "embedment_depth_m": case["embedment_depth_m"]}
        if case["skirt"]:
            base["skirt_side_resistance"] = True
        soil = {"condition": "undrained", "su_mudline_kpa": case["su_mudline_kpa"],
                "su_gradient_kpa_per_m": case["su_gradient_kpa_per_m"]}
        points = vh_envelope(base, soil, moment_knm=case["moment_knm"], n_points=6)
        # Compare the interior bearing points separately from the sliding limit.
        out = []
        for point in points[:-1]:
            h, v = point["horizontal_kn"], point["vertical_kn"]
            out.append({"horizontal_kn": h, "digitalmodel_vertical_kn": v, **_groundhog(case, h, v)})
        rows.append({**case, "points": out})
    OUT.write_text(json.dumps({
        "source": "groundhog 0.15.0 verticalcapacity_undrained_api and slidingcapacity_undrained_api "
                  "(API RP 2GEO 2011 forms; clause locators not established)",
        "generator": "scripts/benchmark/groundhog_mudmat_envelope_7319.py",
        "roughness_factor": 0.67, "skirt_reaction_coefficient": K_RU,
        "cases": rows}, indent=2) + "\n")
    print(f"wrote {OUT}")


if __name__ == "__main__":
    main()
