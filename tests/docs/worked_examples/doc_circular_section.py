"""Worked examples of docs/examples/circular-section-weight-buoyancy.md, run on the current code (#5416)."""

from digitalmodel.structural.pipe_cross_section import PipeCrossSection

DOCUMENT = "docs/examples/circular-section-weight-buoyancy.md"


def cases():
    p = PipeCrossSection(
        steel_od_mm=200,
        steel_wt_mm=10,
        steel_density=8000,
        lpp_thickness_mm=5,
        lpp_density=1000,
        concrete_thickness_mm=20,
        concrete_density=2400,
        seawater_density=1000,
        internal_contents="air",
    )
    return [
        {
            "label": "dry mass kg/m",
            "stated": 85.7,
            "computed": p.total_weight_in_air_kg_m,
            "tolerance": 0.05,
        },
        {
            "label": "displaced volume m3/m",
            "stated": 0.049087,
            "computed": p.displaced_volume_m3_m,
            "tolerance": 5e-7,
        },
        {
            "label": "displaced water mass kg/m",
            "stated": 49.1,
            "computed": p.buoyancy_force_kg_m,
            "tolerance": 0.05,
        },
        {
            "label": "submerged mass kg/m",
            "stated": 36.6,
            "computed": p.submerged_weight_kg_m,
            "tolerance": 0.05,
        },
        {
            "label": "submerged force kN/m",
            "stated": 0.359,
            "computed": p.submerged_weight_kN_m,
            "tolerance": 0.0005,
        },
    ]
