"""Worked examples of src/digitalmodel/structural/pipe_cross_section/docs/worked-layered-pipe-buoyancy.md, run on the current code (#5416)."""

from digitalmodel.structural.pipe_cross_section import PipeCrossSection

DOCUMENT = "src/digitalmodel/structural/pipe_cross_section/docs/worked-layered-pipe-buoyancy.md"


def cases():
    out = []
    exp = {
        "bare": (47.2, 0.0, 47.2, 32.1, 15.0, 0.0315),
        "coated": (47.2, 4.1, 51.2, 35.6, 15.6, 0.0349),
    }
    for name, c in (("bare", 0.0), ("coated", 5.25)):
        p = PipeCrossSection(
            steel_od_mm=200.25,
            steel_wt_mm=10.125,
            steel_density=7800.25,
            lpp_thickness_mm=c,
            lpp_density=1200.75,
            concrete_thickness_mm=0.0,
            seawater_density=1020.5,
            internal_contents="air",
            internal_fluid_density=0.0,
        )
        e = exp[name]
        steel = p.layers[0].weight_per_meter_kg
        coat = sum(l.weight_per_meter_kg for l in p.layers[1:])
        d = p.to_dict()
        out += [
            dict(label=f"{name} steel", stated=e[0], computed=steel, tolerance=0.05),
            dict(label=f"{name} coat", stated=e[1], computed=coat, tolerance=0.05),
            dict(
                label=f"{name} air",
                stated=e[2],
                computed=p.total_weight_in_air_kg_m,
                tolerance=0.05,
            ),
            dict(
                label=f"{name} displaced",
                stated=e[3],
                computed=p.buoyancy_force_kg_m,
                tolerance=0.05,
            ),
            dict(
                label=f"{name} submerged",
                stated=e[4],
                computed=p.submerged_weight_kg_m,
                tolerance=0.05,
            ),
            dict(
                label=f"{name} disp vol",
                stated=e[5],
                computed=p.displaced_volume_m3_m,
                tolerance=0.00005,
            ),
            dict(
                label=f"{name} bore mm",
                stated=180.0,
                computed=p.layers[0].inner_diameter_mm,
                tolerance=0.05,
            ),
        ]
        for sec in ("summary", "buoyancy"):
            s = d.get(sec, {})
            for k, v in (
                ("Displaced_Volume_m3_m", e[5]),
                ("Total_Weight_Air_kg_m", e[2]),
                ("Buoyancy_Force_kg_m", e[3]),
                ("Submerged_Weight_kg_m", e[4]),
            ):
                if k in s:
                    out.append(
                        dict(
                            label=f"{name} to_dict {sec}.{k}",
                            stated=v,
                            computed=s[k],
                            tolerance=1e-9,
                        )
                    )
    return out
