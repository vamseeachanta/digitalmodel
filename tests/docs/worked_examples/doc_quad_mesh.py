"""Worked examples of docs/domains/hull_library/quad-mesh-quality.md, run on the current code (#5416)."""

import importlib.util

spec = importlib.util.spec_from_file_location(
    "qex", "examples/domains/hydrodynamics/quad_mesh_quality.py"
)
qex = importlib.util.module_from_spec(spec)
spec.loader.exec_module(qex)
DOCUMENT = "docs/domains/hull_library/quad-mesh-quality.md"


def cases():
    r = qex.build_report()
    d = r.to_dict()
    tab = {
        0: (2.0, 90.0, 90.0, 2.0, "PASS"),
        1: (1.0, 53.1, 126.9, 0.8, "FAIL"),
        2: (4.1, 14.0, 180.0, 0.0, "FAIL"),
        3: (2.2, 26.6, 333.4, -1.0, "FAIL"),
        4: (1.4, None, None, 0.8, "FAIL"),
    }
    out = []
    for i, (er, amin, amax, j, st) in tab.items():
        p = d["panels"][i]
        n = qex.CASE_NAMES[i]
        out.append(
            dict(
                label=f"{n} edge ratio",
                stated=er,
                computed=p["edge_ratio"],
                tolerance=0.05,
            )
        )
        if amin is None:
            out.append(
                dict(
                    label=f"{n} angles unevaluated",
                    stated="NOT_EVALUATED",
                    computed=p["checks"]["corner_angles"]["status"],
                    tolerance=0,
                )
            )
        else:
            out.append(
                dict(
                    label=f"{n} angle min",
                    stated=amin,
                    computed=min(p["corner_angles_deg"]),
                    tolerance=0.05,
                )
            )
            out.append(
                dict(
                    label=f"{n} angle max",
                    stated=amax,
                    computed=max(p["corner_angles_deg"]),
                    tolerance=0.05,
                )
            )
        out.append(
            dict(
                label=f"{n} min J",
                stated=j,
                computed=p["min_projected_jacobian"],
                tolerance=0.05,
            )
        )
        out.append(
            dict(label=f"{n} status", stated=st, computed=p["status"], tolerance=0)
        )
    out.append(
        dict(label="mesh status", stated="FAIL", computed=d["status"], tolerance=0)
    )
    cs = d["check_summaries"]
    out.append(
        dict(
            label="mapping failed panels",
            stated="(2, 3)",
            computed=str(tuple(cs["mapping_jacobian"]["failed_panels"])),
            tolerance=0,
        )
    )
    out.append(
        dict(
            label="mapping not_evaluated",
            stated="(4,)",
            computed=str(tuple(cs["mapping_jacobian"]["not_evaluated_panels"])),
            tolerance=0,
        )
    )
    out.append(
        dict(
            label="planarity failed",
            stated="(4,)",
            computed=str(tuple(cs["planarity"]["failed_panels"])),
            tolerance=0,
        )
    )
    out.append(
        dict(
            label="edge ratio failed",
            stated="()",
            computed=str(tuple(cs["edge_ratio"]["failed_panels"])),
            tolerance=0,
        )
    )
    out.append(
        dict(
            label="angles failed",
            stated="(1, 2, 3)",
            computed=str(tuple(cs["corner_angles"]["failed_panels"])),
            tolerance=0,
        )
    )
    out.append(
        dict(
            label="warp plane dist",
            stated=0.4,
            computed=d["panels"][4]["max_plane_distance"],
            tolerance=0.05,
        )
    )
    out.append(
        dict(
            label="solver qual",
            stated="NOT_EVALUATED",
            computed=str(d.get("solver_qualification", {}).get("status")),
            tolerance=0,
        )
    )
    return out
