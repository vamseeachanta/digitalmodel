"""Worked examples of docs/registry/implementation-map-families.md, run on the current code (#5416)."""

from pathlib import Path
import yaml

DOCUMENT = "docs/registry/implementation-map-families.md"


def cases():
    doc = yaml.safe_load(Path("docs/registry/implementation-map.yaml").read_text(encoding="utf-8"))
    fam = {f["id"]: f for f in doc["families"]}
    sc = fam["scour"]
    calc = sorted(
        e["symbol"] for e in sc["implementations"] if e["relation"] == "independent"
    )
    dele = sorted(
        e["symbol"] for e in sc["implementations"] if e["relation"] == "delegate"
    )
    out = [
        {
            "label": "scour calculations",
            "stated": [
                "critical_sediment_motion",
                "monopile_scour_depth",
                "monopile_scour_depth_hec18",
                "pipeline_scour_depth",
                "post_scour_vertical_stress_kpa",
                "rock_armour_thickness",
            ],
            "computed": calc,
            "tolerance": 0,
        },
        {
            "label": "scour delegates",
            "stated": ["ScourWorkflow.router"],
            "computed": dele,
            "tolerance": 0,
        },
    ]
    # Scour 7 and total 70 since 304a2992b (#5839) added post_scour_vertical_stress_kpa.
    stated = {
        "second-order-slow-drift-response": 5,
        "extreme-statistics": 14,
        "design-waves": 5,
        "sloshing": 8,
        "geotechnics": 22,
        "scour": 7,
        "pipelay-screening": 9,
    }
    for k, n in stated.items():
        out.append(
            {
                "label": f"members {k}",
                "stated": n,
                "computed": len(fam[k]["implementations"]) if k in fam else None,
                "tolerance": 0,
            }
        )
    out.append(
        {
            "label": "total members seven families",
            "stated": 70,
            "computed": sum(len(fam[k]["implementations"]) for k in stated if k in fam),
            "tolerance": 0,
        }
    )
    # 31 since #8553 added LayerFriction, read and rejected as a result record (#8584).
    # The document counts the names that were read; a name found later by a regeneration
    # starts as ``disposition: needs_review`` and is stated on its own (#8510).
    rows = [
        (r, f)
        for r in doc["rejected_candidates"]
        for f in (r.get("families") or [])
        if f in stated
    ]
    out.append(
        {
            "label": "rejected candidates (other matching names)",
            "stated": 31,
            "computed": sum(1 for r, _ in rows if r.get("disposition") != "needs_review"),
            "tolerance": 0,
        }
    )
    out.append(
        {
            "label": "names awaiting review",
            "stated": ["extreme-statistics: gumbel_mpm"],
            "computed": sorted(
                f"{f}: {r['symbol']}" for r, f in rows if r.get("disposition") == "needs_review"
            ),
            "tolerance": 0,
        }
    )
    return out
