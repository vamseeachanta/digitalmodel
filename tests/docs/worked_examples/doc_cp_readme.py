"""Worked examples of src/digitalmodel/cathodic_protection/README.md, run on the current code (#5416)."""

import sys
import re
import io
import runpy
import contextlib
from digitalmodel.cathodic_protection.design_spec import design_from_yaml
from digitalmodel.cathodic_protection.multi_zone_design_spec import (
    design_zones_from_yaml,
)
from digitalmodel.cathodic_protection.sensitivity import run_sweep

DOCUMENT = "src/digitalmodel/cathodic_protection/README.md"


EX = "examples/cathodic_protection/"


def _run(script):
    buf = io.StringIO()
    old = sys.argv
    sys.argv = [script]
    try:
        with contextlib.redirect_stdout(buf):
            try:
                runpy.run_path(EX + script, run_name="__main__")
            except SystemExit:
                pass
    finally:
        sys.argv = old
    return buf.getvalue()


def cases():
    out = []
    r = design_from_yaml(EX + "synthetic_design.yml")
    out += [
        dict(
            label="yaml mean A",
            stated=1.2,
            computed=r["current_demand_A"],
            tolerance=0.05,
        ),
        dict(
            label="yaml charge Ah",
            stated=105120.0,
            computed=r["required_charge_Ah"],
            tolerance=0.05,
        ),
        dict(
            label="yaml mass kg",
            stated=87.6,
            computed=r["required_anode_mass_kg"],
            tolerance=0.05,
        ),
    ]
    m = design_zones_from_yaml(EX + "synthetic_multi_zone.yml")
    z = m["zones"]
    out += [
        dict(
            label="mz zone1 A",
            stated=1.2,
            computed=z[0]["current_demand_A"],
            tolerance=0.05,
        ),
        dict(
            label="mz zone2 A",
            stated=2.4,
            computed=z[1]["current_demand_A"],
            tolerance=0.05,
        ),
        dict(
            label="mz total A",
            stated=3.6,
            computed=m["totals"]["current_demand_A"],
            tolerance=0.05,
        ),
        dict(
            label="mz zone1 kg",
            stated=87.6,
            computed=z[0]["required_anode_mass_kg"],
            tolerance=0.05,
        ),
        dict(
            label="mz zone2 kg",
            stated=175.2,
            computed=z[1]["required_anode_mass_kg"],
            tolerance=0.05,
        ),
        dict(
            label="mz total kg",
            stated=262.8,
            computed=m["totals"]["required_anode_mass_kg"],
            tolerance=0.05,
        ),
    ]
    t = _run("example_offshore_jacket.py")
    n = re.search(r"Anodes required: (\d+) \((\w+) governs\)", t)
    out += [
        dict(label="jacket anodes", stated=195, computed=int(n.group(1)), tolerance=0),
        dict(label="jacket governs", stated="mass", computed=n.group(2), tolerance=0),
    ]
    t = _run("example_pipeline_cp.py")
    for soil, v in ((10, 25.9), (50, 16.0), (200, 10.5)):
        mm = re.search(rf"^\s*{soil}\s+[\d.]+\s+([\d.]+)", t, re.M)
        out.append(
            dict(
                label=f"pipeline {soil} ohm-m A",
                stated=v,
                computed=float(mm.group(1)),
                tolerance=0.05 + 0.005,
            )
        )
    t = _run("example_ship_hull.py")
    st = re.search(r"stated: (\d+) anodes of [\d.]+ kg, (\w+)", t)
    rv = re.search(r"revised: (\d+) anodes of [\d.]+ kg, (\w+)", t)
    gov = re.search(r"required count \d+ \((\w+) governs\)", t)
    out += [
        dict(
            label="hull stated count", stated=48, computed=int(st.group(1)), tolerance=0
        ),
        dict(
            label="hull stated status", stated="FAIL", computed=st.group(2), tolerance=0
        ),
        dict(
            label="hull fail on final output",
            stated="final_current_output",
            computed=gov.group(1),
            tolerance=0,
        ),
        dict(
            label="hull revised count",
            stated=50,
            computed=int(rv.group(1)),
            tolerance=0,
        ),
        dict(
            label="hull revised status",
            stated="PASS",
            computed=rv.group(2),
            tolerance=0,
        ),
    ]
    t = _run("run_edition_study.py")
    for ed, (a, kg, n) in {
        "2010": (1.3279, 218.111, 9),
        "2019": (5.1514, 846.119, 34),
    }.items():
        mm = re.search(rf"^{ed}\s+([\d.]+)\s+([\d.]+)\s+(\d+)", t, re.M)
        out += [
            dict(
                label=f"F103 {ed} mean A",
                stated=a,
                computed=float(mm.group(1)),
                tolerance=0.00005,
            ),
            dict(
                label=f"F103 {ed} mass kg",
                stated=kg,
                computed=float(mm.group(2)),
                tolerance=0.0005,
            ),
            dict(
                label=f"F103 {ed} anodes",
                stated=n,
                computed=int(mm.group(3)),
                tolerance=0,
            ),
        ]
    cfg = (
        "tests/fixtures/cathodic_protection/workflow_inputs/published_jacket_sweep.yml"
    )
    for mode in ("published", "standard_tables"):
        out.append(
            dict(
                label=f"sweep rows {mode}",
                stated=12,
                computed=len(run_sweep(cfg, mode=mode)),
                tolerance=0,
            )
        )
    return out
