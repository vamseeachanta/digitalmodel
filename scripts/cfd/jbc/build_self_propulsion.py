"""Body-force self-propulsion case (Tokyo 2015 case 1.5a) from a towed JBC run.

    uv run --no-project --python 3.11 --no-sources --with 'wkhtmltopdf==0.2' --with-editable '.[test]' \
        python scripts/cfd/jbc/build_self_propulsion.py TOWED_CASE NEW_CASE STL_REPAIR_JSON

Propeller model: a uniform axial body force over an annulus from the hub
(0.18 R) to the tip, 0.1 D thick, centred on the published propeller position
(x/Lpp = 0.985714 from FP, 0.0404214 Lpp below the waterline), moved with the
hull attitude. The thrust is PRESCRIBED at the measured ship-point value,
T = KT rho n^2 D^4 (KT 0.217, n 7.8 rps), half of it on the half domain. No
torque and no swirl. This is the "given n" branch of the case 1.5a
instructions with the measured thrust standing in for a propeller model, so the
run returns the thrust deduction and the towing force R_T(SP) - T, not n, KT
or KQ.

The new case reuses the towed case's mesh and starts from its last solution.
"""
from __future__ import annotations

import json
import math
import re
import shutil
import sys
from pathlib import Path

import numpy as np

from digitalmodel.solvers.openfoam import jbc_reference as jr

THICKNESS_D = 0.1


def propeller_geometry(attitude: jr.Attitude) -> dict:
    lpp, d = jr.HULL["lpp_m"], jr.PROPELLER["diameter_m"]
    x_lpp = jr.PROPELLER["x_from_fp_lpp"]
    z_lpp = -jr.PROPELLER["z_below_wl_lpp"]
    half = THICKNESS_D * d / 2
    ends = jr.workshop_to_case([x_lpp - half / lpp, x_lpp + half / lpp], [0.0, 0.0], [z_lpp, z_lpp], attitude)
    centre = ends.mean(0)
    return {"p1": ends[0].tolist(), "p2": ends[1].tolist(), "centre": centre.tolist(),
            "outer_radius": d / 2, "inner_radius": jr.PROPELLER["hub_ratio"] * d / 2,
            "thickness": 2 * half}


def thrust_full_n() -> float:
    return jr.CASE_1_5A["kt"] * jr.CONDITION["density_kg_m3"] * jr.CASE_1_5A["n_rps"] ** 2 \
        * jr.PROPELLER["diameter_m"] ** 4


def topo_set(g: dict) -> str:
    v = lambda p: f"({p[0]:.6f} {p[1]:.6f} {p[2]:.6f})"  # noqa: E731
    return f"""FoamFile {{ version 2.0; format ascii; class dictionary; object topoSetDict.propeller; }}
actions
(
    {{ name propellerCells; type cellSet; action new;
      source cylinderAnnulusToCell;
      p1 {v(g['p1'])}; p2 {v(g['p2'])};
      outerRadius {g['outer_radius']:.6f}; innerRadius {g['inner_radius']:.6f}; }}
    {{ name propeller; type cellZoneSet; action new; source setToCellZone; set propellerCells; }}
);
"""


def fv_options(force_half_n: float) -> str:
    # Flow is in -x; the propeller pushes water aft (-x) and the hull forward.
    return f"""FoamFile {{ version 2.0; format ascii; class dictionary; object fvOptions; }}
propeller
{{
    type            vectorSemiImplicitSource;
    active          yes;
    selectionMode   cellZone;
    cellZone        propeller;
    volumeMode      absolute;
    injectionRateSuSp
    {{
        U           (({-force_half_n:.8g} 0 0) 0);
    }}
}}
"""


INFLOW_FO = """
    propellerInflow
    {
        type            volFieldValue;
        libs            (fieldFunctionObjects);
        regionType      cellZone;
        name            propeller;
        operation       volAverage;
        fields          (U);
        writeFields     false;
        log             false;
        writeControl    timeStep;
        writeInterval   10;
    }
"""


def add_inflow_monitor(control_dict: Path) -> None:
    """Volume-averaged velocity over the propeller zone, for the wake estimate."""
    text = control_dict.read_text(encoding="utf-8")
    head, sep, tail = text.partition("functions\n{")
    if not sep:
        raise SystemExit(f"no functions block in {control_dict}")
    control_dict.write_text(head + sep + INFLOW_FO + tail, encoding="utf-8")


def main(towed: Path, new: Path, repair_json: Path) -> int:
    if new.exists():
        raise SystemExit(f"{new} exists; refusing to overwrite")
    att = jr.Attitude(**json.loads(repair_json.read_text(encoding="utf-8"))["attitude"])
    times = sorted((p for p in towed.iterdir() if p.is_dir() and p.name.replace(".", "").isdigit()
                    and p.name != "0"), key=lambda p: float(p.name))
    if not times:
        raise SystemExit(f"{towed} has no reconstructed solution time")
    new.mkdir(parents=True)
    for sub in ("constant", "system", "0.orig"):
        shutil.copytree(towed / sub, new / sub, symlinks=True)
    shutil.copytree(times[-1], new / "0", ignore=shutil.ignore_patterns("uniform"))
    for name in ("log.checkMesh", "CHECKMESH_VERDICT"):   # same mesh as the towed case
        if (towed / name).is_file():
            shutil.copy2(towed / name, new / name)
    g = propeller_geometry(att)
    t_full = thrust_full_n()
    (new / "system" / "topoSetDict.propeller").write_text(topo_set(g))
    (new / "system" / "fvOptions").write_text(fv_options(t_full / 2))
    add_inflow_monitor(new / "system" / "controlDict")
    # The towed case may have been stopped by settle_watch (stopAt writeNow).
    cd = new / "system" / "controlDict"
    cd.write_text(re.sub(r"^stopAt\s+\w+;", "stopAt          endTime;", cd.read_text(), flags=re.M))
    for f in ("RUN_DONE", "RUN_FAILED"):
        (new / f).unlink(missing_ok=True)
    record = {"towed_case": str(towed), "start_from_time": times[-1].name, "propeller": g,
              "thrust_full_n": t_full, "thrust_half_domain_n": t_full / 2,
              "model": "prescribed uniform axial body force, no torque or swirl",
              "attitude": "case 1.1a towed attitude (case 1.5a attitude not published in the workbook)"}
    (new / "self_propulsion.json").write_text(json.dumps(record, indent=1) + "\n")
    print(json.dumps(record, indent=1))
    return 0


if __name__ == "__main__":
    raise SystemExit(main(Path(sys.argv[1]).resolve(), Path(sys.argv[2]).resolve(), Path(sys.argv[3])))
