"""Sample the CFD velocity at the SPIV points of plane S4 (case 1.3a).

    uv run --no-project --python 3.11 --no-sources --with 'wkhtmltopdf==0.2' --with-editable '.[test]' \
        python scripts/cfd/jbc/sample_wake.py CASE_DIR SPIV_DAT STL_REPAIR_JSON

The SPIV grid (y/Lpp, z/Lpp from the waterline, hull-fixed) at x/Lpp = 0.9843
is moved into the case frame with the hull's attitude, mirrored onto the
solved half (y <= 0), and written as a ``points`` set. ``postProcess`` samples
U at the latest time (reconstructed first when the case ran in parallel).
``--static`` places the plane on the even-keel hull (double-body case).
The result, back in the workshop frame as u/U, goes to ``CASE/wake_s4.npz``.
"""
from __future__ import annotations

import json
import subprocess
import sys
from pathlib import Path

import numpy as np

from digitalmodel.solvers.openfoam import jbc_reference as jr

X_S4_LPP = 0.9843


def sample_dict(points: np.ndarray) -> str:
    rows = "\n".join(f"            ({p[0]:.6f} {p[1]:.6f} {p[2]:.6f})" for p in points)
    return f"""FoamFile {{ version 2.0; format ascii; class dictionary; object sampleWake; }}
functions
{{
sampleWake
{{
type            sets;
libs            (sampling);
interpolationScheme cellPoint;
setFormat       raw;
fields          (U);
sets
{{
    s4
    {{
        type    cloud;
        axis    xyz;
        points
        (
{rows}
        );
    }}
}}
}}
}}
"""


def main(case: Path, spiv: Path, repair_json: Path, static: bool = False) -> int:
    d = np.loadtxt(spiv, skiprows=3)
    valid = (d[:, 2] != 0) | (d[:, 3] != 0) | (d[:, 4] != 0)
    y_ws, z_ws = np.abs(d[valid, 0]), d[valid, 1]
    y_ws, idx = np.unique(np.column_stack([y_ws, z_ws]), axis=0, return_index=True)
    y_ws, z_ws = y_ws[:, 0], y_ws[:, 1]
    if static:   # double body: even keel at the design draft, no lift
        att = jr.Attitude(0.0, 0.0, 0.0, jr.HULL["draft_m"])
    else:
        att = jr.Attitude(**json.loads(repair_json.read_text(encoding="utf-8"))["attitude"])
    pts = jr.workshop_to_case(np.full_like(y_ws, X_S4_LPP), -y_ws, z_ws, att)
    (case / "system" / "sampleWake").write_text(sample_dict(pts))
    foam = "source $(ls -d /usr/lib/openfoam/openfoam*/etc/bashrc | sort -V | tail -1)"
    cmds = f"{foam}; cd {case}; "
    if list(case.glob("processor0")):
        cmds += "reconstructPar -latestTime > log.reconstructPar 2>&1; "
    cmds += "postProcess -latestTime -dict system/sampleWake -fields '(U)' > log.sampleWake 2>&1"
    subprocess.run(["bash", "-lc", cmds], check=True)
    files = sorted(case.glob("postProcessing/sampleWake/*/s4_U.xy"), key=lambda p: float(p.parent.name))
    if not files:
        raise SystemExit(f"no sample output under {case}/postProcessing/sampleWake")
    s = np.loadtxt(files[-1])
    # match rows back to the requested points (sampling may drop points outside the mesh)
    tree_pts = pts[:, :3]
    from scipy.spatial import cKDTree
    dist, j = cKDTree(tree_pts).query(s[:, :3])
    ok = dist < 1e-5
    u = -s[ok, 3] / jr.CONDITION["velocity_m_s"]
    np.savez_compressed(case / "wake_s4.npz", y=y_ws[j[ok]], z=z_ws[j[ok]], u=u,
                        requested=len(pts), returned=int(ok.sum()))
    print(f"{case.name}: sampled {ok.sum()} of {len(pts)} points, mean u/U {u.mean():.3f}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main(Path(sys.argv[1]).resolve(), Path(sys.argv[2]), Path(sys.argv[3]),
                          static="--static" in sys.argv[4:]))
