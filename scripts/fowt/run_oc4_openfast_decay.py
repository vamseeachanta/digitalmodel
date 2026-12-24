"""Run the OC4 free decays with OpenFAST and record their periods (#5780).

    python scripts/fowt/run_oc4_openfast_decay.py --fst <r-test case .fst> [--openfast <exe>]

``--fst`` is ``glue-codes/openfast/5MW_OC4Semi_WSt_WavesWN/5MW_OC4Semi_WSt_WavesWN.fst``
from OpenFAST/r-test at the ``reference_commit`` of
``docs/domains/orcaflex/wind/fowt-oc4/basis.yml`` (the v5.0.0 tag). That case
uses MoorDyn. The decay cases are written beside it. Each DOF runs as its own
OpenFAST process, all at once. OpenFAST is not a dependency; runs belong in
nightly jobs, not the PR gate.

Writes ``docs/domains/orcaflex/examples/fowt/oc4-deepcwind/openfast_decay.json``:
the period of each decay against the OpenFAST linearisation periods in
``basis.yml`` (``comparators.openfast_linearisation_periods``).
"""
from __future__ import annotations

import argparse
import json
import re
import subprocess
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path

import yaml

from digitalmodel.floating_wind.openfast_decay import compare_periods, run_decay
from digitalmodel.floating_wind.openfast_runner import find_openfast

ROOT = Path(__file__).resolve().parents[2]
BASIS = ROOT / "docs" / "domains" / "orcaflex" / "wind" / "fowt-oc4" / "basis.yml"
OUT = ROOT / "docs" / "domains" / "orcaflex" / "examples" / "fowt" / "oc4-deepcwind" / "openfast_decay.json"
# Initial offset per DOF: m for surge and heave, deg for pitch and yaw.
OFFSETS = {"surge": 5.0, "heave": 2.0, "pitch": 2.0, "yaw": 5.0}
TMAX_S = 600.0


def main(argv=None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--fst", required=True, type=Path)
    parser.add_argument("--openfast", default=None)
    parser.add_argument("--out", default=OUT, type=Path)
    args = parser.parse_args(argv)
    exe = find_openfast(args.openfast)
    if exe is None:
        parser.error("OpenFAST not found: pass --openfast, set OPENFAST_EXE or put openfast on PATH")
    banner = subprocess.run([str(exe), "-v"], capture_output=True, text=True, check=False).stdout
    version = re.search(r"OpenFAST-v\S+", banner)
    basis = yaml.safe_load(BASIS.read_text(encoding="utf-8"))
    lin = basis["comparators"]["openfast_linearisation_periods"]

    with ThreadPoolExecutor(max_workers=len(OFFSETS)) as pool:
        futures = {dof: pool.submit(run_decay, args.fst, dof, offset, tmax_s=TMAX_S,
                                    executable=exe, timeout_s=4 * 3600)
                   for dof, offset in OFFSETS.items()}
        decays = {dof: future.result() for dof, future in futures.items()}
    rows = compare_periods({d: p.period_s for d, p in decays.items()},
                           {d: lin["value"][d] for d in OFFSETS})
    result = {
        "description": "OpenFAST free-decay periods of the OC4-DeepCwind semi (r-test "
                       "5MW_OC4Semi_WSt_WavesWN: still water, no wind, rotor parked). Mean "
                       "zero-up-crossing period about the record mean; damped periods. SI units.",
        "openfast_version": version.group(0) if version else None,
        "r_test_commit": basis["reference_commit"],
        "r_test_case": args.fst.name,
        "tmax_s": TMAX_S,
        "comparator_source": lin["source"],
        "decays": [{"dof": row.dof, "initial_offset": OFFSETS[row.dof],
                    "period_s": row.measured_s, "n_cycles": decays[row.dof].n_cycles,
                    "cycle_periods_s": list(decays[row.dof].cycle_periods_s),
                    "linearisation_period_s": row.reference_s,
                    "difference_pct": row.difference_pct} for row in rows],
    }
    args.out.write_text(json.dumps(result, indent=1) + "\n", encoding="utf-8", newline="\n")
    for row in rows:
        print(f"{row.dof:6s} {row.measured_s:9.3f} s  lin {row.reference_s:9.3f} s  "
              f"{row.difference_pct:+.2f} %")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
