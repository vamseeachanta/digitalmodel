"""Record the OC4 natural periods from RAFT against the OpenFAST decays (#5780).

    python scripts/fowt/run_oc4_raft_periods.py --design <OC4semi-WAMIT_Coefs.yaml>

``--design`` is ``tests/test_data/OC4semi-WAMIT_Coefs.yaml`` from WISDEM/RAFT
at the v2.0.4 tag (commit a1e6a0a95326edaca713e031d9d06a5fd057d8fa), with its
``OC4semi-WAMIT_Coefs/marin_semi.*`` WAMIT files beside it. RAFT runs from the
design's folder, so its relative ``hydroPath`` resolves. RAFT
(``openraft==2.0.4``) is not a dependency; install it in your own environment.

Writes ``docs/domains/orcaflex/examples/fowt/oc4-deepcwind/raft_periods.json``:
the undamped RAFT period of each motion against the damped OpenFAST decay
periods in ``openfast_decay.json`` and the OpenFAST linearisation periods in
``basis.yml``.
"""
from __future__ import annotations

import argparse
import json
import os
from collections.abc import Mapping
from pathlib import Path

import yaml

from digitalmodel.floating_wind.openfast_decay import compare_periods
from digitalmodel.marine_ops.fowt_raft.adapter import RAFT_REQUIREMENT, run_raft

ROOT = Path(__file__).resolve().parents[2]
BASIS = ROOT / "docs" / "domains" / "orcaflex" / "wind" / "fowt-oc4" / "basis.yml"
FOLDER = ROOT / "docs" / "domains" / "orcaflex" / "examples" / "fowt" / "oc4-deepcwind"
DECAY = FOLDER / "openfast_decay.json"
OUT = FOLDER / "raft_periods.json"
DOFS = ("surge", "heave", "pitch", "yaw")
RAFT_DESIGN = ("WISDEM/RAFT v2.0.4, commit a1e6a0a95326edaca713e031d9d06a5fd057d8fa, "
               "tests/test_data/OC4semi-WAMIT_Coefs.yaml with the marin_semi WAMIT files")

__all__ = ["RAFT_REQUIREMENT", "compare", "linearisation_periods", "main"]


def linearisation_periods() -> dict[str, float]:
    """Return the OpenFAST linearisation periods recorded in ``basis.yml`` (s)."""
    basis = yaml.safe_load(BASIS.read_text(encoding="utf-8"))
    return dict(basis["comparators"]["openfast_linearisation_periods"]["value"])


def compare(raft_periods: Mapping[str, object] | None, decay_record: Mapping,
            lin_periods: Mapping[str, object]) -> list[dict]:
    """Compare RAFT periods with the OpenFAST decay and linearisation periods.

    Domain: every period is finite and positive in seconds (booleans, None,
    NaN, complex, masked, dates and text are refused by ``compare_periods``).
    ``raft_periods`` holds surge, heave, pitch and yaw; None (modes not
    matched) is refused. A motion with no decay gives None, not established.
    Differences are 100 (RAFT - comparator) / comparator, in the order surge,
    heave, pitch, yaw.
    """
    if not isinstance(raft_periods, Mapping) or any(d not in raft_periods for d in DOFS):
        raise ValueError(f"RAFT periods must give {', '.join(DOFS)}")
    raft = {dof: raft_periods[dof] for dof in DOFS}
    decay = {row["dof"]: row["period_s"] for row in decay_record["decays"] if row["dof"] in DOFS}
    to_decay = compare_periods(raft, decay) if decay else []
    to_lin = compare_periods(raft, {dof: lin_periods[dof] for dof in DOFS})
    by_decay = {row.dof: row for row in to_decay}
    return [{
        "dof": row.dof,
        "raft_period_s": row.measured_s,
        "decay_period_s": by_decay[row.dof].reference_s if row.dof in by_decay else None,
        "difference_from_decay_pct":
            by_decay[row.dof].difference_pct if row.dof in by_decay else None,
        "linearisation_period_s": row.reference_s,
        "difference_from_linearisation_pct": row.difference_pct,
    } for row in to_lin]


def main(argv=None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--design", required=True, type=Path)
    parser.add_argument("--out", default=OUT, type=Path)
    args = parser.parse_args(argv)
    design_path = args.design.resolve()
    out = args.out.resolve()
    design = yaml.safe_load(design_path.read_text(encoding="utf-8"))
    here = Path.cwd()
    os.chdir(design_path.parent)  # RAFT reads hydroPath relative to the working folder
    try:
        summary = run_raft(design)
    finally:
        os.chdir(here)
    decay = json.loads(DECAY.read_text(encoding="utf-8"))
    rows = compare(summary.periods_s, decay, linearisation_periods())
    result = {
        "description": "OC4-DeepCwind natural periods from RAFT (undamped eigen-analysis, "
                       "WAMIT added mass and damping) against the damped OpenFAST free-decay "
                       "periods and the OpenFAST linearisation periods. SI units.",
        "raft_version": summary.raft_version,
        "raft_design": RAFT_DESIGN,
        "decay_source": "openfast_decay.json",
        "linearisation_source": "basis.yml comparators.openfast_linearisation_periods",
        "periods": rows,
    }
    out.write_text(json.dumps(result, indent=1) + "\n", encoding="utf-8", newline="\n")
    for row in rows:
        to_decay = row["difference_from_decay_pct"]
        print(f"{row['dof']:6s} RAFT {row['raft_period_s']:9.3f} s  decay "
              f"{'n/a' if to_decay is None else f'{to_decay:+.2f} %'}  "
              f"lin {row['difference_from_linearisation_pct']:+.2f} %")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
