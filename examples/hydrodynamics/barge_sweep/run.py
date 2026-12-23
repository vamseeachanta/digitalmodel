# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Run the #5908 barge sweep: L = 40-70 m, weight, GM, roll RAO peak and wall time.

    python examples/hydrodynamics/barge_sweep/run.py --scratch <dir> --output <dir> [--no-rao]
"""

import argparse
import json
import platform
import os
from pathlib import Path

from digitalmodel.hydrodynamics.hull_library import barge_structure as bs
from digitalmodel.hydrodynamics.hull_library import barge_sweep as sw

HERE = Path(__file__).resolve().parent
LENGTHS = [40.0, 45.0, 50.0, 55.0, 60.0, 65.0, 70.0]
BEAM, DEPTH, DRAFT = 15.0, 3.5, 2.5  # stated sweep basis (assumed hull, not a client vessel)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--scratch", type=Path, required=True)
    parser.add_argument("--output", type=Path, required=True)
    parser.add_argument("--no-rao", action="store_true")
    args = parser.parse_args()
    args.output.mkdir(parents=True, exist_ok=True)
    refs = json.loads((HERE / "weight_references.json").read_text())
    checks, summary = sw.weight_check(refs["references"])
    hydro = [sw.hydrostatic_check(bs.BargeInput(L, BEAM, DEPTH, DRAFT)) for L in LENGTHS]
    hydro_rows, worst = [r for r, _ in hydro], max(w for _, w in hydro)
    if worst > 1e-9:
        raise SystemExit(f"Mesh hydrostatics differ from closed form by {worst:.2e}")
    rows = sw.run_sweep(LENGTHS, BEAM, DEPTH, DRAFT, args.scratch, rao=not args.no_rao)
    sw.write_csv(rows, args.output / "sweep.csv")
    example = bs.estimate(bs.BargeInput(LENGTHS[0], BEAM, DEPTH, DRAFT)).to_dict()
    first, last = rows[0], rows[-1]
    answer = (f"Lightship steel rises from {first['lightship_t']:.0f} t at {first['length_m']:.0f} m to "
              f"{last['lightship_t']:.0f} t at {last['length_m']:.0f} m (B {BEAM:g} m, D {DEPTH:g} m, "
              f"T {DRAFT:g} m); GM at the stated loading is {min(r['gm_m'] for r in rows):.2f}-"
              f"{max(r['gm_m'] for r in rows):.2f} m. The rule-minimum estimate is below all four public "
              f"lightship weights (published/estimate {summary['min_ratio']}-{summary['max_ratio']}).")
    meta = {"answer": answer,
            "sweep_note": ("Loading: draft T with deck cargo making up the displacement, cargo centroid 2.0 m "
                           "above deck (stated). Roll RAO is beam seas, potential flow only (no viscous roll "
                           "damping), so the peak is bounded by the 0.05 rad/s grid and overstates the "
                           "physical response. Times are on " + platform.machine() + f" with {os.cpu_count()} "
                           "cores; rao_s is the Capytaine solve, wall_s the whole variant.")}
    sw.write_html(rows, checks, summary, hydro_rows, example, args.output / "sweep.html", meta)
    results = {"answer": answer, "rule": bs.RULE, "assumptions": bs.ASSUMPTIONS, "sweep": rows,
               "weight_check": checks, "weight_check_summary": summary, "hydrostatic_check": hydro_rows,
               "example_estimate": example}
    (args.output / "results.json").write_text(json.dumps(results, indent=2, sort_keys=True) + "\n")
    print(answer)


if __name__ == "__main__":
    main()
