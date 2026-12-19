"""VIV worked example (issue 204): F105 free-span response and fatigue versus current.

Run:  python examples/viv/viv_worked_example.py [output_dir]
Writes viv_response_fatigue.png and viv_worked_example.csv.
"""

from __future__ import annotations

import csv
import sys
from pathlib import Path

from digitalmodel.subsea.pipeline.free_span import FreespanVIVFatigue
from digitalmodel.subsea.pipeline.free_span.models import PipeSpanInput

BASE = dict(od_m=0.2731, wt_m=0.0127, span_length_m=45.0, seabed_gap_m=0.3)
SUBMERGED_WEIGHT_N_M = 850.0


def sweep(currents):
    rows = []
    for u in currents:
        inp = PipeSpanInput(current_velocity_ms=u, **BASE)
        r = FreespanVIVFatigue(inp, submerged_weight_N_m=SUBMERGED_WEIGHT_N_M).assess()
        rows.append((u, r.Ur_CF, r.cf_A_over_D, r.il_A_over_D, r.cf_stress_mpa, r.damage_per_year))
    return rows


def main(out_dir: str = ".") -> None:
    import matplotlib

    matplotlib.use("Agg")
    import matplotlib.pyplot as plt

    out = Path(out_dir)
    out.mkdir(parents=True, exist_ok=True)
    rows = sweep([0.05 * k for k in range(1, 31)])
    with open(out / "viv_worked_example.csv", "w", newline="", encoding="utf-8") as fh:
        w = csv.writer(fh)
        w.writerow(["U_m_s", "Vr_CF", "A_CF_over_D", "A_IL_over_D", "CF_stress_MPa", "damage_per_year"])
        w.writerows(rows)
    u = [r[0] for r in rows]
    fig, (a1, a2) = plt.subplots(1, 2, figsize=(10, 4))
    a1.plot(u, [r[2] for r in rows], label="cross-flow A/D")
    a1.plot(u, [r[3] for r in rows], label="in-line A/D")
    a1.set_xlabel("Current speed (m/s)")
    a1.set_ylabel("A/D")
    a1.legend()
    a1.grid(True)
    a2.semilogy(u, [max(r[5], 1e-12) for r in rows])
    a2.set_xlabel("Current speed (m/s)")
    a2.set_ylabel("Fatigue damage per year of constant current")
    a2.grid(True)
    fig.suptitle("DNV-RP-F105 screening, 273.1 mm x 12.7 mm span, L = 45 m")
    fig.tight_layout()
    fig.savefig(out / "viv_response_fatigue.png", dpi=120)


if __name__ == "__main__":
    main(*sys.argv[1:2])
