"""Worked example (#3829): governing heading at CoG vs stern, and a seed-selection error table.

SYNTHETIC data only: the RAO set describes no real vessel. Run:
    python examples/pipelay/pipelay_point_motion_example.py
"""
import numpy as np

from digitalmodel.benchmarks.metrics import compute_time_domain_stats
from digitalmodel.benchmarks.seed_selection import linear_seed_signals, select_seeds
from digitalmodel.marine_ops.installation.crane_tip_motion import _jonswap_spectrum, crane_tip_raos
from digitalmodel.marine_ops.installation.models import CraneTipConfig
from digitalmodel.pipelay.vessel_motion import (
    governing_heading_summary,
    lay_point_motion_check,
    synthetic_vessel,
)

HS_M, TP_S = 2.0, 9.0
STERN = CraneTipConfig(-70.0, 0.0, 10.0)


def main():
    vessel = synthetic_vessel()
    check = lay_point_motion_check(vessel, STERN, hs_m=HS_M, tp_s=TP_S, point_name="stern_roller")
    print(governing_heading_summary(check))

    # Irregular case: stern heave at the governing heading, ten 3-hour seeds.
    # The 0.01 rad/s RAO grid repeats every 628 s, so seed maxima fall below the
    # 3-hour Rayleigh MPM; the table shows the seed-selection error, not that MPM.
    j = list(vessel.rao_headings).index(
        check["locations"]["stern_roller"]["governing"]["heave_m"]["heading_deg"])
    omega = vessel.rao_frequencies
    rao = crane_tip_raos(vessel, STERN)["heave"]["amplitude"][:, j]
    s_resp = rao**2 * _jonswap_spectrum(omega, HS_M, 2 * np.pi / TP_S, 3.3)
    signals = linear_seed_signals(omega, s_resp, seeds=range(1, 11), duration_s=10800.0, dt_s=0.5)
    stats = [compute_time_domain_stats(sig, seed) for seed, sig in signals.items()]
    sel = select_seeds({s.seed: s.maximum for s in stats}, stats_list=stats, model_name="synthetic stern heave")
    print()
    print(sel.table(unit="m"))


if __name__ == "__main__":
    main()
