"""Return levels of significant wave height from a public NDBC buoy record.

Screening only. The method, data and limits are in README.md beside this file.
"""
from __future__ import annotations

import argparse
import json
from pathlib import Path

import matplotlib
import numpy as np

from digitalmodel.hydrodynamics.extreme_value import fit_gev, gev_return_level
from digitalmodel.marine_ops.jackup_inputs import (
    frozen_annual_maxima,
    gumbel_return_levels,
)
from digitalmodel.orcaflex.postprocessor import encounter_probability

matplotlib.use("Agg")

HERE = Path(__file__).resolve().parent
DATA = HERE.parents[1] / "data/jackup_screening"
TAIL_STATEMENT = (
    "Tail shape not established: {n} annual maxima, below the 15 under which "
    "maximum-likelihood GEV fits can be unstable."
)


def summarise(design_life: float = 25, return_periods=(10, 50, 100)) -> dict:
    """Fit both models to the selected annual maxima and tabulate each period."""
    record = frozen_annual_maxima(DATA)
    maxima = record["wave_height"]
    gumbel = gumbel_return_levels(maxima, return_periods)
    gev = fit_gev(maxima)
    return {
        "qualification": record["qualification"],
        "station": record["station"],
        "fit_years": record["fit_years"],
        "selection_basis": record["selection_basis"],
        "annual_maxima_m": maxima,
        "n": gev.n,
        "gumbel": {"loc_m": gumbel["location"], "scale_m": gumbel["scale"],
                   "method": gumbel["method"], "source": gumbel["source"]},
        "gev": {"loc_m": gev.loc, "scale_m": gev.scale, "xi": gev.xi,
                "ks_statistic": gev.ks_statistic, "method": "maximum likelihood"},
        "design_life_years": design_life,
        "return_levels": [
            {"return_period_years": period,
             "gumbel_m": gumbel["return_levels"][str(period)],
             "gev_m": gev_return_level(gev, period),
             "encounter_probability": encounter_probability(period, design_life)}
            for period in return_periods
        ],
        "tail_statement": TAIL_STATEMENT.format(n=gev.n),
    }


def plot_return_levels(summary: dict, path: Path) -> None:
    """Draw both fitted curves; observed maxima are left out (see README.md)."""
    from matplotlib import pyplot as plt

    periods = np.geomspace(1.5, 100.0, 100).tolist()
    gumbel = gumbel_return_levels(summary["annual_maxima_m"], periods)["return_levels"]
    gev = fit_gev(summary["annual_maxima_m"])
    figure, axis = plt.subplots(figsize=(8, 5))
    try:
        axis.semilogx(periods, [gumbel[str(p)] for p in periods],
                      label="Gumbel, method of moments")
        axis.semilogx(periods, [gev_return_level(gev, p) for p in periods],
                      "--", label=f"GEV, maximum likelihood (shape {gev.xi:.2f})")
        axis.set(xlabel="Return period [years]", ylabel="Significant wave height [m]",
                 title=f"NDBC {summary['station']}: fits to {summary['n']} annual maxima")
        axis.grid(True, which="both", alpha=0.4)
        axis.legend()
        figure.subplots_adjust(bottom=0.2)
        figure.text(0.5, 0.03, "Screening only. " + summary["tail_statement"],
                    ha="center", fontsize=8)
        figure.savefig(path, dpi=150)
    finally:
        plt.close(figure)


def run(output_dir: Path, design_life: float = 25, return_periods=(10, 50, 100)) -> dict:
    """Write the JSON summary and the plot to ``output_dir``; return the summary."""
    summary = summarise(design_life, return_periods)
    output_dir = Path(output_dir)
    output_dir.mkdir(parents=True, exist_ok=True)
    (output_dir / "ndbc_extreme_value_summary.json").write_text(
        json.dumps(summary, indent=2) + "\n", encoding="utf-8", newline="\n")
    plot_return_levels(summary, output_dir / "return_levels.png")
    return summary


def main(argv=None) -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--output-dir", type=Path, default=HERE / "results")
    summary = run(parser.parse_args(argv).output_dir)
    print(f"NDBC {summary['station']}, n = {summary['n']}, "
          f"GEV KS statistic {summary['gev']['ks_statistic']:.3f}, "
          f"{summary['qualification']}")
    for row in summary["return_levels"]:
        print(f"{row['return_period_years']} years: Gumbel {row['gumbel_m']:.1f} m, "
              f"GEV {row['gev_m']:.1f} m, encounter probability "
              f"{100 * row['encounter_probability']:.1f} % in "
              f"{summary['design_life_years']} years")
    print(summary["tail_statement"])
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
