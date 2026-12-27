# ABOUTME: Benchmark of the BS 7910 crack growth laws and the multiaxial criteria
# ABOUTME: against FATLAS crack-growth and welded multiaxial tests (#4922).
"""Benchmark crack growth and multiaxial methods against FATLAS (#4922).

Same source pin, cache and licence rule as :mod:`.fatlas_benchmark`: raw rows are
never committed, only group statistics in ``docs/benchmarks/fatlas/``.

Crack growth. FATLAS holds no crack growth tests on wrought or welded structural
steel: every steel row is additively manufactured (AM). The comparison therefore
shows how AM steels sit against the BS 7910 steel laws; it does not validate the
laws for rolled plate. Points are correlated within a test series, so each series
gives one value: its mean log10 ratio of measured to predicted growth rate.

Multiaxial. Welded steel specimens under normal stress and torsion. For each
specimen family the uniaxial tests give a mean S-N curve (m = 3) and the torsion
tests one with m = 5. Each combined test then gives a life factor
``N_test / N_predicted``: below 1 the criterion predicts too long a life. Nominal
stress ranges are used, so the criteria are compared on each family's own curve.
"""

from __future__ import annotations

import json
import math
from pathlib import Path
from typing import Final

import numpy as np
import pandas as pd

from .crack_growth import BS7910_LAWS, N_MM15_PER_MPA_SQRT_M
from .fatlas_benchmark import FATLAS_CITATION, FATLAS_COMMIT, _round, _runout_flags, fetch_table, fit_sn
from .multiaxial_fatigue import (
    StressState,
    findley_critical_plane,
    principal_stress_range,
    von_mises_equivalent,
)
from digitalmodel.common.inputs import require_inputs

DADN_SHA256: Final[str] = (
    "90f1324b5b60a6039a7641c2d811d8d7f06f901e0ee3ee493e939fd3cb9d2d83"
)
MX_SHA256: Final[str] = (
    "e778d7d0ade7110e3b4df68e6b89fbc521e7f1ff59faff156b988da0c9b4852e"
)

DATASETS: Final[dict[str, str]] = {
    "FatigueData-AM2022": "Zhang et al., Scientific Data 10, 249 (2023), "
    "doi:10.6084/m9.figshare.22337629; article CC BY 4.0",
    "HCY-multiaxial-welded": "H.C. Yildirim, welded multiaxial tests compiled "
    "from the literature in FATLAS; CC BY 4.0",
    "Winther2026": "Winther et al., Int J Fatigue 209 (2026) 109580, "
    "doi:10.1016/j.ijfatigue.2026.109580; CC BY 4.0",
}

# ── Crack growth ──────────────────────────────────────────────────────────
#: AM steel families. The first is the closest to structural steel.
STEEL_FAMILIES: Final[dict[str, tuple[str, ...]]] = {
    "low_alloy": ("ER70S-6 steel", "ER100S-1 steel", "high-strength low alloy steel"),
    "austenitic": ("304L", "316L"),
    "precipitation_hardening": ("15-5 PH", "17-4 PH"),
    "ultra_high_strength": (
        "18Ni300",
        "Maraging Steel 300",
        "AerMet100 steel",
        "300M steel",
    ),
}
#: (law, lowest R, R upper limit, environment)
GROWTH_CASES: Final[tuple[tuple[str, float, float, str], ...]] = (
    ("air_simplified_upper", 0.0, 0.5, "air"),
    ("air_two_stage_upper", 0.0, 0.5, "air"),
    ("air_two_stage_mean_high_r", 0.5, 1.0, "air"),
    ("air_simplified_upper", 0.0, 0.5, "seawater"),
)
#: Growth rates above this are outside the Paris regime (m/cycle).
DADN_MAX: Final[float] = 1e-6
MIN_SERIES: Final[int] = 3


def growth_group_result(
    table: pd.DataFrame, family: str, case: tuple[str, float, float, str]
) -> dict | None:
    """Measured over predicted growth rate of one steel family and law."""
    law_key, r_lo, r_hi, environment = case
    law = BS7910_LAWS[law_key]
    # All cases use the Paris stage above the air R < 0.5 transition.
    dk_min = (
        BS7910_LAWS["air_two_stage_upper"].transition_dk / N_MM15_PER_MPA_SQRT_M
    )
    rows = table[
        (table["dataset"] == "FatigueData-AM2022")
        & (table["material_class"] == "steel")
        & table["material"].isin(STEEL_FAMILIES[family])
        & (table["environment"] == environment)
        & (table["R"] >= r_lo)
        & (table["R"] < r_hi)
        & (table["dK_MPa_sqrtm"] >= dk_min)
        & (table["dadN_m_per_cycle"] > 0)
        & (table["dadN_m_per_cycle"] <= DADN_MAX)
    ]
    if rows["series_id"].nunique() < MIN_SERIES:
        return None
    ratio = np.log10(
        rows["dadN_m_per_cycle"].to_numpy()
        / law.rate(rows["dK_MPa_sqrtm"].to_numpy())
    )
    series = pd.Series(ratio).groupby(rows["series_id"].to_numpy()).mean()
    return {
        "key": f"{family}_{environment}_{law_key}",
        "family": family,
        "environment": environment,
        "law": law_key,
        "n_points": int(len(rows)),
        "n_series": int(len(series)),
        "n_sources": int(rows["source_id"].nunique()),
        "dk_min_MPa_sqrtm": _round(float(rows["dK_MPa_sqrtm"].min()), 2),
        "dk_max_MPa_sqrtm": _round(float(rows["dK_MPa_sqrtm"].max()), 2),
        "rate_ratio_median": _round(10.0 ** float(series.median()), 3),
        "rate_ratio_max_series": _round(10.0 ** float(series.max()), 3),
        "fraction_points_above_law": _round(float(np.mean(ratio > 0)), 3),
    }


# ── Multiaxial ────────────────────────────────────────────────────────────
MIN_REFERENCE: Final[int] = 5
MIN_TORSION: Final[int] = 4
#: Findley constant of the library default.
K_FINDLEY: Final[float] = 0.3


def equivalent_ranges(d_sigma: float, d_tau: float) -> dict[str, float]:
    """Equivalent stress range of each library criterion (MPa)."""
    require_inputs(d_sigma=(d_sigma, 'nonnegative'), d_tau=(d_tau, 'nonnegative'))  # #5364
    state = StressState(sigma_x=d_sigma, tau_xy=d_tau)
    return {
        "von_mises": von_mises_equivalent(state).equivalent_stress_range,
        "principal": principal_stress_range(state).equivalent_stress_range,
        "findley_raw": findley_critical_plane(
            state, K_FINDLEY
        ).equivalent_stress_range,
        "findley_normalised": findley_critical_plane(
            state, K_FINDLEY, normalise_uniaxial=True
        ).equivalent_stress_range,
    }


def interaction_life(n_sigma: float, n_tau: float, exponent: float) -> float:
    """Life N at which ``(N/N_sigma)^e + (N/N_tau)^e = 1``."""
    require_inputs(  # #5364
        n_sigma=(n_sigma, 'positive'),
        n_tau=(n_tau, 'positive'),
        exponent=(exponent, 'positive'),
    )
    return (n_sigma**-exponent + n_tau**-exponent) ** (-1.0 / exponent)


def load_group(row: pd.Series) -> str:
    """Proportional, 90 degree phase, other phase, or frequency shift."""
    if row["load_case"] == "proportional":
        return "proportional"
    if pd.notna(row["freq_ratio"]) and row["freq_ratio"] != 1.0:
        return "frequency_shift"
    # 180 degrees only reverses the sign of the shear: a proportional path.
    if row["phase_deg"] == 180.0:
        return "proportional"
    return "phase_90" if row["phase_deg"] == 90.0 else "phase_other"


def multiaxial_life_factors(table: pd.DataFrame) -> pd.DataFrame:
    """One row per combined-load failure and criterion: group, life factor."""
    rows = table[
        table["dataset"].isin(["HCY-multiaxial-welded", "Winther2026"])
        & (table["secondary_load"] == "torsion")
        & (table["N"] > 0)
    ]
    out = []
    _runout_flags(rows["runout"])
    for family, tests in rows.groupby("specimen_type"):
        uni = tests[tests["load_case"] == "primary only"]
        tor = tests[tests["load_case"] == "secondary only"]
        if (uni["runout"] == 0).sum() < MIN_REFERENCE:
            continue
        sigma = fit_sn(uni["d1_nom_MPa"], uni["N"], uni["runout"] == 1, slope=3.0)
        tau = None
        if (tor["runout"] == 0).sum() >= MIN_TORSION:
            tau = fit_sn(tor["d2_nom_MPa"], tor["N"], tor["runout"] == 1, slope=5.0)
        combined = tests[
            tests["load_case"].isin(["proportional", "non-proportional"])
            & (tests["runout"] == 0)
            # Rows without both components are not combined loading.
            & (tests["d1_nom_MPa"] > 0)
            & (tests["d2_nom_MPa"] > 0)
        ]
        for _, row in combined.iterrows():
            ds, dt = float(row["d1_nom_MPa"]), float(row["d2_nom_MPa"])
            lives = {
                name: 10.0 ** (sigma.log_a - 3.0 * math.log10(eq))
                for name, eq in equivalent_ranges(ds, dt).items()
            }
            if tau is not None:
                n_s = 10.0 ** (sigma.log_a - 3.0 * math.log10(ds))
                n_t = 10.0 ** (tau.log_a - 5.0 * math.log10(dt))
                lives["damage_interaction_e1"] = interaction_life(n_s, n_t, 1.0)
                lives["damage_interaction_e2"] = interaction_life(n_s, n_t, 2.0)
            out += [
                {
                    "family": family,
                    "group": load_group(row),
                    "criterion": name,
                    "life_factor": float(row["N"]) / life,
                }
                for name, life in lives.items()
            ]
    return pd.DataFrame(out, columns=["family", "group", "criterion", "life_factor"])


def multiaxial_results(table: pd.DataFrame) -> list[dict]:
    factors = multiaxial_life_factors(table)
    results = []
    for (criterion, group), sub in factors.groupby(["criterion", "group"]):
        log_f = np.log10(sub["life_factor"].to_numpy())
        results.append(
            {
                "key": f"{criterion}_{group}",
                "criterion": criterion,
                "group": group,
                "n_tests": int(len(sub)),
                "n_families": int(sub["family"].nunique()),
                "life_factor_geomean": _round(10.0 ** float(log_f.mean()), 3),
                "sd_log_life_factor": _round(float(log_f.std(ddof=1)), 3),
                "fraction_non_conservative": _round(float(np.mean(log_f < 0)), 3),
            }
        )
    return results


# ── Driver ────────────────────────────────────────────────────────────────
def run_benchmark(dadn: pd.DataFrame, mx: pd.DataFrame) -> dict:
    growth = [
        res
        for case in GROWTH_CASES
        for family in STEEL_FAMILIES
        if (res := growth_group_result(dadn, family, case)) is not None
    ]
    return {
        "source": {
            "citation": FATLAS_CITATION,
            "commit": FATLAS_COMMIT,
            "files": {
                "data/processed/dadn.csv": DADN_SHA256,
                "data/processed/mx.csv": MX_SHA256,
            },
            "datasets": DATASETS,
        },
        "crack_growth": growth,
        "multiaxial": multiaxial_results(mx),
    }


def load_tables(cache_dir: Path | str | None = None) -> tuple:
    return tuple(
        pd.read_csv(fetch_table(name, sha, cache_dir), low_memory=False)
        for name, sha in (("dadn.csv", DADN_SHA256), ("mx.csv", MX_SHA256))
    )


def main(argv: list[str] | None = None) -> int:
    import argparse

    parser = argparse.ArgumentParser(description="FATLAS growth/multiaxial benchmark")
    parser.add_argument("--out", type=Path, default=Path("docs/benchmarks/fatlas"))
    parser.add_argument("--cache-dir", type=Path, default=None)
    args = parser.parse_args(argv)
    results = run_benchmark(*load_tables(args.cache_dir))
    args.out.mkdir(parents=True, exist_ok=True)
    (args.out / "fatlas_growth_multiaxial.json").write_text(
        json.dumps(results, indent=2, ensure_ascii=False) + "\n", encoding="utf-8"
    )
    return 0


if __name__ == "__main__":  # pragma: no cover
    raise SystemExit(main())
