# ABOUTME: Benchmark of the DNV-RP-C203 S-N classes and the chain T-N assumptions
# ABOUTME: against the open FATLAS test-data atlas (#4920). Raw data fetched on demand.
"""Benchmark our fatigue curves against FATLAS test data (#4920).

FATLAS (Yıldırım, H.C. *FATLAS: Fatigue atlas of metallic structures*,
https://github.com/halidcan/fatlas) is an open compilation of published fatigue
tests. The compiled data are CC BY 4.0 and each test point keeps its source
reference. The ``Deng2025-welded`` rows are CC BY-NC-ND 4.0 (non-commercial
only); they are excluded here (:data:`EXCLUDED_DATASETS`).

Licence rule for this repo: raw FATLAS rows are never committed. The S-N table is
downloaded from a pinned commit (:data:`FATLAS_COMMIT`), its SHA-256 is checked
and it is cached outside the repository. Only group statistics (counts, fitted
intercepts, scatter and margins) are committed, with citations, in
``docs/benchmarks/fatlas/``.

Method, per group of tests:

* fit ``log10 N = log10 a - m log10 S`` by maximum likelihood with a normal
  scatter in log10 N; run-outs are kept as right-censored observations;
* fixed slope m = 3 (the first segment of the C203 curves for welded classes)
  and, as a check, a free slope;
* failures beyond the C203 knee (N > 1e7) are dropped because the curve slope
  changes there; run-outs are kept at any N;
* characteristic intercept = mean - 2 SD (the C203 basis, section 2.4.1);
* margins against the code curve: life factor ``10**(log a_char - log a_code)``
  and the ratio of characteristic to code stress range at 2e6 cycles.

Mooring chain: the FATLAS ``HCY-mooring`` rows are compared with the studless
chain T-N curve used by :mod:`digitalmodel.mooring_resilience.screening`
(``a_D = 6.0e10, m = 3``), which :mod:`digitalmodel.structural.fatigue.worked_examples`
also uses since #4922. FATLAS records the
stress range as given in the source spreadsheet and does not state the area
basis; the comparison assumes the same nominal-area basis as the code curve.
If the data use one bar, converting to the nominal two-bar area halves
stress and divides the cubic life factor by eight. The reported life
factor is then an upper bound.
"""

from __future__ import annotations

import hashlib
import json
import math
import re
import urllib.request
from dataclasses import dataclass
from pathlib import Path
from typing import Callable, Final

import numpy as np
import pandas as pd
from scipy import optimize, stats

from . import c203_sn_tables as _c203
from .weld_classification import (
    WeldDetail,
    c203_class_for_gusset_length,  # noqa: F401  (re-exported)
    classify_weld_detail,
)

# ── Source pin ────────────────────────────────────────────────────────────
FATLAS_REPO: Final[str] = "halidcan/fatlas"
FATLAS_COMMIT: Final[str] = "019a909d12237107e53ab10663be6811a6db5844"
SN_PATH: Final[str] = "data/processed/sn.csv"
SN_SHA256: Final[str] = (
    "f4c7eed3fb090e278bf3872241fae61281c336a0cecdbf965c07e19487c09277"
)
SN_URL: Final[str] = (
    f"https://raw.githubusercontent.com/{FATLAS_REPO}/{FATLAS_COMMIT}/{SN_PATH}"
)
DEFAULT_CACHE_DIR: Final[Path] = Path.home() / ".cache" / "digitalmodel" / "fatlas"

FATLAS_CITATION: Final[str] = (
    "Yıldırım, H.C. FATLAS: Fatigue atlas of metallic structures. "
    "https://github.com/halidcan/fatlas (commit " + FATLAS_COMMIT[:7] + ")"
)

#: Datasets whose licence does not allow use in this repo.
EXCLUDED_DATASETS: Final[dict[str, str]] = {
    "Deng2025-welded": "CC BY-NC-ND 4.0: non-commercial, no derivatives",
}

#: Datasets used, with the licence FATLAS records and the citation to give.
DATASET_CITATIONS: Final[dict[str, dict[str, str]]] = {
    "HCY-welded": {
        "licence": "CC BY 4.0",
        "citation": "H.C. Yildirim, welded high-strength steel joints (AW, TIG, "
        "HFMI), compiled from the literature in FATLAS; per-point sources in "
        "FATLAS sources.csv",
    },
    "Ono2021-gusset": {
        "licence": "CC BY 4.0",
        "citation": "Ono, Baptista, Kinoshita, Yıldırım & Nussbaumer, Int J "
        "Fatigue 152 (2021) 106167, doi:10.1016/j.ijfatigue.2021.106167",
    },
    "Seitl2025-S460": {
        "licence": "CC BY 4.0",
        "citation": "Al Khazali, Malikova, Lesiuk & Seitl, Zenodo (2025), "
        "doi:10.5281/zenodo.17054222",
    },
    "HCY-mooring": {
        "licence": "CC BY 4.0",
        "citation": "H.C. Yildirim, mooring chain S-N data (corroded and new), "
        "compiled in FATLAS from Lone et al. 2021, Fernández et al. 2014 and "
        "Gabrielsen et al.",
    },
}

#: Failures above this cycle count lie beyond the C203 knee and are not used.
N_MAX_FAILURE: Final[float] = _c203.N_KNEE_AIR
#: Reference cycle count for stress-range margins (FAT convention).
N_REF: Final[float] = 2e6
#: Groups with fewer failures than this are not reported.
MIN_FAILURES: Final[int] = 10
#: Improved welds: the HFMI and TIG benefit depends on R; keep R <= 0.15.
R_MAX_IMPROVED: Final[float] = 0.15

#: Studless chain T-N used by mooring_resilience.screening (DNV-OS-E301).
CHAIN_STUDLESS_LOG_AD: Final[float] = math.log10(6.0e10)


# ── Data access ───────────────────────────────────────────────────────────
def _sha256(path: Path) -> str:
    digest = hashlib.sha256()
    with path.open("rb") as handle:
        for block in iter(lambda: handle.read(1 << 20), b""):
            digest.update(block)
    return digest.hexdigest()


def fetch_table(
    name: str,
    sha256: str,
    cache_dir: Path | str | None = None,
    *,
    download: bool = True,
) -> Path:
    """Return the path of ``data/processed/<name>`` at the pinned commit.

    The file is cached under ``cache_dir/<commit>/<name>`` (outside the repo by
    default), downloaded if missing, and its SHA-256 must equal ``sha256``.
    """
    root = Path(cache_dir) if cache_dir is not None else DEFAULT_CACHE_DIR
    path = root / FATLAS_COMMIT / name
    if not path.exists():
        if not download:
            raise FileNotFoundError(path)
        path.parent.mkdir(parents=True, exist_ok=True)
        tmp = path.with_suffix(".part")
        url = SN_URL.rsplit("/", 1)[0] + "/" + name
        with urllib.request.urlopen(url, timeout=120) as response:  # noqa: S310
            tmp.write_bytes(response.read())
        tmp.replace(path)
    actual = _sha256(path)
    if actual != sha256:
        raise ValueError(f"FATLAS {name} hash mismatch: {actual} != {sha256}")
    return path


def fetch_sn_table(
    cache_dir: Path | str | None = None, *, download: bool = True
) -> Path:
    """Return the path of the pinned FATLAS ``sn.csv``, downloading it if needed."""
    return fetch_table("sn.csv", SN_SHA256, cache_dir, download=download)


def load_sn_table(path: Path | str) -> pd.DataFrame:
    """Read ``sn.csv`` and drop the excluded (licence) datasets."""
    table = pd.read_csv(path, low_memory=False)
    return table[~table["dataset"].isin(EXCLUDED_DATASETS)].reset_index(drop=True)


# ── Censored regression ───────────────────────────────────────────────────
@dataclass(frozen=True)
class SNFit:
    """Fit of ``log10 N = log_a - m log10 S`` with normal scatter in log10 N."""

    log_a: float
    m: float
    sd: float
    n_failures: int
    n_runouts: int

    @property
    def log_a_char(self) -> float:
        """Characteristic intercept, mean minus two standard deviations."""
        return self.log_a - 2.0 * self.sd

    def stress_at(self, cycles: float, characteristic: bool = False) -> float:
        log_a = self.log_a_char if characteristic else self.log_a
        return 10.0 ** ((log_a - math.log10(cycles)) / self.m)


def _runout_flags(values) -> np.ndarray:
    flags = pd.Series(values)
    if not flags.isin([0, 1]).all():
        raise ValueError("runout status must be known and binary")
    return flags.to_numpy(dtype=bool)


def fit_sn(
    stress_range: np.ndarray,
    cycles: np.ndarray,
    runout: np.ndarray,
    slope: float | None = None,
) -> SNFit:
    """Maximum-likelihood S-N fit with run-outs as right-censored lives.

    ``slope`` fixes m; ``None`` fits it. Failures contribute the normal density
    of log10 N, run-outs the probability of exceeding their cycle count.
    """
    log_s = np.log10(np.asarray(stress_range, dtype=float))
    log_n = np.log10(np.asarray(cycles, dtype=float))
    censored = _runout_flags(runout)
    failed = ~censored
    if failed.sum() < 3:
        raise ValueError("at least three failures are needed for a fit")

    def unpack(theta: np.ndarray) -> tuple[float, float, float]:
        if slope is None:
            return theta[0], theta[1], math.exp(theta[2])
        return theta[0], float(slope), math.exp(theta[1])

    def negative_log_likelihood(theta: np.ndarray) -> float:
        log_a, m, sd = unpack(theta)
        z = (log_n - (log_a - m * log_s)) / sd
        total = np.sum(stats.norm.logpdf(z[failed]) - math.log(sd))
        total += np.sum(stats.norm.logsf(z[censored]))
        return -float(total)

    # Start from least squares on the failures.
    if slope is None:
        m0, intercept = np.polyfit(log_s[failed], log_n[failed], 1)
        m0 = -m0
    else:
        m0 = float(slope)
        intercept = float(np.mean(log_n[failed] + m0 * log_s[failed]))
    resid = log_n[failed] - (intercept - m0 * log_s[failed])
    sd0 = max(float(np.std(resid)), 0.05)
    start = (
        [intercept, m0, math.log(sd0)] if slope is None else [intercept, math.log(sd0)]
    )
    result = optimize.minimize(
        negative_log_likelihood,
        np.asarray(start, dtype=float),
        method="Nelder-Mead",
        options={"xatol": 1e-10, "fatol": 1e-10, "maxiter": 20000, "maxfev": 40000},
    )
    if not result.success:
        raise RuntimeError(f"S-N fit did not converge: {result.message}")
    log_a, m, sd = unpack(result.x)
    return SNFit(
        log_a=float(log_a),
        m=float(m),
        sd=float(sd),
        n_failures=int(failed.sum()),
        n_runouts=int(censored.sum()),
    )


# ── Groups ────────────────────────────────────────────────────────────────
_HFMI = re.compile(r"^(HFMI|HFIP|HiFIT|UIT|UP)\b")
_GUSSET_LENGTH = re.compile(r"gusset length L = ([\d.]+) mm")


def condition_family(condition: str) -> str | None:
    """Map a FATLAS weld condition to AW, TIG or HFMI (None: not used).

    Quasi-static pre-loaded HFMI series (``qs``) and TIG series with deliberate
    defects or applied after cracking are not used.
    """
    text = str(condition).strip()
    if text == "AW":
        return "AW"
    if text.startswith("TIG"):
        if text in {"TIG defect", "TIG (after crack)"}:
            return None
        return "TIG"
    if _HFMI.match(text):
        return None if text.endswith(" qs") else "HFMI"
    return None


@dataclass(frozen=True)
class WeldGroup:
    """One welded-steel benchmark group and the C203 class it is compared with."""

    key: str
    dataset: str
    detail: str
    family: str
    c203_class: str
    basis: str
    extra: Callable[[pd.DataFrame], pd.Series] | None = None


def _gusset_band(lo: float, hi: float) -> Callable[[pd.DataFrame], pd.Series]:
    def select(frame: pd.DataFrame) -> pd.Series:
        length = frame["notes"].str.extract(_GUSSET_LENGTH, expand=False).astype(float)
        not_ground = ~frame["notes"].fillna("").str.contains("ground")
        return (length > lo) & (length <= hi) & not_ground

    return select


_BUTT = "C203 App. A: transverse butt weld, as welded, both sides -> D"
_TRANS = "C203 App. A: transverse non-load-carrying attachment, t <= 25 mm -> E"
_TJOINT = "Assumed non-load-carrying T-joint (fillet toe) -> E; F if load-carrying"
_LONG = "C203 App. A: longitudinal attachment, class by length L"
_LONG_HCY = "Length not recorded; assumed 120 < L <= 300 mm -> F1"
_CRUC = "C203 App. A: cruciform, load-carrying, toe failure -> F"

WELD_GROUPS: Final[tuple[WeldGroup, ...]] = (
    WeldGroup("butt_AW", "HCY-welded", "butt weld", "AW", "D", _BUTT),
    WeldGroup("butt_TIG", "HCY-welded", "butt weld", "TIG", "D", _BUTT),
    WeldGroup("butt_HFMI", "HCY-welded", "butt weld", "HFMI", "D", _BUTT),
    WeldGroup(
        "transverse_AW", "HCY-welded", "transverse attachment", "AW", "E", _TRANS
    ),
    WeldGroup(
        "transverse_TIG", "HCY-welded", "transverse attachment", "TIG", "E", _TRANS
    ),
    WeldGroup(
        "transverse_HFMI", "HCY-welded", "transverse attachment", "HFMI", "E", _TRANS
    ),
    WeldGroup("tjoint_AW", "HCY-welded", "T-joint", "AW", "E", _TJOINT),
    WeldGroup("tjoint_TIG", "HCY-welded", "T-joint", "TIG", "E", _TJOINT),
    WeldGroup("tjoint_HFMI", "HCY-welded", "T-joint", "HFMI", "E", _TJOINT),
    WeldGroup(
        "longitudinal_AW",
        "HCY-welded",
        "longitudinal attachment",
        "AW",
        "F1",
        _LONG_HCY,
    ),
    WeldGroup(
        "longitudinal_TIG",
        "HCY-welded",
        "longitudinal attachment",
        "TIG",
        "F1",
        _LONG_HCY,
    ),
    WeldGroup(
        "longitudinal_HFMI",
        "HCY-welded",
        "longitudinal attachment",
        "HFMI",
        "F1",
        _LONG_HCY,
    ),
    WeldGroup(
        "gusset_L50_AW",
        "Ono2021-gusset",
        "longitudinal attachment",
        "AW",
        "E",
        _LONG + " <= 50 mm -> E",
        _gusset_band(0.0, 50.0),
    ),
    WeldGroup(
        "gusset_L120_AW",
        "Ono2021-gusset",
        "longitudinal attachment",
        "AW",
        "F",
        _LONG + " 50-120 mm -> F",
        _gusset_band(50.0, 120.0),
    ),
    WeldGroup(
        "gusset_L300_AW",
        "Ono2021-gusset",
        "longitudinal attachment",
        "AW",
        "F1",
        _LONG + " 120-300 mm -> F1",
        _gusset_band(120.0, 300.0),
    ),
    WeldGroup(
        "gusset_Lgt300_AW",
        "Ono2021-gusset",
        "longitudinal attachment",
        "AW",
        "G",
        _LONG + " > 300 mm -> G",
        _gusset_band(300.0, math.inf),
    ),
    WeldGroup("cruciform_AW", "Seitl2025-S460", "cruciform joint", "AW", "F", _CRUC),
)


def select_weld_group(table: pd.DataFrame, group: WeldGroup) -> pd.DataFrame:
    """Rows of one welded group (steel, positive stress range and life)."""
    rows = table[
        (table["dataset"] == group.dataset)
        & (table["material_class"] == "steel")
        & (table["detail"] == group.detail)
        & (table["condition"].map(condition_family) == group.family)
        & (table["stress_range_MPa"] > 0)
        & (table["N"] > 0)
    ]
    if group.family != "AW":
        rows = rows[rows["R"].fillna(0.0) <= R_MAX_IMPROVED]
    if group.extra is not None:
        rows = rows[group.extra(rows)]
    keep = _runout_flags(rows["runout"]) | (rows["N"] <= N_MAX_FAILURE)
    return rows[keep]


def _code_stress_at(log_a1: float, m1: float, cycles: float) -> float:
    return 10.0 ** ((log_a1 - math.log10(cycles)) / m1)


def code_stress_at(c203_class: str, cycles: float = N_REF) -> float:
    """C203 in-air stress range (MPa) at ``cycles`` on the first segment."""
    params = _c203.BILINEAR[c203_class]
    return _code_stress_at(params.log_a1_air, params.m1, cycles)


def _round(value: float, digits: int = 4) -> float:
    return float(round(value, digits))


def weld_group_result(table: pd.DataFrame, group: WeldGroup) -> dict | None:
    """Statistics and code margins of one welded group (None if too few tests)."""
    rows = select_weld_group(table, group)
    runout = _runout_flags(rows["runout"])
    if int((~runout).sum()) < MIN_FAILURES:
        return None
    s = rows["stress_range_MPa"].to_numpy()
    n = rows["N"].to_numpy()
    fixed = fit_sn(s, n, runout, slope=3.0)
    free = fit_sn(s, n, runout)
    code = _c203.BILINEAR[group.c203_class]
    life_mean = 10.0 ** (fixed.log_a - code.log_a1_air)
    life_char = 10.0 ** (fixed.log_a_char - code.log_a1_air)
    return {
        "key": group.key,
        "dataset": group.dataset,
        "detail": group.detail,
        "condition": group.family,
        "c203_class": group.c203_class,
        "class_basis": group.basis,
        "n_failures": fixed.n_failures,
        "n_runouts": fixed.n_runouts,
        "n_sources": int(rows["source_id"].nunique()),
        "m3_log_a_mean": _round(fixed.log_a),
        "m3_sd_logN": _round(fixed.sd),
        "m3_log_a_char": _round(fixed.log_a_char),
        "free_m": _round(free.m, 3),
        "free_sd_logN": _round(free.sd),
        "stress_2e6_mean_MPa": _round(fixed.stress_at(N_REF), 2),
        "stress_2e6_char_MPa": _round(fixed.stress_at(N_REF, True), 2),
        "code_stress_2e6_MPa": _round(code_stress_at(group.c203_class), 2),
        "code_log_a1": code.log_a1_air,
        "life_factor_mean": _round(life_mean, 3),
        "life_factor_char": _round(life_char, 3),
        "stress_margin_char": _round(life_char ** (1.0 / 3.0), 3),
    }


# ── Mooring chain ─────────────────────────────────────────────────────────
def chain_groups(table: pd.DataFrame) -> dict[str, pd.DataFrame]:
    """FATLAS chain tests split into new (corrosion grade 1) and corroded."""
    rows = table[
        (table["dataset"] == "HCY-mooring")
        & (table["stress_range_MPa"] > 0)
        & (table["N"] > 0)
    ]
    new = rows["condition"].astype(str).str.strip() == "corrosion grade 1"
    return {"chain_all": rows, "chain_new": rows[new], "chain_corroded": rows[~new]}


def chain_group_result(key: str, rows: pd.DataFrame) -> dict:
    runout = _runout_flags(rows["runout"])
    s = rows["stress_range_MPa"].to_numpy()
    n = rows["N"].to_numpy()
    fixed = fit_sn(s, n, runout, slope=3.0)
    free = fit_sn(s, n, runout)
    return {
        "key": key,
        "dataset": "HCY-mooring",
        "n_failures": fixed.n_failures,
        "n_runouts": fixed.n_runouts,
        "n_sources": int(rows["source_id"].nunique()),
        "stress_range_min_MPa": _round(float(s.min()), 2),
        "stress_range_max_MPa": _round(float(s.max()), 2),
        "m3_log_a_mean": _round(fixed.log_a),
        "m3_sd_logN": _round(fixed.sd),
        "m3_log_a_char": _round(fixed.log_a_char),
        "free_m": _round(free.m, 3),
        "free_sd_logN": _round(free.sd),
        "studless_log_aD": _round(CHAIN_STUDLESS_LOG_AD),
        "life_factor_char_vs_studless": _round(
            10.0 ** (fixed.log_a_char - CHAIN_STUDLESS_LOG_AD), 3
        ),
        "life_factor_mean_vs_studless": _round(
            10.0 ** (fixed.log_a - CHAIN_STUDLESS_LOG_AD), 3
        ),
        "fraction_failures_below_studless": _round(
            float(
                np.mean(
                    np.log10(n[~runout])
                    < CHAIN_STUDLESS_LOG_AD - 3.0 * np.log10(s[~runout])
                )
            ),
            4,
        ),
    }


# ── Weld classifier check ─────────────────────────────────────────────────
#: A length inside each gusset band, given to the classifier.
GUSSET_CHECK_LENGTH_MM: Final[dict[str, float]] = {
    "gusset_L50_AW": 50.0,
    "gusset_L120_AW": 120.0,
    "gusset_L300_AW": 300.0,
    "gusset_Lgt300_AW": 400.0,
}


def classifier_check(welded: list[dict]) -> list[dict]:
    """Class our weld classifier gives each FATLAS gusset band, and its margin.

    The classifier is given an attachment length inside each band. The test mean
    is compared with the class it returns (life factor < 1: the class predicts
    longer lives than the tests' mean).
    """
    rows = []
    for res in welded:
        if not res["key"].startswith("gusset_"):
            continue
        length = GUSSET_CHECK_LENGTH_MM[res["key"]]
        detail = WeldDetail(
            description="longitudinal attachment, fillet welded gusset",
            joint_type="attachment",
            transverse_load=False,
            attachment_length_mm=length,
        )
        assigned = classify_weld_detail(detail).dnv_class
        log_a1 = _c203.BILINEAR[assigned].log_a1_air
        rows.append(
            {
                "key": res["key"],
                "attachment_length_mm": length,
                "c203_class_by_length": res["c203_class"],
                "classifier_class": assigned,
                "life_factor_mean_vs_classifier": _round(
                    10.0 ** (res["m3_log_a_mean"] - log_a1), 3
                ),
                "life_factor_char_vs_classifier": _round(
                    10.0 ** (res["m3_log_a_char"] - log_a1), 3
                ),
            }
        )
    return rows


# ── Driver ────────────────────────────────────────────────────────────────
def run_benchmark(table: pd.DataFrame) -> dict:
    """All committed statistics; ``table`` is the licence-filtered sn.csv."""
    if table["dataset"].isin(EXCLUDED_DATASETS).any():
        raise ValueError("excluded datasets must be removed before the benchmark")
    welded = [r for g in WELD_GROUPS if (r := weld_group_result(table, g)) is not None]
    chain = [chain_group_result(k, rows) for k, rows in chain_groups(table).items()]
    return {
        "source": {
            "citation": FATLAS_CITATION,
            "repo": FATLAS_REPO,
            "commit": FATLAS_COMMIT,
            "file": SN_PATH,
            "sha256": SN_SHA256,
            "licence": "Compiled data CC BY 4.0; code MIT; per-point sources cited in FATLAS sources.csv",
            "excluded_datasets": dict(EXCLUDED_DATASETS),
            "datasets": DATASET_CITATIONS,
        },
        "method": {
            "fit": "MLE, normal scatter in log10 N, run-outs right-censored",
            "characteristic": "mean - 2 SD of log10 N",
            "n_max_failure": N_MAX_FAILURE,
            "n_ref": N_REF,
            "min_failures": MIN_FAILURES,
            "r_max_improved": R_MAX_IMPROVED,
            "code": "DNV-RP-C203 (2011) Table 2-1 in air, first segment (m1, log a1)",
        },
        "welded_steel": welded,
        "weld_classifier_check": classifier_check(welded),
        "mooring_chain": chain,
    }


def write_plots(table: pd.DataFrame, results: dict, out_dir: Path) -> list[Path]:
    """Scatter plots of the CC BY test points with fitted and code curves."""
    import matplotlib

    matplotlib.use("Agg")
    import matplotlib.pyplot as plt

    out_dir.mkdir(parents=True, exist_ok=True)
    by_key = {g.key: g for g in WELD_GROUPS}
    paths = []
    welded = results["welded_steel"]
    panels = sorted(
        {r["key"].rsplit("_", 1)[0] for r in welded},
        key=lambda k: (
            [r["key"] for r in welded].index(k + "_AW")
            if k + "_AW" in [r["key"] for r in welded]
            else 99
        ),
    )
    colours = {"AW": "#4C72B0", "TIG": "#DD8452", "HFMI": "#55A868"}
    cols = 3
    nrows = math.ceil(len(panels) / cols)
    fig, axes = plt.subplots(
        nrows, cols, figsize=(4.2 * cols, 3.6 * nrows), squeeze=False
    )
    cycles = np.logspace(4, 7, 50)
    for ax, panel in zip(axes.flat, panels):
        for res in [r for r in welded if r["key"].rsplit("_", 1)[0] == panel]:
            rows = select_weld_group(table, by_key[res["key"]])
            colour = colours[res["condition"]]
            fail = rows["runout"] == 0
            ax.scatter(
                rows.loc[fail, "N"],
                rows.loc[fail, "stress_range_MPa"],
                s=6,
                color=colour,
                alpha=0.5,
                label=f"{res['condition']} (n={len(rows)})",
            )
            ax.scatter(
                rows.loc[~fail, "N"],
                rows.loc[~fail, "stress_range_MPa"],
                s=12,
                marker=">",
                facecolors="none",
                edgecolors=colour,
                alpha=0.6,
            )
            char = 10.0 ** ((res["m3_log_a_char"] - np.log10(cycles)) / 3.0)
            ax.plot(cycles, char, color=colour, lw=1.2, ls="--")
        code_class = (
            by_key[panel + "_AW"].c203_class if panel + "_AW" in by_key else None
        )
        if code_class:
            p = _c203.BILINEAR[code_class]
            ax.plot(
                cycles,
                10.0 ** ((p.log_a1_air - np.log10(cycles)) / p.m1),
                color="black",
                lw=1.6,
                label=f"C203 {code_class} (air)",
            )
        ax.set_xscale("log")
        ax.set_yscale("log")
        ax.set_title(panel.replace("_", " "), fontsize=9)
        ax.set_xlabel("N")
        ax.set_ylabel("stress range (MPa)")
        ax.grid(True, which="both", lw=0.3, alpha=0.5)
        ax.legend(fontsize=6)
    for ax in list(axes.flat)[len(panels) :]:
        ax.axis("off")
    fig.suptitle(
        "FATLAS welded steel vs DNV-RP-C203 (dashed: test mean - 2 SD, m = 3; "
        "> run-out). Data: FATLAS, CC BY 4.0",
        fontsize=8,
    )
    fig.tight_layout()
    path = out_dir / "fatlas_welded_steel.png"
    fig.savefig(path, dpi=80)
    plt.close(fig)
    paths.append(path)

    groups = chain_groups(table)
    fig, ax = plt.subplots(figsize=(6.0, 4.2))
    for key, colour in (("chain_new", "#4C72B0"), ("chain_corroded", "#C44E52")):
        rows = groups[key]
        ax.scatter(
            rows["N"],
            rows["stress_range_MPa"],
            s=8,
            color=colour,
            alpha=0.6,
            label=f"{key.split('_')[1]} (n={len(rows)})",
        )
    cycles = np.logspace(4, 9, 50)
    ax.plot(
        cycles,
        10.0 ** ((CHAIN_STUDLESS_LOG_AD - np.log10(cycles)) / 3.0),
        "k-",
        label="studless a_D = 6.0e10, m = 3 (mooring_resilience)",
    )
    allc = next(r for r in results["mooring_chain"] if r["key"] == "chain_all")
    ax.plot(
        cycles,
        10.0 ** ((allc["m3_log_a_char"] - np.log10(cycles)) / 3.0),
        "--",
        color="gray",
        label="tests mean - 2 SD, m = 3",
    )
    ax.set_xscale("log")
    ax.set_yscale("log")
    ax.set_ylim(10, 1000)
    ax.set_xlabel("N")
    ax.set_ylabel("nominal stress range (MPa)")
    ax.grid(True, which="both", lw=0.3, alpha=0.5)
    ax.legend(fontsize=7)
    ax.set_title(
        "FATLAS mooring chain vs chain T-N curves. Data: FATLAS, CC BY 4.0", fontsize=8
    )
    fig.tight_layout()
    path = out_dir / "fatlas_mooring_chain.png"
    fig.savefig(path, dpi=80)
    plt.close(fig)
    paths.append(path)
    return paths


def main(argv: list[str] | None = None) -> int:
    import argparse

    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--out", type=Path, default=Path("docs/benchmarks/fatlas"))
    parser.add_argument("--cache-dir", type=Path, default=None)
    parser.add_argument("--no-plots", action="store_true")
    args = parser.parse_args(argv)
    table = load_sn_table(fetch_sn_table(args.cache_dir))
    results = run_benchmark(table)
    args.out.mkdir(parents=True, exist_ok=True)
    (args.out / "fatlas_benchmark.json").write_text(
        json.dumps(results, indent=2, ensure_ascii=False) + "\n", encoding="utf-8"
    )
    if not args.no_plots:
        write_plots(table, results, args.out)
    return 0


if __name__ == "__main__":  # pragma: no cover
    raise SystemExit(main())
