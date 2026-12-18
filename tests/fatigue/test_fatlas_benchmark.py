"""FATLAS benchmark of the C203 S-N classes and chain T-N curves (#4920).

The committed statistics in ``docs/benchmarks/fatlas/fatlas_benchmark.json``
are derived from FATLAS (CC BY 4.0) at a pinned commit; the raw rows are not in
this repo. The tests here:

* pin every headline number quoted in the validation note to the JSON;
* recompute every code-side number (C203 stress, margins, chain curves) from
  the library, so a change to a code curve makes the note stale and fails;
* check the fitting method on synthetic censored data;
* enforce the licence rule (Deng2025-welded excluded, no raw rows committed);
* recompute everything from the pinned FATLAS file (network opt-in).
"""

from __future__ import annotations

import json
import math
import re
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.fatigue import c203_sn_tables as c203
from digitalmodel.fatigue import fatlas_benchmark as fb

REPO = Path(__file__).resolve().parents[2]
OUT = REPO / "docs" / "benchmarks" / "fatlas"
RESULTS = json.loads((OUT / "fatlas_benchmark.json").read_text(encoding="utf-8"))
WELDED = {row["key"]: row for row in RESULTS["welded_steel"]}
CHAIN = {row["key"]: row for row in RESULTS["mooring_chain"]}
CLASSIFIER = {row["key"]: row for row in RESULTS["weld_classifier_check"]}


# ── Headline numbers quoted in the note ────────────────────────────────────
# key: (n_failures, n_runouts, sd, stress_2e6_char, code_stress, life_mean, life_char)
WELDED_PINS = {
    "butt_AW": (27, 3, 0.4094, 85.71, 90.02, 5.688, 0.863),
    "butt_TIG": (69, 5, 0.3562, 111.01, 90.02, 9.674, 1.876),
    "butt_HFMI": (151, 4, 0.3306, 118.03, 90.02, 10.332, 2.254),
    "transverse_AW": (149, 0, 0.3265, 68.75, 79.98, 2.856, 0.635),
    "transverse_TIG": (169, 14, 0.4647, 92.43, 79.98, 13.118, 1.544),
    "transverse_HFMI": (44, 0, 0.3191, 112.77, 79.98, 12.183, 2.803),
    "tjoint_TIG": (136, 3, 0.5616, 75.45, 79.98, 11.148, 0.84),
    "tjoint_HFMI": (55, 0, 0.4704, 122.22, 79.98, 31.143, 3.569),
    "longitudinal_AW": (354, 22, 0.2947, 59.85, 63.0, 3.332, 0.857),
    "longitudinal_TIG": (131, 31, 0.4952, 66.86, 63.0, 11.691, 1.195),
    "longitudinal_HFMI": (162, 2, 0.3608, 98.06, 63.0, 19.866, 3.771),
    "gusset_L50_AW": (41, 2, 0.4384, 53.58, 79.98, 2.264, 0.301),
    "gusset_L120_AW": (120, 9, 0.2142, 70.58, 71.01, 2.633, 0.982),
    "gusset_L300_AW": (421, 16, 0.2507, 58.42, 63.0, 2.53, 0.798),
    "gusset_Lgt300_AW": (78, 7, 0.2384, 42.53, 50.0, 1.845, 0.615),
    "cruciform_AW": (16, 3, 0.3313, 58.34, 71.01, 2.55, 0.555),
}

# key: (n_failures, sd, life_mean_vs_studless, life_char_vs_studless)
CHAIN_PINS = {
    "chain_all": (176, 0.417, 3.234, 0.474),
    "chain_new": (107, 0.3516, 5.194, 1.029),
    "chain_corroded": (69, 0.2903, 1.551, 0.408),
}

# key: (classifier class, life factor of test mean vs it)
CLASSIFIER_PINS = {
    "gusset_L50_AW": ("E", 2.264),
    "gusset_L120_AW": ("E", 1.842),
    "gusset_L300_AW": ("E", 1.236),
    "gusset_Lgt300_AW": ("E", 0.451),
}


def test_every_group_is_pinned():
    assert set(WELDED) == set(WELDED_PINS)
    assert set(CHAIN) == set(CHAIN_PINS)
    assert set(CLASSIFIER) == set(CLASSIFIER_PINS)


@pytest.mark.parametrize("key", sorted(WELDED_PINS))
def test_welded_pins(key):
    row = WELDED[key]
    n_fail, n_run, sd, s_char, s_code, life_mean, life_char = WELDED_PINS[key]
    assert row["n_failures"] == n_fail
    assert row["n_runouts"] == n_run
    assert row["m3_sd_logN"] == sd
    assert row["stress_2e6_char_MPa"] == s_char
    assert row["code_stress_2e6_MPa"] == s_code
    assert row["life_factor_mean"] == life_mean
    assert row["life_factor_char"] == life_char


@pytest.mark.parametrize("key", sorted(CHAIN_PINS))
def test_chain_pins(key):
    row = CHAIN[key]
    n_fail, sd, life_mean, life_char = CHAIN_PINS[key]
    assert row["n_failures"] == n_fail
    assert row["n_runouts"] == 0
    assert row["m3_sd_logN"] == sd
    assert row["life_factor_mean_vs_studless"] == life_mean
    assert row["life_factor_char_vs_studless"] == life_char


@pytest.mark.parametrize("key", sorted(CLASSIFIER_PINS))
def test_classifier_pins(key):
    cls, life_mean = CLASSIFIER_PINS[key]
    assert CLASSIFIER[key]["classifier_class"] == cls
    assert CLASSIFIER[key]["life_factor_mean_vs_classifier"] == life_mean


# ── Code-side numbers recomputed from the library ──────────────────────────
@pytest.mark.parametrize("key", sorted(WELDED_PINS))
def test_welded_code_side_matches_library(key):
    row = WELDED[key]
    group = next(g for g in fb.WELD_GROUPS if g.key == key)
    assert row["c203_class"] == group.c203_class
    params = c203.BILINEAR[group.c203_class]
    assert row["code_log_a1"] == params.log_a1_air
    assert row["code_stress_2e6_MPa"] == pytest.approx(
        10 ** ((params.log_a1_air - math.log10(2e6)) / params.m1), abs=0.005
    )
    assert row["m3_log_a_char"] == pytest.approx(
        row["m3_log_a_mean"] - 2 * row["m3_sd_logN"], abs=2e-4
    )
    assert row["life_factor_mean"] == pytest.approx(
        10 ** (row["m3_log_a_mean"] - params.log_a1_air), rel=2e-3, abs=1.5e-3
    )
    assert row["life_factor_char"] == pytest.approx(
        10 ** (row["m3_log_a_char"] - params.log_a1_air), rel=2e-3, abs=1.5e-3
    )
    assert row["stress_margin_char"] == pytest.approx(
        row["stress_2e6_char_MPa"] / row["code_stress_2e6_MPa"], rel=2e-3
    )


def test_chain_curves_match_library_constants():
    from digitalmodel.mooring_resilience.screening import ResilienceFactors
    from digitalmodel.structural.fatigue import worked_examples

    factors = ResilienceFactors()
    assert factors.sn_m == 3.0
    assert fb.CHAIN_STUDLESS_LOG_AD == pytest.approx(math.log10(factors.sn_a_D))
    example = worked_examples._chain_seawater_cp()
    assert example.m == 3.0
    assert fb.CHAIN_WORKED_EXAMPLE_LOG_A == pytest.approx(math.log10(example.A))
    for row in CHAIN.values():
        assert row["studless_log_aD"] == pytest.approx(
            fb.CHAIN_STUDLESS_LOG_AD, abs=1e-4
        )
        assert row["worked_example_log_a"] == pytest.approx(
            fb.CHAIN_WORKED_EXAMPLE_LOG_A, abs=1e-4
        )
        assert row["life_factor_mean_vs_studless"] == pytest.approx(
            10 ** (row["m3_log_a_mean"] - fb.CHAIN_STUDLESS_LOG_AD),
            rel=2e-3,
            abs=1.5e-3,
        )
        assert row["life_factor_char_vs_studless"] == pytest.approx(
            10 ** (row["m3_log_a_char"] - fb.CHAIN_STUDLESS_LOG_AD),
            rel=2e-3,
            abs=1.5e-3,
        )


def test_worked_example_chain_curve_lies_above_every_chain_test():
    # Finding: the worked-example chain curve (A = 1.55e15, m = 3) predicts
    # longer lives than every FATLAS chain failure; the test mean is ~8000x
    # shorter. The studless curve (a_D = 6.0e10) sits 3.2x below the mean.
    row = CHAIN["chain_all"]
    assert row["fraction_failures_below_worked_example"] == 1.0
    assert row["life_factor_mean_vs_worked_example"] == 0.000125
    assert row["life_factor_mean_vs_studless"] > 1.0


def test_classifier_has_no_gusset_length_input():
    from digitalmodel.fatigue.weld_classification import (
        WeldDetail,
        classify_weld_detail,
    )

    detail = WeldDetail(
        description="longitudinal attachment, fillet welded gusset",
        joint_type="attachment",
        transverse_load=False,
    )
    assert classify_weld_detail(detail).dnv_class == "E"
    for key, row in CLASSIFIER.items():
        log_a1 = c203.BILINEAR[row["classifier_class"]].log_a1_air
        assert row["life_factor_mean_vs_classifier"] == pytest.approx(
            10 ** (WELDED[key]["m3_log_a_mean"] - log_a1), rel=2e-3, abs=1.5e-3
        )


# ── Note table matches the JSON ────────────────────────────────────────────
def _note_rows() -> dict[str, list[str]]:
    rows = {}
    for line in (OUT / "README.md").read_text(encoding="utf-8").splitlines():
        cells = [c.strip() for c in line.strip().strip("|").split("|")]
        if len(cells) > 2 and cells[0].startswith("`") and cells[0].endswith("`"):
            rows[cells[0].strip("`")] = cells
    return rows


def test_note_tables_quote_the_json():
    rows = _note_rows()
    for key, res in WELDED.items():
        cells = rows[key]
        assert cells[1] == res["c203_class"]
        assert cells[2] == f"{res['n_failures']} / {res['n_runouts']}"
        assert cells[3] == f"{res['m3_sd_logN']:.2f}"
        assert cells[4] == f"{res['stress_2e6_mean_MPa']:.0f}"
        assert cells[5] == f"{res['stress_2e6_char_MPa']:.0f}"
        assert cells[6] == f"{res['code_stress_2e6_MPa']:.0f}"
        assert cells[7] == f"{res['life_factor_mean']:.2f}"
        assert cells[8] == f"{res['life_factor_char']:.2f}"
    for key, res in CHAIN.items():
        cells = rows[key]
        assert cells[1] == f"{res['n_failures']}"
        assert cells[2] == f"{res['m3_sd_logN']:.2f}"
        assert cells[3] == f"{res['free_m']:.2f}"
        assert cells[4] == f"{res['life_factor_mean_vs_studless']:.2f}"
        assert cells[5] == f"{res['life_factor_char_vs_studless']:.2f}"


# ── Method ────────────────────────────────────────────────────────────────
def _synthetic(seed=7, n=400, log_a=12.5, m=3.0, sd=0.2, runout_at=2e6):
    rng = np.random.default_rng(seed)
    s = 10 ** rng.uniform(np.log10(60), np.log10(300), n)
    log_n = log_a - m * np.log10(s) + rng.normal(0, sd, n)
    runout = log_n > np.log10(runout_at)
    cycles = np.where(runout, runout_at, 10**log_n)
    return s, cycles, runout


def test_censored_fit_recovers_parameters():
    s, n, runout = _synthetic()
    assert runout.sum() > 20
    fixed = fb.fit_sn(s, n, runout, slope=3.0)
    assert fixed.log_a == pytest.approx(12.5, abs=0.03)
    assert fixed.sd == pytest.approx(0.2, abs=0.02)
    free = fb.fit_sn(s, n, runout)
    assert free.m == pytest.approx(3.0, abs=0.15)
    assert fixed.log_a_char == pytest.approx(fixed.log_a - 2 * fixed.sd)


def test_dropping_runouts_biases_the_fit_low():
    s, n, runout = _synthetic()
    kept = fb.fit_sn(s, n, runout, slope=3.0)
    failures_only = fb.fit_sn(s[~runout], n[~runout], runout[~runout], slope=3.0)
    assert failures_only.log_a < kept.log_a - 0.02


def test_fit_needs_failures():
    with pytest.raises(ValueError):
        fb.fit_sn([100, 200], [1e6, 1e5], [False, False], slope=3.0)


@pytest.mark.parametrize(
    "condition, family",
    [
        ("AW", "AW"),
        ("TIG", "TIG"),
        ("TIG (Robotized)", "TIG"),
        ("TIG defect", None),
        ("TIG (after crack)", None),
        ("HFMI", "HFMI"),
        ("HiFIT S1", "HFMI"),
        ("HiFIT S1 qs", None),
        ("UIT at Smax", "HFMI"),
        ("UP", "HFMI"),
        ("PWHT", None),
    ],
)
def test_condition_family(condition, family):
    assert fb.condition_family(condition) == family


@pytest.mark.parametrize(
    "length, cls",
    [
        (30, "E"),
        (50, "E"),
        (50.1, "F"),
        (120, "F"),
        (150, "F1"),
        (300, "F1"),
        (406.4, "G"),
    ],
)
def test_gusset_length_class(length, cls):
    assert fb.c203_class_for_gusset_length(length) == cls


def test_gusset_bands_agree_with_length_rule():
    for group in fb.WELD_GROUPS:
        if group.key.startswith("gusset_"):
            length = {"E": 25.0, "F": 100.0, "F1": 200.0, "G": 400.0}[group.c203_class]
            assert group.extra is not None
            assert fb.c203_class_for_gusset_length(length) == group.c203_class


# ── Licence rule ──────────────────────────────────────────────────────────
def test_noncommercial_dataset_is_excluded():
    assert "Deng2025-welded" in fb.EXCLUDED_DATASETS
    used = {
        row["dataset"] for row in RESULTS["welded_steel"] + RESULTS["mooring_chain"]
    }
    assert used.isdisjoint(fb.EXCLUDED_DATASETS)
    assert used <= set(fb.DATASET_CITATIONS)
    assert RESULTS["source"]["excluded_datasets"] == fb.EXCLUDED_DATASETS


def test_run_benchmark_refuses_unfiltered_table():
    import pandas as pd

    table = pd.DataFrame({"dataset": ["Deng2025-welded"]})
    with pytest.raises(ValueError):
        fb.run_benchmark(table)


def test_no_raw_rows_committed():
    allowed = {".md", ".json", ".png"}
    for path in OUT.iterdir():
        assert path.suffix in allowed, path
        if path.suffix in {".md", ".json"}:
            assert not re.search(r"\bSN\d{6}\b", path.read_text(encoding="utf-8")), path


def test_source_is_pinned_and_cited():
    src = RESULTS["source"]
    assert src["commit"] == fb.FATLAS_COMMIT
    assert src["sha256"] == fb.SN_SHA256
    assert fb.FATLAS_COMMIT in fb.SN_URL
    assert "FATLAS" in src["citation"] and "halidcan/fatlas" in src["citation"]


# ── Full recomputation from the pinned source (network opt-in) ─────────────
@pytest.mark.network
def test_recompute_from_pinned_fatlas():
    table = fb.load_sn_table(fb.fetch_sn_table())
    assert not table["dataset"].isin(fb.EXCLUDED_DATASETS).any()
    assert fb.run_benchmark(table) == RESULTS
