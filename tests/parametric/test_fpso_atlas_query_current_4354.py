"""The shipped FPSO atlas query must interpolate from a current atlas (#4354).

Before the fix the default pointer named atlas a4f8b8069228 while the build
basis fingerprint was bddaaf9a0a59, so the router judged the atlas stale and
escalated the shipped point (Hs 3.5 m, Tp 11 s, depth 1,500 m) before any
interpolation.
"""

from __future__ import annotations

import json
from pathlib import Path

import pandas as pd
import pytest
import yaml

from digitalmodel.parametric.query import router
from digitalmodel.parametric.refresh import REPO_ROOT, basis_status

ATLAS_DIR = REPO_ROOT / "atlases" / "fpso_mooring_full"
QUERY_INPUT = REPO_ROOT / "examples" / "workflows" / "fpso-mooring-atlas-query" / "input.yml"


def _default_id() -> str:
    return (ATLAS_DIR / "default.txt").read_text().strip()


def test_default_pointer_names_an_atlas_built_from_the_current_basis():
    atlas_id = _default_id()
    manifest = yaml.safe_load((ATLAS_DIR / atlas_id / "manifest.yaml").read_text())
    provenance = manifest["provenance"]
    # The folder is named after the fingerprint recorded at build; a legacy
    # record is judged through the fingerprint equivalence table.
    assert provenance["content_fingerprint"].startswith(atlas_id)
    stale, reason = basis_status("fpso-mooring-full", provenance)
    assert stale is False, reason


# Main's published atlas before the #5614 lookup change. It uses the corrected
# surge current area L x T (#5973) and the port-heading signs (#5974), so the
# rebuild is compared with it, not with an older build.
PUBLISHED_ID = "d9479ae3795e"
# The rebuild and main differ only in the last digits: the grid tensions by
# at most 5.1e-13 relative, and the predicted, actual and largest validation
# errors by at most 5.4e-13 relative. 1e-9 is far above this drift and far
# below any physics change, so those figures are compared at 1e-9 relative.
# A sample's own rel_error is not: it is |predicted - actual| / |actual|, and
# at Hs 3.5 m that small difference magnifies drift in either value about
# 1,460 times. Each rel_error is therefore checked against its own predicted
# and actual values, which the generator records exactly.
REL_TOL = 1e-9


def _assert_same_validation(old_v: dict, new_v: dict) -> None:
    for key in ("metric", "threshold", "passes", "n_holdout",
                "undefined_errors", "zero_reference_misses"):
        assert new_v[key] == old_v[key], key
    assert new_v["max_rel_error"] == pytest.approx(
        old_v["max_rel_error"], rel=REL_TOL, abs=0)
    old_s, new_s = old_v["worst_samples"], new_v["worst_samples"]
    assert len(new_s) == len(old_s)
    for index, (old, new) in enumerate(zip(old_s, new_s)):
        assert new.keys() == old.keys(), index
        assert (new["point"], new["in_range"]) == (old["point"], old["in_range"]), index
        for key in ("predicted", "actual"):
            assert new[key] == pytest.approx(old[key], rel=REL_TOL, abs=0), (index, key)
        for sample in (old, new):
            expected = abs(sample["predicted"] - sample["actual"]) / abs(sample["actual"])
            assert sample["rel_error"] == expected, index
    assert new_v["max_rel_error"] == max(sample["rel_error"] for sample in new_s)


def test_validation_comparison_accepts_drift_magnified_in_a_small_rel_error():
    """A 2e-12 drift in one actual value moves its rel_error by ~2.9e-9."""
    record = json.loads((ATLAS_DIR / PUBLISHED_ID / "validation.json").read_text())
    rebuilt = json.loads(json.dumps(record))
    sample = rebuilt["worst_samples"][3]
    assert sample["rel_error"] < 1e-3
    sample["actual"] *= 1 + 2e-12
    sample["rel_error"] = abs(sample["predicted"] - sample["actual"]) / abs(sample["actual"])
    moved = abs(sample["rel_error"] / record["worst_samples"][3]["rel_error"] - 1)
    assert moved > REL_TOL
    _assert_same_validation(record, rebuilt)

    # A physics change or an edited rel_error is still refused.
    sample["actual"] *= 1 + 1e-6
    with pytest.raises(AssertionError):
        _assert_same_validation(record, rebuilt)
    edited = json.loads(json.dumps(record))
    edited["worst_samples"][3]["rel_error"] *= 1 + 1e-12
    with pytest.raises(AssertionError):
        _assert_same_validation(record, edited)


def test_exact_ocimf_lookup_preserves_the_published_atlas():
    """Compare the #5614 rebuild with main's current published grid."""
    source = ATLAS_DIR / PUBLISHED_ID
    updated = ATLAS_DIR / _default_id()
    assert updated != source

    axes = ["Hs", "Tp", "water_depth_m"]
    old = pd.read_parquet(source / "grid.parquet").sort_values(axes, ignore_index=True)
    new = pd.read_parquet(updated / "grid.parquet").sort_values(axes, ignore_index=True)
    assert len(new) == len(old) == 36
    assert new[axes].equals(old[axes])
    assert new["max_line_tension_N"].tolist() == pytest.approx(
        old["max_line_tension_N"].tolist(), rel=REL_TOL, abs=0)

    old_v = json.loads((source / "validation.json").read_text())
    new_v = json.loads((updated / "validation.json").read_text())
    assert new_v["passes"] is True and new_v["n_holdout"] == 7
    _assert_same_validation(old_v, new_v)


def test_shipped_query_interpolates_instead_of_escalating(tmp_path: Path):
    cfg = yaml.safe_load(QUERY_INPUT.read_text())
    assert cfg["parametric_query"]["point"] == {
        "Hs": 3.5,
        "Tp": 11.0,
        "water_depth_m": 1500.0,
    }
    cfg["parametric_query"]["output_dir"] = str(tmp_path)

    result = router(cfg)["parametric_query"]["result"]

    assert result["stale"] is False
    assert result["in_range"] is True
    assert result.get("action") != "escalate"

    # Comparator (interpolation invariant, not a prior run): Hs 3.5 m lies
    # half way between the grid rows Hs 3 m and Hs 4 m at Tp 11 s and
    # 1,500 m, so linear interpolation returns their mean.
    grid = pd.read_parquet(ATLAS_DIR / _default_id() / "grid.parquet")
    rows = grid[(grid.Tp == 11.0) & (grid.water_depth_m == 1500.0)].set_index("Hs")
    midpoint = 0.5 * (
        rows.loc[3.0, "max_line_tension_N"] + rows.loc[4.0, "max_line_tension_N"]
    )
    assert result["value"] == pytest.approx(midpoint, rel=1e-9)

    # archived-run pin: value from atlas ff145d68304b (elastic catenary with the
    # flat-bed grounded branch, #4278 item 3). Atlas 1e5aa37d689b gave
    # 8654157.953267828 N from free-hanging lines that passed below the bed.
    # Atlas c8dca5bc406c: chain EA is 85.4 d^2 kN (#5446), 44 times lower than the
    # modulus used before, and the tension changes from 8498264.05 N.
    # Atlas 16554ca09c6b: studless chain mass 0.0199 d^2 kg/m (Orcina / Ramnas,
    # #4363) replaces the uncited 0.0277 d^2, and the tension changes from
    # 8430303.276736258 N (atlas aba5d84c1721), -8.60 %.
    # Atlas 1d73d677660f uses a surge current area of L x T (#5973). The
    # tension changes from 7705192.481998112 N, +47.33 %.
    # Merge ce582fe5f retains both 1d73d677660f and main's 74268f87f0d3.
    # Rebuilding with the lookup checks (#7849) gives c5bd59835f43, with
    # all 36 tensions unchanged from 1d73d677660f, including this midpoint's
    # two adjacent grid values.
    assert result["value"] == pytest.approx(11352222.68839392, rel=1e-6)
    lo, hi = result["confidence"]["band"]
    assert lo <= result["value"] <= hi
