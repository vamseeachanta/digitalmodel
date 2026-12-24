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


def test_exact_ocimf_lookup_preserves_the_published_atlas():
    """The #5614 lookup optimisation retains main's published grid and validation.

    Atlas e23087293d71 is main's build before the optimisation; the default is
    the rebuild with it. Main's 3ee98d45f added two miss counters to the
    validation record, so the rebuild carries them as zero counts.
    """
    source = ATLAS_DIR / "e23087293d71"
    updated = ATLAS_DIR / _default_id()
    assert updated != source
    assert (updated / "grid.parquet").read_bytes() == (source / "grid.parquet").read_bytes()
    published = json.loads((source / "validation.json").read_text())
    rebuilt = json.loads((updated / "validation.json").read_text())
    assert {key: rebuilt[key] for key in published} == published
    assert {key: rebuilt[key] for key in set(rebuilt) - set(published)} == {
        "undefined_errors": 0, "zero_reference_misses": 0}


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
    assert result["value"] == pytest.approx(7705192.481998112, rel=1e-6)
    lo, hi = result["confidence"]["band"]
    assert lo <= result["value"] <= hi
