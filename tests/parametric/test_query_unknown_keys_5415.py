"""The atlas-query router refuses a key it does not read (#5415).

All 22 atlas and library queries of the workflow registry run through
``digitalmodel.parametric.query.router``. A misspelled key in the
``parametric_query`` block or its ``policy`` block was accepted silently, so the
answer looked as if the setting had been applied.
"""

from __future__ import annotations

import copy
from pathlib import Path

import pytest
import yaml

from digitalmodel.parametric import query

ROOT = Path(__file__).resolve().parents[2]
EXAMPLE = ROOT / "examples/workflows/riser-fatigue-atlas-query/input.yml"


def _example(tmp_path: Path) -> dict:
    cfg = yaml.safe_load(EXAMPLE.read_text(encoding="utf-8"))
    cfg["parametric_query"]["output_dir"] = str(tmp_path)
    return cfg


def _run(cfg: dict, tmp_path: Path) -> dict:
    # The engine hands the config to ``query.router`` unchanged. Calling the
    # router directly keeps this package's CI job (PyPI assetutilities,
    # without ``configure_embed``) able to run these tests.
    return query.router(copy.deepcopy(cfg))


def test_example_still_runs(tmp_path):
    result = _run(_example(tmp_path), tmp_path)["parametric_query"]["result"]
    assert result["in_range"] is True


@pytest.mark.parametrize("key", ["zz_misspelled_key", "atlas_rot", "outputdir"])
def test_unknown_block_key_is_refused(tmp_path, key):
    cfg = _example(tmp_path)
    cfg["parametric_query"][key] = "x"
    with pytest.raises(ValueError, match=rf"parametric_query: unknown key\(s\) \['{key}'\]"):
        _run(cfg, tmp_path)


def test_unknown_policy_key_is_refused(tmp_path):
    cfg = _example(tmp_path)
    cfg["parametric_query"]["policy"]["on_out_of_rang"] = "error"
    with pytest.raises(ValueError, match=r"parametric_query.policy: unknown key\(s\) \['on_out_of_rang'\]"):
        _run(cfg, tmp_path)


@pytest.mark.parametrize("value", ["optional", None, True, 1, float("nan")])
def test_confidence_other_than_required_is_refused(tmp_path, value):
    # Every answer carries a confidence band or holds back its verdict, so
    # ``required`` is the only setting the router honours.
    cfg = _example(tmp_path)
    cfg["parametric_query"]["policy"]["confidence"] = value
    with pytest.raises(ValueError, match=r"parametric_query.policy.confidence must be 'required'"):
        query.router(cfg)


def test_router_without_engine_keeps_atlas_root_and_no_policy(tmp_path):
    # Direct callers (tests, refresh checks) pass atlas_root and no policy.
    cfg = {"parametric_query": {"atlas": "riser_fatigue",
                                "atlas_root": str(ROOT / "atlases"),
                                "output_dir": str(tmp_path),
                                "point": {"scf": 1.15, "viv_stress_scale": 1.0,
                                          "design_life_years": 25.0, "dff": 10.0}}}
    result = query.router(cfg)["parametric_query"]["result"]
    assert result["in_range"] is True


@pytest.mark.parametrize("block", ["parametric_query", "point", "policy"])
@pytest.mark.parametrize("value", ["text", [1, 2], 3])
def test_block_that_is_not_a_mapping_is_refused(tmp_path, block, value):
    cfg = _example(tmp_path)
    if block == "parametric_query":
        cfg["parametric_query"] = value
    else:
        cfg["parametric_query"][block] = value
    with pytest.raises(ValueError, match="must be a mapping"):
        query.router(cfg)


def _atlas(name):
    return query.Atlas.load(ROOT / "atlases", name)


def test_anchor_rejects_unmodelled_adhesion():
    atlas = _atlas("anchor_capacity")
    point = dict(diameter_m=5, length_m=20, su_kpa=40, demand_kN=4500, factor_of_safety=2)
    assert query._handle_capacity_demand(atlas, point)["capacity_kN"] == pytest.approx(15236.72, abs=.01)
    with pytest.raises(ValueError, match="alpha"):
        query._handle_capacity_demand(atlas, dict(point, alpha=.25))


def test_bin_cannot_replace_line_strength():
    atlas = _atlas("synthetic_rope_mooring_fatigue")
    load = dict(tension_range_kN=3000, n_cycles=1e6)
    point = dict(MBL_kN=10000, dff=60, design_life_years=20, tension_range_bins=[load])
    result = query._handle_fatigue_bins(atlas, point)
    assert result["value"] == pytest.approx(20 * .259 / (1e6 * .3**13.46))
    assert result["screening_status"] == "fail"
    load["MBL_kN"] = 20000
    with pytest.raises(ValueError, match="bin"):
        query._handle_fatigue_bins(atlas, point)


@pytest.mark.parametrize("change", [{"stress_MPa": 18}, {"area_mm2": 0}])
def test_chain_stress_comes_from_load_and_positive_area(change):
    atlas = _atlas("mooring_fatigue")
    point = dict(area_mm2=10000, tension_range_kN=400, n_cycles=1e6,
                 sn_curve="DNVGL-OS-E301:studless_chain", dff=3, design_life_years=20)
    # Miner sum for 40 MPa at 1e6 cycles.
    assert query._handle_fatigue_bins(atlas, point)["value"] == pytest.approx(20 * 6e10 / (1e6 * 40**3))
    with pytest.raises(ValueError, match="stress_MPa|area_mm2"):
        query._handle_fatigue_bins(atlas, {**point, **change})


@pytest.mark.parametrize("key", ["design_life_years", "dff"])
@pytest.mark.parametrize("bad", [True, 0, -20, float("nan")])
@pytest.mark.parametrize("name", ["riser_fatigue", "synthetic_rope_mooring_fatigue"])
def test_fatigue_controls(name, key, bad):
    point = dict(design_life_years=20, dff=1, scf=1.15, viv_stress_scale=1,
                 MBL_kN=10000, tension_range_kN=3000, n_cycles=1e6)
    point[key] = bad
    with pytest.raises((TypeError, ValueError), match=key):
        query._HANDLERS[name](_atlas(name), point)


@pytest.mark.parametrize("period", [0, False, float("inf")])
def test_period_before_frequency_conversion(period):
    with pytest.raises((TypeError, ValueError), match="period_s"):
        query._handle_rao(_atlas("rao_tabulation"), dict(period_s=period, heading_deg=0))


def test_api_second_edition_provenance():
    # API publication notice 2RD E2, 2013.
    assert query._provenance(_atlas("code_check"))["standards"] == [
        {"id": "API-STD-2RD", "edition": "2013"}
    ]


def test_tighter_policy_invalidates_anchor(monkeypatch):
    from digitalmodel.parametric import refresh

    row = copy.deepcopy(refresh._row("anchor-capacity"))
    assert _atlas("anchor_capacity").validation["max_rel_error"] == pytest.approx(.02870453)
    row["parametric"]["tolerance"]["threshold"] = .01
    monkeypatch.setattr(refresh, "_row", lambda _: row)
    assert refresh.refresh_status("anchor-capacity")["stale"]
