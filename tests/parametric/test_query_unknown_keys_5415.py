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


@pytest.mark.parametrize("policy", [False, [], 0, "", None])
def test_false_valued_policy_cannot_return_a_pass(tmp_path, policy):
    cfg = {"parametric_query": {"atlas": "fowt_mooring", "output_dir": str(tmp_path),
                                "point": {"watch_circle_radius": 12.5, "mbr_limit_m": 5.0},
                                "policy": policy}}
    with pytest.raises(ValueError, match="parametric_query.policy must be a mapping"):
        query.router(cfg)
