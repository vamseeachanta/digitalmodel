"""Five geotechnical workflows refuse a key they do not read (#5415).

anchor-capacity, pile-capacity, scour-assessment, mudmat-bearing-capacity and
liquefaction-triggering accepted a misspelled key in their block (rows ``open``
in docs/audits/unused-inputs-2026-12-20.csv), and in the nested blocks read
with ``.get`` a misspelled optional input fell back to its default silently.
The engine route now checks the block against the keys the router reads.
"""

from __future__ import annotations

import copy
from pathlib import Path

import pytest
import yaml

from digitalmodel.engine import engine

ROOT = Path(__file__).resolve().parents[2]
EXAMPLES = ROOT / "examples/workflows"

# (example folder, block, nested path of the misspelled key or ())
CASES = [
    ("anchor-capacity", "anchor_capacity", ()),
    ("anchor-capacity", "anchor_capacity", ("drag_anchor",)),
    ("anchor-capacity", "anchor_capacity", ("drag_anchor", "design")),
    ("anchor-capacity", "anchor_capacity", ("suction_anchor", "soil")),
    ("anchor-capacity", "anchor_capacity", ("suction_anchor", "caisson")),
    ("anchor-capacity", "anchor_capacity", ("suction_anchor", "design")),
    ("anchor-capacity", "anchor_capacity", ("outputs",)),
    ("pile-capacity", "pile_capacity", ()),
    ("pile-capacity", "pile_capacity", ("pile",)),
    ("pile-capacity", "pile_capacity", ("soil",)),
    ("pile-capacity", "pile_capacity", ("design",)),
    ("scour-assessment", "scour", ()),
    ("scour-assessment", "scour", ("outputs",)),
    ("mudmat-bearing-capacity", "mudmat_bearing_capacity", ()),
    ("mudmat-bearing-capacity", "mudmat_bearing_capacity", ("foundation",)),
    ("mudmat-bearing-capacity", "mudmat_bearing_capacity", ("soil",)),
    ("mudmat-bearing-capacity", "mudmat_bearing_capacity", ("loads",)),
    ("mudmat-bearing-capacity", "mudmat_bearing_capacity", ("design",)),
    ("liquefaction", "liquefaction", ()),
    ("liquefaction", "liquefaction", ("seismic",)),
    ("liquefaction", "liquefaction", ("design",)),
]


def _example(name: str) -> dict:
    return yaml.safe_load((EXAMPLES / name / "input.yml").read_text(encoding="utf-8"))


def _run(cfg: dict, tmp_path: Path) -> dict:
    return engine(cfg=copy.deepcopy(cfg), embed=True, root_folder=str(tmp_path),
                  log_to_file=False)


@pytest.mark.parametrize("name, block, nested", CASES,
                         ids=[f"{c[0]}:{'.'.join((c[1],) + c[2])}" for c in CASES])
def test_misspelled_key_is_refused_with_its_name(name, block, nested, tmp_path):
    cfg = _example(name)
    target = cfg[block]
    for key in nested:
        target = target[key]
    target["zz_misspelled_key"] = 1.0
    where = ".".join((block,) + nested)
    with pytest.raises(ValueError, match=rf"{where}: unknown key\(s\) \['zz_misspelled_key'\]"):
        _run(cfg, tmp_path)


@pytest.mark.parametrize("name, block", sorted({(c[0], c[1]) for c in CASES}))
def test_example_still_runs(name, block, tmp_path):
    assert block in _run(_example(name), tmp_path)


def test_misspelled_optional_input_no_longer_falls_back_to_its_default(tmp_path):
    # ``Nc`` misspelled as ``NC`` used to run with the default 9.0 silently.
    cfg = _example("anchor-capacity")
    cfg["anchor_capacity"]["suction_anchor"]["soil"]["NC"] = cfg["anchor_capacity"][
        "suction_anchor"]["soil"].pop("Nc")
    with pytest.raises(ValueError, match=r"suction_anchor.soil: unknown key\(s\) \['NC'\]"):
        _run(cfg, tmp_path)


def test_pile_soil_layers_entries_are_checked(tmp_path):
    cfg = _example("pile-capacity")
    block = cfg["pile_capacity"]
    soil = block.pop("soil")
    block["soil_layers"] = [
        {"thickness_m": 30.0, "Su_kpa": soil["Su_kpa"], "sigma_v_kpa": soil["sigma_v_kpa"]},
        {"thickness_m": 5.0, "Su_kpa": 80.0, "sigma_v_kpa": 200.0, "su_kpa": 1.0},
    ]
    with pytest.raises(ValueError, match=r"pile_capacity.soil_layers\[1\]: unknown key\(s\) \['su_kpa'\]"):
        _run(cfg, tmp_path)


@pytest.mark.parametrize("key", [1, True, None])
def test_non_text_key_is_refused(key, tmp_path):
    cfg = _example("mudmat-bearing-capacity")
    cfg["mudmat_bearing_capacity"]["loads"][key] = 1.0
    with pytest.raises(ValueError, match=r"mudmat_bearing_capacity.loads: unknown key"):
        _run(cfg, tmp_path)


def test_case_block_stays_free_text(tmp_path):
    # Names and notes are harmless: ``case`` may hold any field.
    cfg = _example("liquefaction")
    cfg["liquefaction"]["case"]["analyst_note"] = "screen only"
    assert _run(cfg, tmp_path)["liquefaction"]["screening_status"]
