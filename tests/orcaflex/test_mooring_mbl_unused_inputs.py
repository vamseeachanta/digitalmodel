"""Mooring MBL inputs that take no part in the check (PRO-91, #5415).

The MBL check compares max_tension_kn with each segment material's MBL. On
main, a misspelled key in the block, the design or a segment was accepted
silently, and line geometry, pretension and segment lengths changed nothing
without a word.
"""

from __future__ import annotations

import pytest

from digitalmodel.orcaflex.mooring_workflow import MooringMBLWorkflow


def _cfg(**block):
    design = {
        "water_depth": 1500.0,
        "fairlead_depth": 10.0,
        "target_pretension": 1500.0,
        "segments": [{"material_key": "R4_84mm_chain", "length": 150.0}],
    }
    mbl = {"condition": "intact", "max_tension_kn": 3000.0, "design": design,
           "repo_root": "tests/citations/fixtures"}
    mbl.update(block)
    return {"basename": "mooring_mbl", "mooring_mbl_design": mbl}


def test_unused_design_inputs_are_named_beside_the_result():
    out = MooringMBLWorkflow().router(_cfg())["mooring_mbl"]
    # 3000 kN x 1.67 / 7208 kN (R4 84 mm chain MBL) = 5010 / 7208 = 0.6951.
    assert out["results"]["R4_84mm_chain"]["utilisation_with_sf"] == pytest.approx(0.6951)
    assert [row["input"] for row in out["inputs_not_used"]] == [
        "design.water_depth",
        "design.fairlead_depth",
        "design.target_pretension",
        "design.segments[0].length",
    ]


@pytest.mark.parametrize(
    "where",
    ["block", "design", "segment"],
)
def test_misspelled_key_is_refused(where):
    cfg = _cfg()
    block = cfg["mooring_mbl_design"]
    target = {
        "block": block,
        "design": block["design"],
        "segment": block["design"]["segments"][0],
    }[where]
    target["max_tension_kN"] = 3000.0  # wrong case: a typo of a real key
    with pytest.raises(ValueError, match="unknown key.*max_tension_kN"):
        MooringMBLWorkflow().router(cfg)
