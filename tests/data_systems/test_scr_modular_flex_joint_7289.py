"""SCR modular case carries the End A flex-joint moment-angle table (#7289).

Comparator: the "Flexjoint Stiffness" variable-data table that the End A
``ConnectionxBendingStiffness`` of each public Orcina A05 flex-joint line names
(``docs/domains/orcaflex/examples/modular/A05/<model>/includes``), read here from
the source files and not from the catalogue. The source holds deflection angle
(deg) against restoring moment (kip.ft); OrcaFlex SI units take kN.m:
1 kip.ft = 4448.2216152605 N x 0.3048 m (NIST SP 811, 2008, Appendix B).
"""

from __future__ import annotations

from pathlib import Path

import pytest
import yaml

from digitalmodel.data_systems.scr_cases import modular_case
from digitalmodel.parametrics.case_spec_orcaflex import to_modular_spec
from digitalmodel.solvers.orcaflex.modular_generator import ModularModelGenerator

from .test_scr_modular_case_7289 import _layout_from_example

ROOT = Path(__file__).resolve().parents[2]
A05 = ROOT / "docs/domains/orcaflex/examples/modular/A05"
KIP_FT_IN_KN_M = 4448.2216152605 * 0.3048 / 1000.0
SOURCES = {
    "a05-semisub-flexjoint": ("A05 Catenary with semisub", "Riser with Flexjoint"),
    "a05-spar-flexjoint": ("A05 Catenary with spar", "Riser"),
}


def _source_table(row_id):
    model, line_name = SOURCES[row_id]
    inc = A05 / model / "includes"
    lines = yaml.safe_load((inc / "07_lines.yml").read_text(encoding="utf-8"))["Lines"]
    (line,) = [x for x in lines if x["Name"] == line_name]
    name = line["ConnectionxBendingStiffness, ConnectionyBendingStiffness"][0][0]
    var = yaml.safe_load((inc / "02_var_data.yml").read_text(encoding="utf-8"))["VariableData"]
    (table,) = [t for t in var["Bendingconnectionstiffness"] if t["Name"] == name]
    pairs = table["IndependentValue, DependentValue"]
    return name, [float(a) for a, _ in pairs], [float(m) * KIP_FT_IN_KN_M for _, m in pairs]


@pytest.mark.parametrize("row_id", sorted(SOURCES))
def test_end_a_names_the_source_flex_joint_table(row_id):
    out = modular_case(row_id, layout=_layout_from_example())
    name, angles, moments = _source_table(row_id)
    (table,) = out["structure"]["end_stiffness_tables"]
    assert table["name"] == name
    assert table["angle_deg"] == angles
    assert table["moment_kn_m"] == pytest.approx(moments, rel=1e-8)
    (line,) = out["structure"]["lines"]
    assert line["end_a"]["bending_stiffness_table"] == name
    assert "bending_stiffness_table" not in line["end_b"]


def test_spot_value_in_kn_m():
    out = modular_case("a05-semisub-flexjoint", layout=_layout_from_example())
    (table,) = out["structure"]["end_stiffness_tables"]
    # 133.63202 kip.ft at 14.99 deg (A05 semisub source table, last point)
    assert table["angle_deg"][-1] == 14.99
    assert table["moment_kn_m"][-1] == pytest.approx(133.63202 * 1.3558179483314, rel=1e-9)


def test_flex_joint_is_no_longer_listed_as_not_carried():
    out = modular_case("a05-semisub-flexjoint", layout=_layout_from_example())
    assert not any("End A is pinned" in gap for gap in out["not_established"])


def test_generated_model_names_the_table_at_end_a(tmp_path):
    out = modular_case("a05-semisub-flexjoint", layout=_layout_from_example())
    name, angles, moments = _source_table("a05-semisub-flexjoint")
    spec = to_modular_spec(out)
    assert spec.riser.lines[0].end_a.bending_stiffness_table == name
    ModularModelGenerator.from_spec(spec).generate(tmp_path)
    inc = tmp_path / "includes"
    var = yaml.safe_load((inc / "02_var_data.yml").read_text(encoding="utf-8"))["VariableData"]
    (table,) = var["Bendingconnectionstiffness"]
    assert table["Name"] == name
    pairs = table["IndependentValue, DependentValue"]
    assert [a for a, _ in pairs] == angles
    assert [m for _, m in pairs] == pytest.approx(moments, rel=1e-8)
    (line,) = yaml.safe_load((inc / "07_riser_lines.yml").read_text(encoding="utf-8"))["Lines"]
    stiffness = next(v for k, v in line.items() if k.startswith("ConnectionxBendingStiffness"))
    assert stiffness[0][0] == name
    assert stiffness[1][0] == 0


def test_unknown_table_name_is_refused():
    out = modular_case("a05-semisub-flexjoint", layout=_layout_from_example())
    out["structure"]["lines"][0]["end_a"]["bending_stiffness_table"] = "no such table"
    with pytest.raises(Exception, match="no such table"):
        to_modular_spec(out)


def test_table_and_scalar_stiffness_together_are_refused():
    out = modular_case("a05-semisub-flexjoint", layout=_layout_from_example())
    out["structure"]["lines"][0]["end_a"]["bending_stiffness_kn_m_rad"] = 10.0
    with pytest.raises(Exception, match="bending_stiffness"):
        to_modular_spec(out)
