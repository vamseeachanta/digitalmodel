"""Modular-generator bridge for the landing-string case spec (#7294).

Hand checks (closed form, not a solver result):

* OrcaFlex adds the contents over the bore and seawater buoyancy over the OD
  of a line. The string hangs in annulus fluid of density rho_o, so the
  bridge line mass per metre is rho_s A_s + (rho_w - rho_o) A_o; the line's
  OrcaFlex effective weight per metre, (m + rho_i A_i - rho_w A_o) g, then
  equals the ledger's g (rho_s A_s + rho_i A_i - rho_o A_o).
* The payload is one clump at End B of mass payload / g + rho_w V, so that its
  weight less seawater buoyancy is the effective payload.
* The static top effective tension of the hanging string is therefore
  w_e L + payload = hook load - overpull of ``run_case``; for the B01 string
  with 250 kN payload, 50 kN overpull and 2200 kg/m3 inside and out it is
  526141.536 - 50000 = 476141.536 N.
"""

import math

import pytest
import yaml

from digitalmodel.riser_database import landing_string_bridge as bridge_mod
from digitalmodel.riser_database.landing_strings import base_case_spec, run_case
from digitalmodel.solvers.orcaflex.modular_generator import ModularModelGenerator
from digitalmodel.solvers.orcaflex.modular_generator.schema import ProjectInputSpec

ROW = "orcina-b01-drill-string"
CALLER = {"payload_n": 250000.0, "overpull_n": 50000.0, "surface_pressure_pa": 0.0,
          "gravity_m_s2": 9.80665, "source": "assumed example inputs for the test"}
BRIDGE = {"segment_length_m": 10.0, "hook_elevation_m": 20.0, "payload_volume_m3": 2.0,
          "payload_height_m": 3.0, "seabed_normal_stiffness_kn_m_m2": 100.0,
          "seabed_shear_stiffness_kn_m_m2": 10.0}


def _spec(**caller):
    return base_case_spec(ROW, **{**CALLER, **caller})


def _orcaflex_top_tension_n(data, g):
    lt = data["riser"]["line_types"][0]
    line = data["riser"]["lines"][0]
    clump = data["riser"]["clump_types"][0]
    od, bore = lt["outer_diameter"], lt["inner_diameter"]
    rho_w = data["environment"]["water"]["density"] * 1000.0
    rho_i = line["contents"]["density"] * 1000.0
    w = g * (lt["mass_per_length"] * 1000.0 + rho_i * math.pi / 4 * bore**2
             - rho_w * math.pi / 4 * od**2)
    length = sum(s["length"] for s in line["sections"])
    clump_eff = g * (clump["mass"] * 1000.0 - rho_w * clump["volume"])
    return w * length + clump_eff


@pytest.mark.parametrize("rho_o", [2200.0, 1025.0])
def test_bridge_top_tension_equals_ledger_hook_load_less_overpull(rho_o):
    spec = _spec()
    spec["structure"]["outside_fluid_density_kg_per_m3"] = rho_o
    data = bridge_mod.to_modular_spec(spec, bridge=BRIDGE)
    hook = run_case(spec)["hook_load_n"]
    assert _orcaflex_top_tension_n(data, 9.80665) == pytest.approx(hook - 50000.0, rel=1e-12)


def test_b01_hand_value():
    data = bridge_mod.to_modular_spec(_spec(), bridge=BRIDGE)
    assert _orcaflex_top_tension_n(data, 9.80665) == pytest.approx(476141.536, rel=1e-8)


def test_string_hangs_from_the_hook_with_a_free_lower_end():
    data = bridge_mod.to_modular_spec(_spec(), bridge=BRIDGE)
    line = data["riser"]["lines"][0]
    assert line["end_a"]["type"] == "vessel" and line["end_a"]["position"] == [0.0, 0.0, 20.0]
    assert line["end_b"]["type"] == "free"
    assert line["end_b"]["position"][2] == pytest.approx(20.0 - 1035.0)
    assert line["clump_attachments"]["start_arc_length"] == 1035.0
    assert line["clump_attachments"]["end_arc_length"] == 1035.0


def test_generator_writes_the_string_and_the_payload_clump(tmp_path):
    data = bridge_mod.to_modular_spec(_spec(), bridge=BRIDGE)
    ModularModelGenerator.from_spec(ProjectInputSpec(**data)).generate(tmp_path)
    lines = yaml.safe_load((tmp_path / "includes" / "07_riser_lines.yml").read_text())["Lines"]
    assert [line["Name"] for line in lines] == ["Drill String"]
    attach = lines[0]["AttachmentType, Attachmentx, Attachmenty, Attachmentz, AttachmentzRelativeTo"]
    assert attach == [["payload", 0, 0, 1035.0, "End A"]]
    clumps = yaml.safe_load((tmp_path / "includes" / "04_riser_clump_types.yml").read_text())
    rho_w, g = 1025.0, 9.80665
    assert clumps["ClumpTypes"][0]["Mass"] == pytest.approx((250000.0 / g + rho_w * 2.0) / 1000.0)


def test_a_string_reaching_the_seabed_is_refused():
    with pytest.raises(ValueError, match="seabed"):
        bridge_mod.to_modular_spec(_spec(), bridge={**BRIDGE, "hook_elevation_m": 10.0})


def test_a_negative_line_mass_is_refused():
    spec = _spec()
    spec["structure"]["outside_fluid_density_kg_per_m3"] = 40000.0
    with pytest.raises(ValueError, match="mass"):
        bridge_mod.to_modular_spec(spec, bridge=BRIDGE)


@pytest.mark.parametrize("drop", sorted(bridge_mod.BRIDGE_KEYS))
def test_every_bridge_input_is_required(drop):
    b = dict(BRIDGE)
    del b[drop]
    with pytest.raises(ValueError, match=drop):
        bridge_mod.to_modular_spec(_spec(), bridge=b)


def test_gaps_name_what_the_bridge_does_not_carry():
    text = " ".join(bridge_mod.MODULAR_BRIDGE_GAPS)
    for word in ("overpull", "surface pressure", "marine riser", "tool joints", "static"):
        assert word in text
