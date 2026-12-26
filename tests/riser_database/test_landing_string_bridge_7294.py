"""Modular-generator bridge for the landing-string case spec (#7294).

Hand checks (closed form, not a solver result):

* OrcaFlex adds the contents over the bore and seawater buoyancy over the OD
  of a line. The string hangs in annulus fluid of density rho_o, so the
  bridge line mass per metre is rho_s A_s + (rho_w - rho_o) A_o; the line's
  OrcaFlex effective weight per metre, (m + rho_i A_i - rho_w A_o) g, then
  equals the ledger's g (rho_s A_s + rho_i A_i - rho_o A_o).
* The payload is one clump at End B of mass payload / g + rho_w V, so that its
  weight less seawater buoyancy is the effective payload.
* OrcaFlex applies buoyancy only up to the water surface, so above MWL the
  line weighs g (m + rho_i A_i) = w_e + rho_w g A_o per metre. The static top
  effective tension of the written model is therefore
  w_e L + payload + rho_w g A_o min(max(hook_z, 0), L), where
  w_e L + payload = hook load - overpull of ``run_case`` (#7694 after-merge
  read). For the B01 string with 250 kN payload, 50 kN overpull and 2200 kg/m3
  inside and out, w_e L + payload = 526141.536 - 50000 = 476141.536 N (the
  ledger's figure); A_o = pi/4 0.1397^2 = 0.015327901 m2 and
  rho_w g A_o = 1025 x 9.80665 x A_o = 154.073247 N/m, so with the hook 20 m
  above MWL the model's top effective tension is
  476141.536 + 20 x 154.073247 = 479223.000 N.
"""

import datetime
import math

import numpy as np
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
    # Above MWL OrcaFlex gives the line no buoyancy: rho_w g A_o per dry metre more.
    dry = min(max(line["end_a"]["position"][2], 0.0), length)
    w_dry_extra = g * rho_w * math.pi / 4 * od**2
    clump_eff = g * (clump["mass"] * 1000.0 - rho_w * clump["volume"])
    return w * length + w_dry_extra * dry + clump_eff


RHO_W_G_A_O = 1025.0 * 9.80665 * math.pi / 4 * 0.1397**2  # 154.073247 N/m


@pytest.mark.parametrize("rho_o", [2200.0, 1025.0])
def test_bridge_top_tension_is_ledger_less_overpull_plus_the_dry_length_term(rho_o):
    spec = _spec()
    spec["structure"]["outside_fluid_density_kg_per_m3"] = rho_o
    data = bridge_mod.to_modular_spec(spec, bridge=BRIDGE)
    hook = run_case(spec)["hook_load_n"]
    expected = hook - 50000.0 + RHO_W_G_A_O * 20.0
    assert _orcaflex_top_tension_n(data, 9.80665) == pytest.approx(expected, rel=1e-12)


def test_a_wholly_wet_string_has_the_ledger_top_tension():
    spec = _spec()
    spec["environment"]["water_depth_m"] = 1100.0
    data = bridge_mod.to_modular_spec(spec, bridge={**BRIDGE, "hook_elevation_m": -10.0})
    hook = run_case(spec)["hook_load_n"]
    assert _orcaflex_top_tension_n(data, 9.80665) == pytest.approx(hook - 50000.0, rel=1e-12)


@pytest.mark.parametrize("hook_z, top_te_n", [(15.000000001, 478452.634),
                                             (20.0, 479223.000), (34.0, 481380.026)])
def test_b01_hand_value(hook_z, top_te_n):
    # 476141.536 N (ledger) + 154.073247 N/m x the dry length above MWL.
    data = bridge_mod.to_modular_spec(_spec(), bridge={**BRIDGE, "hook_elevation_m": hook_z})
    assert _orcaflex_top_tension_n(data, 9.80665) == pytest.approx(top_te_n, abs=1e-3)


def test_the_gaps_name_the_dry_length_over_weight():
    text = " ".join(bridge_mod.MODULAR_BRIDGE_GAPS)
    assert "above mean water level" in text and "rho_w g A_o" in text
    assert "min(max(hook_z, 0), L)" in text


@pytest.mark.parametrize("hook_z", [2000.0, 1035.0, 1033.6, 1033.5])
def test_a_lower_end_or_clump_at_or_above_the_sea_surface_is_refused(hook_z):
    # Lower end at hook_z - 1035 m. The 3 m clump is centred on the lower end
    # (OrcaFlex help, Clumps: aligned with line axes), so its top is 1.5 m above
    # it: 1033.5 puts the top at MWL, 1033.6 at +0.1 m.
    with pytest.raises(ValueError, match="sea surface"):
        bridge_mod.to_modular_spec(_spec(), bridge={**BRIDGE, "hook_elevation_m": hook_z})


@pytest.mark.parametrize("hook_z, end_b_z", [(1033.4, -1.6), (1032.0, -3.0)])
def test_a_clump_just_below_the_sea_surface_is_accepted(hook_z, end_b_z):
    # 1033.4: clump spans -3.1 to -0.1 m; 1032.0: -4.5 to -1.5 m. Both fully wet.
    data = bridge_mod.to_modular_spec(_spec(), bridge={**BRIDGE, "hook_elevation_m": hook_z})
    assert data["riser"]["lines"][0]["end_b"]["position"][2] == pytest.approx(end_b_z)


def test_the_surface_threshold_is_half_the_clump_height():
    edge = 1035.0 - 3.0 / 2.0
    bridge_mod.to_modular_spec(_spec(), bridge={**BRIDGE, "hook_elevation_m": edge - 1e-9})
    with pytest.raises(ValueError, match="sea surface"):
        bridge_mod.to_modular_spec(_spec(), bridge={**BRIDGE, "hook_elevation_m": edge})


BAD_SCALARS = [float("nan"), float("inf"), None, True, np.bool_(True), np.timedelta64(1, "s"),
               np.datetime64("2026-01-01"), datetime.timedelta(seconds=1),
               datetime.datetime(2026, 1, 1), 1 + 0j, "1", "", np.ma.masked]


@pytest.mark.parametrize("key", sorted(bridge_mod.BRIDGE_KEYS))
@pytest.mark.parametrize("bad", BAD_SCALARS, ids=repr)
def test_every_bridge_input_refuses_non_real_values(key, bad):
    with pytest.raises((TypeError, ValueError)):
        bridge_mod.to_modular_spec(_spec(), bridge={**BRIDGE, key: bad})


CASE_FIELDS = [("structure", "string_length_m"), ("structure", "inside_fluid_density_kg_per_m3"),
               ("structure", "outside_fluid_density_kg_per_m3"),
               ("environment", "water_depth_m"), ("environment", "gravity_m_per_s2"),
               ("environment", "seawater_density_kg_per_m3"), ("load_case", "payload_n"),
               ("line_types", "outer_diameter_m"), ("line_types", "inner_diameter_m"),
               ("line_types", "steel_density_kg_per_m3"), ("line_types", "youngs_modulus_pa")]


def _set_case(spec, section, key, value):
    node = spec["line_types"][0] if section == "line_types" else spec[section]
    if value is _DROP:
        del node[key]
    else:
        node[key] = value


_DROP = object()


@pytest.mark.parametrize("section, key", CASE_FIELDS)
@pytest.mark.parametrize("bad", BAD_SCALARS, ids=repr)
def test_every_case_field_refuses_non_real_values(section, key, bad):
    spec = _spec()
    _set_case(spec, section, key, bad)
    with pytest.raises((TypeError, ValueError)):
        bridge_mod.to_modular_spec(spec, bridge=BRIDGE)


@pytest.mark.parametrize("section, key", CASE_FIELDS)
def test_a_missing_case_field_is_a_value_error(section, key):
    spec = _spec()
    _set_case(spec, section, key, _DROP)
    with pytest.raises(ValueError, match=key):
        bridge_mod.to_modular_spec(spec, bridge=BRIDGE)


def test_empty_line_types_is_a_value_error():
    spec = _spec()
    spec["line_types"] = []
    with pytest.raises(ValueError, match="line_types"):
        bridge_mod.to_modular_spec(spec, bridge=BRIDGE)


@pytest.mark.parametrize("section, key, value", [
    ("load_case", "payload_n", -1.0), ("environment", "gravity_m_per_s2", 0.0),
    ("line_types", "inner_diameter_m", 0.1397), ("line_types", "inner_diameter_m", 0.0),
    ("structure", "outside_fluid_density_kg_per_m3", -1.0),
    ("environment", "seawater_density_kg_per_m3", 0.0)])
def test_case_values_outside_the_domain_are_refused(section, key, value):
    spec = _spec()
    _set_case(spec, section, key, value)
    with pytest.raises(ValueError, match=key):
        bridge_mod.to_modular_spec(spec, bridge=BRIDGE)


@pytest.mark.parametrize("key, value", [("segment_length_m", 50.000001), ("segment_length_m", 0.0),
                                        ("payload_volume_m3", 0.0), ("payload_height_m", -1.0),
                                        ("seabed_normal_stiffness_kn_m_m2", -1.0),
                                        ("seabed_shear_stiffness_kn_m_m2", -1.0)])
def test_bridge_values_outside_the_domain_are_refused(key, value):
    with pytest.raises(ValueError, match=key):
        bridge_mod.to_modular_spec(_spec(), bridge={**BRIDGE, key: value})


def test_numpy_integer_and_float_inputs_are_accepted():
    spec = _spec()
    spec["environment"]["water_depth_m"] = np.int64(1020)
    spec["load_case"]["payload_n"] = np.float32(250000.0)
    b = {**BRIDGE, "hook_elevation_m": np.int32(20), "segment_length_m": np.uint8(50),
         "seabed_shear_stiffness_kn_m_m2": np.int64(0)}
    data = bridge_mod.to_modular_spec(spec, bridge=b)
    line = data["riser"]["lines"][0]
    assert line["end_a"]["position"][2] == 20.0 and type(line["end_a"]["position"][2]) is float
    assert line["sections"][0]["segment_length"] == 50.0
    assert _orcaflex_top_tension_n(data, 9.80665) == pytest.approx(479223.000, abs=1e-3)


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
