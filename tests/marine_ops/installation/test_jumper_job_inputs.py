"""Jumper job inputs from the public example, with synthetic overrides."""
import math
from pathlib import Path

import pytest
import yaml

from digitalmodel.marine_ops.installation import jumper_installation as job
from digitalmodel.marine_ops.installation import jumper_lift as lift
from digitalmodel.marine_ops.installation import jumper_to_modular_spec as modular
from digitalmodel.marine_ops.installation.jumper_input import validate_input
from digitalmodel.marine_ops.installation.jumper_installation_schema import JumperInstallationSpec
from digitalmodel.marine_ops.installation.jumper_report import build_installation_report


@pytest.fixture
def spec():
    folder = Path(__file__).resolve().parents[3] / "docs/domains/orcaflex/subsea/jumper/installation"
    data = yaml.safe_load((folder / "gom_tieback_mf_plet/spec.yml").read_text())
    data["environment"]["metocean"]["wave"]["significant"] = .5
    return data


def write(spec, tmp_path):
    path = tmp_path / "spec.yml"
    path.write_text(yaml.safe_dump(spec))
    return path


def decision(spec, tmp_path):
    output = job.run_pipeline(str(write(spec, tmp_path)), str(tmp_path / "results"),
                              go_no_go_criteria=dict(dynamic_factor=1.45, sling_static_load_te=47.200032))
    return output, {c.name: c for c in output.go_no_go.criteria}


def test_crane_rating(spec, tmp_path):
    spec["crane_configuration"]["SZ"]["swl_te"] = 40
    output, checks = decision(spec, tmp_path)
    for name, factor in (("SWL", 1), ("dynamic capacity", 1.45)):
        row = checks[f"Crane {name} utilisation (SZ)"]
        assert row.value == pytest.approx(47.200032 * factor / 40)
        assert row.state.name == "FAIL"
    payload = build_installation_report(output).jumper_installation
    assert payload["cranes"]["SZ"]["dynamic_utilisation"] == pytest.approx(47.200032 * 1.45 / 40)


def test_metric_pipe(spec, tmp_path):
    spec["pipe"]["outer_diameter"] = .32385
    _, checks = decision(spec, tmp_path)
    row = checks["Minimum bend radius factor (R/OD)"]
    assert row.value == pytest.approx(1.27 / .32385)
    assert row.state.name == "FAIL"
    spec["jumper"]["pipe_od_inch"] = 10.75
    with pytest.raises(ValueError, match="pipe_od_inch"):
        job.parse_jumper_config(spec)


def test_override_round_trip(spec, tmp_path):
    spec["jumper"]["sling_mbl_te"] = 100
    validated = JumperInstallationSpec.from_yaml(write(spec, tmp_path))
    out = validated.to_yaml(tmp_path / "copy.yml")
    copied = yaml.safe_load(out.read_text())
    _, checks = decision(copied, tmp_path)
    row = checks["Sling safety factor (MBL / static sling load)"]
    assert row.value == pytest.approx(100 / 47.200032)
    assert row.state.name == "FAIL"


@pytest.mark.parametrize("name,value", [("clamp_weight_kg", -260), ("pipe_od_inch", True),
                                        ("pipe_od_inch", None), ("pipe_wt_inch", 6)])
def test_bad_job_values(name, value):
    with pytest.raises(ValueError):
        job.stage_2_calculate({"jumper": {name: value}})


@pytest.mark.parametrize("schema", [True, False])
def test_boolean_wave(spec, schema):
    spec["environment"]["metocean"]["wave"]["significant"] = False
    with pytest.raises(ValueError):
        (JumperInstallationSpec.from_dict if schema else job.extract_metocean_conditions)(spec)


def test_empty_model(tmp_path):
    (tmp_path / "master.yml").write_text("- includefile: general.yml\n")
    (tmp_path / "general.yml").write_text("General: {UnitsSystem: SI}\n")
    (tmp_path / "inputs").mkdir()
    (tmp_path / "inputs/parameters.yml").write_text("{}")
    with pytest.raises(ValueError):
        validate_input(tmp_path)


def analysis(**overrides):
    return lift.run_jumper_analysis(lift.JumperConfig(ddf=1.5, **overrides))


def test_negative_kit():
    with pytest.raises(ValueError):
        analysis(kit1_wi_insul_kg=-8682)


def test_report_cranes():
    result = analysis(crane_sz_swl_te=60, crane_sz_radius_m=22, crane_dz_swl_te=80, crane_dz_radius_m=15)
    report = build_installation_report(job.PipelineOutput("example", jumper_analysis=result))
    for name, swl, radius in (("SZ", 60, 22), ("DZ", 80, 15)):
        row = report.jumper_installation["cranes"][name]
        assert (row["swl_te"], row["radius_m"]) == (swl, radius)
        assert row["dynamic_utilisation"] == pytest.approx(47.200032 * 1.5 / swl)


@pytest.mark.parametrize("wall", [0, 6])
def test_pipe_bore(wall):
    with pytest.raises(ValueError):
        analysis(pipe_wt_inch=wall)


def test_middle_clamp():
    result = analysis(seg_d_inch=800, num_buoy_modules_in_d=14)
    # Centre of the 1.168 m gap between two seven-module banks.
    assert result["pipe_geometry"]["clamp_locations_m"][2] == pytest.approx(34.458, abs=.0005)
    # A 21.59 m straight leaves only 51 mm outside each bank. Clamp 2 is 305 mm in.
    with pytest.raises(ValueError, match="Clamp"):
        analysis(seg_d_inch=950)


def test_model_weight():
    result = lift.run_all()
    wc = result["weight_check_insulated"]
    assert wc["num_buoy_modules"] == 24
    assert wc["grand_total_kg"] == pytest.approx(46032.48595184 + 2*583.772904)


def test_hydro_diameters():
    result = analysis(pipe_insul_od_inch=20)
    for key, diameter in (("buoyancy_module", 1.14532), ("strake_module", .51680)):
        module = result[key]
        assert module.id_m == pytest.approx(.508)
        assert module.od_hydro_m == pytest.approx(diameter, abs=5e-6)


@pytest.mark.parametrize("count", [0, 2])
def test_strake_length(count):
    result = analysis(num_strakes=count, strake_length_m=1.5)
    rows = result["orcaflex_sections"]
    assert sum(r["length_m"] for r in rows if r["line_type"] == modular.LT_STRAKE) == pytest.approx(count * 1.5)
    assert sum(r["length_m"] for r in rows) == pytest.approx(result["pipe_geometry"]["total_length_m"] + 2.6)


def test_bare_kits():
    assert analysis(kit1_wo_insul_kg=8438)["weight_uninsulated"]["total_kg"] == 8438+6333+4684+8189


def sections(data):
    line = data["generic"]["lines"][0]["properties"]
    return line, next(rows for k, rows in line.items() if k.startswith("LineType,"))


def test_elbow_curvature(spec, tmp_path):
    line, rows = sections(modular.build_modular_spec(write(spec, tmp_path)))
    assert line["IncludeTorsion"] and line["PreBendSpecifiedBy"] == "Curvature"
    # In the X-Z plane, rotation about +Y takes +Z to +X.
    turns = [r[1]*r[4] for r in rows if r[4]]
    assert turns == pytest.approx([s*math.pi/2 for s in [1, 1, -1, -1, 1, 1]])


def test_modular_wall(spec, tmp_path):
    spec["pipe"]["wall_thickness"] = .05
    data = modular.build_modular_spec(write(spec, tmp_path))
    assert data["generic"]["line_types"][0]["inner_diameter"] == pytest.approx(.27305 - 2*.05)


def test_modular_displacement(spec, tmp_path):
    spec["pipe"].pop("insulated_od")
    spec["jumper"]["pipe_insul_od_inch"] = 14.75
    data = modular.build_modular_spec(write(spec, tmp_path))
    types = {t["name"]: t for t in data["generic"]["line_types"]}
    for name, expected in ((modular.LT_BUOY, 961.25), (modular.LT_STRAKE, 120.25)):
        diameter = .27305 + 2*types[name]["properties"]["CoatingThickness"]
        assert 1025 * math.pi * diameter**2 / 4 == pytest.approx(expected, abs=.01)


def test_no_strake_sections(spec, tmp_path):
    spec["jumper"]["num_strakes"] = 0
    _, rows = sections(modular.build_modular_spec(write(spec, tmp_path)))
    assert all(r[0] != modular.LT_STRAKE and r[1] > 0 for r in rows)


def test_incoming_bearing(spec, tmp_path):
    spec["simulation"] = {"north_direction": 90}
    spec["environment"]["metocean"]["wave"]["direction"] = 0
    data = modular.build_modular_spec(write(spec, tmp_path))
    assert data["environment"]["waves"]["direction"] == 270


@pytest.mark.parametrize("north,incoming,expected", [(180, 0, 0), (90, 0, 270)])
def test_incoming_bearing_survives_schema_round_trip(spec, tmp_path, north, incoming, expected):
    """Model north is kept by the schema; a YAML copy converts to the same direction.

    Propagation = (north + 180 - incoming) % 360: (180 + 180 - 0) % 360 = 0 and
    (90 + 180 - 0) % 360 = 270.
    """
    spec["simulation"] = {"north_direction": north}
    spec["environment"]["metocean"]["wave"]["direction"] = incoming
    direct = modular.build_modular_spec(write(spec, tmp_path))
    copy = JumperInstallationSpec.from_yaml(write(spec, tmp_path)).to_yaml(tmp_path / "copy.yml")
    copied = modular.build_modular_spec(str(copy))
    for data in (direct, copied):
        assert data["environment"]["waves"]["direction"] == expected
    assert copied["simulation"]["north_direction"] == north


@pytest.mark.parametrize("north", [True, "north", float("nan")])
def test_bad_north_refused(spec, north):
    spec["simulation"] = {"north_direction": north}
    with pytest.raises(ValueError):
        JumperInstallationSpec.from_dict(spec)


def test_omitted_sling_rating_survives_to_dict(spec, tmp_path):
    """to_dict writes sling_mbl_te: None when it was omitted; the configured
    1,200 t rating stays, so both paths give 1200 / 47.200032 = 25.42371."""
    spec["jumper"].pop("sling_mbl_te", None)
    copied = JumperInstallationSpec.from_dict(spec).to_dict()
    assert copied["jumper"]["sling_mbl_te"] is None
    rows = []
    for data in (spec, copied):
        results = job.stage_2_calculate(data)
        assert results["config"].sling_mbl_te == 1200
        decision_ = job.stage_3_go_no_go(
            results["config"].name, results,
            dict(dynamic_factor=1.45, sling_static_load_te=47.2),
            job.extract_metocean_conditions(data))
        rows.append(decision_)
    assert rows[0].overall_state == rows[1].overall_state
    assert rows[0].overall_state.name == "MARGINAL"
