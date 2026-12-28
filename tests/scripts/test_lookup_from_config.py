"""End-to-end checks against hand cases in tests/contracts/mcp_ported_functions.yaml."""

import datetime
import hashlib
import json
from pathlib import Path

import numpy as np
import pytest
import yaml
from PIL import Image, ImageColor

from digitalmodel.lookup import lookup, read_csv
from scripts.reusable import lookup_from_config as builder

EXAMPLES = Path(__file__).resolve().parents[2] / "examples/lookup"
SEISMIC = EXAMPLES / "seismic_force.yaml"
STRESS = EXAMPLES / "plane_stress.yaml"


def read(path):
    return json.loads(path.read_text(encoding="utf-8"))


@pytest.mark.parametrize(
    ("example", "highlight"),
    [
        pytest.param(SEISMIC, "#732877", id="seismic-case-change"),
        pytest.param(STRESS, "#c35d00", id="stress-nonlinearity"),
    ],
)
def test_native_chart_png(tmp_path, example, highlight):
    out = tmp_path / "lookup"
    assert builder.main([str(example), "--out", str(out)]) == 0
    with Image.open(out / "chart.png") as image:
        assert image.format == "PNG"
        assert image.size == (1200, 576)  # 10 by 4.8 inches at 120 dpi
        rgb = image.convert("RGB")

    # Exclude the colour bar and legend so only plotted points can satisfy these.
    nodes = rgb.crop((0, 0, 560, 500)).getdata()
    probes = rgb.crop((660, 0, 1200, 500)).getdata()
    assert ImageColor.getrgb("#440154") in nodes  # viridis minimum
    assert ImageColor.getrgb("#fde725") in nodes  # viridis maximum
    assert ImageColor.getrgb("#bccbd5") in probes  # checked midpoints
    assert ImageColor.getrgb(highlight) in probes


def test_seismic_case_boundary_dry_and_repeat(tmp_path):
    out = tmp_path / "lookup"
    args = [str(SEISMIC), "--out", str(out)]
    assert builder.main(args + ["--dry"]) == 0
    assert not out.exists()
    assert builder.main(args) == 0
    table = read_csv(out / "table.csv")
    assert len(table) == 121
    assert table.meta["units"]["fp_kn"] == "kN"
    assert table.fixed["h_m"] == 10
    # ASCE 7-16 Eq. 13.3-1, 0.4 * 2.5 * 100 / (6 / 1.5) * (1 + 2 * 5 / 10).
    assert lookup(table, {"wp_kn": 100, "z_m": 5}).values["fp_kn"] == 50
    boundary = lookup(table, {"wp_kn": 100, "z_m": 3.5})
    assert not boundary.trusted and boundary.flag_boundary == ["governing"]
    probes = read(out / "probes.json")
    assert any(
        p["point"] == {"wp_kn": 100, "z_m": 3.5} and p["flag_boundary"] == ["governing"]
        for p in probes
    )
    summary = read(out / "summary.json")
    assert summary["interpolation"]["flag_changes"] == 21
    assert summary["interpolation"]["probes"] == 320
    assert (out / "chart.png").read_bytes().startswith(b"\x89PNG")
    for name, digest in summary["sha256"].items():
        assert hashlib.sha256((out / name).read_bytes()).hexdigest() == digest
    before = {p.name: p.read_bytes() for p in out.iterdir()}
    assert builder.main(args) == 0
    assert {p.name: p.read_bytes() for p in out.iterdir()} == before


def test_three_axes_and_independent_midpoint_error(tmp_path):
    out = tmp_path / "stress"
    assert builder.main([str(STRESS), "--out", str(out)]) == 0
    table = read_csv(out / "table.csv")
    assert len(table) == 405
    # Strength of Materials Sec. 12.3, centre 50 + radius sqrt(30**2 + 40**2).
    point = {"sigma_x_mpa": 80, "sigma_y_mpa": 20, "tau_xy_mpa": 40}
    assert lookup(table, point).values["sigma_1_mpa"] == 100
    mid = dict(point, tau_xy_mpa=42.5)
    probes = read(out / "probes.json")
    probe = next(p for p in probes if p["point"] == mid)
    exact = 50 + (30**2 + 42.5**2) ** 0.5
    linear = (100 + 50 + (30**2 + 45**2) ** 0.5) / 2
    assert probe["direct"]["sigma_1_mpa"] == pytest.approx(exact)
    assert probe["abs_error"] == pytest.approx(linear - exact)
    stats = table.meta["interpolation"]
    assert stats["probes"] == len(probes) == 1300
    assert stats["nonlinear"] == sum(p["nonlinear"] for p in probes) > 0
    assert stats["max_abs_error_within_regime"] == max(p["abs_error"] for p in probes)
    assert stats["max_abs_error_within_regime"] <= table.meta["limits"]["max_abs_error"]


@pytest.mark.parametrize(
    ("old", "new", "message"),
    [
        ("wp_kn: kN", "wp_kn: ''", "wp_kn"),
        ("sds: 1.0", "sds: .nan", "sds"),
        ("min: 0", "min: false", "z_m"),
        ("count: 11", "count: 1", "count"),
        ("max_cells: 150", "max_cells: 100", "max_cells"),
        (
            "max_cells: 150",
            "max_cells: 150, valid_max: 10",
            "outside the declared valid range",
        ),
        ("ip: 1.5", "ip: 2", "ip"),
        ("ip: 1.5", "ip: 1, ip: 1.5", "unique"),
        ("ip: 1.5, ", "", "ip"),
        ("[governing]", "[missing]", "missing"),
        (
            "digitalmodel.structural.equipment_support.nonstructural_seismic_force",
            "os.system",
            "digitalmodel",
        ),
        ("nonstructural_seismic_force", "unknown", "contracts"),
        ("sds: 1.0", "sds: !!python/name:builtins.print ''", "constructor"),
        # YAML 1.1 would silently read these as 750, 36000, 40, 16 and 10.
        ("h_m: 10", "h_m: 12:30", "ambiguous YAML number '12:30'"),
        ("h_m: 10", "h_m: 10:00:00", "ambiguous YAML number"),
        ("min: 50", "min: 050", "ambiguous YAML number '050'"),
        ("h_m: 10", "h_m: 0x10", "ambiguous YAML number"),
        ("h_m: 10", "h_m: 1_0", "ambiguous YAML number"),
        ("sds: 1.0", "sds: 1:0.5", "ambiguous YAML number"),
        ("sds: 1.0", "sds: 1_0.5", "ambiguous YAML number"),
        ("h_m: 10", "h_m: 09:30", "h_m"),
    ],
)
def test_bad_config_writes_nothing(tmp_path, capsys, old, new, message):
    config = tmp_path / "bad.yaml"
    config.write_text(
        SEISMIC.read_text(encoding="utf-8").replace(old, new), encoding="utf-8"
    )
    out = tmp_path / "out"
    with pytest.raises(SystemExit) as error:
        builder.main([str(config), "--out", str(out)])
    assert error.value.code != 0
    assert message in capsys.readouterr().err
    assert not out.exists()


def test_error_limit_failure_preserves_destination(tmp_path, capsys):
    cfg = yaml.safe_load(STRESS.read_text(encoding="utf-8"))
    cfg["limits"]["max_abs_error"] = 0
    path = tmp_path / "strict.yaml"
    path.write_text(yaml.safe_dump(cfg), encoding="utf-8")
    out = tmp_path / "result"
    out.mkdir()
    old = out / "table.csv"
    old.write_bytes(b"original")
    with pytest.raises(SystemExit):
        builder.main([str(path), "--out", str(out)])
    assert "exceeds max_abs_error" in capsys.readouterr().err
    assert list(out.iterdir()) == [old] and old.read_bytes() == b"original"


@pytest.mark.parametrize("allowed", [np.ma.masked, np.timedelta64(1, "s"), "bad path"])
def test_build_refuses_invalid_allow_function_even_for_public_case(allowed):
    cfg = yaml.safe_load(SEISMIC.read_text(encoding="utf-8"))
    with pytest.raises(ValueError, match="--allow-function"):
        builder.build(cfg, allowed)


@pytest.mark.parametrize("max_abs_error", [0.15, 100])
def test_uniform_corner_flag_contradicted_by_probe_aborts_build(
    tmp_path, capsys, max_abs_error
):
    # Bending gives 200 MPa. Both force endpoints add 100 MPa, so all
    # corners fail. At zero force the direct stress passes even at 0.72 * 350.
    function = "digitalmodel.installation.pipelay.stress.smys_stress_check"
    config = tmp_path / "overbend.yaml"
    config.write_text(
        f"""function: {function}
source: Synthetic overbend
fixed:
  outer_diameter: 400
  bend_radius: 200000
  youngs_modulus: 200000
  allowable_fraction: 0.72
  steel_area: 10000
axes:
  axial_force: {{min: -1000000, max: 1000000, count: 2}}
  smys: {{min: 350, max: 360, count: 2}}
output: longitudinal_stress
flags: [passes]
units:
  outer_diameter: mm
  bend_radius: mm
  youngs_modulus: MPa
  allowable_fraction: '-'
  steel_area: mm2
  axial_force: N
  smys: MPa
  longitudinal_stress: MPa
limits: {{max_cells: 4, nonlinear_abs: 0.05, max_abs_error: {max_abs_error}}}
""",
        encoding="utf-8",
    )
    out = tmp_path / "out"
    with pytest.raises(SystemExit) as error:
        builder.main([str(config), "--allow-function", function, "--out", str(out)])
    assert error.value.code != 0
    message = capsys.readouterr().err
    assert "axial_force" in message
    assert "direct passes=True contradicts uniform corner value False" in message
    assert not out.exists()


def test_scalar_return_and_explicit_fixed_inputs():
    # Hyperbolic decline, hand case in tests/contracts/mcp_ported_functions.yaml.
    cfg = {
        "function": "digitalmodel.production_engineering.marginal_well_economics.monthly_rate",
        "source": "Synthetic production decline at one year",
        "axes": {
            "initial_rate": {"min": 500, "max": 1000, "count": 2},
            "decline_rate_per_yr": {"min": 0.39, "max": 0.4, "count": 2},
        },
        "fixed": {"b_factor": 0.5, "month": 12},
        "output": "value",
        "flags": [],
        "units": {
            "initial_rate": "bopd",
            "decline_rate_per_yr": "1/yr",
            "b_factor": "-",
            "month": "months",
            "value": "bopd",
        },
        "limits": {"max_cells": 4, "nonlinear_abs": 0.001, "max_abs_error": 0.1},
    }
    table, _ = builder.build(cfg)
    assert table.row_at((1, 1))["value"] == pytest.approx(1000 / 1.44)


def test_refuse_unrelated_files(tmp_path):
    sentinel = tmp_path / "chart.png"
    sentinel.write_bytes(b"original")
    with pytest.raises(SystemExit):
        builder.main([str(SEISMIC), "--out", str(tmp_path)])
    assert list(tmp_path.iterdir()) == [sentinel]
    assert sentinel.read_bytes() == b"original"


@pytest.mark.parametrize(
    ("text", "value"),
    [
        ("0", 0),
        ("-3", -3),
        ("+2", 2),
        ("10", 10),
        ("1.0", 1.0),
        (".5", 0.5),
        ("-1.5e+3", -1500.0),
        ("2.", 2.0),
        ("007.5", 7.5),
    ],
)
def test_plain_decimal_numbers_still_load(text, value):
    loaded = yaml.load(f"x: {text}", Loader=builder.ConfigLoader)["x"]
    assert loaded == value and type(loaded) is type(value)


@pytest.mark.parametrize(
    "value",
    [
        True,
        np.bool_(False),
        None,
        float("nan"),
        np.float32("inf"),
        1j,
        np.timedelta64(5, "s"),
        np.datetime64("2026-01-01"),
        "10",
        datetime.date(2026, 1, 1),
        datetime.timedelta(seconds=5),
        np.ma.masked,
    ],
)
def test_number_refuses_non_real_values(value):
    with pytest.raises((TypeError, ValueError), match="h_m"):
        builder.number(value, "h_m")


def test_number_accepts_numpy_scalars():
    assert builder.number(np.int32(10), "h_m") == 10.0
    assert builder.number(np.float32(2.5), "h_m") == 2.5


def test_numpy_inputs_reach_calculation_and_saved_metadata(tmp_path):
    cfg = yaml.safe_load(SEISMIC.read_text(encoding="utf-8"))
    cfg["fixed"]["h_m"] = np.int32(10)
    cfg["axes"]["wp_kn"]["min"] = np.int32(50)
    cfg["limits"]["valid_min"] = np.float32(0)
    table, probes = builder.build(cfg)
    out = tmp_path / "lookup"
    builder.publish(table, probes, out)
    saved = read_csv(out / "table.csv")
    assert saved.fixed["h_m"] == 10
    assert saved.meta["axes"]["wp_kn"]["min"] == 50
    assert saved.meta["limits"]["valid_min"] == 0
    assert lookup(saved, {"wp_kn": 100, "z_m": 5}).values["fp_kn"] == 50
    assert isinstance(cfg["fixed"]["h_m"], np.int32)
