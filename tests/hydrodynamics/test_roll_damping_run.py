"""End-to-end prescribed-period calculations, independent of any private data."""

import csv
import math
from pathlib import Path

import pytest
import yaml

from digitalmodel.hydrodynamics import roll_damping_components as rc
from digitalmodel.hydrodynamics.roll_damping_run import main, run

EXAMPLES = Path(__file__).resolve().parents[2] / "examples/hydrodynamics/roll_damping"


@pytest.mark.parametrize("kind", ["barge", "ship"])
def test_example_writes_repeatable_component_table(tmp_path, monkeypatch, kind):
    def unexpected(*args, **kwargs):
        pytest.fail("solver radiation must never be recomputed or speed corrected")

    monkeypatch.setattr(rc, "wave_damping_forward_speed", unexpected)
    source = EXAMPLES / f"{kind}_components.yaml"
    case = yaml.safe_load(source.read_text())
    out = tmp_path / "components.csv"
    args = [str(source), "--out", str(out)]
    assert main(args) == 0
    first = out.read_bytes()
    assert main(args) == 0
    assert out.read_bytes() == first
    with out.open(newline="") as stream:
        rows = list(csv.DictReader(stream))
    assert [r["component"] for r in rows] == [
        "friction",
        "eddy",
        "lift",
        "wave",
        "bilge_keel_normal",
        "bilge_keel_hull_pressure",
        "total",
    ]
    damping = {r["component"]: float(r["damping_Nm_s_per_rad"]) for r in rows}
    critical = 2 * math.sqrt(
        case["stiffness"] * (case["inertia"] + case["added_inertia"])
    )
    for r in rows:
        assert float(r["roll_period_s"]) == case["roll_period_s"]
        assert float(r["roll_amplitude_deg"]) == case["roll_amplitude_deg"]
        assert float(r["critical_Nm_s_per_rad"]) == pytest.approx(critical)
        assert float(r["percent_critical"]) == pytest.approx(
            100 * damping[r["component"]] / critical
        )
    assert damping["wave"] == case["wave_damping"]
    total_pct = next(float(r["percent_critical"]) for r in rows if r["component"] == "total")
    assert total_pct == pytest.approx(
        {"ship": 2.9066, "barge": 8.9042}[kind], abs=0.00005
    )
    assert not any(r["flags"] for r in rows)
    assert damping.pop("total") == pytest.approx(sum(damping.values()))
    if kind == "barge":
        # Chakrabarti (2001), eq. 35 p. 924, evaluated off resonance.
        phi = math.radians(case["roll_amplitude_deg"])
        omega = math.tau / case["roll_period_s"]
        expected = (2 / math.pi) * 1025 * 100 * 5**4 * 10.4 * 10.96 * phi * omega
        assert damping["eddy"] == pytest.approx(expected)
        assert damping["lift"] == damping["bilge_keel_normal"] == 0
    else:
        assert min(damping.values()) > 0


def test_default_csv_and_domain_flags(tmp_path):
    case = yaml.safe_load((EXAMPLES / "barge_components.yaml").read_text())
    case.update(roll_amplitude_deg=15, bilge_radius=0.5)
    source = tmp_path / "angle.yaml"
    source.write_text(yaml.safe_dump(case))
    assert main([str(source)]) == 0
    output = source.with_suffix(".csv").read_text()
    assert rc.FLAG_AMPLITUDE_ABOVE_PAPER_EXAMPLES in output
    assert rc.FLAG_EQ35_WITH_ROUNDED_BILGE in output


@pytest.mark.parametrize(
    "change",
    [
        {"roll_period_s": 0},
        {"roll_amplitude_deg": 45},
        {"inertia": True},
        {"added_inertia": -2.0e9},
        {"wave_damping": float("nan")},
        {"wave_damping": -1},
        {"hull_type": "ship"},
        {"sections": []},
        {"wrong_angle": 8},
        {"bilge_keel_length": 10},
    ],
)
def test_invalid_yaml_values_do_not_write_results(tmp_path, change):
    case = yaml.safe_load((EXAMPLES / "barge_components.yaml").read_text())
    source, out = tmp_path / "bad.yaml", tmp_path / "bad.csv"
    source.write_text(yaml.safe_dump(case | change))
    with pytest.raises(ValueError):
        run(source, out)
    assert not out.exists()


def test_radiation_must_be_explicit_and_unique(tmp_path):
    case = yaml.safe_load((EXAMPLES / "ship_components.yaml").read_text())
    del case["wave_damping"]
    source = tmp_path / "bad.yaml"
    for extra in ("", "wave_damping: 0\nwave_damping: 1\n"):
        source.write_text(yaml.safe_dump(case) + extra)
        with pytest.raises(ValueError, match="wave_damping"):
            run(source, tmp_path / "bad.csv")


def test_signed_hull_pressure_survives_csv(tmp_path):
    case = yaml.safe_load((EXAMPLES / "barge_components.yaml").read_text())
    case.update(
        beam=5,
        draft=8,
        kg=1,
        bilge_radius=1.75,
        bilge_keel_breadth=0.4,
        bilge_keel_length=20,
    )
    source, output = tmp_path / "signed.yaml", tmp_path / "signed.csv"
    source.write_text(yaml.safe_dump(case))
    parts = run(source, output)
    with output.open(newline="") as stream:
        pct = {
            row["component"]: float(row["percent_critical"])
            for row in csv.DictReader(stream)
        }
    assert pct["bilge_keel_hull_pressure"] < 0 < parts.bilge_keel
    total = pct.pop("total")
    assert total == pytest.approx(sum(pct.values()))


def test_refuse_to_overwrite_input(tmp_path):
    source = tmp_path / "input.yaml"
    source.write_text("hull_type: ship")
    with pytest.raises(ValueError, match="paths"):
        run(source, source)
    assert source.read_text() == "hull_type: ship"


def test_csv_cannot_overwrite_hard_linked_source(tmp_path):
    content = (EXAMPLES / "barge_components.yaml").read_bytes()
    source = tmp_path / "case.yaml"
    source.write_bytes(content)
    out = tmp_path / "case.csv"
    out.hardlink_to(source)
    with pytest.raises(ValueError, match="paths must differ"):
        run(source, out)
    assert source.read_bytes() == content
