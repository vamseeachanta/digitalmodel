"""Calculator output through each exporter, and the CLI --plot option (#4912)."""

import json
import re

import matplotlib
import pytest
import yaml

matplotlib.use("Agg")

from digitalmodel.hydrodynamics.passing_ship.calculator import PassingShipCalculator
from digitalmodel.hydrodynamics.passing_ship.cli import main
from digitalmodel.hydrodynamics.passing_ship.exporters import ResultExporter

CONFIG = {
    "moored_vessel": {"length": 180.0, "beam": 32.0, "draft": 11.0, "block_coefficient": 0.60},
    "passing_vessel": {"length": 200.0, "beam": 32.0, "draft": 11.0, "block_coefficient": 0.60},
    "environment": {"water_density": 1025.0},
    "calculation": {
        "lateral_separation": 50.0,
        "passing_velocity": 5.0,
        "stagger_distance": 40.0,
    },
}
WRITERS = ["to_orcaflex_format", "to_aqwa_format", "to_summary_report"]


@pytest.fixture(scope="module")
def config_dir(tmp_path_factory):
    folder = tmp_path_factory.mktemp("configs")
    for name in ("a", "b"):
        (folder / f"{name}.yaml").write_text(yaml.safe_dump(CONFIG))
    return folder


@pytest.fixture(scope="module")
def results(config_dir):
    calculator = PassingShipCalculator.from_config_file(config_dir / "a.yaml")
    rows = [
        calculator.calculate_forces(separation=50.0, stagger=s, velocity=5.0)
        for s in (-60.0, 40.0)
    ]
    # Every component must be non-zero, or a writer that emits zeros would pass.
    assert all(abs(row[k]) > 1.0 for row in rows for k in ("surge", "sway", "yaw"))
    return rows


def test_orcaflex_carries_calculator_values(results, tmp_path):
    path = tmp_path / "forces.json"
    ResultExporter(results).to_orcaflex_format(path)
    history = json.loads(path.read_text())["TimeHistories"]
    assert history["Time"] == [0, 1]
    assert history["SurgeForce"] == [r["surge"] for r in results]
    # OrcaFlex vessel axes have +y port: sway and yaw change sign (#6245).
    assert history["SwayForce"] == [-r["sway"] for r in results]
    assert history["YawMoment"] == [-r["yaw"] for r in results]

    ResultExporter(results[0]).to_orcaflex_format(path)
    history = json.loads(path.read_text())["TimeHistories"]
    assert history["Time"] == [0.0, 1.0]
    assert history["SwayForce"] == [-results[0]["sway"]] * 2


def test_aqwa_carries_calculator_values(results, tmp_path):
    path = tmp_path / "forces.dat"
    ResultExporter(results).to_aqwa_format(path)
    text = path.read_text()
    for card, columns in {
        "FORC": ("surge", "sway", None),
        "MOMT": (None, None, "yaw"),
    }.items():
        lines = [line.split()[1:] for line in text.splitlines() if line.startswith(card)]
        assert len(lines) == len(results)
        for values, row in zip(lines, results):
            # AQWA vessel axes have +y port: sway and yaw change sign (#6245).
            sign = {"surge": 1.0, "sway": -1.0, "yaw": -1.0}
            expected = [sign[k] * row[k] if k else 0.0 for k in columns]
            assert [float(v) for v in values] == pytest.approx(expected, rel=1e-6)
    assert "FY and MZ are negated" in text


def test_summary_carries_calculator_values(results, tmp_path):
    path = tmp_path / "summary.md"
    ResultExporter(results).to_summary_report(path)
    text = path.read_text()
    for label, key in (("Surge Force", "surge"), ("Sway Force", "sway"), ("Yaw Moment", "yaw")):
        written = [float(v) for v in re.findall(rf"- {label}: (\S+) N", text)]
        assert written == pytest.approx([r[key] for r in results], abs=0.005)
        low, high = re.search(rf"\| {label} \([^)]*\) \| (\S+) \| (\S+) \|", text).groups()
        assert [float(low), float(high)] == pytest.approx(sorted(r[key] for r in results), abs=0.005)


@pytest.mark.parametrize("writer", WRITERS)
def test_long_key_names_give_the_same_file(results, tmp_path, writer):
    long_names = [
        {"surge_force": r["surge"], "sway_force": r["sway"], "yaw_moment": r["yaw"]} for r in results
    ]
    texts = []
    for name, rows in (("short", results), ("long", long_names)):
        exporter = ResultExporter(rows)
        exporter.timestamp = "fixed"
        getattr(exporter, writer)(tmp_path / name)
        texts.append((tmp_path / name).read_text())
    assert texts[0] == texts[1]


@pytest.mark.parametrize("writer", WRITERS)
@pytest.mark.parametrize(
    ("change", "error"),
    [
        (lambda r: r.pop("sway"), KeyError),
        (lambda r: r.update(yaw=float("nan")), ValueError),
        (lambda r: r.update(surge_force=r["surge"] + 1.0), ValueError),
    ],
    ids=["missing", "not finite", "keys disagree"],
)
def test_bad_component_raises_and_writes_nothing(results, tmp_path, writer, change, error):
    bad = dict(results[1])
    change(bad)
    path = tmp_path / "out"
    with pytest.raises(error):
        getattr(ResultExporter([results[0], bad]), writer)(path)
    assert not path.exists()


SIGNATURE = {"png": b"\x89PNG", "pdf": b"%PDF", "svg": b"<?xml"}


@pytest.mark.parametrize("plot_format", SIGNATURE)
def test_plot_stagger_sweep(config_dir, tmp_path, monkeypatch, plot_format):
    monkeypatch.setattr(
        "sys.argv",
        ["cli", "--config", str(config_dir / "a.yaml"), "--stagger-range=-100,100,50",
         "--plot", "--plot-format", plot_format, "-o", str(tmp_path)],
    )
    assert main() == 0
    assert (tmp_path / f"forces.{plot_format}").read_bytes().startswith(SIGNATURE[plot_format])


@pytest.mark.parametrize("batch", [False, True], ids=["single", "batch"])
def test_plot_single_positions(config_dir, tmp_path, monkeypatch, batch):
    source = ["--batch", "-d", str(config_dir)] if batch else ["--config", str(config_dir / "a.yaml")]
    monkeypatch.setattr("sys.argv", ["cli", *source, "--plot", "-o", str(tmp_path)])
    assert main() == 0
    assert (tmp_path / "comparison.png").read_bytes().startswith(SIGNATURE["png"])


def test_plot_shows_calculated_forces(results, monkeypatch, tmp_path):
    from digitalmodel.hydrodynamics.passing_ship import cli

    figures = []
    monkeypatch.setattr("matplotlib.pyplot.close", figures.append)
    rows = [{**r, "stagger_distance": s} for r, s in zip(results, (-60.0, 40.0))]
    cli.plot_results({"multiple": True, "results": rows}, tmp_path)
    cli.plot_results({"a": results[0], "b": results[1]}, tmp_path)
    sweep, bars = figures
    for axis, key in zip(sweep.axes, ("surge", "sway", "yaw")):
        assert list(axis.lines[0].get_xdata()) == [-60.0, 40.0]
        assert axis.lines[0].get_ydata() == pytest.approx([r[key] / 1e6 for r in results])
    for axis, key in zip(bars.axes, ("surge", "sway", "yaw")):
        assert [b.get_height() for b in axis.patches] == pytest.approx([r[key] / 1e6 for r in results])
