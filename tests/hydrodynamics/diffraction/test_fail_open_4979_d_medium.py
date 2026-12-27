"""Fail-closed regressions for the MEDIUM findings D1-06 to D2-23 of issue #4979.

Each test reproduces one finding with a small synthetic input and asserts that
the analysis refuses or flags it. No licensed solver is used.
"""

from __future__ import annotations

import json
import math
from dataclasses import replace
from types import SimpleNamespace as NS

import numpy as np
import pytest
import yaml

from digitalmodel.hydrodynamics.diffraction import benchmark_rao_summary as summary
from digitalmodel.hydrodynamics.diffraction import wamit_l00_validation as l00
from digitalmodel.hydrodynamics.diffraction.analytical_cylinder import (
    CylinderGeometry,
    heave_added_mass_damping,
)
from digitalmodel.hydrodynamics.diffraction.aqwa_batch_runner import (
    AQWABatchConfig,
    AQWABatchJobConfig,
    AQWABatchRunner,
)
from digitalmodel.hydrodynamics.diffraction.aqwa_converter import AQWAConverter
from digitalmodel.hydrodynamics.diffraction.aqwa_deck_basis import read_aqwa_basis
from digitalmodel.hydrodynamics.diffraction.aqwa_result_extractor import (
    AQWAResultExtractor,
)
from digitalmodel.hydrodynamics.diffraction.aqwa_runner import (
    AQWARunner,
    AQWARunResult,
    AQWARunStatus,
)
from digitalmodel.hydrodynamics.diffraction.batch_processor import (
    BatchConfiguration,
    BatchProcessor,
)
from digitalmodel.hydrodynamics.diffraction.input_schemas import (
    EnvironmentSpec,
    HeadingRangeSpec,
    VesselGeometry,
    VesselInertia,
    WaveHeadingSpec,
)
from digitalmodel.hydrodynamics.diffraction.orcaflex_exporter import OrcaFlexExporter
from digitalmodel.hydrodynamics.diffraction.orcawave_runner import (
    OrcaWaveRunner,
    RunResult,
    RunStatus,
)
from digitalmodel.hydrodynamics.diffraction.orcawave_to_orcaflex import (
    convert_orcawave_xlsx_to_orcaflex,
    rao_data_to_diffraction_results,
)
from digitalmodel.hydrodynamics.diffraction.output_validator import OutputValidator
from digitalmodel.hydrodynamics.diffraction.postprocess import (
    postprocess_diffraction_run,
)
from digitalmodel.hydrodynamics.diffraction.qtf_free_surface import wavelength_range
from digitalmodel.hydrodynamics.diffraction.result_extractor import ResultExtractor
from digitalmodel.hydrodynamics.diffraction.vessel_deck_builder import (
    _inertia_for,
    build_deck,
)
from digitalmodel.hydrodynamics.diffraction.wamit_reference_loader import (
    WamitReferenceLoader,
)
from digitalmodel.hydrodynamics.models import RAOData
from digitalmodel.marine_ops.vessel_db.loader import Record

from .test_fail_open_pro05_d1 import FREQS, _lis_text
from .test_fail_open_pro05_d2 import _results

NAN, INF = math.nan, math.inf


# ---- D1-06 / D2-15: water depth ----


def _aqwa_run(tmp_path, **kwargs):
    (tmp_path / "case.LIS").write_text(_lis_text())
    return AQWARunResult(
        status=AQWARunStatus.COMPLETED, output_dir=tmp_path, spec_name="case", **kwargs
    )


@pytest.mark.parametrize("depth", [None, 0.0, -50.0, NAN])
def test_d1_06_unknown_water_depth_is_not_extracted_as_zero(tmp_path, depth):
    out = AQWAResultExtractor(water_depth=depth).extract(_aqwa_run(tmp_path))
    assert not out.success and out.results is None
    assert "water depth" in out.error_message.lower()


def test_d1_06_batch_extraction_uses_the_depth_of_the_spec(tmp_path):
    runner = AQWABatchRunner(AQWABatchConfig(jobs=[]))
    run = _aqwa_run(tmp_path, water_depth=80.0)
    job = AQWABatchJobConfig(spec_path=tmp_path / "spec.yml")
    assert runner._extract_results(run, job).water_depth == 80.0
    job = AQWABatchJobConfig(spec_path=tmp_path / "spec.yml", water_depth_override=60.0)
    assert runner._extract_results(run, job).water_depth == 60.0


@pytest.mark.parametrize("runner", [AQWARunner, OrcaWaveRunner])
def test_d2_15_infinite_depth_is_infinite_and_missing_depth_raises(runner):
    def spec(depth):
        return NS(environment=NS(water_depth=depth))

    assert runner._spec_water_depth(spec("infinite")) == INF
    assert runner._spec_water_depth(spec(30)) == 30.0
    for bad in (NS(), spec(None), spec("unknown"), spec(0.0), spec(NAN)):
        with pytest.raises(ValueError, match="water depth"):
            runner._spec_water_depth(bad)


def test_d2_15_orcawave_extractor_refuses_an_unknown_depth(tmp_path):
    run = RunResult(status=RunStatus.COMPLETED, output_dir=tmp_path)
    (tmp_path / "case.sim").write_text("")
    out = ResultExtractor().extract(run)
    assert not out.success and "water depth" in out.error_message.lower()
    run.water_depth = 45.0
    assert ResultExtractor()._extract_water_depth(run) == 45.0


def _rao():
    shape = (3, 2, 6)
    return RAOData(
        np.array([0.3, 0.6, 0.9]), np.array([0.0, 90.0]), np.ones(shape), np.zeros(shape)
    )


def test_d2_15_workbook_bridge_has_no_default_depth(tmp_path):
    with pytest.raises(ValueError, match="water depth"):
        rao_data_to_diffraction_results(_rao())
    with pytest.raises(ValueError, match="water depth"):
        convert_orcawave_xlsx_to_orcaflex(tmp_path / "absent.xlsx", tmp_path)
    assert rao_data_to_diffraction_results(_rao(), water_depth=30.0).water_depth == 30.0


@pytest.mark.parametrize("depth", [0.0, NAN, None])
def test_d2_15_vessel_type_export_refuses_an_unknown_depth(tmp_path, depth):
    results = _results()
    results.water_depth = depth
    with pytest.raises(ValueError, match="water depth"):
        OrcaFlexExporter(results, tmp_path).export_vessel_type()


def test_d2_15_vessel_type_export_names_deep_water(tmp_path):
    results = _results()
    results.water_depth = INF
    path = OrcaFlexExporter(results, tmp_path).export_vessel_type()
    assert yaml.safe_load(path.read_text())["VesselType"]["WaterDepth"] == "infinite"


# ---- D1-11: input schema ----


def _inertia(**change):
    data = dict(mass=1e6, centre_of_gravity=[0, 0, 0], radii_of_gyration=[10, 20, 20])
    return VesselInertia(**{**data, **change})


@pytest.mark.parametrize(
    "build",
    [
        lambda: EnvironmentSpec(water_depth=NAN),
        lambda: _inertia(mass=INF),
        lambda: _inertia(centre_of_gravity=[0, 0, NAN]),
        lambda: _inertia(radii_of_gyration=[-10, 20, 20]),
        lambda: _inertia(radii_of_gyration=[10, NAN, 20]),
        lambda: _inertia(radii_of_gyration=[10, 20, 0]),
        lambda: _inertia(mode="free_floating", cog_z=NAN),
        lambda: VesselGeometry(mesh_file="a.gdf", waterline_z=NAN),
        lambda: VesselGeometry(mesh_file="a.gdf", reference_point=[0, INF, 0]),
        lambda: WaveHeadingSpec(values=[NAN, 0]),
        lambda: WaveHeadingSpec(values=[]),
        lambda: HeadingRangeSpec(start=0, end=INF),
        lambda: HeadingRangeSpec(start=180, end=0),
    ],
)
def test_d1_11_schema_refuses_unphysical_input(build):
    with pytest.raises(ValueError):
        build()


def test_d1_11_infinite_depth_number_is_deep_water():
    assert EnvironmentSpec(water_depth=INF).water_depth == "infinite"


# ---- D1-12: analytical cylinder ----


@pytest.mark.parametrize("dims", [(NAN, 5, 50), (10, NAN, 50), (10, 5, NAN), (10, 5, INF)])
def test_d1_12_cylinder_refuses_nonfinite_dimensions(dims):
    with pytest.raises(ValueError, match="radius|draft|water_depth"):
        CylinderGeometry(*dims)


@pytest.mark.parametrize("name", ["water_density", "gravity", "omega"])
@pytest.mark.parametrize("value", [-1025.0, 0.0, NAN, INF])
def test_d1_12_cylinder_refuses_unphysical_constants(name, value):
    inputs = {"omega": 1.0, "geometry": CylinderGeometry(10, 5, 50), name: value}
    with pytest.raises(ValueError, match=name):
        heave_added_mass_damping(**inputs)


# ---- D1-13: benchmark summary tables ----


def _solver(heading, peak, phase):
    """One heading; the peak response is at the second frequency."""
    component = NS(
        headings=NS(values=np.array([heading]), count=1),
        frequencies=NS(periods=np.array([20.0, 10.0])),
        magnitude=np.array([[0.1], [peak]]),
        phase=np.array([[0.0], [phase]]),
    )
    dofs = ("surge", "sway", "heave", "roll", "pitch", "yaw")
    return NS(raos=NS(**dict.fromkeys(dofs, component)))


def _second_row(a, b, quantity):
    table = getattr(summary, f"compute_{quantity}_summary")({"A": a, "B": b}, ["A", "B"], None)
    return table[0]["rows"][1]


def test_d1_13_non_integer_heading_shows_the_real_difference():
    a, b = _solver(22.5, 1.0, 10.0), _solver(22.5, 3.0, 170.0)
    row = _second_row(a, b, "amplitude")
    assert (row["heading"], row["diff_pct"]) == ("22.5", "200.0")
    assert _second_row(a, b, "phase")["phase_diff"] == "160.0"


def test_d1_13_phase_difference_is_wrapped():
    row = _second_row(_solver(0.0, 1.0, 179.0), _solver(0.0, 1.0, -179.0), "phase")
    assert row["phase_diff"] == "2.0"


def test_d1_13_missing_reference_is_unavailable():
    a, b = _solver(0.0, 1.0, 10.0), _solver(90.0, 1.0, 10.0)
    assert _second_row(a, b, "amplitude")["diff_pct"] == "unavailable"
    assert _second_row(a, b, "phase")["phase_diff"] == "unavailable"
    a = _solver(0.0, NAN, 10.0)
    assert _second_row(a, _solver(0.0, 1.0, 10.0), "amplitude")["diff_pct"] == "unavailable"


# ---- D1-15 / D2-18: a failed validation is not exported ----


def test_d1_15_batch_processor_fails_and_does_not_export(tmp_path, monkeypatch):
    config = BatchConfiguration(
        vessel_name="v", source_type="aqwa", source_path=tmp_path, water_depth=100.0,
        output_dir=tmp_path / "out", export_formats=["all"], validate=True,
    )
    processor = BatchProcessor([config])
    monkeypatch.setattr(processor, "_process_aqwa", lambda c: _results(mag_fill=NAN))
    result = processor.process_configuration(config)
    assert result.validation_status == "FAIL" and result.status == "error"
    assert "validation" in result.error_message.lower()
    assert not result.output_files
    assert [p.name for p in config.output_dir.iterdir()] == ["v_validation.json"]


def test_d2_18_postprocess_withholds_exports_on_fail(tmp_path):
    results = _results()
    for matrix in results.damping.matrices:
        matrix.matrix[2, 2] = -1e6
    (tmp_path / "diffraction_results.json").write_text(json.dumps(results.to_dict()))
    out = postprocess_diffraction_run(tmp_path, tmp_path / "out", make_plots=False)
    assert out.validation_status == "FAIL" and out.exports == {}
    assert not list((tmp_path / "out").glob("*.yml")) + list((tmp_path / "out").glob("*.csv"))
    index = json.loads(out.index.read_text())
    assert index["exports"] == {} and "FAIL" in index["exports_withheld"]


# ---- D1-16: AQWA converter ----


def _aqwa_data():
    f = np.array(FREQS)
    grid = {"magnitude": np.ones((3, 1)), "phase": np.zeros((3, 1))}
    raos = {d: dict(grid) for d in ("surge", "sway", "heave", "roll", "pitch", "yaw")}
    matrices = {"frequencies": f, "matrices": [np.eye(6)] * 3}
    return {
        "rao_data": {"frequencies": f, "headings": np.array([0.0]), **raos},
        "added_mass_data": matrices,
        "damping_data": dict(matrices),
    }


def _convert(tmp_path, depth=100.0, **change):
    (tmp_path / "v.LIS").write_text(_lis_text())
    return AQWAConverter(tmp_path, "v").convert_to_unified_schema(
        depth, **{**_aqwa_data(), **change}
    )


def test_d1_16_complete_pre_extracted_data_are_accepted(tmp_path):
    results = _convert(tmp_path)
    assert len(results.added_mass.matrices) == 3
    assert "M24/M42" in results.notes


@pytest.mark.parametrize("key", ["added_mass_data", "damping_data"])
@pytest.mark.parametrize(
    "matrices", [[np.eye(6)] * 2, [np.eye(6)] * 2 + [np.eye(6) * NAN], [np.eye(3)] * 3]
)
def test_d1_16_incomplete_matrices_are_refused(tmp_path, key, matrices):
    data = {"frequencies": np.array(FREQS), "matrices": matrices}
    with pytest.raises(ValueError, match="matri"):
        _convert(tmp_path, **{key: data})


def test_d1_16_incomplete_raos_are_refused(tmp_path):
    raos = _aqwa_data()["rao_data"]
    with pytest.raises(ValueError, match="yaw"):
        _convert(tmp_path, rao_data={k: v for k, v in raos.items() if k != "yaw"})
    short = {"magnitude": np.ones((2, 1)), "phase": np.zeros((2, 1))}
    with pytest.raises(ValueError, match="heave"):
        _convert(tmp_path, rao_data={**raos, "heave": short})


def test_d1_16_parsed_gaps_are_refused(tmp_path, monkeypatch):
    (tmp_path / "v.LIS").write_text(_lis_text())
    from digitalmodel.hydrodynamics.diffraction import aqwa_converter as module

    parsed = module.parse_listing_with_deck(tmp_path / "v.LIS", None)
    for name in ("raos", "added_mass", "damping"):
        gap = dict(parsed[name])
        gap.pop(next(iter(gap)))
        monkeypatch.setattr(
            module, "parse_listing_with_deck",
            lambda *a, _d={**parsed, name: gap}, **k: dict(_d),
        )
        with pytest.raises(ValueError, match="missing"):
            AQWAConverter(tmp_path, "v").convert_to_unified_schema(100.0)


@pytest.mark.parametrize("depth", [None, 0.0, -1.0, NAN])
def test_d1_16_water_depth_is_checked(tmp_path, depth):
    with pytest.raises(ValueError, match="water depth"):
        _convert(tmp_path, depth=depth)


# ---- D1-17: AQWA deck read-back ----


def _fidp(mode, values):
    row = "".join(f"{v:10.3e}" if isinstance(v, float) else f"{v:>10}" for v in values)
    return f"{'':5}1FIDP{mode:10d}{row}"


def test_d1_17_absent_and_unreadable_matrix_rows_are_named(tmp_path):
    deck = tmp_path / "a.dat"
    deck.write_text(
        "\n".join([
            "          FDR1",
            _fidp(3, [0.0, 0.0, 5.0, 0.0, 0.0, 0.0]),
            _fidp(4, [0.0, 0.0, 0.0, "bad", 0.0, 0.0]),
            " END",
        ])
    )
    basis = read_aqwa_basis(deck)
    assert basis.additional_damping[2][2] == 5.0
    notes = " ".join(basis.warnings)
    assert "FIDP" in notes and "1, 2, 4, 5, 6" in notes
    assert "could not be read" in notes


# ---- D2-19: second-order frequency limits ----


@pytest.mark.parametrize(
    "limits",
    [
        {"max_frequency": NAN},
        {"min_frequency": NAN},
        {"min_frequency": -1.0},
        {"min_frequency": 5.0, "max_frequency": 1.0},
        {"min_frequency": 50.0},
    ],
)
def test_d2_19_limits_that_drop_every_pair_are_refused(limits):
    with pytest.raises(ValueError, match="frequency"):
        wavelength_range([0.3, 0.6, 1.0, 1.5], INF, "sum", **limits)


def test_d2_19_valid_limits_are_unchanged():
    # omega = 3 rad/s: 2 pi g / omega^2 = 6.846 m
    waves = wavelength_range([0.3, 0.6, 1.0, 1.5], INF, "sum", max_frequency=3.0)
    assert waves.shortest == pytest.approx(2 * math.pi * 9.80665 / 9.0)
    assert wavelength_range([0.5], INF, "difference").shortest == pytest.approx(
        2 * math.pi * 9.80665 / 0.25
    )


# ---- D2-20: WAMIT reference file ----


def _reference(tmp_path, **change):
    data = {
        "vessel_name": "v", "water_depth": "infinite",
        "frequencies_rad_s": [0.5, 1.0], "headings_deg": [0.0],
        "raos": {"heave": {"magnitude": [[1.0], [0.5]], "phase": [[0.0], [0.0]]}},
        **change,
    }
    path = tmp_path / "ref.yaml"
    path.write_text(yaml.safe_dump({k: v for k, v in data.items() if v is not None}))
    return WamitReferenceLoader.from_yaml(path)


def test_d2_20_valid_reference_is_accepted(tmp_path):
    assert _reference(tmp_path).water_depth == INF
    assert _reference(tmp_path, water_depth=3.0).water_depth == 3.0


@pytest.mark.parametrize(
    "change",
    [
        {"water_depth": -50}, {"water_depth": 0}, {"water_depth": "nan"},
        {"water_depth": -INF}, {"water_depth": None}, {"water_depth": True},
        {"frequencies_rad_s": [0.0, 1.0]}, {"frequencies_rad_s": [1.0, 0.5]},
        {"frequencies_rad_s": [0.5, NAN]}, {"headings_deg": [NAN]},
    ],
)
def test_d2_20_invalid_reference_is_refused(tmp_path, change):
    with pytest.raises(ValueError, match="water_depth|frequencies_rad_s|headings_deg"):
        _reference(tmp_path, **change)


# ---- D2-21: L00 RAO comparison per heading ----


def _two_headings(columns, headings=(0.0, 90.0)):
    """Results whose RAO magnitude is ``columns[j]`` at heading ``j``."""
    results = _results()
    f = results.raos.surge.frequencies
    heads = replace(results.raos.surge.headings, values=np.array(headings))
    for name in ("surge", "sway", "heave", "roll", "pitch", "yaw"):
        component = getattr(results.raos, name)
        component.headings = heads
        component.magnitude = np.tile(np.array(columns, float), (f.count, 1))
        component.phase = np.zeros_like(component.magnitude)
    return results


def _rao_statuses(calculated, reference):
    case = l00.compare_results("2.1", calculated, reference)
    return case, {r.status for r in case.rows if r.quantity == "rao"}


def test_d2_21_swapped_headings_with_equal_envelopes_fail():
    case, statuses = _rao_statuses(_two_headings([1.0, 0.5]), _two_headings([0.5, 1.0]))
    assert case.status == l00.FAIL and statuses == {l00.FAIL}
    row = next(r for r in case.rows if r.quantity == "rao")
    assert row.deviation_pct == pytest.approx(50.0)


def test_d2_21_reference_heading_that_was_not_calculated_is_not_established():
    _, statuses = _rao_statuses(
        _two_headings([1.0, 0.5]), _two_headings([1.0, 0.5], headings=(0.0, 45.0))
    )
    assert statuses == {l00.NOT_ESTABLISHED}


def test_d2_21_phase_is_reported_as_not_evaluated():
    case, statuses = _rao_statuses(_two_headings([1.0, 0.5]), _two_headings([1.0, 0.5]))
    assert case.status == l00.PASS and statuses == {l00.PASS}
    assert "phase NOT_EVALUATED" in case.note
    assert "phase NOT_EVALUATED" in l00.render_markdown([case])


# ---- D2-22: RAO units in the validator ----


def _roll_report(value, unit):
    results = _results()
    results.raos.roll.magnitude[:] = value
    results.raos.roll.unit = unit
    return OutputValidator(results).run_all_validations()


def test_d2_22_rad_per_m_is_converted_before_the_limits():
    # 0.36 rad/m = 20.6 deg/m: above both the 15 and the 20 deg/m limit
    report = _roll_report(0.36, "rad/m")
    assert any("ROLL" in s for s in report["resonance_checks"]["excessive_amplification"])
    assert any("Roll" in s and "20.63" in s for s in report["physical_validity"]["raos"])
    same = _roll_report(0.36, "deg/m")
    assert not same["resonance_checks"]["excessive_amplification"]


@pytest.mark.parametrize("unit", ["m/m", "deg", "mm/m"])
def test_d2_22_unknown_unit_fails(unit):
    report = _roll_report(0.3, unit)
    assert report["overall_status"] == "FAIL"
    assert any("ROLL" in s and "unit" in s for s in report["data_integrity"]["errors"])


# ---- D2-23: vessel deck inertia ----


def _record(**change):
    fields = {"loa_m": 250.0, "beam_m": 46.0, "draft_m": 12.0, "depth_m": 24.0}
    return Record(
        name="X", scope="floating", layer="particulars", vessel_type="FPSO",
        raw_fields={**fields, "displacement_t": 120000.0, **change},
        citations=[{"fields": ["all"], "source": "test", "access": "public"}],
    )


@pytest.mark.parametrize(
    "missing, displacement",
    # Without a displacement the solver places the body, so draft is not used.
    [("beam", 1.2e5), ("loa", 1.2e5), ("draft", 1.2e5), ("beam", None), ("loa", None)],
)
def test_d2_23_missing_dimension_gives_no_inertia(missing, displacement):
    record = _record(displacement_t=displacement, **{f"{missing}_m": None})
    dims = {"loa": 250.0, "beam": 46.0, "draft": 12.0, missing: None}
    with pytest.raises(ValueError, match=missing if missing == "draft" else "gyration|loa"):
        _inertia_for(record, dims)


@pytest.mark.parametrize("draft", [NAN, -12.0])
def test_d2_23_unusable_dimension_gives_no_deck(tmp_path, draft):
    assert build_deck(_record(draft_m=draft), tmp_path) is None


def test_aqwa_phase_is_lag(tmp_path):
    data = _aqwa_data()
    data["rao_data"]["heave"]["phase"][:] = 90
    result = _convert(tmp_path, **data)
    assert result.phase_convention == "orcina_lag"
    assert result.raos.heave.phase[0, 0] == 90


def test_aqwa_passive_coupling(tmp_path):
    data = _aqwa_data()
    u = [0, 1, 0, 1, 0, 1]
    v = np.array([0, 1, 0, 1, 0, -1])
    data["damping_data"]["matrices"] = [100*np.eye(6) + 400*np.outer(u, u)] * 3
    result = _convert(tmp_path, **data)
    assert v @ result.damping.matrices[0].matrix @ v == 700  # 100*3 + 400*1²
