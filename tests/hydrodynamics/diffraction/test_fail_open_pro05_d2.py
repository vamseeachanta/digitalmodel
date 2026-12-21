"""Fail-closed regressions for PRO-05 group D2 (issue #4979).

Each test reproduces one HIGH finding (D2-01 .. D2-14) with a small
synthetic input and asserts that the analysis refuses or flags it instead of
reporting a pass. No optional solver (OrcFxAPI, AQWA, capytaine) is needed;
OrcFxAPI is replaced by a stub module where the extractor imports it.
"""

from __future__ import annotations

import contextlib
import copy
import importlib
import io
import math
import sys
import types
from pathlib import Path
from types import SimpleNamespace as NS

import numpy as np
import pandas as pd
import pytest
import yaml

from digitalmodel.hydrodynamics.diffraction.output_schemas import (
    ADDED_MASS_UNITS,
    DAMPING_UNITS,
    DOF,
    AddedMassSet,
    DampingSet,
    DiffractionResults,
    FrequencyData,
    HeadingData,
    HydrodynamicMatrix,
    RAOComponent,
    RAOSet,
)

# ---------------------------------------------------------------------------
# Synthetic result bundle
# ---------------------------------------------------------------------------


def _results(mag_fill=0.5, mat_fill=None, source="solver", nf=25):
    """DiffractionResults with nf frequencies and 9 headings (0..360 deg).

    ``mag_fill`` fills every RAO magnitude; ``mat_fill`` fills every matrix
    entry (None gives a positive frequency-dependent diagonal).
    """
    f = np.geomspace(0.05, 2.0, nf) if nf >= 60 else np.linspace(0.05, 2.0, nf)
    h = np.arange(0, 361, 45.0)
    fd = FrequencyData(values=f, periods=None, count=0, min_freq=0, max_freq=0)
    hd = HeadingData(values=h, count=0, min_heading=0, max_heading=0)
    comps = {
        d.name.lower(): RAOComponent(
            d, np.full((nf, h.size), mag_fill), np.zeros((nf, h.size)), fd, hd, ""
        )
        for d in DOF
    }
    raos = RAOSet("v", "OrcaWave", 100.0, created_date="", **comps)

    def mat(w):
        if mat_fill is not None:
            return np.full((6, 6), mat_fill)
        return np.diag([1e6] * 3 + [1e8] * 3) * (1 + 0.1 * w)

    am = [
        HydrodynamicMatrix(mat(w), float(w), "added_mass", ADDED_MASS_UNITS, source)
        for w in f
    ]
    dp = [
        HydrodynamicMatrix(mat(w), float(w), "damping", DAMPING_UNITS, source)
        for w in f
    ]
    return DiffractionResults(
        "v",
        "OrcaWave",
        100.0,
        raos,
        AddedMassSet("v", "OrcaWave", 100.0, am, fd, ""),
        DampingSet("v", "OrcaWave", 100.0, dp, fd, ""),
    )


def _quiet(fn, *args, **kwargs):
    with contextlib.redirect_stdout(io.StringIO()):
        return fn(*args, **kwargs)


# ---------------------------------------------------------------------------
# D2-01 / D2-02  OutputValidator
# ---------------------------------------------------------------------------


def test_d2_01_all_nan_raos_and_coefficients_fail_validation():
    from digitalmodel.hydrodynamics.diffraction.output_validator import validate_results

    report = _quiet(validate_results, _results(mag_fill=np.nan, mat_fill=np.nan))
    assert report["overall_status"] == "FAIL"


@pytest.mark.parametrize(
    "kwargs",
    [
        {"mat_fill": 0.0, "source": "placeholder"},  # placeholder zero matrices
        {"mag_fill": 0.0},  # every RAO component identically zero
    ],
    ids=["placeholder-zero-matrices", "all-zero-raos"],
)
def test_d2_02_placeholder_or_all_zero_data_is_not_a_pass(kwargs):
    from digitalmodel.hydrodynamics.diffraction.output_validator import validate_results

    report = _quiet(validate_results, _results(**kwargs))
    assert report["overall_status"] == "FAIL"


# ---------------------------------------------------------------------------
# D2-03  MultiSolverComparator
# ---------------------------------------------------------------------------


def test_d2_03_two_all_zero_rao_sets_are_not_excellent_agreement():
    from digitalmodel.hydrodynamics.diffraction.multi_solver_comparator import (
        ComparisonPolicy,
        MultiSolverComparator,
    )

    comparator = MultiSolverComparator(
        {"A": _results(mag_fill=0.0, nf=60), "B": _results(mag_fill=0.0, nf=60)},
        policy=ComparisonPolicy(0.05, 1e-3, 0.9, "d2-03"),
    )
    report = comparator.generate_report()
    pair = next(iter(report.pairwise_results.values()))
    assert pair.overall_agreement != "EXCELLENT"
    consensus = comparator.compute_consensus()
    assert all(c.consensus_level != "FULL" for c in consensus.values())


# ---------------------------------------------------------------------------
# D2-04 / D2-05 / D2-06  WAMIT L00 validation
# ---------------------------------------------------------------------------


def test_d2_04_zero_reference_does_not_hide_large_calculated_values():
    from digitalmodel.hydrodynamics.diffraction import wamit_l00_validation as w

    row = w._compare_series(
        "rao",
        "sway",
        [0.1, 0.5, 1.0],
        [50.0, 80.0, 99.0],
        [0.1, 0.5, 1.0],
        [0.0, 0.0, 0.0],
        w.ToleranceBands(),
    )
    assert row.status == w.FAIL


def test_d2_05_missing_reference_dofs_and_matrices_do_not_validate_case(tmp_path):
    from digitalmodel.hydrodynamics.diffraction import wamit_l00_validation as w
    from digitalmodel.hydrodynamics.diffraction.wamit_reference_loader import (
        WamitReferenceLoader,
    )

    path = tmp_path / "ref.yaml"
    path.write_text(
        yaml.safe_dump(
            {
                "vessel_name": "v",
                "water_depth": 50.0,
                "frequencies_rad_s": [0.2, 0.6, 1.0],
                "headings_deg": [0.0],
                "raos": {
                    "heave": {
                        "magnitude": [[1.0], [0.8], [0.3]],
                        "phase": [[0.0], [0.0], [0.0]],
                    }
                },
            }
        )
    )
    ref = WamitReferenceLoader.from_yaml(path)
    calc = copy.deepcopy(ref)
    for name in ("surge", "sway", "roll", "pitch", "yaw"):
        comp = getattr(calc.raos, name)
        comp.magnitude = np.full_like(comp.magnitude, 42.0)
        comp.phase = np.zeros_like(comp.phase)
    for m in calc.added_mass.matrices + calc.damping.matrices:
        m.matrix = np.full((6, 6), 1e9)
        m.source = "solver"

    case = w.compare_results("d2-05", calc, ref)
    assert case.status != w.PASS
    assert case.counts.get(w.NOT_ESTABLISHED, 0) >= 17


def test_d2_06_single_point_overlap_is_not_a_pass():
    from digitalmodel.hydrodynamics.diffraction import wamit_l00_validation as w

    fr = np.linspace(0.1, 2.0, 50)
    ref = np.sin(fr) + 1.5
    row = w._compare_series(
        "added_mass",
        "heave",
        [2.0, 3.0],
        [ref[-1], 1e9],
        fr,
        ref,
        w.ToleranceBands(),
    )
    assert row.status == w.NOT_ESTABLISHED


# ---------------------------------------------------------------------------
# D2-07 / D2-08  report computations
# ---------------------------------------------------------------------------


def _hydrostatics(c44=1e8):
    from digitalmodel.hydrodynamics.diffraction.report_data_models import (
        HydrostaticData,
    )

    c = np.zeros((6, 6))
    c[2, 2], c[3, 3], c[4, 4] = 1e7, c44, 1e9
    inertia = np.diag([1e7] * 3 + [1e9, 1e10, 1e10])
    return HydrostaticData(
        volume=1e4,
        mass=1e7,
        centre_of_buoyancy=[0, 0, -5],
        centre_of_mass=[0, 0, 0],
        waterplane_area=1e3,
        restoring_matrix=c.tolist(),
        inertia_matrix=inertia.tolist(),
    )


def test_d2_07_resonance_outside_solved_range_is_not_clamped_to_grid_end():
    from digitalmodel.hydrodynamics.diffraction.report_computations import (
        compute_natural_periods,
    )

    # Roll: omega_n = sqrt(1e8 / (1e9 + 1e9)) = 0.2236 rad/s (T = 28.10 s),
    # below the 0.3 rad/s grid start (T_max = 20.94 s).
    freqs = list(np.linspace(0.3, 2.0, 30))
    amd = {"heave": [1e7] * 30, "roll": [1e9] * 30, "pitch": [1e10] * 30}
    periods = compute_natural_periods(_hydrostatics(), amd, freqs)
    assert periods["roll"] is None
    # Heave root lies inside the grid: T = 2 pi sqrt(2e7 / 1e7) = 8.886 s.
    assert periods["heave"] == pytest.approx(2 * math.pi * math.sqrt(2.0), rel=1e-6)


def test_d2_08_nan_gm_and_zeta_produce_not_evaluated_warnings():
    from digitalmodel.hydrodynamics.diffraction.report_computations import (
        compute_stability,
        generate_executive_warnings,
    )
    from digitalmodel.hydrodynamics.diffraction.report_data_models import (
        DiffractionReportData,
        RollDampingData,
    )

    gm = compute_stability(_hydrostatics(c44=float("nan")))["gm_transverse"]
    warnings = generate_executive_warnings(
        DiffractionReportData(vessel_name="v", gm_transverse=gm)
    )
    assert any(w.startswith("NOT_EVALUATED") and "GM_T" in w for w in warnings)

    warnings = generate_executive_warnings(
        DiffractionReportData(vessel_name="v", gm_transverse=float("nan"))
    )
    assert any(w.startswith("NOT_EVALUATED") and "GM_T" in w for w in warnings)

    rd = DiffractionReportData(
        vessel_name="v",
        gm_transverse=3.0,
        roll_damping=RollDampingData(
            frequencies_rad_s=[0.5],
            periods_s=[2 * math.pi / 0.5],
            roll_damping_percent_critical=[2.0],
            B_44=[1e5],
            A_44=[2e9],
            C_44=1e8,
            I_44=2.7e9,
            zeta_at_peak=float("nan"),
        ),
    )
    warnings = generate_executive_warnings(rd)
    assert any(w.startswith("NOT_EVALUATED") and "damping" in w for w in warnings)


# ---------------------------------------------------------------------------
# D2-09  mesh quality gate
# ---------------------------------------------------------------------------


def _box_quads(L=10.0, B=4.0, T=2.0, n=6):
    def grid(p0, u, v):
        quads = []
        for i in range(n):
            for j in range(n):
                quads.append(
                    [
                        p0 + u * i / n + v * j / n,
                        p0 + u * (i + 1) / n + v * j / n,
                        p0 + u * (i + 1) / n + v * (j + 1) / n,
                        p0 + u * i / n + v * (j + 1) / n,
                    ]
                )
        return quads

    P = np.array
    return (
        grid(P([-L / 2, -B / 2, -T]), P([0, B, 0]), P([L, 0, 0]))
        + grid(P([-L / 2, -B / 2, -T]), P([L, 0, 0]), P([0, 0, T]))
        + grid(P([-L / 2, B / 2, -T]), P([0, 0, T]), P([L, 0, 0]))
        + grid(P([-L / 2, -B / 2, -T]), P([0, 0, T]), P([0, B, 0]))
        + grid(P([L / 2, -B / 2, -T]), P([0, B, 0]), P([0, 0, T]))
    )


def _write_gdf(path, quads):
    lines = ["box", "1.0 9.80665", "0 0", str(len(quads))]
    for q in quads:
        for p in q:
            lines.append(" ".join(f"{x:.6f}" for x in p))
    path.write_text("\n".join(lines) + "\n")
    return path


def test_d2_09_inverted_panel_mesh_blocks_the_quality_gate(tmp_path):
    from digitalmodel.hydrodynamics.diffraction.quality_gates import (
        run_mesh_quality_gate,
    )

    quads = _box_quads()
    outward = run_mesh_quality_gate(
        _write_gdf(tmp_path / "out.gdf", quads), curvature=False
    )
    inverted = run_mesh_quality_gate(
        _write_gdf(tmp_path / "inv.gdf", [q[::-1] for q in quads]), curvature=False
    )
    assert outward.status != "FAIL"
    assert inverted.status == "FAIL"
    assert any("inward" in issue for issue in inverted.blocking)


# ---------------------------------------------------------------------------
# D2-10  OrcaFlex exporter
# ---------------------------------------------------------------------------


def test_d2_10_placeholder_matrices_and_unit_system_in_legacy_exports(tmp_path):
    from digitalmodel.hydrodynamics.diffraction.orcaflex_exporter import (
        OrcaFlexExporter,
    )

    placeholder = _results(mat_fill=0.0, source="placeholder")
    out = _quiet(OrcaFlexExporter(placeholder, tmp_path / "p").export_all)
    df = pd.read_csv(out["added_mass_csv"])
    assert not (df["AddedMass"] == 0.0).any()
    assert set(df["Unit"]) == {"NOT_AVAILABLE"}

    native = _results(source="solver")
    native.unit_system = "orcaflex"
    out = _quiet(OrcaFlexExporter(native, tmp_path / "o").export_all)
    units = set(pd.read_csv(out["added_mass_csv"])["Unit"])
    assert units == {"te", "te.m", "te.m^2"}
    units = set(pd.read_csv(out["damping_csv"])["Unit"])
    assert all(u.startswith("kN.") for u in units)


# ---------------------------------------------------------------------------
# D2-11  reverse parsers
# ---------------------------------------------------------------------------


def test_d2_11_reverse_parsers_refuse_missing_mass_depth_and_headings(tmp_path):
    from digitalmodel.hydrodynamics.diffraction.reverse_parsers import (
        AQWAInputParser,
        OrcaWaveInputParser,
    )

    dat = tmp_path / "min.dat"
    dat.write_text(
        "JOB AQWA LINE\nTITLE probe\n   DECK 1\n END\n   DECK 6\n"
        " 1HRTZ    1   0.05\n 1HRTZ    2   0.10\n END\n"
    )
    with pytest.raises(ValueError):
        AQWAInputParser().parse(dat)

    yml = tmp_path / "ow.yml"
    yml.write_text(
        yaml.safe_dump(
            {
                "UnitsSystem": "SI",
                "WavesReferredToBy": "period (s)",
                "PeriodOrFrequency": [5, 10, 20, -3],
                "Bodies": [
                    {
                        "BodyName": "b",
                        "BodyMeshFileName": "hull.gdf",
                        "BodyInertiaSpecifiedBy": "Matrix (for a general body)",
                        "BodyMass": 5000,
                    }
                ],
            }
        )
    )
    with pytest.raises(ValueError):
        OrcaWaveInputParser().parse(yml)


# ---------------------------------------------------------------------------
# D2-12  OrcaWave backend inertia tensor
# ---------------------------------------------------------------------------


def test_d2_12_partial_inertia_tensor_is_refused():
    from digitalmodel.hydrodynamics.diffraction.orcawave_backend import (
        _build_inertia_tensor,
    )

    # The backend guard is tested on its own, independent of schema
    # validation, so a spec built without validation is also refused.
    inertia = NS(
        mass=1e6,
        centre_of_gravity=[0, 0, 0],
        inertia_tensor={"Ixx": 1e8},
        radii_of_gyration=None,
    )
    with pytest.raises(ValueError, match="Iyy"):
        _build_inertia_tensor(NS(vessel=NS(name="v", inertia=inertia)))


# ---------------------------------------------------------------------------
# D2-13  OrcaFlex vessel-type extractor / converter
# ---------------------------------------------------------------------------


class _Table(list):
    @property
    def Size(self):
        return len(self)


@pytest.fixture
def _stub_orcfxapi():
    """Import the extractor against a stub OrcFxAPI, then restore sys.modules.

    The modules imported here hold a reference to the stub, so they are
    removed afterwards and other tests import fresh copies.
    """
    names = ["OrcFxAPI"] + [
        f"digitalmodel.hydrodynamics.diffraction.solver.{name}"
        for name in ("orcawave_data_extraction", "orcawave_converter")
    ]
    saved = {name: sys.modules.pop(name) for name in names if name in sys.modules}
    sys.modules["OrcFxAPI"] = types.ModuleType("OrcFxAPI")
    try:
        yield importlib.import_module(names[1])
    finally:
        for name in names:
            sys.modules.pop(name, None)
        sys.modules.update(saved)


def test_d2_13_incomplete_load_rao_grid_and_missing_matrices_are_refused(
    _stub_orcfxapi,
):
    extraction = _stub_orcfxapi

    def entry(T, d, v):
        return NS(
            Period=T,
            Direction=d,
            **{
                f"LoadRAO{n}": v
                for n in ("Surge", "Sway", "Heave", "Roll", "Pitch", "Yaw")
            },
        )

    vt = NS(
        LoadRAOs=_Table(
            [entry(10.0, 0.0, 2e6 + 1e6j), entry(10.0, 90.0, 3e6), entry(5.0, 0.0, 1e6)]
        ),
        AddedMassAndDamping=_Table([NS(Period=10.0)]),
    )
    with pytest.raises(ValueError):
        extraction.extract_all_rao_data(NS(VesselType=vt))

    extractor = extraction.OrcaWaveDataExtractor(NS(VesselType=vt))
    with pytest.raises(ValueError):
        extractor.extract_added_mass_at_frequency(2 * np.pi / 5.0)
    with pytest.raises(ValueError):
        extractor.extract_damping_at_frequency(2 * np.pi / 5.0)

    converter_mod = importlib.import_module(
        "digitalmodel.hydrodynamics.diffraction.solver.orcawave_converter"
    )
    converter = object.__new__(converter_mod.OrcaWaveConverter)
    converter.vessel_name = "v"
    converter.model_file = Path("model.sim")
    f, h = np.array([0.5, 1.0]), np.array([0.0])
    rao_data = {"frequencies": f, "headings": h}
    for d in DOF:
        rao_data[d.name.lower()] = {
            "magnitude": np.ones((2, 1)),
            "phase": np.zeros((2, 1)),
        }
    rao_set = converter._build_rao_set(rao_data, 100.0)
    assert rao_set.heave.unit not in ("m/m",)
    assert rao_set.roll.unit not in ("deg/m", "rad/m")


# ---------------------------------------------------------------------------
# D2-14  WAMIT .1 reader and to_diffraction_results
# ---------------------------------------------------------------------------


def test_d2_14_truncated_wamit_rows_and_missing_rao_cells_are_not_zero(tmp_path):
    from digitalmodel.hydrodynamics.diffraction.wamit_files import (
        WamitData,
        read_wamit_file,
        to_diffraction_results,
    )

    lines = []
    for period, modes in ((10.0, range(1, 7)), (5.0, range(1, 4))):
        for i in modes:
            for j in range(1, 7):
                a = 1.0 if i == j else 0.01
                lines.append(f"{period:.4f} {i} {j} {a:.6e} {a / 2:.6e}")
    path = tmp_path / "trunc.1"
    path.write_text("\n".join(lines) + "\n")
    with pytest.raises(ValueError, match="missing"):
        read_wamit_file(path, rho=1025.0, g=9.80665, length=1.0)

    rao = np.full((2, 1, 6), 0.5 + 0.0j)
    rao[1, 0, 2] = complex(np.nan, np.nan)  # one missing heave cell
    data = WamitData(
        rho=1025.0,
        g=9.80665,
        length=1.0,
        periods=np.array([10.0, 5.0]),
        headings_deg=np.array([0.0]),
        rao=rao,
        source_files=["t"],
        dimensional=True,
    )
    results = to_diffraction_results(data, "v")
    heave = results.raos.heave.magnitude
    assert np.isnan(heave).sum() == 1
    assert not (heave == 0.0).any()
