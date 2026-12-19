"""PRO-05 fail-closed regressions for the hull library (HL group).

ABOUTME: Each test pins a HIGH finding from issue #4979 (HL-03, HL-04,
HL-07, HL-08): uncovered spectra, blank solver cells, NaN dimensions and
dimensionally distant reference RAOs raise or are flagged instead of
passing as valid results.
"""

from __future__ import annotations

from types import SimpleNamespace

import numpy as np
import openpyxl
import pytest

from digitalmodel.hydrodynamics.hull_library.catalog import (
    HullCatalog,
    SeaStateDefinition,
)
from digitalmodel.hydrodynamics.hull_library.mesh_generator import (
    HullMeshGenerator,
    MeshGeneratorConfig,
)
from digitalmodel.hydrodynamics.hull_library.mesh_scaler import (
    ScaleDimensions,
    validate_scaled_mesh,
)
from digitalmodel.hydrodynamics.hull_library.profile_schema import (
    HullProfile,
    HullStation,
    HullType,
)
from digitalmodel.hydrodynamics.hull_library.rao_extractor import (
    xlsx_to_hydro_coefficients,
    xlsx_to_rao_data,
)
from digitalmodel.hydrodynamics.models import RAOData

NAN = float("nan")
_DOF = ["Surge", "Sway", "Heave", "Roll", "Pitch", "Yaw"]


def _profile() -> HullProfile:
    return HullProfile(
        name="box",
        hull_type=HullType.BARGE,
        stations=[
            HullStation(x_position=x, waterline_offsets=[(0, 5), (10, 5)])
            for x in (0, 50, 100)
        ],
        length_bp=100,
        beam=10,
        draft=5,
        depth=10,
        source="pro05 synthetic",
    )


# ---------------------------------------------------------------------------
# HL-03: spectral motions with narrow-band or wrong-heading RAOs
# ---------------------------------------------------------------------------


def _unit_rao(frequencies, directions=(0.0,)) -> RAOData:
    freqs = np.asarray(frequencies, dtype=float)
    dirs = np.asarray(directions, dtype=float)
    amps = np.ones((len(freqs), len(dirs), 6))
    return RAOData(
        frequencies=freqs, directions=dirs, amplitudes=amps, phases=np.zeros_like(amps)
    )


@pytest.mark.parametrize("method", ["compute_motions", "compute_accelerations"])
@pytest.mark.parametrize(
    "rao, heading",
    [
        (_unit_rao(np.linspace(0.8, 1.2, 5)), 0.0),  # narrow band
        (_unit_rao([0.6]), 0.0),  # single frequency
        (_unit_rao(np.linspace(0.05, 4.0, 80)), 90.0),  # heading 90 deg from data
    ],
)
def test_hl03_uncovered_spectrum_or_heading_raises(method, rao, heading):
    cat = HullCatalog()
    cat.register_hull(_profile())
    sea = SeaStateDefinition(significant_height=4.0, peak_period=10.0, heading=heading)
    with pytest.raises(ValueError):
        if method == "compute_motions":
            cat.compute_motions("box", sea, rao)
        else:
            cat.compute_accelerations("box", sea, rao, point=(0.0, 0.0, 0.0), cog=(0.0, 0.0, 0.0))
    # A full-coverage unit RAO at the matching heading is still evaluated.
    sea0 = SeaStateDefinition(significant_height=4.0, peak_period=10.0, heading=0.0)
    resp = cat.compute_motions("box", sea0, _unit_rao(np.linspace(0.05, 4.0, 80)))
    assert resp.significant_values["heave_sig"] == pytest.approx(2.0, rel=0.05)


# ---------------------------------------------------------------------------
# HL-04: pipeline-format xlsx reader
# ---------------------------------------------------------------------------


def _pipeline_xlsx(path, *, heave_mag=0.8, rao_cols=True, matrix_value=1.0):
    wb = openpyxl.Workbook()
    ws = wb.active
    ws.title = "RAOs"
    hdr = ["Frequency (rad/s)", "Period (s)"]
    if rao_cols:
        for d in _DOF:
            hdr += [f"{d}_Mag_H0.0", f"{d}_Phase_H0.0"]
    ws.append(hdr)
    for w in (0.5, 1.0, 1.5):
        row = [w, 2 * np.pi / w]
        if rao_cols:
            for d in _DOF:
                row += [heave_mag if d == "Heave" else 0.8, 10.0]
        ws.append(row)
    for name in ("AddedMass", "Damping"):
        sheet = wb.create_sheet(name)
        sheet.append(
            ["Frequency (rad/s)", "Period (s)"]
            + [f"{a}_{b}" for a in _DOF for b in _DOF]
        )
        for w in (0.5, 1.0, 1.5):
            sheet.append([w, 2 * np.pi / w] + [matrix_value] * 36)
    wb.save(path)
    return path


@pytest.mark.parametrize(
    "case, kwargs",
    [
        ("blank_heave", {"heave_mag": None}),
        ("negative_heave", {"heave_mag": -0.8}),
        ("no_rao_columns", {"rao_cols": False}),
    ],
)
def test_hl04_pipeline_rao_blank_negative_or_empty_raises(tmp_path, case, kwargs):
    path = _pipeline_xlsx(tmp_path / f"{case}.xlsx", **kwargs)
    with pytest.raises(ValueError):
        xlsx_to_rao_data(path)
    # A complete file is still read unchanged.
    valid = xlsx_to_rao_data(_pipeline_xlsx(tmp_path / "valid.xlsx"))
    np.testing.assert_allclose(valid.amplitudes[:, 0, 2], 0.8)


def test_hl04_pipeline_blank_matrices_raise(tmp_path):
    path = _pipeline_xlsx(tmp_path / "blank_matrix.xlsx", matrix_value=None)
    with pytest.raises(ValueError):
        xlsx_to_hydro_coefficients(path)
    coeffs = xlsx_to_hydro_coefficients(_pipeline_xlsx(tmp_path / "valid.xlsx"))
    np.testing.assert_allclose(coeffs.added_mass, 1.0)


# ---------------------------------------------------------------------------
# HL-07: mesh scaling with NaN dimensions
# ---------------------------------------------------------------------------


def test_hl07_nan_scale_dimensions_rejected_and_not_a_bbox_pass():
    with pytest.raises(ValueError):
        ScaleDimensions(NAN, NAN, NAN)
    with pytest.raises(ValueError):
        ScaleDimensions(100.0, float("inf"), 5.0)

    mesh = HullMeshGenerator().generate(
        _profile(), MeshGeneratorConfig(target_panels=200)
    )
    # A duck-typed NaN target bypasses the dataclass guard; validation must
    # still not report a dimensional pass.
    nan_target = SimpleNamespace(length_m=NAN, beam_m=NAN, draft_m=NAN)
    assert validate_scaled_mesh(mesh, nan_target)["bounding_box_ok"] is False
    assert validate_scaled_mesh(mesh, ScaleDimensions(100.0, 10.0, 5.0))[
        "bounding_box_ok"
    ]


# ---------------------------------------------------------------------------
# HL-08: reference-hull RAOs returned for a dimensionally distant target
# ---------------------------------------------------------------------------


def _registry(tmp_path):
    from digitalmodel.hydrodynamics.hull_library.rao_registry import RaoRegistry

    raos = tmp_path / "data" / "raos"
    reg = RaoRegistry(raos)
    reg.register_rao(
        "BOX-50",
        "orcawave",
        2.0,
        [0.0],
        np.array([0.5, 1.0]),
        np.ones((2, 1, 6)),
        np.zeros((2, 1, 6)),
    )
    return raos


def test_hl08_distant_reference_rao_is_not_available(tmp_path):
    from digitalmodel.hydrodynamics.hull_library.analysis_setup import (
        HullAnalysisInput,
        setup_hull_analysis,
    )

    raos = _registry(tmp_path)
    result = setup_hull_analysis(
        HullAnalysisInput(loa_m=10.0, beam_m=2.5, draft_m=2.0), raos_dir=raos
    )
    assert result.hull_id == "BOX-50"
    assert result.rao_available is False
    assert result.rao_data is None
    assert result.rao_status == "NOT_APPLICABLE"
    assert result.summary["rao_available"] is False

    exact = setup_hull_analysis(
        HullAnalysisInput(loa_m=50.0, beam_m=12.0, draft_m=2.0), raos_dir=raos
    )
    assert exact.rao_available is True
    assert exact.rao_status == "REFERENCE_HULL_UNSCALED"
    assert exact.rao_scaled is False


# ---------------------------------------------------------------------------
# HL-03: the centre of gravity sets the lever arms and is not assumed
# ---------------------------------------------------------------------------


def test_hl03_point_acceleration_needs_a_finite_cog():
    cat = HullCatalog()
    cat.register_hull(_profile())
    sea = SeaStateDefinition(significant_height=4.0, peak_period=10.0, heading=0.0)
    rao = _unit_rao(np.linspace(0.05, 4.0, 80))
    with pytest.raises(TypeError, match="cog"):
        cat.compute_accelerations("box", sea, rao, point=(50.0, 0.0, 0.0))
    with pytest.raises(ValueError, match="cog"):
        cat.compute_accelerations(
            "box", sea, rao, point=(50.0, 0.0, 0.0), cog=(float("nan"), 0.0, 0.0)
        )


def test_hl03_pitch_acceleration_scales_with_the_lever_arm():
    """Unit pitch RAO alone: vertical acceleration is dx times the pitch term.

    With the point at x = 50 m, a CoG at 40 m gives dx = 10 m and the assumed
    origin gave 50 m, five times as much.
    """
    cat = HullCatalog()
    cat.register_hull(_profile())
    sea = SeaStateDefinition(significant_height=4.0, peak_period=10.0, heading=0.0)
    rao = _unit_rao(np.linspace(0.05, 4.0, 80))
    rao.amplitudes[:, :, [0, 1, 2, 3, 5]] = 0.0
    near, far = (
        cat.compute_accelerations("box", sea, rao, point=(50.0, 0.0, 0.0), cog=(x, 0.0, 0.0))
        for x in (40.0, 0.0)
    )
    assert near["vertical"] > 0
    assert far["vertical"] == pytest.approx(5 * near["vertical"])
