"""Tests for the high-fidelity solver tier (issue #1025).

Offline: validates input generation (analytic GDF meshes, OrcaWave spec, OrcaFlex
config), fail-closed dispatch and the RAO result-fold. No OrcaWave/OrcaFlex
licence required -- the solve itself is the licensed step.
"""

from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.floating_wind.floaters import IEA_15MW_RNA
from digitalmodel.floating_wind.screening import LoadCase, screen_concept
from digitalmodel.floating_wind.solver_tier import (
    FrequencyGrid,
    box_gdf,
    build_orcaflex_motion_config,
    build_orcawave_spec,
    build_panel_mesh,
    cylinder_gdf,
    dispatch_case,
    fold_rao_results,
    prepare_shortlist,
    prepare_variant,
)
from digitalmodel.orcaflex.batch_parametric import ParameterSweep

LOADS = [
    LoadCase(name="operational", hs_m=2.5, tp_s=8.0),
    LoadCase(name="extreme", hs_m=10.0, tp_s=14.0),
]


def _spar_variant():
    res = screen_concept(
        "spar",
        dict(diameter=20.0, draft=120.0, steel_mass_t=6000.0),
        sweeps=[ParameterSweep(name="draft", values=[120.0])],
        topside=IEA_15MW_RNA,
        load_cases=LOADS,
    )
    return res.variants[0]


def _barge_variant(**coefficients):
    res = screen_concept(
        "barge",
        dict(length=60.0, beam=60.0, draft=12.0, steel_mass_t=5000.0, **coefficients),
        sweeps=[ParameterSweep(name="beam", values=[60.0])],
        topside=IEA_15MW_RNA,
        load_cases=LOADS,
    )
    return res.variants[0]


def _semi_variant():
    res = screen_concept(
        "semi",
        dict(
            n_columns=3,
            column_diameter=12.5,
            column_radius=51.75,
            draft=20.0,
            pontoon_height=7.0,
            pontoon_volume=10000.0,
            steel_mass_t=4000.0,
        ),
        sweeps=[ParameterSweep(name="column_diameter", values=[12.5])],
        topside=IEA_15MW_RNA,
        load_cases=LOADS,
    )
    return res.variants[0]


def _parse_gdf_panel_count(text: str) -> int:
    lines = text.strip().splitlines()
    declared = int(lines[3])
    vertices = len(lines) - 4
    assert vertices == declared * 4  # 4 vertices per panel
    return declared


def test_box_gdf_is_well_formed():
    text = box_gdf(60.0, 60.0, 12.0, nx=6, ny=6, nz=3)
    n = _parse_gdf_panel_count(text)
    # bottom nx*ny + 2*(nx*nz) + 2*(ny*nz) = 36 + 36 + 36 = 108
    assert n == 6 * 6 + 2 * 6 * 3 + 2 * 6 * 3


def test_cylinder_gdf_is_well_formed():
    text = cylinder_gdf(20.0, 120.0, n_theta=24, nz=8)
    n = _parse_gdf_panel_count(text)
    # bottom fan n_theta + side n_theta*nz = 24 + 192 = 216
    assert n == 24 + 24 * 8


def test_build_panel_mesh_routing():
    spar_gdf, spar_status = build_panel_mesh(_spar_variant())
    assert spar_status == "prepared" and spar_gdf is not None
    barge_gdf, barge_status = build_panel_mesh(_barge_variant(block_coeff=1))
    assert barge_status == "prepared" and barge_gdf is not None
    semi_gdf, semi_status = build_panel_mesh(_semi_variant())
    assert semi_status == "needs_supplied_mesh" and semi_gdf is None


def test_orcawave_spec_inertia_from_properties():
    v = _spar_variant()
    spec = build_orcawave_spec(v, mesh_file="hull.gdf", grid=FrequencyGrid())
    inertia = spec["vessel"]["inertia"]
    p = v.properties
    assert inertia["inertia_tensor_origin"] == "centre_of_mass"
    # mass = displacement (kg)
    assert inertia["mass"] == pytest.approx(p.displacement_t * 1000.0, rel=1e-6)
    # CoG sits KG - draft below the still-water line (negative z).
    assert inertia["centre_of_gravity"][2] == pytest.approx(
        p.KG_m - p.draft_m, abs=1e-3
    )
    # Radii of gyration use the screen's pitch radius of gyration.
    assert inertia["radii_of_gyration"][1] == pytest.approx(
        round(p.pitch_radius_gyration_m, 3)
    )
    assert spec["analysis_type"] == "diffraction"


def test_prepare_variant_writes_mesh_and_spec(tmp_path: Path):
    case = prepare_variant(_spar_variant(), tmp_path)
    assert case.status == "prepared"
    assert case.mesh_path is not None and case.mesh_path.exists()
    assert case.orcawave_spec_path.exists()
    spec = yaml.safe_load(case.orcawave_spec_path.read_text())
    assert spec["vessel"]["geometry"]["mesh_file"] == "hull.gdf"
    assert case.orcaflex_config["basename"] == "orcaflex"


def test_prepare_semi_needs_supplied_mesh(tmp_path: Path):
    case = prepare_variant(_semi_variant(), tmp_path)
    assert case.status == "needs_supplied_mesh"
    assert case.mesh_path is None
    # Spec is still written, referencing the supplied-mesh placeholder.
    spec = yaml.safe_load(case.orcawave_spec_path.read_text())
    assert spec["vessel"]["geometry"]["mesh_file"] == "SUPPLIED_MESH.gdf"
    assert any("supply a panel mesh" in n for n in case.notes)


def test_prepare_shortlist(tmp_path: Path):
    barge = _barge_variant(block_coeff=1)
    barge.case_id = "barge"
    cases = prepare_shortlist([_spar_variant(), barge], tmp_path)
    assert cases[0].mesh_path != cases[1].mesh_path
    assert len(cases) == 2
    assert all(c.status == "prepared" for c in cases)


def test_dispatch_is_fail_closed_without_license(tmp_path: Path):
    case = prepare_variant(_spar_variant(), tmp_path)
    # No licence: stays prepared, never raises.
    out = dispatch_case(case, license_available=False)
    assert out.status == "prepared"
    # With a licence: marked dispatched.
    out2 = dispatch_case(case, license_available=True)
    assert out2.status == "dispatched"


def test_dispatch_skips_supplied_mesh_case(tmp_path: Path):
    case = prepare_variant(_semi_variant(), tmp_path)
    out = dispatch_case(case, license_available=True)
    assert out.status == "needs_supplied_mesh"


def test_fold_rao_results_updates_motion_and_verdict():
    v = _spar_variant()
    assert v.passed  # passes on the closed-form proxy
    # A solved RAO peak that exceeds the limit must flip the verdict.
    folded = fold_rao_results(v, solved_motion_value=3.5, daf_limit=2.0)
    motion = [c for c in folded.checks if c.name == "motion"][0]
    assert motion.value == pytest.approx(3.5)
    assert not motion.passed
    assert not folded.passed
    assert folded.governing_check == "motion"
    assert "solved RAO peak" in motion.basis


@pytest.mark.parametrize("mesh", [box_gdf(60, 60, 12), cylinder_gdf(20, 120)], ids=["box", "spar"])
def test_every_panel_faces_outward(mesh):
    vertices = np.loadtxt(mesh.splitlines()[4:]).reshape(-1, 4, 3)
    a, b, c, _ = vertices.transpose(1, 0, 2)
    normal = np.cross(b - a, c - a)
    # Both shapes are convex with (0, 0, -1) strictly inside.
    assert np.all(np.sum(normal * (a - [0, 0, -1]), axis=1) > 0)


def test_non_box_barge_needs_supplied_mesh():
    barge = _barge_variant()
    assert barge.properties.displacement_t == pytest.approx(41040 * 1.025)
    assert build_panel_mesh(barge) == (None, "needs_supplied_mesh")


@pytest.mark.parametrize("peak,limit", [(-3.5, 2), (True, 2), (np.inf, 2), (1, np.inf),
                                        (1, 0), (1, True)])
def test_invalid_rao_inputs(peak, limit):
    with pytest.raises((ValueError, TypeError)):
        fold_rao_results(_spar_variant(), solved_motion_value=peak, daf_limit=limit)


def test_shortlist_collision_refused_before_writes(tmp_path):
    with pytest.raises(FileExistsError):
        prepare_shortlist([_spar_variant(), _barge_variant()], tmp_path)
    assert not list(tmp_path.iterdir())


def test_existing_solver_input_survives(tmp_path):
    v = _spar_variant()
    output = tmp_path / v.case_id / "orcawave_spec.yml"
    output.parent.mkdir()
    output.write_bytes(b"keep")
    with pytest.raises(FileExistsError):
        prepare_shortlist([v.model_copy(update={"case_id": "first"}), v], tmp_path)
    assert output.read_bytes() == b"keep"
    assert not (tmp_path / "first").exists()
    assert not (output.parent / "hull.gdf").exists()


def test_tlp_does_not_become_catenary():
    params = dict(column_diameter=12, column_radius=40, draft=20, pontoon_height=5,
                  pontoon_volume=4000, steel_mass_t=4000, tendon_length_m=180, tendon_EA_N=2e9)
    tlp = screen_concept("tlp", params, [], IEA_15MW_RNA, LOADS).variants[0]
    inertia = build_orcawave_spec(tlp, mesh_file="supplied.gdf")["vessel"]["inertia"]
    assert inertia["mass"] == (4000 + 2280) * 1000
    with pytest.raises(ValueError, match="TLP"):
        build_orcaflex_motion_config(tlp, rao_source="result")


def test_barge_roll_radius_uses_beam_not_length():
    """55 x 40 x 3 m box barge: roll keeps the beam spread, pitch the length.

    Both radii share the vertical term, so kxx^2 = kyy^2 - (L^2 - B^2) / 12
    = kyy^2 - (3025 - 1600) / 12 = kyy^2 - 118.75 m^2.
    """
    res = screen_concept(
        "barge",
        dict(length=55.0, beam=40.0, draft=3.0, steel_mass_t=2100.0, block_coeff=1),
        sweeps=[ParameterSweep(name="beam", values=[40.0])],
        topside=IEA_15MW_RNA,
        load_cases=[LoadCase(name="operational", hs_m=3.0, tp_s=10.0)],
    )
    v = res.variants[0]
    p = v.properties
    assert p.roll_radius_gyration_m**2 == pytest.approx(
        p.pitch_radius_gyration_m**2 - 118.75, rel=1e-12
    )
    radii = build_orcawave_spec(v, mesh_file="hull.gdf")["vessel"]["inertia"][
        "radii_of_gyration"
    ]
    assert radii == [55.495, 56.555, 56.555]
    # Ixx = m kxx^2 = 6,765 t x 55.495^2 m^2, not 6,765 x 56.555^2.
    assert p.total_mass_t * radii[0] ** 2 == pytest.approx(20_834_136.844, rel=1e-9)


def test_symmetric_hull_roll_radius_equals_pitch():
    v = _spar_variant()
    assert v.properties.roll_radius_gyration_m is None
    radii = build_orcawave_spec(v, mesh_file="hull.gdf")["vessel"]["inertia"][
        "radii_of_gyration"
    ]
    assert radii[0] == radii[1] == round(v.properties.pitch_radius_gyration_m, 3)
