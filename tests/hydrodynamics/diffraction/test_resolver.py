"""Tests for diffraction inverse resolver."""

from __future__ import annotations

from dataclasses import fields
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.hydrodynamics.diffraction.aqwa_runner import (
    AQWARunResult,
    AQWARunStatus,
)
from digitalmodel.hydrodynamics.diffraction.assumption_ledger import (
    AssumptionLedger,
    AssumptionSource,
    Confidence,
)
from digitalmodel.hydrodynamics.diffraction.input_schemas import DiffractionSpec
from digitalmodel.hydrodynamics.diffraction.orcawave_runner import RunResult, RunStatus
from digitalmodel.hydrodynamics.diffraction.parametric_spec_generator import (
    estimate_cog,
    estimate_cog_from_dimensions,
    estimate_mass,
    estimate_mass_from_dimensions,
    estimate_radii_of_gyration,
    estimate_radii_of_gyration_from_dimensions,
)
from digitalmodel.hydrodynamics.diffraction.report_data_models import (
    DiffractionReportData,
)
from digitalmodel.hydrodynamics.diffraction.report_generator import (
    generate_diffraction_report,
)
from digitalmodel.hydrodynamics.diffraction.resolver import (
    ASSUMPTION_CONTROLLED_FIELDS,
    OUTCOME_DESCRIPTIONS,
    OUTCOME_REQUIREMENTS,
    OUTCOME_SOLVE_TYPE,
    Outcome,
    PrincipalDimensions,
    ResolverConfig,
    ResolverInputs,
    resolve,
)
from digitalmodel.hydrodynamics.hull_library.lookup import HullMatch
from digitalmodel.hydrodynamics.hull_library.profile_schema import (
    HullProfile,
    HullStation,
    HullType,
)


def _write_box_mesh(path: Path) -> Path:
    path.write_text(
        "\n".join(
            [
                "# box mesh",
                "1.0 9.80665",
                "0 0",
                "2",
                "0 0 -2",
                "10 0 -2",
                "10 4 -2",
                "0 4 -2",
                "0 0 0",
                "10 0 0",
                "10 4 0",
                "0 4 0",
            ]
        ),
        encoding="utf-8",
    )
    return path


def _detailed_partial(mesh: Path) -> dict:
    return {
        "vessel": {
            "name": "detailed",
            "geometry": {
                "mesh_file": str(mesh),
                "mesh_format": "gdf",
                "symmetry": "none",
                "reference_point": [0.0, 0.0, 0.0],
                "waterline_z": 0.0,
                "length_units": "m",
            },
            "inertia": {
                "mode": "free_floating",
                "mass": 10_000.0,
                "centre_of_gravity": [5.0, 0.0, -1.0],
                "radii_of_gyration": [1.0, 2.5, 2.6],
                "cog_z": -1.0,
            },
        },
        "environment": {
            "water_depth": 100.0,
            "water_density": 1025.0,
            "gravity": 9.80665,
        },
        "frequencies": {
            "input_type": "frequency",
            "range": {"start": 0.2, "end": 2.0, "count": 30},
        },
        "wave_headings": {
            "range": {"start": 0.0, "end": 180.0, "increment": 15.0},
            "symmetry": True,
        },
    }


class FakeLookup:
    def __init__(self, score: float) -> None:
        self.score = score

    def get_hull_form(self, target):  # noqa: ANN001
        return HullMatch(
            hull_id="FAKE",
            similarity_score=self.score,
            scaling_factors={},
            matched_entry={"displacement_t": 12.0},
            source="fake",
        )


def test_barebones_mesh_water_depth_resolves_and_ledgers(tmp_path: Path) -> None:
    mesh = _write_box_mesh(tmp_path / "box.gdf")

    spec, ledger = resolve(
        Outcome.SHIP_RAOS,
        ResolverInputs(estimate_inertia=True, mesh_file=str(mesh), water_depth=50.0),
        hull_lookup=FakeLookup(0.1),
    )

    assert isinstance(spec, DiffractionSpec)
    assert spec.vessel.geometry.mesh_file == str(mesh)
    assert spec.vessel.inertia.mass > 0
    assert any(r.field == "vessel.principal_dimensions" for r in ledger)


def test_partial_dimensions_avoid_mesh_dimension_derivation(tmp_path: Path) -> None:
    mesh = _write_box_mesh(tmp_path / "box.gdf")

    spec, ledger = resolve(
        "ship_raos",
        ResolverInputs(
            estimate_inertia=True,
            dimensions=PrincipalDimensions(loa=20.0, beam=5.0, draft=2.0),
            mesh_file=str(mesh),
            water_depth=80.0,
            partial_spec={"vessel": {"name": "partial"}},
        ),
        hull_lookup=FakeLookup(0.1),
    )

    assert spec.vessel.name == "partial"
    assert not any(r.field == "vessel.principal_dimensions" for r in ledger)


def test_detailed_run_has_empty_ledger_and_report_empty_state(
    tmp_path: Path,
) -> None:
    mesh = _write_box_mesh(tmp_path / "box.gdf")

    spec, ledger = resolve(
        Outcome.SHIP_RAOS,
        ResolverInputs(partial_spec=_detailed_partial(mesh)),
    )

    assert spec.vessel.name == "detailed"
    assert len(ledger) == 0
    out = tmp_path / "report.html"
    generate_diffraction_report(
        DiffractionReportData(vessel_name="detailed", mode="compact"),
        out,
        assumption_ledger=ledger,
    )
    text = out.read_text(encoding="utf-8")
    assert 'id="assumptions"' in text
    assert "No assumed values" in text


def test_lookup_threshold_falls_through_below_near_threshold(
    tmp_path: Path,
) -> None:
    mesh = _write_box_mesh(tmp_path / "box.gdf")
    dims = PrincipalDimensions(loa=10.0, beam=4.0, draft=2.0)

    _, high_ledger = resolve(
        Outcome.SHIP_RAOS,
        ResolverInputs(estimate_inertia=True, dimensions=dims, mesh_file=str(mesh), water_depth=50.0),
        hull_lookup=FakeLookup(0.99),
    )
    _, low_ledger = resolve(
        Outcome.SHIP_RAOS,
        ResolverInputs(estimate_inertia=True, dimensions=dims, mesh_file=str(mesh), water_depth=50.0),
        hull_lookup=FakeLookup(0.1),
    )

    high_mass = [r for r in high_ledger if r.field == "vessel.inertia.mass"][0]
    low_mass = [r for r in low_ledger if r.field == "vessel.inertia.mass"][0]
    assert high_mass.source == AssumptionSource.DATABASE_LOOKUP
    assert high_mass.confidence == Confidence.HIGH
    assert low_mass.source == AssumptionSource.ESTIMATED_FROM_DATA


def test_dual_backend_ledger_field_and_report_render(tmp_path: Path) -> None:
    ledger = AssumptionLedger()
    ledger.record(
        "frequencies.range",
        {"start": 0.2},
        AssumptionSource.ASSUMED_DEFAULT,
        "default",
        Confidence.LOW,
    )

    assert "assumption_ledger" in {f.name for f in fields(RunResult)}
    assert "assumption_ledger" in {f.name for f in fields(AQWARunResult)}
    assert (
        RunResult(status=RunStatus.PENDING, assumption_ledger=ledger).assumption_ledger
        is ledger
    )
    assert (
        AQWARunResult(
            status=AQWARunStatus.PENDING, assumption_ledger=ledger
        ).assumption_ledger
        is ledger
    )

    out = tmp_path / "report.html"
    generate_diffraction_report(
        DiffractionReportData(vessel_name="vessel", mode="compact"),
        out,
        assumption_ledger=ledger,
    )
    assert 'id="assumptions"' in out.read_text(encoding="utf-8")


def test_inertia_mode_free_floating_vs_explicit(tmp_path: Path) -> None:
    mesh = _write_box_mesh(tmp_path / "box.gdf")
    dims = PrincipalDimensions(loa=10.0, beam=4.0, draft=2.0)

    free_spec, free_ledger = resolve(
        Outcome.SHIP_RAOS,
        ResolverInputs(
            estimate_inertia=True,
            dimensions=dims,
            mesh_file=str(mesh),
            water_depth=50.0,
            inertia_mode="free_floating",
        ),
        hull_lookup=FakeLookup(0.1),
    )
    explicit_spec, explicit_ledger = resolve(
        Outcome.SHIP_RAOS,
        ResolverInputs(
            estimate_inertia=True,
            dimensions=dims,
            mesh_file=str(mesh),
            water_depth=50.0,
            inertia_mode="explicit",
        ),
        hull_lookup=FakeLookup(0.1),
    )

    assert free_spec.vessel.inertia.radii_of_gyration is not None
    assert explicit_spec.vessel.inertia.radii_of_gyration is None
    assert explicit_spec.vessel.inertia.inertia_tensor is not None
    assert any(r.field == "vessel.inertia.radii_of_gyration" for r in free_ledger)
    assert not any(
        r.field == "vessel.inertia.radii_of_gyration" for r in explicit_ledger
    )


def test_no_circular_import_when_hull_library_imported_first() -> None:
    """Guard against the resolver re-introducing a circular import.

    The diffraction package eagerly imports ``resolver``; if ``resolver``
    imported ``parametric_spec_generator`` / ``hull_library`` at module load,
    the chain hull_library.mesh_generator -> bemrosetta -> diffraction.__init__
    -> resolver -> parametric_spec_generator -> hull_library.mesh_generator
    (half-initialised) raises ImportError. Those edges are lazy; this checks it
    in a fresh interpreter (same-process import caching would mask the cycle).
    """
    import subprocess
    import sys

    code = (
        "import digitalmodel.hydrodynamics.hull_library.mesh_generator\n"
        "import digitalmodel.hydrodynamics.diffraction\n"
        "from digitalmodel.hydrodynamics.diffraction import resolve, Outcome\n"
    )
    result = subprocess.run(
        [sys.executable, "-c", code], capture_output=True, text=True
    )
    assert result.returncode == 0, result.stderr


def test_explicit_inertia_tensor_origin_is_centre_of_mass(tmp_path: Path) -> None:
    mesh = _write_box_mesh(tmp_path / "box.gdf")
    spec, _ = resolve(
        Outcome.SHIP_RAOS,
        ResolverInputs(
            estimate_inertia=True,
            dimensions=PrincipalDimensions(loa=100.0, beam=20.0, draft=10.0),
            mesh_file=str(mesh),
            water_depth=100.0,
            inertia_mode="explicit",
        ),
        hull_lookup=FakeLookup(0.1),
    )

    # Empirical radii of gyration are CG-relative, so the estimated diagonal
    # tensor must be labelled centre_of_mass, not the schema default
    # body_origin (which would mis-state the reference for an offset CoG).
    assert spec.vessel.inertia.inertia_tensor is not None
    assert spec.vessel.inertia.inertia_tensor_origin == "centre_of_mass"


def _write_open_box_mesh(path: Path) -> Path:
    """Wetted box surface (bottom + 4 sides, open at z = 0), outward normals.

    The run entry points pass meshes through the blocking quality gate, which
    refuses the two disjoint plates of ``_write_box_mesh`` (D1-08).
    """
    bottom = ["0 4 -2", "10 4 -2", "10 0 -2", "0 0 -2"]
    sides = [
        ["0 0 -2", "10 0 -2", "10 0 0", "0 0 0"],
        ["10 0 -2", "10 4 -2", "10 4 0", "10 0 0"],
        ["10 4 -2", "0 4 -2", "0 4 0", "10 4 0"],
        ["0 4 -2", "0 0 -2", "0 0 0", "0 4 0"],
    ]
    vertices = bottom + [v for side in sides for v in side]
    path.write_text(
        "\n".join(["# open box mesh", "1.0 9.80665", "0 0", "5", *vertices]),
        encoding="utf-8",
    )
    return path


def test_ledger_travels_through_run_entrypoints(tmp_path: Path) -> None:
    from digitalmodel.hydrodynamics.diffraction.aqwa_runner import run_aqwa
    from digitalmodel.hydrodynamics.diffraction.orcawave_runner import run_orcawave

    mesh = _write_open_box_mesh(tmp_path / "box.gdf")
    spec, ledger = resolve(
        Outcome.SHIP_RAOS,
        ResolverInputs(estimate_inertia=True, mesh_file=str(mesh), water_depth=50.0),
        hull_lookup=FakeLookup(0.1),
    )
    assert len(ledger) > 0

    # The provenance ledger must ride the result from a real run entry point
    # (dry-run, license-free) so it reaches report generation — not only when
    # a caller hand-constructs the result object.
    orca_result = run_orcawave(
        spec,
        output_dir=tmp_path / "orca",
        dry_run=True,
        assumption_ledger=ledger,
    )
    assert orca_result.assumption_ledger is ledger

    aqwa_result = run_aqwa(
        spec,
        output_dir=tmp_path / "aqwa",
        dry_run=True,
        assumption_ledger=ledger,
    )
    assert aqwa_result.assumption_ledger is ledger


def test_mesh_units_symmetry_and_draft_use_waterline(tmp_path: Path) -> None:
    mesh = _write_box_mesh(tmp_path / "half_box.gdf")

    spec, ledger = resolve(
        Outcome.SHIP_RAOS,
        ResolverInputs(
            estimate_inertia=True,
            mesh_file=str(mesh),
            water_depth=50.0,
            partial_spec={
                "vessel": {
                    "geometry": {
                        "mesh_file": str(mesh),
                        "symmetry": "xz",
                        "length_units": "ft",
                        "waterline_z": 0.0,
                    }
                }
            },
        ),
        hull_lookup=FakeLookup(0.1),
    )

    assert spec.vessel.inertia.centre_of_gravity[0] == pytest.approx(1.524)
    assert spec.vessel.inertia.centre_of_gravity[2] == pytest.approx(-0.3048)
    dims_record = [r for r in ledger if r.field == "vessel.principal_dimensions"][0]
    assert dims_record.value["beam"] == pytest.approx(2.4384)
    assert dims_record.value["draft"] == pytest.approx(0.6096)


def test_mesh_dimension_derivation_fail_closed(tmp_path: Path) -> None:
    mesh = _write_box_mesh(tmp_path / "box.gdf")

    with pytest.raises(ValueError, match="unknown length_units"):
        resolve(
            Outcome.SHIP_RAOS,
            ResolverInputs(
                estimate_inertia=True,
                mesh_file=str(mesh),
                water_depth=50.0,
                partial_spec={
                    "vessel": {
                        "geometry": {
                            "mesh_file": str(mesh),
                            "length_units": "furlong",
                        }
                    }
                },
            ),
        )


def test_estimator_dimension_functions_match_profile_wrappers() -> None:
    profile = HullProfile(
        name="profile",
        hull_type=HullType.BARGE,
        stations=[
            HullStation(x_position=0.0, waterline_offsets=[(0.0, 1.0), (2.0, 1.0)]),
            HullStation(x_position=10.0, waterline_offsets=[(0.0, 1.0), (2.0, 1.0)]),
        ],
        length_bp=10.0,
        beam=4.0,
        draft=2.0,
        depth=3.0,
        source="test",
        block_coefficient=0.8,
        displacement=None,
    )
    dims = PrincipalDimensions(
        length_bp=10.0,
        beam=4.0,
        draft=2.0,
        block_coefficient=0.8,
    )

    assert estimate_mass(profile) == pytest.approx(estimate_mass_from_dimensions(dims))
    assert estimate_cog(profile) == estimate_cog_from_dimensions(dims)
    assert estimate_radii_of_gyration(
        profile
    ) == estimate_radii_of_gyration_from_dimensions(dims)


def test_assumption_controlled_manifest_is_ledgered(tmp_path: Path) -> None:
    mesh = _write_box_mesh(tmp_path / "box.gdf")
    _, ledger = resolve(
        Outcome.QTF,
        ResolverInputs(estimate_inertia=True, mesh_file=str(mesh), water_depth=50.0),
        hull_lookup=FakeLookup(0.1),
    )

    recorded = {record.field for record in ledger}
    expected = {
        "vessel.geometry.mesh_format",
        "vessel.geometry.symmetry",
        "vessel.geometry.reference_point",
        "vessel.geometry.waterline_z",
        "vessel.geometry.length_units",
        "vessel.inertia.mass",
        "vessel.inertia.centre_of_gravity",
        "vessel.inertia.radii_of_gyration",
        "vessel.inertia.cog_z",
        "environment.water_density",
        "environment.gravity",
        "frequencies.range",
        "wave_headings.range",
        "solver_options.qtf_calculation",
    }
    assert expected <= recorded
    assert expected <= set(ASSUMPTION_CONTROLLED_FIELDS)


def test_outcome_requirements_are_data_driven(tmp_path: Path) -> None:
    mesh = _write_box_mesh(tmp_path / "box.gdf")
    spec, _ = resolve(
        Outcome.QTF,
        ResolverInputs(estimate_inertia=True, mesh_file=str(mesh), water_depth=50.0),
        hull_lookup=FakeLookup(0.1),
    )

    assert "solver_options.qtf_calculation" in OUTCOME_REQUIREMENTS[Outcome.QTF]
    assert spec.solver_options.qtf_calculation is True


# --- broadened outcome set -------------------------------------------------


def test_mean_drift_outcome_sets_solve_type(tmp_path: Path) -> None:
    mesh = _write_box_mesh(tmp_path / "box.gdf")
    spec, ledger = resolve(
        Outcome.MEAN_DRIFT,
        ResolverInputs(estimate_inertia=True, mesh_file=str(mesh), water_depth=50.0),
        hull_lookup=FakeLookup(0.1),
    )
    assert spec.solver_options.solve_type == "mean_drift"
    # Mean drift is a second-order mean force, not a QTF run.
    assert spec.solver_options.resolved_qtf().enabled is False
    assert any(r.field == "solver_options.solve_type" for r in ledger)


def test_diagonal_qtf_outcome_enables_qtf(tmp_path: Path) -> None:
    mesh = _write_box_mesh(tmp_path / "box.gdf")
    spec, _ = resolve(
        Outcome.DIAGONAL_QTF,
        ResolverInputs(estimate_inertia=True, mesh_file=str(mesh), water_depth=50.0),
        hull_lookup=FakeLookup(0.1),
    )
    assert spec.solver_options.solve_type == "diagonal_qtf"
    assert spec.solver_options.resolved_qtf().enabled is True


def test_full_qtf_outcome_enables_qtf(tmp_path: Path) -> None:
    mesh = _write_box_mesh(tmp_path / "box.gdf")
    spec, ledger = resolve(
        "full_qtf",  # string form also accepted
        ResolverInputs(estimate_inertia=True, mesh_file=str(mesh), water_depth=50.0),
        hull_lookup=FakeLookup(0.1),
    )
    assert spec.solver_options.solve_type == "full_qtf"
    assert spec.solver_options.resolved_qtf().enabled is True
    assert any(r.field == "solver_options.solve_type" for r in ledger)


def test_legacy_qtf_outcome_unchanged(tmp_path: Path) -> None:
    # Back-compat: the generic QTF outcome still uses the flat flag and does
    # not force a QTF solve type.
    mesh = _write_box_mesh(tmp_path / "box.gdf")
    spec, _ = resolve(
        Outcome.QTF,
        ResolverInputs(estimate_inertia=True, mesh_file=str(mesh), water_depth=50.0),
        hull_lookup=FakeLookup(0.1),
    )
    assert spec.solver_options.qtf_calculation is True


def test_every_outcome_has_requirements_and_description() -> None:
    for outcome in Outcome:
        assert outcome in OUTCOME_REQUIREMENTS, outcome
        assert outcome in OUTCOME_DESCRIPTIONS, outcome
    # The solve-type-driven outcomes are a subset of the full set.
    assert set(OUTCOME_SOLVE_TYPE).issubset(set(Outcome))


def test_partial_inertia_stops_before_lookup_or_mesh_read():
    from digitalmodel.hydrodynamics.diffraction.resolver import MissingInertiaError

    inputs = ResolverInputs(mesh_file="absent.gdf", water_depth=50,
                            partial_spec={"vessel": {"inertia": {"mass": 82000}}})
    with pytest.raises(MissingInertiaError) as error:
        resolve("ship_raos", inputs)
    assert error.value.missing == [
        "vessel.inertia.centre_of_gravity", "vessel.inertia.radii_of_gyration"
    ]


def test_explicit_free_floating_inputs_skip_estimation():
    inertia = {"mass": 82000, "centre_of_gravity": [5, 0, -1],
               "radii_of_gyration": [1.291, 2.944, 3.109]}
    spec, ledger = resolve("ship_raos", ResolverInputs(
        mesh_file="absent.gdf", water_depth=50, partial_spec={"vessel": {"inertia": inertia}}
    ))
    assert spec.vessel.inertia.cog_z == -1
    assert not any(r.field in {"vessel.principal_dimensions", "vessel.hull_lookup"}
                   for r in ledger)


def test_opt_in_records_basis_without_mutating_template(tmp_path):
    template = {"metadata": {"tags": ["box"]}}
    spec, ledger = resolve("ship_raos", ResolverInputs(
        estimate_inertia=True, water_depth=50, partial_spec=template,
        mesh_file=str(_write_box_mesh(tmp_path / "box.gdf")),
    ), hull_lookup=FakeLookup(0.1))
    assert template["metadata"]["tags"] == ["box"]
    assert spec.metadata.tags == ["box", "uncited-estimate:vessel.inertia"]
    rows = [r for r in ledger if r.field.startswith("vessel.inertia.")]
    assert len(rows) == 4
    assert all(r.basis.startswith("uncited estimate") for r in rows)


def _box_inputs(length=100):
    return dict(mesh_file="box.gdf", estimate_inertia=True, water_depth=50,
                dimensions=dict(loa=length, beam=20, draft=5))


@pytest.mark.parametrize(("source", "length", "kg"), [
    ("catalog", 100, 10_250_000), ("panel_catalog", 80, 8_200_000),
])
def test_matched_box_displacement(source, length, kg):
    from types import SimpleNamespace

    from unittest.mock import Mock

    from digitalmodel.hydrodynamics.hull_library.lookup import (
        HullCatalog, HullCatalogEntry, HullLookup, PanelCatalog,
    )

    # Synthetic submerged box, displacement = 1025 kg/m³ * L * 20 * 5.
    profile = SimpleNamespace(displacement=10250, length_bp=100, beam=20, draft=5)
    entry = SimpleNamespace(hull_id="box", displacement_t=10250,
                            length_m=100, beam_m=20, draft_m=5)
    if source == "catalog":
        catalog = Mock(spec=HullCatalog)
        catalog.list_hulls.return_value = ["box"]
        catalog.get_hull.return_value = Mock(spec=HullCatalogEntry, profile=profile)
    else:
        catalog = Mock(spec=PanelCatalog, entries=[entry])
    inputs = _box_inputs(length)
    if source == "catalog":
        # Profile length is between perpendiculars even when LOA is also known.
        inputs["dimensions"].update(loa=105, length_bp=length)
    spec, _ = resolve("ship_raos", inputs, hull_lookup=HullLookup(catalog))
    assert spec.vessel.inertia.mass == pytest.approx(kg)


def test_mesh_waterline_and_midpoint(tmp_path):
    mesh = tmp_path / "box.gdf"
    mesh.write_text("-50000 -10000 -3000\n50000 10000 2000\n")
    geometry = {"length_units": "mm", "waterline_z": 2}
    spec, ledger = resolve("ship_raos", dict(
        mesh_file=str(mesh), estimate_inertia=True, water_depth=50,
        partial_spec={"vessel": {"geometry": geometry}},
    ), hull_lookup=FakeLookup(0))
    dims = next(r.value for r in ledger if r.field == "vessel.principal_dimensions")
    assert dims["draft"] == pytest.approx(5)  # 2 m - (-3000 mm)
    assert spec.vessel.inertia.centre_of_gravity[0] == 0


def test_midships_in_centred_mesh(tmp_path):
    mesh = tmp_path / "box.gdf"
    mesh.write_text("-50 -10 -5\n50 10 0\n")
    spec, _ = resolve("ship_raos", dict(mesh_file=str(mesh), estimate_inertia=True,
                                        water_depth=50), hull_lookup=FakeLookup(0))
    assert spec.vessel.inertia.centre_of_gravity[0] == 0


def test_freshwater_fallback():
    inputs = _box_inputs()
    inputs["dimensions"] = dict(loa=200, beam=30, draft=10)
    inputs["partial_spec"] = {"environment": {"water_density": 1000}}
    spec, _ = resolve("ship_raos", inputs, hull_lookup=FakeLookup(0))
    assert spec.vessel.inertia.mass == 39_000_000  # 0.65 * 200 * 30 * 10 * 1000


def test_full_qtf_refuses_first_order():
    with pytest.raises(ValueError, match="solve_type"):
        resolve("full_qtf", dict(**_box_inputs(), partial_spec={
            "solver_options": {"solve_type": "potential_only"},
        }), hull_lookup=FakeLookup(0))


@pytest.mark.parametrize("field", ["water_depth", "mass", "partial_depth"])
def test_boolean_depth_or_mass(field):
    inputs = _box_inputs()
    if field == "water_depth":
        inputs["water_depth"] = True
    elif field == "partial_depth":
        del inputs["water_depth"]
        inputs["partial_spec"] = {"environment": {"water_depth": True}}
    else:
        inputs["partial_spec"] = {"vessel": {"inertia": {"mass": True}}}
    with pytest.raises(ValueError, match="water_depth|mass"):
        resolve("ship_raos", inputs, hull_lookup=FakeLookup(0))


def test_numeric_mass_before_tensor_estimate():
    spec, _ = resolve("ship_raos", dict(**_box_inputs(), partial_spec={
        "vessel": {"inertia": {"mode": "explicit", "mass": "1.025e7"}},
    }))
    assert spec.vessel.inertia.inertia_tensor["Iyy"] == 6_406_250_000  # M (0.25 L)²


def test_panel_loa_controls_selection_and_mass_but_not_pitch_radius():
    from digitalmodel.hydrodynamics.hull_library.lookup import (
        HullLookup, PanelCatalog, PanelCatalogEntry,
    )

    # Synthetic panel hulls. The 95 m hull would win if LBP were used for lookup.
    panel = PanelCatalogEntry(
        hull_id="overall", hull_type="ship", name="test", source="synthetic",
        panel_format="gdf", file_path="box.gdf", length_m=100, beam_m=20,
        draft_m=5, displacement_t=7000,
    )
    shorter = panel.model_copy(update={"hull_id": "short", "length_m": 95,
                                       "displacement_t": 6000})
    inputs = _box_inputs(np.int32(100))
    inputs["dimensions"]["length_bp"] = np.int32(95)
    inputs["inertia_mode"] = "explicit"
    for entries in ([panel], [panel, shorter]):
        spec, ledger = resolve("ship_raos", inputs,
                               hull_lookup=HullLookup(PanelCatalog(entries=entries)))
        assert next(r.value for r in ledger if r.field == "vessel.hull_lookup") == "overall"
        assert spec.vessel.inertia.mass == 7_000_000  # 7000 t × 1000 kg/t, unit scale
        assert spec.vessel.inertia.inertia_tensor["Iyy"] == 3_948_437_500  # M (95/4)²


@pytest.mark.parametrize("bad", [
    True, np.bool_(True), np.ma.masked, np.nan, np.timedelta64(1, "s"),
    np.datetime64("2026-01-01"), 1 + 0j, "bad", 0,
])
def test_invalid_catalogue_displacement_is_not_mass(bad):
    from unittest.mock import Mock

    lookup = Mock()
    lookup.get_hull_form.return_value = HullMatch(
        hull_id="invalid", similarity_score=1, scaling_factors={},
        matched_entry={"displacement_t": bad}, source="panel_catalog",
    )
    with pytest.raises((TypeError, ValueError), match="displacement_t"):
        resolve("ship_raos", _box_inputs(), hull_lookup=lookup)
