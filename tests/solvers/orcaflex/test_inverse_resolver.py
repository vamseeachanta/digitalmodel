"""Tests for the OrcaFlex inverse resolver (license-free, offline).

Mirrors the diffraction resolver tests: outcome + sparse inputs -> complete
ProjectInputSpec + AssumptionLedger, generatable by ModularModelGenerator.
"""

from __future__ import annotations

import math
import numpy as np
from pathlib import Path

import pytest

from digitalmodel.solvers.orcaflex.inverse_resolver import (
    MOORING_OUTCOMES,
    OUTCOME_DESCRIPTIONS,
    PIPELINE_OUTCOMES,
    RISER_OUTCOMES,
    MooringResolverInputs,
    Outcome,
    PipelineResolverInputs,
    RiserResolverInputs,
    resolve,
)
from digitalmodel.solvers.orcaflex.modular_generator import ModularModelGenerator
from digitalmodel.solvers.orcaflex.modular_generator.schema import ProjectInputSpec


def test_barebones_outcome_resolves_to_valid_mooring_spec() -> None:
    spec, ledger = resolve(Outcome.MOORING_STRENGTH)
    assert isinstance(spec, ProjectInputSpec)
    assert spec.mooring is not None
    assert spec.pipeline is None and spec.riser is None and spec.generic is None
    assert len(spec.mooring.lines) == 8
    # Barebones -> everything assumed -> non-empty ledger (no silent assumptions).
    fields = {r.field for r in ledger.rows()}
    assert "environment.water.depth" in fields
    assert "mooring.num_lines" in fields


def test_string_outcome_accepted() -> None:
    spec, _ = resolve("mooring_strength")
    assert spec.metadata.structure == "mooring"


def test_supplied_inputs_are_honored_and_not_ledgered() -> None:
    spec, ledger = resolve(
        Outcome.MOORING_STRENGTH,
        MooringResolverInputs(
            water_depth=1500.0, num_lines=12, chain_diameter=0.13, chain_grade="R5"
        ),
    )
    assert spec.environment.water.depth == 1500.0
    assert len(spec.mooring.lines) == 12
    seg = spec.mooring.lines[0].segments[0]
    assert seg.diameter == 0.13
    assert seg.grade.value == "R5"
    fields = {r.field for r in ledger.rows()}
    # User-supplied values are not recorded as assumptions.
    assert "environment.water.depth" not in fields
    assert "mooring.num_lines" not in fields
    assert "mooring.chain_diameter" not in fields


def test_outcome_drives_simulation_stages() -> None:
    strength, _ = resolve(Outcome.MOORING_STRENGTH)
    pretension, _ = resolve(Outcome.MOORING_PRETENSION)
    assert strength.simulation.stages == [8, 16]
    assert pretension.simulation.stages == [10]


def test_anchor_radius_scales_with_water_depth() -> None:
    shallow, _ = resolve(
        Outcome.MOORING_STRENGTH, MooringResolverInputs(water_depth=100)
    )
    deep, _ = resolve(Outcome.MOORING_STRENGTH, MooringResolverInputs(water_depth=1000))
    shallow_r = shallow.mooring.lines[0].anchor.position[0]
    deep_r = deep.mooring.lines[0].anchor.position[0]
    assert deep_r > shallow_r


def test_pretension_applied_when_supplied() -> None:
    spec, ledger = resolve(
        Outcome.MOORING_STRENGTH, MooringResolverInputs(pretension=1200.0)
    )
    assert all(line.pretension == 1200.0 for line in spec.mooring.lines)
    recorded = {row.field: row.value for row in ledger.rows()}
    for i, line in enumerate(spec.mooring.lines):
        expected = [f + 0.01 * (a - f) for f, a in zip(line.fairlead.position, line.anchor.position)]
        assert line.line_end_position == pytest.approx(expected)
        assert recorded[f"mooring.lines[{i}].line_end_position"] == line.line_end_position


def _host_inputs(position: list[float], heading: float) -> MooringResolverInputs:
    vessel = {"name": "vessel_1", "initial_position": position,
              "properties": {"InitialHeading": heading}}
    return MooringResolverInputs(
        water_depth=100.0, num_lines=4, fairlead_radius=20.0, anchor_radius=1020.0,
        pretension=500.0, partial_spec={"generic": {"vessels": [vessel]}},
    )


def _global_fairlead(local: list[float], position: list[float], heading: float) -> list[float]:
    c, s = math.cos(math.radians(heading)), math.sin(math.radians(heading))
    x, y, z = local
    return [position[0] + c * x - s * y, position[1] + s * x + c * y, position[2] + z]


def test_free_end_interpolates_from_global_fairlead_on_rotated_host() -> None:
    position, heading = [5.0, -3.0, 0.0], 90.0
    spec, _ = resolve(Outcome.MOORING_STRENGTH, _host_inputs(position, heading))
    for line in spec.mooring.lines:
        fairlead = _global_fairlead(line.fairlead.position, position, heading)
        expected = [f + 0.01 * (a - f) for f, a in zip(fairlead, line.anchor.position)]
        assert line.line_end_position == pytest.approx(expected)


def test_free_end_is_separated_from_translated_host_fairlead() -> None:
    # Fairlead radius 20 m, anchor radius 1,020 m, depth 100 m, host at [10, 0, -1] m:
    # the local-frame chord previously placed End B on the global fairlead.
    position = [10.0, 0.0, -1.0]
    spec, _ = resolve(Outcome.MOORING_STRENGTH, _host_inputs(position, 0.0))
    for line in spec.mooring.lines:
        fairlead = _global_fairlead(line.fairlead.position, position, 0.0)
        chord = math.dist(fairlead, line.anchor.position)
        wire = math.dist(fairlead, line.line_end_position)
        assert wire == pytest.approx(0.01 * chord)
        assert wire > 9.0


def _mooring_inputs(generic: object) -> MooringResolverInputs:
    return MooringResolverInputs(
        water_depth=100.0, num_lines=4, fairlead_radius=20.0, anchor_radius=1020.0,
        pretension=500.0, partial_spec={"generic": generic},
    )


def test_free_end_accepts_generic_model_object() -> None:
    # A GenericModel object (not a dict) as partial_spec["generic"] resolved at the base.
    from digitalmodel.solvers.orcaflex.modular_generator.schema.generic import (
        GenericModel,
        GenericVessel,
    )

    position = [10.0, 0.0, -1.0]
    generic = GenericModel(vessels=[GenericVessel(name="vessel_1", initial_position=position)])
    spec, _ = resolve(Outcome.MOORING_STRENGTH, _mooring_inputs(generic))
    for line in spec.mooring.lines:
        fairlead = _global_fairlead(line.fairlead.position, position, 0.0)
        chord = math.dist(fairlead, line.anchor.position)
        assert math.dist(fairlead, line.line_end_position) == pytest.approx(0.01 * chord)


def test_free_end_uses_6d_buoy_initial_attitude_yaw() -> None:
    # 6D buoy at x = 40 m with yaw 180 deg: the fairlead at local x = 20 m lies at
    # global x = 20 m, so End B is at 20 + 0.01 * (1020 - 20) = 30 m.
    buoy = {"name": "vessel_1", "initial_position": [40.0, 0.0, 0.0],
            "properties": {"InitialAttitude": [0.0, 0.0, 180.0]}}
    spec, _ = resolve(Outcome.MOORING_STRENGTH, _mooring_inputs({"buoys_6d": [buoy]}))
    line_1 = spec.mooring.lines[0]
    assert line_1.fairlead.position[:2] == pytest.approx([20.0, 0.0])
    assert line_1.line_end_position[0] == pytest.approx(30.0)
    assert line_1.line_end_position[1] == pytest.approx(0.0, abs=1e-9)


@pytest.mark.parametrize("as_model", [False, True], ids=["dict", "model"])
@pytest.mark.parametrize(
    ("typed_fields", "expected_end_b"),
    [
        pytest.param({}, [39.9, 0.0, -1.99], id="omitted"),
        pytest.param({"initial_position": None}, [30.0, 0.0, -1.0], id="explicit-null"),
    ],
)
def test_free_end_initial_position_precedence(as_model, typed_fields, expected_end_b) -> None:
    from digitalmodel.solvers.orcaflex.modular_generator.schema.generic import GenericModel

    vessel = {"name": "vessel_1", "properties": {"InitialPosition": [10, 0, -1]}, **typed_fields}
    generic = {"vessels": [vessel]}
    inputs = _mooring_inputs(GenericModel(**generic) if as_model else generic)
    spec, _ = resolve(Outcome.MOORING_STRENGTH, inputs)
    assert spec.mooring.lines[0].line_end_position == pytest.approx(expected_end_b)


def test_partial_spec_mooring_is_used_verbatim() -> None:
    partial = {
        "mooring": {
            "lines": [
                {
                    "name": "L1",
                    "segments": [
                        {"type": "chain", "diameter": 0.1, "length": 500, "grade": "R3"}
                    ],
                    "anchor": {"type": "anchor", "position": [800, 0, -200]},
                    "fairlead": {
                        "type": "fairlead",
                        "position": [40, 0, 0],
                        "vessel": "v",
                    },
                }
            ]
        }
    }
    spec, ledger = resolve(
        Outcome.MOORING_STRENGTH, MooringResolverInputs(partial_spec=partial)
    )
    assert len(spec.mooring.lines) == 1
    assert spec.mooring.lines[0].name == "L1"
    # The user-supplied mooring is not re-derived, so no mooring.* assumptions.
    assert not any(r.field.startswith("mooring.") for r in ledger.rows())


def test_generates_orcaflex_model_yaml(tmp_path: Path) -> None:
    # Typed moorings reference hosts; the caller supplies their definitions.
    spec, _ = resolve(
        Outcome.MOORING_STRENGTH,
        MooringResolverInputs(
            partial_spec={"generic": {"vessels": [{"name": "vessel_1"}]}}
        ),
    )
    out = tmp_path / "model"
    ModularModelGenerator.from_spec(spec).generate(out)
    assert (out / "master.yml").exists()
    assert any(out.rglob("*.yml"))


def test_every_outcome_has_a_description() -> None:
    for outcome in Outcome:
        assert outcome in OUTCOME_DESCRIPTIONS, outcome
    assert MOORING_OUTCOMES.issubset(set(Outcome))
    assert RISER_OUTCOMES.issubset(set(Outcome))
    assert PIPELINE_OUTCOMES.issubset(set(Outcome))
    # Families partition the outcome set without overlap.
    assert MOORING_OUTCOMES | RISER_OUTCOMES | PIPELINE_OUTCOMES == set(Outcome)
    assert not (MOORING_OUTCOMES & RISER_OUTCOMES)
    assert not (RISER_OUTCOMES & PIPELINE_OUTCOMES)


def test_unsupported_outcome_raises() -> None:
    with pytest.raises(ValueError):
        resolve("buckling_check")  # not a defined Outcome


def test_inputs_must_match_outcome_family() -> None:
    # A riser outcome cannot be resolved with mooring inputs.
    with pytest.raises(ValueError):
        resolve(Outcome.RISER_STATIC, MooringResolverInputs(water_depth=500))


# ---------------------------------------------------------------------------
# Riser outcomes
# ---------------------------------------------------------------------------


def test_barebones_riser_resolves_to_valid_spec() -> None:
    spec, ledger = resolve(Outcome.RISER_STATIC)
    assert isinstance(spec, ProjectInputSpec)
    assert spec.riser is not None
    assert spec.mooring is None and spec.pipeline is None and spec.generic is None
    assert spec.metadata.structure == "riser"
    assert len(spec.riser.lines) == 1
    assert len(spec.riser.line_types) == 1
    fields = {r.field for r in ledger.rows()}
    assert "riser.outer_diameter" in fields
    assert "riser.bottom_position" in fields
    assert "environment.water.depth" in fields


def test_string_riser_outcome_accepted() -> None:
    spec, _ = resolve("riser_static")
    assert spec.riser is not None


def test_riser_supplied_inputs_honored_and_not_ledgered() -> None:
    spec, ledger = resolve(
        Outcome.RISER_DYNAMIC,
        RiserResolverInputs(
            water_depth=1200.0,
            outer_diameter=0.4,
            wall_thickness=0.03,
            length=2000.0,
            vessel_name="FPSO_A",
            configuration="lazy_wave",
        ),
    )
    assert spec.environment.water.depth == 1200.0
    lt = spec.riser.line_types[0]
    assert lt.outer_diameter == 0.4
    assert lt.inner_diameter == 0.34  # 0.4 - 2*0.03
    line = spec.riser.lines[0]
    assert line.get_total_length() == 2000.0
    assert spec.riser.vessel.name == "FPSO_A"
    assert line.configuration.value == "lazy_wave"
    fields = {r.field for r in ledger.rows()}
    assert "riser.outer_diameter" not in fields
    assert "riser.wall_thickness" not in fields
    assert "riser.length" not in fields
    assert "riser.vessel_name" not in fields
    # Stiffness/mass are always derived (never user-supplied) -> still ledgered.
    assert "riser.axial_stiffness" in fields


def test_riser_outcome_drives_simulation_stages() -> None:
    static, _ = resolve(Outcome.RISER_STATIC)
    dynamic, _ = resolve(Outcome.RISER_DYNAMIC)
    assert static.simulation.stages == [10]
    assert dynamic.simulation.stages == [8, 16]


def test_riser_bottom_position_scales_with_water_depth() -> None:
    shallow, _ = resolve(Outcome.RISER_STATIC, RiserResolverInputs(water_depth=200))
    deep, _ = resolve(Outcome.RISER_STATIC, RiserResolverInputs(water_depth=1500))
    shallow_x = shallow.riser.lines[0].end_b.position[0]
    deep_x = deep.riser.lines[0].end_b.position[0]
    assert deep_x > shallow_x


def test_riser_touchdown_is_fixed_at_the_global_seabed_depth() -> None:
    """The touchdown sits at z = -depth (global), so End B is Fixed, not Anchored.

    Anchored measures z up from the seabed: z = -1500 there would place End B
    1,500 m below a 1,500 m seabed (#3988).
    """
    spec, _ = resolve(Outcome.RISER_STATIC, RiserResolverInputs(water_depth=1500))
    end_b = spec.riser.lines[0].end_b
    assert end_b.type.value == "fixed"
    assert end_b.position[2] == -1500.0


def test_generated_riser_line_end_b_is_fixed_at_the_seabed(tmp_path: Path) -> None:
    """The generated OrcaFlex line, not only the spec, has End B Fixed at z = -1500 (#3988)."""
    import yaml

    spec, _ = resolve(Outcome.RISER_STATIC, RiserResolverInputs(water_depth=1500))
    out = tmp_path / "riser_model"
    ModularModelGenerator.from_spec(spec).generate(out)
    data = yaml.safe_load((out / "includes" / "07_riser_lines.yml").read_text(encoding="utf-8"))
    line = data["Lines"][0]
    key = next(k for k in line if str(k).startswith("Connection, ConnectionX"))
    end_a, end_b = line[key]
    assert end_b[:4] == ["Fixed", 1525.0, 0.0, -1500.0]
    assert end_a[0] == "vessel_1"


def test_caller_bottom_position_is_global_and_written_as_given(tmp_path: Path) -> None:
    """A caller-supplied bottom position is a global point, written Fixed as given.

    Behaviour from #5733, pinned here by #5749: before #5733 End B was Anchored,
    so z = 0 meant 0 m above a 1,500 m seabed (global -1,500 m).  It is now
    Fixed, so z = 0 is the global point at the surface and z = -1,500 is the
    seabed.  The resolver does not move a caller's point to the seabed.
    """
    import yaml

    for given in ([800.0, 10.0, -1500.0], [800.0, 10.0, 0.0]):
        spec, _ = resolve(
            Outcome.RISER_STATIC,
            RiserResolverInputs(water_depth=1500, bottom_position=given),
        )
        end_b = spec.riser.lines[0].end_b
        assert end_b.type.value == "fixed"
        assert list(end_b.position) == given
        out = tmp_path / f"riser_{int(given[2])}"
        ModularModelGenerator.from_spec(spec).generate(out)
        data = yaml.safe_load(
            (out / "includes" / "07_riser_lines.yml").read_text(encoding="utf-8"))
        line = data["Lines"][0]
        key = next(k for k in line if str(k).startswith("Connection, ConnectionX"))
        assert line[key][1][:4] == ["Fixed", *given]


def test_partial_spec_riser_is_used_verbatim() -> None:
    partial = {
        "riser": {
            "vessel": {"name": "v"},
            "line_types": [
                {
                    "name": "lt",
                    "outer_diameter": 0.3,
                    "inner_diameter": 0.25,
                    "mass_per_length": 0.15,
                    "bending_stiffness": 20000.0,
                    "axial_stiffness": 2.0e6,
                }
            ],
            "lines": [
                {
                    "name": "R1",
                    "end_a": {"type": "vessel", "name": "v", "position": [40, 0, -10]},
                    "end_b": {"type": "fixed", "position": [800, 0, -1000]},
                    "sections": [
                        {"line_type": "lt", "length": 1400, "segment_length": 10}
                    ],
                }
            ],
        }
    }
    spec, ledger = resolve(
        Outcome.RISER_STATIC, RiserResolverInputs(partial_spec=partial)
    )
    assert len(spec.riser.lines) == 1
    assert spec.riser.lines[0].name == "R1"
    assert not any(r.field.startswith("riser.") for r in ledger.rows())


def test_generates_riser_model_yaml(tmp_path: Path) -> None:
    spec, _ = resolve(Outcome.RISER_DYNAMIC)
    out = tmp_path / "riser_model"
    ModularModelGenerator.from_spec(spec).generate(out)
    assert (out / "master.yml").exists()
    assert any(out.rglob("*.yml"))


# ---------------------------------------------------------------------------
# Pipeline outcomes
# ---------------------------------------------------------------------------


SUPPORT = {"environment": {"seabed": {"stiffness": {"normal": 100}}}}


def test_supported_pipeline_resolves_to_valid_spec() -> None:
    spec, ledger = resolve(Outcome.PIPELINE_ONBOTTOM, {"partial_spec": SUPPORT})
    assert isinstance(spec, ProjectInputSpec)
    assert spec.pipeline is not None
    assert spec.mooring is None and spec.riser is None and spec.generic is None
    assert spec.metadata.structure == "pipeline"
    assert len(spec.pipeline.segments) == 1
    fields = {r.field for r in ledger.rows()}
    assert "pipeline.outer_diameter" in fields
    assert "pipeline.wall_thickness" in fields
    assert "pipeline.coatings.corrosion" in fields


def test_string_pipeline_outcome_accepted() -> None:
    spec, _ = resolve("pipeline_lay")
    assert spec.pipeline is not None


def test_pipeline_supplied_inputs_honored_and_not_ledgered() -> None:
    spec, ledger = resolve(
        Outcome.PIPELINE_LAY,
        PipelineResolverInputs(
            outer_diameter=0.6,
            wall_thickness=0.03,
            length=5000.0,
            material="X70",
        ),
    )
    assert spec.pipeline.dimensions.outer_diameter == 0.6
    assert spec.pipeline.dimensions.wall_thickness == 0.03
    assert spec.pipeline.material == "X70"
    assert sum(s.length for s in spec.pipeline.segments) == 5000.0
    fields = {r.field for r in ledger.rows()}
    assert "pipeline.outer_diameter" not in fields
    assert "pipeline.wall_thickness" not in fields
    assert "pipeline.length" not in fields
    assert "pipeline.material" not in fields


def test_pipeline_outcome_drives_simulation_stages() -> None:
    onbottom, _ = resolve(Outcome.PIPELINE_ONBOTTOM, {"partial_spec": SUPPORT})
    lay, _ = resolve(Outcome.PIPELINE_LAY)
    assert onbottom.simulation.stages == [10]
    assert lay.simulation.stages == [8, 16]


def test_partial_spec_pipeline_is_used_verbatim() -> None:
    partial = {
        "pipeline": {
            "name": "Trunkline",
            "material": "X65",
            "dimensions": {"outer_diameter": 0.5, "wall_thickness": 0.025},
            "coatings": {"corrosion": {"thickness": 0.004, "density": 1.3}},
            "segments": [{"type": "main", "length": 3000, "segment_length": 12}],
        }
    }
    spec, ledger = resolve(
        Outcome.PIPELINE_ONBOTTOM, PipelineResolverInputs(partial_spec={**SUPPORT, **partial})
    )
    assert spec.pipeline.name == "Trunkline"
    assert not any(r.field.startswith("pipeline.") for r in ledger.rows())


def test_generates_pipeline_model_yaml(tmp_path: Path) -> None:
    spec, _ = resolve(Outcome.PIPELINE_ONBOTTOM, {"partial_spec": SUPPORT})
    out = tmp_path / "pipeline_model"
    ModularModelGenerator.from_spec(spec).generate(out)
    assert (out / "master.yml").exists()
    assert any(out.rglob("*.yml"))


def test_ledger_comes_from_shared_common_module() -> None:
    # The promoted ledger is importable from the neutral location and used here.
    from digitalmodel.common.assumption_ledger import AssumptionLedger

    _, ledger = resolve(Outcome.MOORING_STRENGTH)
    assert isinstance(ledger, AssumptionLedger)


@pytest.mark.parametrize("normal", [None, 0, float("inf")])
def test_onbottom_requires_support(normal):
    seabed = {} if normal is None else {"stiffness": {"normal": normal}}
    with pytest.raises(ValueError, match="normal"):
        resolve("pipeline_onbottom", {"partial_spec": {"environment": {"seabed": seabed}}})


def test_onbottom_connections_at_coated_radius(tmp_path):
    import yaml

    seabed = {"stiffness": {"normal": 100}}
    spec, _ = resolve("pipeline_onbottom", {"partial_spec": {"environment": {"seabed": seabed}}})
    ModularModelGenerator.from_spec(spec).generate(tmp_path)
    line = yaml.safe_load(next(tmp_path.rglob("07_lines.yml")).read_text())["Lines"][0]
    ends = next(value for key, value in line.items() if key.startswith("Connection,"))
    # Level bed, 100 m depth plus 0.508/2 + 0.003 m to the centreline.
    assert [end[0] for end in ends] == ["Fixed", "Fixed"]
    assert [end[3] for end in ends] == pytest.approx([-99.743, -99.743])
    assert ends[1][1] - ends[0][1] == 2000


def test_riser_transverse_span():
    spec, _ = resolve("riser_static", {"bottom_position": [25, 150, -100]})
    assert spec.riser.lines[0].get_total_length() == pytest.approx(1.2 * math.hypot(150, 90), abs=0.0005)


def test_trimmed_vessel_needs_explicit_riser_length(tmp_path):
    import yaml

    connections = "Connection, ConnectionX, ConnectionY, ConnectionZ"
    sections = "LineType, Length, TargetSegmentLength"
    top, bottom = [25, 0, -10], [175, 0, -100]
    generic = {
        "vessels": [{"name": "Ship", "initial_position": [0, 0, 0],
                     "properties": {"InitialTrim": 2, "VesselType": "Hull"}}],
        "vessel_types": [{"name": "Hull"}],
        "line_types": [{"name": "riser_pipe", "properties": {"Category": "General"}}],
        "lines": [{"name": "riser_1", "properties": {
            connections: [["Ship", *top], ["Fixed", *bottom]],
            sections: [["riser_pipe", 220, 5]],
        }}],
    }
    inputs = dict(water_depth=np.int32(100), vessel_name="Ship", top_position=top,
                  bottom_position=bottom, partial_spec={"generic": generic})
    spec, ledger = resolve("riser_static", dict(inputs, length=np.int32(220)))
    assert spec.riser.lines[0].get_total_length() == 220
    assert "riser.length" not in {row.field for row in ledger.rows()}
    ModularModelGenerator.from_spec(spec).generate(tmp_path)
    model = yaml.safe_load((tmp_path / "includes" / "20_generic_objects.yml").read_text())
    assert model["Vessels"][0]["InitialTrim"] == 2
    (section,) = model["Lines"][0][sections]
    assert section[:2] == ["riser_pipe", 220]
    assert model["Lines"][0][connections] == [["Ship", *top], ["Fixed", *bottom]]

    with pytest.raises(ValueError, match="InitialTrim") as error:
        resolve("riser_static", inputs)
    assert "line_length" not in str(error.value)


@pytest.mark.parametrize("field", [
    "length", "water_depth", "outer_diameter", "wall_thickness", "top_position", "bottom_position",
])
def test_supplied_riser_measurements_refuse_invalid_values(field):
    for bad in (True, np.bool_(False), np.ma.masked, np.nan, np.inf, None,
                np.timedelta64(1, "s"), np.datetime64("2026-01-01"), 1 + 0j, "bad", "1"):
        value = [25, bad, -10] if field.endswith("_position") else bad
        with pytest.raises((TypeError, ValueError), match=field):
            RiserResolverInputs(**{field: value})


def test_offset_vessel_chords():
    vessel = {"name": "vessel_1", "initial_position": [-150, 0, 0]}
    spec, _ = resolve("mooring_strength", {"num_lines": 4, "partial_spec": {"generic": {"vessels": [vessel]}}})
    for i, span in [(0, 910), (2, 610)]:
        assert spec.mooring.lines[i].segments[0].length == pytest.approx(1.15 * math.hypot(span, 100), abs=0.0005)


def _onbottom_spec(**environment):
    seabed = {"stiffness": {"normal": 100}}
    spec, _ = resolve("pipeline_onbottom", {"partial_spec": {"environment": {"seabed": seabed, **environment}}})
    return spec


def test_onbottom_pipe_has_no_default_ramps(tmp_path):
    # Review round 2, point 2: at 8 m depth the pipe start (0, 0, -7.743) sat
    # inside the default "Ramp inclined" block (block-local 126.359, 25, 2.264).
    import yaml

    spec = _onbottom_spec(water={"depth": 8})
    ModularModelGenerator.from_spec(spec).generate(tmp_path)
    shapes = tmp_path.rglob("09_shapes.yml")
    names = [s["Name"] for f in shapes for s in (yaml.safe_load(f.read_text()) or {}).get("Shapes") or []]
    assert names == []


def test_onbottom_refuses_buoyancy_modules(tmp_path):
    # Review round 2, point 3: attachments named BM without a BM buoy.
    data = _onbottom_spec().model_dump()
    data["equipment"]["buoyancy_modules"] = {"spacing": 100, "properties": {"volume": 0.5}}
    spec = ProjectInputSpec(**data)
    with pytest.raises(ValueError, match="buoyancy"):
        ModularModelGenerator.from_spec(spec).generate(tmp_path)


@pytest.mark.parametrize("stiffness", [{}, {"normal": 0}])
def test_onbottom_generation_requires_support(tmp_path, stiffness):
    # Review round 2, point 4: the builder must not rely on the resolver check.
    data = _onbottom_spec().model_dump()
    data["environment"]["seabed"]["stiffness"] = stiffness
    spec = ProjectInputSpec(**data)
    with pytest.raises(ValueError, match="normal"):
        ModularModelGenerator.from_spec(spec).generate(tmp_path)


def test_onbottom_operation_under_lay_outcome_requires_support():
    with pytest.raises(ValueError, match="normal"):
        resolve("pipeline_lay", {"partial_spec": {"metadata": {"operation": "pipeline_onbottom"}}})


@pytest.mark.parametrize("normal", [True, "100", float("nan"), float("inf"), -5])
def test_onbottom_support_refuses_malformed_stiffness(tmp_path, normal):
    data = _onbottom_spec().model_dump()
    data["environment"]["seabed"]["stiffness"] = {"normal": normal}
    with pytest.raises(ValueError):
        ModularModelGenerator.from_spec(ProjectInputSpec(**data)).generate(tmp_path)


def test_onbottom_support_accepts_numpy_integer(tmp_path):
    import numpy as np

    data = _onbottom_spec().model_dump()
    data["environment"]["seabed"]["stiffness"] = {"normal": np.int32(100)}
    ModularModelGenerator.from_spec(ProjectInputSpec(**data)).generate(tmp_path)
    assert (tmp_path / "master.yml").exists()


def _turret_generic(**turret_fields):
    ship = {"name": "Ship", "initial_position": [-100, 0, 0],
            "properties": {"InitialHeading": 0}}
    turret = {"name": "Turret", "connection": "Ship", "initial_position": [100, 0, 0],
              "properties": {"InitialAttitude": [0, 0, 0]}, **turret_fields}
    return {"vessels": [ship], "buoys_6d": [turret]}


def test_vessel_mounted_turret_chord_uses_global_position():
    # Ship at x = -100 m, turret 100 m forward of it -> global x = 0 m. Fairlead 1 at
    # x = 40 m, anchor at (800, 0, -100) m: 1.15 * hypot(760, 100) = 881.533 m.
    spec, _ = resolve("mooring_strength", {
        "num_lines": 4, "vessel_name": "Turret",
        "partial_spec": {"generic": _turret_generic()},
    })
    line = spec.mooring.lines[0]
    assert line.fairlead.position[0] == pytest.approx(40.0)
    assert line.anchor.position == pytest.approx([800.0, 0.0, -100.0])
    assert line.segments[0].length == pytest.approx(881.533, abs=0.0005)


def test_turret_on_rotated_ship_composes_heading():
    # Ship heading 90 deg at origin; turret 100 m forward -> global (0, 100). Turret yaw
    # -90 deg cancels the ship heading, so fairlead 1 (local x = 40) is at (40, 100).
    generic = _turret_generic()
    generic["vessels"][0].update(initial_position=[0, 0, 0], properties={"InitialHeading": 90})
    generic["buoys_6d"][0]["properties"] = {"InitialAttitude": [0, 0, -90]}
    spec, _ = resolve("mooring_strength", {
        "num_lines": 4, "vessel_name": "Turret", "partial_spec": {"generic": generic},
    })
    expected = 1.15 * math.dist([40, 100, 0], [800, 0, -100])
    assert spec.mooring.lines[0].segments[0].length == pytest.approx(expected, abs=0.0005)


@pytest.mark.parametrize("connection", ["Nowhere", "Turret", "Float3D"])
def test_unresolvable_connection_is_refused(connection):
    generic = _turret_generic(connection=connection)
    generic["buoys_3d"] = [{"name": "Float3D"}]
    with pytest.raises(ValueError):
        resolve("mooring_strength", {
            "num_lines": 4, "vessel_name": "Turret", "partial_spec": {"generic": generic},
        })


@pytest.mark.parametrize("bad", [float("nan"), None, True, np.bool_(True), "10",
                                 complex(1, 0), np.timedelta64(1, "s")])
def test_host_pose_refuses_non_finite_or_non_real(bad):
    vessel = {"name": "vessel_1", "initial_position": [bad, 0, 0]}
    with pytest.raises((TypeError, ValueError)):
        resolve("mooring_strength", {"partial_spec": {"generic": {"vessels": [vessel]}}})


def test_host_pose_accepts_numpy_int32():
    vessel = {"name": "vessel_1", "initial_position": [np.int32(-150), 0, 0],
              "properties": {"InitialHeading": np.int32(0)}}
    spec, _ = resolve("mooring_strength", {
        "num_lines": 4, "partial_spec": {"generic": {"vessels": [vessel]}},
    })
    assert spec.mooring.lines[0].segments[0].length == pytest.approx(
        1.15 * math.hypot(910, 100), abs=0.0005)


def _float_inputs(buoy, **extra):
    return {"num_lines": 4, "water_depth": 100.0, "vessel_name": "Float",
            "partial_spec": {"generic": {"buoys_6d": [{"name": "Float", **buoy}]}}, **extra}


def test_anchored_host_is_refused_for_estimated_lengths():
    # Review round 4, point 1: Anchored z = 90 m is height above the seabed (global
    # z = -10 m); treating it as global gave 317.242 m instead of 252.215 m.
    buoy = {"connection": "Anchored", "initial_position": [0, 0, 90]}
    with pytest.raises(ValueError, match="Anchored"):
        resolve("mooring_strength", _float_inputs(buoy, anchor_radius=240.0))


@pytest.mark.parametrize("attitude", [[0, -10, 0], [5, 0, 0], [0, np.int32(3), 0]])
def test_tilted_6d_host_is_refused_for_estimated_lengths(attitude):
    # Review round 4, point 2: pitch -10 deg gave 157.046 m; the rotated chord is
    # 1.15 * hypot(100.6077, 99.9459) = 163.086 m.
    buoy = {"connection": "Free", "initial_position": [0, 0, -7],
            "properties": {"InitialAttitude": attitude}}
    with pytest.raises(ValueError, match="rotation about z"):
        resolve("mooring_strength", _float_inputs(buoy, anchor_radius=140.0))


@pytest.mark.parametrize("field", ["InitialHeel", "InitialTrim"])
def test_heeled_or_trimmed_vessel_is_refused(field):
    vessel = {"name": "vessel_1", "properties": {field: 2.0}}
    with pytest.raises(ValueError, match="rotation about z"):
        resolve("mooring_strength", {"partial_spec": {"generic": {"vessels": [vessel]}}})


@pytest.mark.parametrize("bad", [float("nan"), True, np.bool_(True), "0", complex(0, 0),
                                 np.timedelta64(0, "s"), [0, 0], "abc"])
def test_host_attitude_refuses_invalid_values(bad):
    attitude = bad if isinstance(bad, (list, str)) else [bad, 0, 0]
    buoy = {"initial_position": [0, 0, 0], "properties": {"InitialAttitude": attitude}}
    with pytest.raises((TypeError, ValueError)):
        resolve("mooring_strength", _float_inputs(buoy))


def test_tilted_or_anchored_host_accepts_explicit_length():
    buoy = {"connection": "Anchored", "initial_position": [0, 0, 90],
            "properties": {"InitialAttitude": [0, -10, 0]}}
    spec, _ = resolve("mooring_strength", _float_inputs(buoy, line_length=250.0))
    assert [line.segments[0].length for line in spec.mooring.lines] == [250.0] * 4


def test_level_6d_host_with_zero_roll_pitch_keeps_chord():
    # Level Free buoy at z = -7 m: fairlead 1 at (40, 0, -7), anchor (140, 0, -100):
    # 1.15 * hypot(100, 93) = 157.046 m.
    buoy = {"connection": "Free", "initial_position": [0, 0, -7],
            "properties": {"InitialAttitude": [np.int32(0), 0.0, 0]}}
    spec, _ = resolve("mooring_strength", _float_inputs(buoy, anchor_radius=140.0))
    assert spec.mooring.lines[0].segments[0].length == pytest.approx(157.046, abs=0.0005)
