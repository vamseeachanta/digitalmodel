"""Load-offset runner (digitalmodel #4822): grid, tables, failures and solvers.

No OrcaFlex licence is used: the OrcaFlex solver is tested against a small fake
of the OrcFxAPI calls it makes.
"""

from __future__ import annotations

import csv
import math
from enum import IntEnum
from pathlib import Path
from types import SimpleNamespace

import pytest
import yaml

from digitalmodel.orcaflex.mooring_design import solve_catenary
from digitalmodel.solvers.orcaflex.load_offset import (
    CatenaryStatics,
    LineLoad,
    OffsetGrid,
    OrcaFlexStatics,
    StaticsFailed,
    main,
    run_load_offset,
    write_case_models,
)
from digitalmodel.solvers.orcaflex.modular_generator import ModularModelGenerator
from digitalmodel.solvers.orcaflex.modular_generator.schema import ProjectInputSpec
from digitalmodel.solvers.orcaflex.modular_generator.writers.basefile import (
    validate_variation_document,
)
from digitalmodel.solvers.orcaflex.yaml_validator import OrcaFlexYAMLValidator

EXAMPLE = (Path(__file__).resolve().parents[3]
           / "docs/domains/orcaflex/examples/modular/typed/load_offset_spread")
DIRECTIONS, OFFSETS = (0, 45, 90), tuple(range(0, 45, 5))


class Springs:
    """Linear springs: force = -k x movement, so every result is known exactly."""

    origin = (100.0, 50.0, 0.0)

    def __init__(self, kx=2.0, ky=3.0, fails_beyond=math.inf):
        self.kx, self.ky, self.limit, self.calls = kx, ky, fails_beyond, []

    def solve(self, x, y):
        self.calls.append((x, y))
        dx, dy = x - self.origin[0], y - self.origin[1]
        if math.hypot(dx, dy) > self.limit:
            raise StaticsFailed("Statics did\nnot converge")
        return [
            LineLoad("bow", (x + 10, y, 0), (-self.kx * dx, 0.0, -5.0), 100 + abs(dx)),
            LineLoad("stern", (x - 10, y, 0), (0.0, -self.ky * dy, -5.0), 100 + abs(dy)),
        ]


# ---------------------------------------------------------- grid and table
def test_loads_resolve_along_the_offset_direction():
    result = run_load_offset(Springs(), OffsetGrid((0, 90, 210), (0, 10)), "Ship")
    x, y, oblique = (result.table(d)[1] for d in (0, 90, 210))
    assert (x.restoring_force_kn, x.side_force_kn) == pytest.approx((20, 0))
    assert (y.restoring_force_kn, y.side_force_kn) == pytest.approx((30, 0))
    assert (x.worst_line, x.worst_tension_kn) == ("bow", 110)
    assert (y.worst_line, y.worst_tension_kn) == ("stern", 110)
    assert x.force_direction_deg == pytest.approx(180)
    assert x.vertical_force_kn == -10
    # The stern spring acts 10 m behind the origin: -10 x (-30) = 300 kN.m.
    assert y.yaw_moment_knm == pytest.approx(300)
    # 210 deg: movement (-8.660, -5), force (17.32, 15).
    c, s = math.cos(math.radians(210)), math.sin(math.radians(210))
    assert oblique.restoring_force_kn == pytest.approx(20 * c * c + 30 * s * s)
    assert oblique.side_force_kn == pytest.approx(20 * c * s - 30 * s * c)
    assert result.stiffness(0) == pytest.approx(2.0)


def test_start_position_is_solved_once():
    solver = Springs()
    result = run_load_offset(solver, OffsetGrid((0, 90), (0, 5)), "Ship")
    assert solver.calls == [(100, 50), (105, 50), (100, 55)]
    assert len(result.rows) == 4
    assert result.rows[0].force_direction_deg is None   # balanced


def test_failed_statics_stay_in_the_table(tmp_path):
    result = run_load_offset(Springs(fails_beyond=7), OffsetGrid((0,), (0, 5, 10)), "Ship")
    assert [r.status for r in result.rows] == ["ok", "ok", "failed"]
    assert result.failed[0].restoring_force_kn is None
    path, = result.write(tmp_path)
    rows = list(csv.DictReader(path.open(encoding="utf-8")))
    assert [r["offset_m"] for r in rows] == ["0.000", "5.000", "10.000"]
    assert rows[2]["status"] == "failed"
    assert rows[2]["restoring_force_kn"] == rows[2]["worst_line"] == ""
    assert rows[2]["message"] == "Statics did not converge"


def test_stiffness_needs_solved_rows():
    result = run_load_offset(Springs(fails_beyond=3), OffsetGrid((0,), (0, 5)), "Ship")
    with pytest.raises(ValueError, match="must be solved"):
        result.stiffness(0)


def test_a_result_that_is_not_a_number_is_a_failure():
    class Broken(Springs):
        def solve(self, x, y):
            return [LineLoad("bow", (0, 0, 0), (math.nan, 0, 0), 1.0)]

    row, = run_load_offset(Broken(), OffsetGrid((0,), (0,)), "Ship").rows
    assert row.status == "failed" and "not a number" in row.message


def test_other_errors_stop_the_run():
    class Faulty(Springs):
        def solve(self, x, y):
            raise KeyError("no such line")

    with pytest.raises(KeyError):
        run_load_offset(Faulty(), OffsetGrid((0,), (0,)), "Ship")


@pytest.mark.parametrize("directions, offsets, message", [
    ((), (0,), "not empty"), ((0, 360), (0,), "repeat"), ((0,), (5, 10), "start at 0"),
    ((0,), (0, 10, 5), "increase"), ((0,), (0, math.nan), "finite"),
])
def test_bad_grids_are_rejected(directions, offsets, message):
    with pytest.raises(ValueError, match=message):
        OffsetGrid(directions, offsets)


# --------------------------------------------------------- OrcaFlex solver
class _Type(IntEnum):
    Vessel, Line, Winch, Link, StiffenerType = range(5)


class _Status(IntEnum):
    LicenceError, StaticsFailed = 3, 27


class _DLLError(Exception):
    def __init__(self, status, text):
        super().__init__(text)
        self.status, self.errorString = status, text


API = SimpleNamespace(ObjectType=_Type, StatusCode=_Status, DLLError=_DLLError,
                      oeEndA="A", oeEndB="B")


class _Line:
    """Reports end loads as OrcaFlex does: on the A side from the B side."""

    type = _Type.Line

    def __init__(self, name, end_a, end_b, vessel_end, on_vessel):
        self.Name, self.EndAConnection, self.EndBConnection = name, end_a, end_b
        self._end, self._on_vessel = vessel_end, on_vessel

    def StaticResult(self, name, end):
        assert end == self._end
        if name in "XYZ":
            return {"X": 1.0, "Y": 2.0, "Z": 3.0}[name]
        sign = 1 if end == "A" else -1
        if name == "End GZ moment":
            return sign * getattr(self, "moment", 0.0)
        return sign * self._on_vessel[{"End GX force": 0, "End GY force": 1,
                                       "End GZ force": 2}[name]]

    def RangeGraph(self, name):
        assert name == "Effective tension"
        return SimpleNamespace(Mean=[10.0, 30.0, 20.0])


class _Model:
    def __init__(self, *objects, error=None):
        self.general = SimpleNamespace(UnitsSystem="SI")
        self.vessel = SimpleNamespace(Name="Ship", type=_Type.Vessel, InitialX=5.0,
                                      InitialY=6.0, InitialZ=0.5,
                                      IncludedInStatics="6 DOF")
        self.objects, self.error, self.log = (self.vessel, *objects), error, []

    def __getitem__(self, name):
        assert name == "Ship"
        return self.vessel

    def Reset(self):
        self.log.append("reset")

    def CalculateStatics(self):
        self.log.append((self.vessel.InitialX, self.vessel.InitialY))
        if self.error:
            raise self.error


def test_both_line_ends_give_the_load_on_the_vessel():
    model = _Model(_Line("a", "SHIP", "Fixed", "A", (1, 2, -3)),
                   _Line("b", "Anchored", "Ship", "B", (1, 2, -3)),
                   _Line("other", "Fixed", "Buoy", "B", (9, 9, 9)))
    solver = OrcaFlexStatics(model, "Ship", API)
    assert solver.origin == (5.0, 6.0, 0.5)
    assert model.vessel.IncludedInStatics == "None"   # held where it is put
    loads = solver.solve(7, 8)
    assert model.log == ["reset", (7, 8)]
    assert [load.line for load in loads] == ["a", "b"]
    assert all(load.force == (1, 2, -3) for load in loads)
    assert loads[0].point == (1, 2, 3) and loads[0].max_tension == 30


def test_only_failed_statics_count_as_a_failed_position():
    line = _Line("a", "Ship", "Fixed", "A", (0, 0, 0))
    failing = _Model(line, error=_DLLError(_Status.StaticsFailed, "not converged"))
    with pytest.raises(StaticsFailed, match="not converged"):
        OrcaFlexStatics(failing, "Ship", API).solve(0, 0)
    unlicensed = _Model(line, error=_DLLError(_Status.LicenceError, "no licence"))
    with pytest.raises(_DLLError, match="no licence"):
        OrcaFlexStatics(unlicensed, "Ship", API).solve(0, 0)


def test_lines_on_a_turret_need_hosts():
    model = _Model(_Line("a", "Turret", "Fixed", "A", (1, 0, 0)))
    with pytest.raises(ValueError, match="turret or buoy"):
        OrcaFlexStatics(model, "Ship", API)
    assert len(OrcaFlexStatics(model, "Ship", API, hosts=["Turret"]).solve(0, 0)) == 1


def test_a_winch_on_the_vessel_is_refused():
    winch = SimpleNamespace(Name="W1", type=_Type.Winch, Connection=["Leg1", "Ship"])
    model = _Model(_Line("a", "Ship", "Fixed", "A", (1, 0, 0)), winch)
    with pytest.raises(ValueError, match="W1"):
        OrcaFlexStatics(model, "Ship", API)


# --------------------------------------------------- catenary and example
@pytest.fixture(scope="module")
def spec() -> dict:
    return yaml.safe_load((EXAMPLE / "spec.yml").read_text(encoding="utf-8"))


@pytest.fixture(scope="module")
def curves(spec):
    solver = CatenaryStatics(ProjectInputSpec(**spec), "FPSO")
    return run_load_offset(solver, OffsetGrid(DIRECTIONS, OFFSETS), "FPSO")


def test_curves_have_the_symmetry_of_the_mooring(curves):
    assert not curves.failed
    start = curves.table(0)[0]
    assert start.horizontal_force_kn == pytest.approx(0, abs=1e-6)
    for surge, sway in zip(curves.table(0), curves.table(90)):
        assert surge.restoring_force_kn == pytest.approx(sway.restoring_force_kn, abs=1e-6)
    for direction in DIRECTIONS:
        forces = [r.restoring_force_kn for r in curves.table(direction)]
        assert forces == sorted(forces)
        assert all(r.side_force_kn == pytest.approx(0, abs=1e-6)
                   for r in curves.table(direction))
    assert curves.table(45)[-1].worst_line == "Leg3"   # opposite 45 deg


def test_tension_agrees_with_a_second_catenary(curves):
    """The inelastic catenary of mooring_design, with the stretch added by hand.

    H L / EA is the stretch of a straight line, so it is slightly short for the
    hanging part. Half a metre of span is about 2.5 % of the force at 40 m offset.
    """
    weight = (0.0219e-3 * 76**2 - 1.025 * math.pi * 0.152**2 / 4) * 9.80665
    stiffness = 0.854 * 76**2 * 100
    for row in curves.table(45):
        other = solve_catenary(water_depth=200, line_length=900, fairlead_depth=10,
                               submerged_weight_per_m=weight * 1e3,
                               pretension=row.worst_tension_kn)
        stretch = other.horizontal_tension * 900 / stiffness
        span = math.hypot(629 - 40, 599 - 10) + row.offset_m
        assert other.anchor_radius + stretch == pytest.approx(span, abs=0.5)


def test_committed_curves_are_current(curves, tmp_path):
    written = curves.write(tmp_path)
    assert sorted(p.name for p in written) == sorted(
        p.name for p in (EXAMPLE / "curves").iterdir())
    for path in written:
        new, old = (list(csv.DictReader(p.open(encoding="utf-8")))
                    for p in (path, EXAMPLE / "curves" / path.name))
        for a, b in zip(new, old, strict=True):
            assert (a["status"], a["worst_line"]) == (b["status"], b["worst_line"])
            for key in ("restoring_force_kn", "vertical_force_kn", "yaw_moment_knm",
                        "worst_tension_kn"):
                assert float(a[key]) == pytest.approx(float(b[key]), abs=0.01), key


def test_slack_and_overstretched_legs_fail(spec):
    solver = CatenaryStatics(ProjectInputSpec(**spec), "FPSO")
    rows = run_load_offset(solver, OffsetGrid((0,), (0, 400)), "FPSO").rows
    assert [r.status for r in rows] == ["ok", "failed"]
    assert "slack" in rows[1].message


@pytest.mark.parametrize("change, message", [
    (lambda d: d["mooring"]["lines"][0].update(
        pretension=500, line_end_position=[0, 0, 0]), "no pretension winch"),
    (lambda d: d["generic"]["vessels"][0]["properties"].update(
        Orientation=[0, 0, 30]), "zero heading"),
    (lambda d: d["generic"]["vessels"][0].update(name="Other"), "no vessel 'FPSO'"),
])
def test_catenary_solver_refuses_what_it_cannot_model(spec, change, message):
    data = yaml.safe_load(yaml.safe_dump(spec))
    change(data)
    with pytest.raises(ValueError, match=message):
        CatenaryStatics(ProjectInputSpec(**data), "FPSO")


def test_generated_models_pass_the_validator(tmp_path):
    ModularModelGenerator(EXAMPLE / "spec.yml").generate(tmp_path)
    cases = write_case_models(tmp_path / "master.yml", "FPSO", (0, 0, 0),
                              OffsetGrid((0, 22.5, -90), (0, 20)), tmp_path / "cases")
    assert [p.name for p in cases] == [
        "case_no_offset.yml", "case_000deg_020m.yml", "case_022p5deg_020m.yml",
        "case_m090deg_020m.yml"]
    validator = OrcaFlexYAMLValidator()
    for path in (tmp_path / "master.yml", *(tmp_path / "includes").iterdir()):
        assert validator.validate_file(path).errors == [], path.name
    for path in cases:   # variation models have their own rules
        validate_variation_document(yaml.safe_load(path.read_text(encoding="utf-8")))
    moved = yaml.safe_load(cases[-1].read_text(encoding="utf-8"))
    assert (cases[-1].parent / moved["BaseFile"]).resolve() == tmp_path / "master.yml"
    assert moved["Vessels"]["FPSO"]["InitialPosition"] == pytest.approx([0, -20, 0])


def test_command_line_reports_failures(tmp_path, capsys):
    run = [str(EXAMPLE / "spec.yml"), "--directions", "0", "--output", str(tmp_path)]
    assert main([*run, "--offsets", "0", "10"]) == 0
    assert (tmp_path / "load_offset_000deg.csv").is_file()
    assert main([*run, "--offsets", "0", "400"]) == 1
    assert "FAILED 0 deg, 400 m" in capsys.readouterr().out


def test_us_offset_refused_before_moving_ship():
    model = _Model(_Line("L", "Ship", "Fixed", "A", (-100, 0, 0)))
    model.general.UnitsSystem = "US"
    with pytest.raises(ValueError, match="SI"):
        OrcaFlexStatics(model, "Ship", API)


@pytest.mark.parametrize("end", ["A", "B"])
def test_global_end_couple(end):
    a, b = ("Ship", "Fixed") if end == "A" else ("Fixed", "Ship")
    line = _Line("L", a, b, end, (-100, 0, 0))
    line.moment = 50
    model = _Model(line)
    model.vessel.InitialY = 0
    row = run_load_offset(OrcaFlexStatics(model, "Ship", API), OffsetGrid((0,), (0,)), "Ship").rows[0]
    assert row.yaw_moment_knm == 250  # -2(-100) + 50 kN m


def test_attached_stiffener_refused():
    line = _Line("L", "Ship", "Fixed", "A", (-100, 0, 0))
    line.AttachmentType = ["sleeve"]
    model = _Model(line, SimpleNamespace(Name="Sleeve", type=_Type.StiffenerType))
    with pytest.raises(ValueError, match="stiffener"):
        OrcaFlexStatics(model, "Ship", API)


def test_invalid_profile_fails_row():
    line = _Line("L", "Ship", "Fixed", "A", (-100, 0, 0))
    line.RangeGraph = lambda name: SimpleNamespace(Mean=[100, math.nan, 110])
    solver = OrcaFlexStatics(_Model(line), "Ship", API)
    row = run_load_offset(solver, OffsetGrid((0,), (0,)), "Ship").rows[0]
    assert row.status == "failed" and row.worst_tension_kn is None


@pytest.mark.parametrize("directions,offsets", [("90", (0, 10)), ((True,), (0,)), ((0,), (0, True))])
def test_malformed_grid(directions, offsets):
    with pytest.raises(ValueError):
        OffsetGrid(directions, offsets)
