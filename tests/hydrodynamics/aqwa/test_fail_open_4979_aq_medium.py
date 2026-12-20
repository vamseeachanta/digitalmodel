"""Fail-closed regressions for the MEDIUM findings AQ-11 to AQ-25 of issue #4979.

ANSYS AQWA and Capytaine are not needed: the extraction engine, the AqwaReader
process, the external-force server and the BEM library are stand-ins.
"""

import struct
from types import SimpleNamespace as NS
from unittest.mock import Mock

import numpy as np
import pandas as pd
import pytest
import yaml

from digitalmodel.hydrodynamics.aqwa import aqwa_analysis_ef_server as ef
from digitalmodel.hydrodynamics.aqwa import aqwa_analysis_raos as raos
from digitalmodel.hydrodynamics.aqwa import aqwa_reader
from digitalmodel.hydrodynamics.aqwa.aqwa_analysis_damping import AqwaDamping
from digitalmodel.hydrodynamics.aqwa.aqwa_validation import AQWAValidator
from digitalmodel.hydrodynamics.bemrosetta.converters import (
    OrcaFlexConverter,
    convert_to_orcaflex,
)
from digitalmodel.hydrodynamics.bemrosetta.core.exceptions import ConverterError, MeshError
from digitalmodel.hydrodynamics.bemrosetta.mesh import DATHandler, GDFHandler, STLHandler
from digitalmodel.hydrodynamics.bemrosetta.models.conversion_result import ConversionStatus
from digitalmodel.hydrodynamics.capytaine.models import DOF, SolverConfig
from digitalmodel.hydrodynamics.capytaine.screening import drag_band_flags, natural_period

from ..capytaine.test_solver_compatibility import configured_solver
from ..diffraction.test_fail_open_pro05_d2 import _results

NAN = float("nan")


# ---- AQ-11: damping files that cannot be read ----

READERS = {
    "natural_period": "get_natural_period_from_lis_file",
    "critical_damping": "get_percent_critical_damping",
    "absolute_damping": "get_absolute_damping",
}


@pytest.mark.parametrize("kind", READERS)
@pytest.mark.parametrize("content", [None, "", "a,b\n"])
def test_aq11_unreadable_damping_file_is_refused(tmp_path, monkeypatch, kind, content):
    path = tmp_path / "out.csv"
    if content is not None:
        path.write_text(content)
    name = str(path) if kind == "absolute_damping" else [str(path)]
    template = {"file_management": {"files": {"files_in_current_directory": {}}}}
    analysis = raos.AqwaRAOs()
    monkeypatch.setattr(analysis, f"get_template_{kind}", lambda cfg: template)
    monkeypatch.setattr(
        raos, "dm_engine", lambda **k: {"basename": "x", "x": {"csv_filename": name}}
    )
    cfg = {"analysis_settings": {"damping": {"output": {}}}}
    with pytest.raises(ValueError, match="out.csv"):
        getattr(analysis, READERS[kind])(cfg, "case")


def test_aq11_empty_damping_table_is_not_skipped():
    table = pd.DataFrame({"a": [1.0]})
    tables = {"natural_period": table, "percent_critical_damping": table,
              "absolute_damping": table}
    for name in tables:
        with pytest.raises(ValueError, match=name):
            raos.AqwaRAOs().prepare_damping({}, {**tables, name: pd.DataFrame()}, "damping")


# ---- AQ-17 / AQ-18: Capytaine adapter and screening ----


@pytest.mark.parametrize(
    "setting",
    [{"green_function": "XieStokesChu"}, {"method": "direct"}, {"engine": "HMatrixEngine"}],
)
def test_aq17_setting_that_would_be_ignored_is_refused(setting):
    solver = configured_solver()
    solver.solver_config = SolverConfig(**setting)
    valid, errors = solver.validate_inputs()
    assert not valid and next(iter(setting)) in " ".join(errors)
    native = NS(
        __version__="3.0.0", Delhommeau=Mock(), DefaultMatrixEngine=Mock(), BEMSolver=Mock()
    )
    with pytest.raises(ValueError, match=next(iter(setting))):
        solver._build_solver(native)
    native.BEMSolver.assert_not_called()


def _body(stiffness):
    return NS(
        name="b", compute_rigid_body_inertia=Mock(return_value="inertia"),
        compute_hydrostatic_stiffness=stiffness,
    )


def test_aq17_prescribed_stiffness_is_applied():
    solver = configured_solver()
    matrix = np.diag([0.0, 0.0, 5.0, 6.0, 7.0, 0.0])
    solver.body_config.hydrostatic_stiffness = matrix
    solver.body_config.dofs = [DOF.HEAVE, DOF.ROLL]
    solver._body = _body(Mock(side_effect=AssertionError("mesh stiffness was used")))
    solver._compute_and_attach_hydrostatics(None)
    attached = solver._body.hydrostatic_stiffness
    np.testing.assert_array_equal(attached.values, np.diag([5.0, 6.0]))
    assert list(attached.influenced_dof.values) == ["Heave", "Roll"]
    solver.body_config.hydrostatic_stiffness = matrix * np.nan
    with pytest.raises(ValueError, match="stiffness"):
        solver._compute_and_attach_hydrostatics(None)


def test_aq17_hydrostatics_failure_stops_the_solve():
    solver = configured_solver()
    solver._body = _body(Mock(side_effect=ArithmeticError("open mesh")))
    with pytest.raises(RuntimeError, match="hydrostatic.*open mesh"):
        solver._compute_and_attach_hydrostatics(None)


def test_aq18_natural_period_outside_the_stored_range_is_refused():
    with pytest.raises(ValueError, match="not bracketed.*63.7.*3.*8"):
        natural_period([3, 5, 8], [1, 2, 3], 100.0, 1.0)
    # T = 2 pi sqrt((1 + 3) / 1) = 12.566 s lies within 10 to 20 s
    assert natural_period([10, 20], [3, 3], 1.0, 1.0) == pytest.approx(4 * np.pi)


@pytest.mark.parametrize("change", [{"mass": np.nan}, {"stiffness": np.nan}, {"periods": [np.nan, 9]}])
def test_aq18_nonfinite_natural_period_input_is_refused(change):
    inputs = {"periods": [10, 20], "added_mass": [3, 3], "mass": 1.0, "stiffness": 1.0}
    with pytest.raises(ValueError):
        natural_period(**{**inputs, **change})


@pytest.mark.parametrize("natural", [np.nan, np.inf, 0.0, -10.0])
def test_aq18_invalid_natural_period_is_not_clear_of_resonance(natural):
    with pytest.raises(ValueError, match="natural period"):
        drag_band_flags([5, 10, 15], [natural])
    with pytest.raises(ValueError, match="Wave periods"):
        drag_band_flags([5, np.nan], [10.0])


# ---- AQ-19: combined damping ----


def _combine(radiation=None, viscous=None, external=None):
    base = {"B33": [1.0, 2.0], "B44": [1.0, 1.0], "B55": [3.0, 3.0]}
    return AqwaDamping().combine_damping(
        [0.3, 0.5], {**base, **(radiation or {})}, {**base, **(viscous or {})}, external
    )


def test_aq19_missing_dof_is_not_zero():
    full = {"B33": [1.0], "B44": [1.0], "B55": [1.0]}
    part = {k: v for k, v in full.items() if k != "B44"}
    with pytest.raises(ValueError, match="radiation.*B44"):
        AqwaDamping().combine_damping([0.5], part, full)
    with pytest.raises(ValueError, match="viscous.*B44"):
        AqwaDamping().combine_damping([0.5], full, part)


@pytest.mark.parametrize("values", [[NAN, 1.0], [-5.0, 1.0], [1.0], 0, [np.inf, 1.0]])
@pytest.mark.parametrize("source", ["radiation", "viscous", "external"])
def test_aq19_invalid_component_is_refused(source, values):
    with pytest.raises(ValueError, match=f"{source}.*B55"):
        _combine(**{source: {"B55": values}})


def test_aq19_external_damping_is_optional():
    result = _combine(external={"B33": [2.0, 0.0]})
    assert result["total"]["B33"].tolist() == [4.0, 4.0]
    assert result["percentages"]["B44"]["external"].tolist() == [0.0, 0.0]


# ---- AQ-20: mesh readers ----

PANEL = "0 0 0\n1 0 0\n1 1 -1\n0 1 -1\n"


def _gdf(tmp_path, body=PANEL, npan=1, flags="0 0", units="1.0 9.80665"):
    path = tmp_path / "m.gdf"
    path.write_text(f"title\n{units}\n{flags}\n{npan}\n{body}")
    return GDFHandler().read(path)


@pytest.mark.parametrize(
    "change, message",
    [
        ({"body": PANEL + "0 0 0\n1 0 0\n1 2 bad\n0 1 0\n", "npan": 2}, "line 11"),
        ({"body": PANEL + "0 0 0\n1 0 0\n1 2\n0 1 0\n", "npan": 2}, "line 11"),
        ({"body": PANEL.replace("-1", "nan", 1)}, "line 7"),
        ({"npan": 2}, "2 panels"),
        ({"body": PANEL * 2}, "1 panels"),
        ({"units": "1.0"}, "ULEN"),
        ({"units": "-1 9.81"}, "ULEN"),
        ({"flags": "2 0"}, "ISX"),
    ],
)
def test_aq20_gdf_errors_are_refused(tmp_path, change, message):
    with pytest.raises(MeshError, match=message):
        _gdf(tmp_path, **change)


def test_aq20_gdf_ulen_does_not_scale_coordinates(tmp_path):
    """WAMIT v7 User Manual, 6.1: ULEN only makes output nondimensional."""
    assert _gdf(tmp_path, units="43.125 9.80665").vertices.max() == 1.0


DECK = """********* test
COOR
    1   11     0.0  0.0  0.0
    1   12     1.0  0.0  0.0
    1   13     1.0  1.0 -1.0
    1   14     0.0  1.0 -1.0
END
    1QPPL DIFF    1(1)(11)(12)(13)({node})
"""


def test_aq20_deck_with_unknown_node_is_refused(tmp_path):
    path = tmp_path / "m.dat"
    path.write_text(DECK.format(node=14))
    assert DATHandler().read(path).n_panels == 1
    path.write_text(DECK.format(node=99))
    with pytest.raises(MeshError, match="node 99"):
        DATHandler().read(path)
    path.write_text(DECK.format(node="x4"))
    with pytest.raises(MeshError, match="element"):
        DATHandler().read(path)


VERTICES = "0 0 0\n1 0 0\n1 1 -1\n0 1 -1\n"


@pytest.mark.parametrize(
    "text, message",
    [
        (f"4 2\n{VERTICES}1 2 3 4\n1 2 x 4\n", "line 7"),
        (f"4 2\n{VERTICES}1 2 3 4\n1 2\n", "line 7"),
        (f"4 2\n{VERTICES}1 2 3 4\n1 2 3 9\n", "line 7"),
        (f"4 2\n{VERTICES}1 2 3 4\n", "2 panels"),
    ],
)
def test_aq20_dat_errors_are_refused(tmp_path, text, message):
    path = tmp_path / "m.dat"
    path.write_text(text)
    with pytest.raises(MeshError, match=message):
        DATHandler().read(path)


def test_aq20_dat_blank_line_does_not_lose_a_vertex(tmp_path):
    path = tmp_path / "m.dat"
    path.write_text("4 1\n0 0 0\n\n1 0 0\n1 1 -1\n0 1 -1\n1 2 3 4\n")
    mesh = DATHandler().read(path)
    assert (mesh.n_vertices, mesh.n_panels) == (4, 1)


FACET = "facet normal 0 0 1\nouter loop\n{}endloop\nendfacet\n"
GOOD = FACET.format("vertex 0 0 0\nvertex 1 0 0\nvertex 0 1 0\n")


@pytest.mark.parametrize("bad", ["vertex 0 0 x\n", "vertex 0 0\n", "", "vertex 0 0 nan\n"])
def test_aq20_ascii_stl_bad_facet_is_refused(tmp_path, bad):
    path = tmp_path / "m.stl"
    path.write_text(
        "solid a\n" + GOOD + FACET.format("vertex 0 0 0\nvertex 1 0 0\n" + bad) + "endsolid\n"
    )
    with pytest.raises(MeshError, match="line|facet"):
        STLHandler().read(path)


def test_aq20_truncated_binary_stl_is_refused(tmp_path):
    record = struct.pack("<12fH", 0, 0, 1, 0, 0, 0, 1, 0, 0, 0, 1, 0, 0)
    path = tmp_path / "m.stl"
    path.write_bytes(b"\0" * 80 + struct.pack("<I", 2) + record + record[:20])
    with pytest.raises(MeshError, match="declares 2"):
        STLHandler().read(path)


# ---- AQ-21: OrcaFlex vessel data ----


def _vessel(tmp_path, convention, origin=(0.0, 0.0, 5.0)):
    results = NS(vessel_name="v", phase_convention=convention, analysis_tool="x")
    path = OrcaFlexConverter(rao_origin=origin).convert_to_vessel_yaml(
        results, tmp_path / "v.yml"
    )
    return yaml.safe_load(path.read_text())["VesselType"]


def test_aq21_phase_convention_follows_the_results(tmp_path):
    assert _vessel(tmp_path, "iso_lead")["RAOPhaseConvention"] == "leads"
    assert _vessel(tmp_path, "orcina_lag")["RAOPhaseConvention"] == "lags"
    assert _vessel(tmp_path, "iso_lead")["RAOOrigin"] == [0.0, 0.0, 5.0]


@pytest.mark.parametrize(
    "convention, origin, message",
    [
        ("unknown", (0, 0, 0), "phase convention"),
        ("iso_lead", None, "RAO origin"),
        ("iso_lead", (0, 0, float("nan")), "RAO origin"),
    ],
)
def test_aq21_unknown_phase_or_origin_is_refused(tmp_path, convention, origin, message):
    with pytest.raises(ConverterError, match=message):
        _vessel(tmp_path, convention, origin)


@pytest.mark.parametrize("part", ["raos", "added_mass", "damping"])
def test_aq21_missing_data_set_is_not_a_success(tmp_path, part):
    results = _results()
    setattr(results, part, None)
    outcome = convert_to_orcaflex(results, tmp_path)
    assert outcome.status is ConversionStatus.FAILED
    assert any(part.split("_")[0][:3].lower() in e.lower() for e in outcome.errors)
    assert not list(tmp_path.glob("*.yml"))


# ---- AQ-22: validator that validates nothing ----


def test_aq22_unimplemented_validation_is_critical(tmp_path):
    present = tmp_path / "a.yml"
    present.write_text("a: 1\n")
    result = AQWAValidator().validate_all(present)
    assert result.overall_status == "NOT_EVALUATED"
    assert any("not implemented" in i for i in result.issues)
    missing = AQWAValidator().validate_all(tmp_path / "absent.yml")
    assert any("does not exist" in i for i in missing.issues)


# ---- AQ-23: AqwaReader process ----

ROWS = ["a:b", "x:Structure Number 1", "x:Motion", "x:Heave", "t,v"]
SERIES = [f"{t},{t + 1}" for t in range(4)] + ["end,end"]


def _read(monkeypatch, *, code=0, lines=None, category="timeresponse"):
    text = "\n".join(ROWS + SERIES if lines is None else lines).encode()

    def popen(args, **kwargs):
        return NS(returncode=code, communicate=lambda: (text, b"selector rejected"))

    monkeypatch.setattr(aqwa_reader.subprocess, "Popen", popen)
    reader = aqwa_reader.AqwaReader()
    monkeypatch.setattr(reader, "get_args_for_data", lambda *a, **k: ["exe"])
    group = {"first_level": [1], "second_level": [1], "third_level": [1], "fourth_level": [3]}
    return reader.get_result_group("a.plt", {}, group, {"category": category})


def test_aq23_complete_output_is_read(monkeypatch):
    assert _read(monkeypatch)["time"] == [0.0, 1.0, 2.0, 3.0]


def test_aq23_failed_process_is_refused(monkeypatch):
    with pytest.raises(RuntimeError, match="exit code 3.*selector rejected"):
        _read(monkeypatch, code=3)


@pytest.mark.parametrize("category", ["timeresponse", "frequency", "equilibrium"])
def test_aq23_output_without_a_series_is_refused(monkeypatch, category):
    with pytest.raises(ValueError, match="a.plt"):
        _read(monkeypatch, lines=ROWS + ["end,end"], category=category)
    with pytest.raises(ValueError, match="a.plt"):
        _read(monkeypatch, lines=ROWS[:2], category=category)


def test_aq23_unknown_category_is_named(monkeypatch):
    with pytest.raises(ValueError, match="category.*other"):
        _read(monkeypatch, category="other")


# ---- AQ-25: external-force server ----


class _Force(list):
    def __add__(self, other):
        return _Force(a + b for a, b in zip(self, other))

    __iadd__ = __add__


@pytest.fixture
def server(monkeypatch):
    monkeypatch.setattr(ef, "BlankForce", lambda n: _Force([0.0] * 3), raising=False)
    monkeypatch.setattr(ef, "BlankAddedMass", lambda n: [np.zeros((6, 6))] * n, raising=False)
    instance = ef.AqwaEFServer()
    instance.cfg = {"analysis_settings": {"ef_input": {
        "def_pos": [{"Struct": 0, "DefPos": [0.0, 0.0, 0.0], "dl_correction": [0, 0, 0]}],
        "load_ramp": {"flag": False}, "analysis_type": "dynamic",
    }}}
    instance.result_df_array = [pd.DataFrame(columns=range(7))]
    return instance


def _analysis(position, velocity=(0.0, 0.0, 0.0)):
    return NS(
        NOfStruct=1,
        GetNodeCurrentPosition=lambda **k: position,
        GetNodeCurrentVelocity=lambda **k: velocity,
        ApplyForceOnStructureAtPoint=lambda **k: _Force([k["FX"], k["FY"], k["FZ"]]),
    )


def test_aq25_fender_force_for_finite_motion(server):
    force, _, error = server.UFFender(_analysis((0, 0.1, 0)), 1, 1, 0.0, 0.1, None, None)
    assert error == 0 and force[1] == pytest.approx(-(50000 * 0.1 + 3000 * 0.01))


@pytest.mark.parametrize(
    "motion", [((0, NAN, 0),), ((0, 0.1, 0), (0, NAN, 0)), ((np.inf, 0.1, 0),)]
)
def test_aq25_nonfinite_motion_returns_an_error_flag(server, motion):
    _, _, error = server.UFFender(_analysis(*motion), 1, 1, 0.0, 0.1, None, None)
    assert error != 0
    result = server.wsp_dampener_by_def_pos(
        _analysis(*motion), 0.0, server.cfg["analysis_settings"]["ef_input"]["def_pos"][0]
    )
    assert result["Error"] != 0


def _added_mass(server, **change):
    entry = {"flag": True, "added_mass": np.eye(6).tolist(), "factor": 1,
             "time": {"start": 0, "end": 10}, **change}
    server.cfg["analysis_settings"]["ef_input"]["numerical_added_mass"] = entry
    return server.get_numerical_added_mass(_analysis((0, 0, 0)), [np.zeros((6, 6))], 1.0)


def test_aq25_numerical_added_mass_is_never_invented(server):
    with pytest.raises(ValueError, match="added_mass"):
        _added_mass(server, added_mass=None)
    with pytest.raises(ValueError, match="added_mass"):
        _added_mass(server, added_mass=(np.eye(6) * NAN).tolist())
    with pytest.raises(ValueError, match="factor"):
        _added_mass(server, factor=2.0)
    added, error = _added_mass(server)
    assert error == 0
    np.testing.assert_array_equal(added[0], np.eye(6))
    added, _ = _added_mass(server, flag=False, added_mass=None)
    np.testing.assert_array_equal(added[0], np.zeros((6, 6)))
