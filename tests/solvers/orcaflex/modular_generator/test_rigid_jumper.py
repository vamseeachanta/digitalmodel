"""Regression tests for the four public rigid jumper references (#1758)."""

import json
import sys
from itertools import product
from pathlib import Path
from types import SimpleNamespace

import pytest
import yaml

from digitalmodel.marine_ops.installation import rigid_jumper_statics as statics
from digitalmodel.marine_ops.installation.rigid_jumper import (
    JumperReference,
    generate,
    starting_guess_lines,
)
from digitalmodel.marine_ops.installation.rigid_jumper_inputs import (
    COATED, DEFAULT_INPUT, PHASES, ROUTES, extract_inputs, read_inputs, source_path,
    write_inputs,
)
from digitalmodel.solvers.orcaflex.run_state import SimulationStateError


@pytest.fixture(scope="module")
def tables():
    return yaml.safe_load(DEFAULT_INPUT.read_text(encoding="utf-8"))


@pytest.mark.slow
def test_native_exports_match_yaml_and_demo_catalog(tables):
    extracted = extract_inputs()
    assert extracted == tables
    _check_demo_catalog(extracted)


def test_input_tables_match_demo_catalog(tables):
    _check_demo_catalog(tables)


def _check_demo_catalog(tables):
    path = DEFAULT_INPUT.parents[1] / "data/rigid_jumpers.json"
    catalog = json.loads(path.read_text())
    assert catalog["common_properties"]["od_mm"] == 219.1
    assert len(catalog["jumpers"]) == 5
    ref = catalog["orcaflex_reference"]
    assert (path.parent / ref["inputs"]).resolve() == DEFAULT_INPUT
    assert ref["phases"] == list(PHASES)
    assert {row[4] for row in tables["Cases"][1:]} == {ref["water_depth_m"]}
    for route in ROUTES:
        lengths = [row[3] for row in tables["Geometry"][1:] if row[0] == route]
        assert ref["routes"][route]["sections"] == len(lengths)
        assert ref["routes"][route]["length_m"] == pytest.approx(sum(lengths))
    p = ref["common_properties"]
    _, od, bore, density, modulus, nu, yield_stress = tables["Pipe"][1]
    assert (p["od_m"], p["id_m"], p["steel_density_kg_m3"]) == (od, bore, density)
    assert p["wt_m"] == pytest.approx((od - bore) / 2)
    assert p["youngs_modulus_pa"] == modulus * 1e9
    assert p["smys_pa"] == yield_stress * 1e6
    assert p["poissons_ratio"] == nu
    for name, layer, thickness, rho in tables["Layers"][1:]:
        assert p["coating_layers"][name][layer - 1] == {
            "thickness_m": thickness, "density_kg_m3": rho,
        }


def test_workbook_and_edited_inputs(tables, tmp_path):
    path = tmp_path / "inputs.xlsx"
    write_inputs(path, tables)
    assert read_inputs(path) == read_inputs(DEFAULT_INPUT.with_suffix(".xlsx"))
    assert read_inputs(path) == read_inputs(DEFAULT_INPUT)
    edited = yaml.safe_load(DEFAULT_INPUT.read_text())
    edited["Pipe"][1][1] = 0.28
    edited["Geometry"][1][3] = 7.25
    edited["Clamps"][1][3] = 9.6
    edited["Rigging"][1][-2] = 3.2
    edited["Layers"][3][3] = 700
    write_inputs(path, edited)
    ref = JumperReference("manifold_to_plet", "SZ", path)
    model = ref.raw
    pipes = [t for t in model["LineTypes"] if t["Name"].startswith(COATED)]
    assert len(pipes) == 3
    assert all(t["OD"] == 0.28 for t in pipes)
    buoyancy = model["VariableData"]["Coatingsorlinings"][0]
    assert buoyancy["LayerThickness, LayerMaterialDensity"][1] == [0.343, 0.7]
    lines = {line["Name"]: line for line in model["Lines"]}

    def table(name, prefix):
        return next(v for k, v in lines[name].items() if k.startswith(prefix))

    assert table("JumperLine", "LineType,")[0][1] == 7.25
    assert table("Cranewire#1", "LineType,")[0][1] == 3.2
    assert table("JumperLine", "AttachmentType,")[0][3] == 9.6
    assert table("Sling#4", "Connection,")[1][3] == 9.6

    cases = list(ref.cases([500, 1500], [1.0, 2.5]))
    assert len({name for name, _ in cases}) == 4
    for (_, spec), (depth, hs) in zip(cases, product([500, 1500], [1.0, 2.5]), strict=True):
        env = spec.environment
        raw = env.raw_properties
        assert raw["SeabedOriginDepth"] == env.water.depth == depth
        assert raw["WaveTrains"][0]["WaveHs"] == env.waves.height == hs
        assert "WaveHeight" not in raw["WaveTrains"][0]
        assert spec.simulation.stages == [10, 300]
    for invalid in ([], [-1], [1, 1], [float("nan")], [float("inf")]):
        with pytest.raises(ValueError, match="Sweep"):
            list(ref.cases(hs=invalid))


@pytest.mark.parametrize("sheet,row,column,value", [
    ("Geometry", 1, 3, -5), ("Pipe", 1, 1, "=1+2"), ("Cases", 2, 5, 1.5),
    ("Cases", 1, 6, 1.5), ("Layers", 1, 3, None),
])
def test_invalid_input_cells(tmp_path, sheet, row, column, value):
    tables = yaml.safe_load(DEFAULT_INPUT.read_text())
    tables[sheet][row][column] = value
    path = tmp_path / "invalid.yml"
    write_inputs(path, tables)
    with pytest.raises(ValueError):
        read_inputs(path)


@pytest.mark.slow
def test_deep_case_generation_and_load_comparison(tmp_path):
    ref = JumperReference("plet_to_plem", "DZ_AHCoff")
    with pytest.raises(ValueError, match="regular H"):
        list(ref.cases(hs=[1.5]))
    with pytest.raises(ValueError, match="Seabed"):
        list(ref.cases(depths=[1200]))
    master, = generate(ref, tmp_path)
    env = yaml.safe_load((master.parent / "includes/03_environment.yml").read_text())
    wave, = env["Environment"]["WaveTrains"]
    assert (wave["WaveType"], wave["WaveHeight"], wave["WavePeriod"]) == ("Dean stream", 2, 8)
    assert "WaveHs" not in wave
    result = statics.compare_statics(ref.yaml_path, master, loads_only=True)
    assert result["method"] == "payload loads only"
    assert result["results"]["vertical_support_kn"]["generated"] == pytest.approx(182.099987)


def test_only_rigging_shapes_are_starting_guesses():
    # #6574: the payload shape stays under the #2514 gate. Rigging shapes are
    # native starting guesses (ends on other objects, stretched crane wire).
    guesses = starting_guess_lines(JumperReference("plet_to_plem", "DZ_AHCoff"))
    assert "JumperLine" not in guesses
    assert guesses == {"Cranewire#1", "Cranewire#2", "Connector1", "Connector2",
                       *(f"Sling#{i}" for i in range(1, 7))}


def test_payload_loads():
    # Source lengths differ. SZ is initially in air, DZ fully submerged.
    for route, phase in product(ROUTES, PHASES):
        doc = yaml.load(source_path(route, phase).read_bytes(),
                        Loader=getattr(yaml, "CSafeLoader", yaml.SafeLoader))
        loads = statics.payload_loads(doc)
        # Two 1.3 m connectors and five clamps. Free-flooded connector bores
        # displace no water. kN = te * m/s².
        assert loads["connectors_and_clamps_kn"] == pytest.approx(
            76.849990 if phase == "SZ" else 54.871765
        )


def test_native_solver_cannot_silently_fall_back(monkeypatch):
    monkeypatch.setitem(sys.modules, "OrcFxAPI", None)
    with pytest.raises(RuntimeError, match="requires OrcFxAPI"):
        statics._solve(Path("master.yml"))


@pytest.mark.parametrize("outcome", ["match", "drift", "unstable", "nan"])
def test_native_comparison_checks_both_solves(monkeypatch, outcome):
    calls = []

    class Model:
        def __init__(self, path):
            self.path = Path(path)
            self.state = "Reset"

        def CalculateStatics(self):
            calls.append(self.path.name)
            self.state = "InStaticState"
            if outcome == "unstable" and len(calls) == 2:
                self.state = "Reset"

        def __getitem__(self, name):
            assert self.state == "InStaticState"
            return self

        def StaticResult(self, field, location):
            return 10 if outcome != "drift" or len(calls) == 1 else 11

        def RangeGraph(self, field):
            return SimpleNamespace(Mean=[float("nan") if outcome == "nan" else 1, -3])

    api = SimpleNamespace(Model=Model, oeEndA=0, oeEndB=1)
    monkeypatch.setitem(sys.modules, "OrcFxAPI", api)
    doc = {"Environment": {"SeabedOriginDepth": 1996, "WaveTrains": []},
           "General": {"StageDuration": [10, 300]}}
    monkeypatch.setattr(statics, "MonolithicExtractor", lambda _: SimpleNamespace(raw=doc))
    monkeypatch.setattr(statics, "GeneratedModelExtractor", lambda _: SimpleNamespace(raw=doc))
    monkeypatch.setattr(statics, "payload_loads", lambda _: {})
    source, master = Path("SZ.yml"), Path("master.yml")
    if outcome == "match":
        result = statics.compare_statics(source, master)
        assert result["results"]["jumper_peak_abs_moment_knm"]["generated"] == 3
        assert calls == ["SZ.yml", "master.yml"]
    else:
        with pytest.raises(SimulationStateError if outcome == "unstable" else ValueError):
            statics.compare_statics(source, master)


@pytest.mark.parametrize("line,row,column,table", [
    ("Sling#1", 1, 0, "StartingShapeX, StartingShapeY, StartingShapeZ"),
    ("Sling#1", 1, 1, "Connection, ConnectionX, ConnectionY, ConnectionZ"),
    # Second read of #6774: these Free ends sit on lines that also carry an
    # arc-length finding, which used to mask the NaN and publish.
    ("Connector1", 0, 1, "Connection, ConnectionX, ConnectionY, ConnectionZ"),
    ("Cranewire#2", 0, 3, "Connection, ConnectionX, ConnectionY, ConnectionZ"),
    ("Cranewire#2", 1, 1, "Connection, ConnectionX, ConnectionY, ConnectionZ"),
])
def test_named_rigging_line_with_nan_still_blocks(monkeypatch, tmp_path, line, row, column,
                                                  table):
    # After-merge read of #6616: a named rigging line skips only the geometry
    # screen. A NaN node or connection coordinate stays a refusal, even when
    # the same line also has a geometry finding.
    from digitalmodel.solvers.orcaflex.modular_generator import ModelValidationError

    ref = JumperReference("plet_to_plem", "DZ_AHCoff")
    cases = JumperReference.cases

    def poisoned(self, depths=None, hs=None):
        for name, spec in cases(self, depths, hs):
            data = spec.model_dump()
            target, = [item for item in data["generic"]["lines"] if item["name"] == line]
            key, = [k for k in target["properties"] if k.startswith(table)]
            target["properties"][key][row][column] = float("nan")
            yield name, type(spec).model_validate(data)

    monkeypatch.setattr(JumperReference, "cases", poisoned)
    assert line in starting_guess_lines(ref)
    with pytest.raises(ModelValidationError, match=f"{line}.*finite"):
        generate(ref, tmp_path)
