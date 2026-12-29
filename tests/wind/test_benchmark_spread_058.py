"""Wind benchmark and spread regressions. Values use the registered SI bases."""

from dataclasses import replace

import numpy as np
import pytest

from digitalmodel.wind import benchmark_report, benchmarks as bm, coefficients, spread
from digitalmodel.wind.cable_vibration import cable_scruton_number
from digitalmodel.wind.comparison import DesignWind
from digitalmodel.wind.profiles import LogLawProfile, PowerLawProfile
from digitalmodel.wind.sources import load_register
from digitalmodel.wind.spread_report import expanded_lookup_rows
from digitalmodel.wind.table import ResultsTable


@pytest.fixture(scope="module")
def reg():
    return load_register()


def test_stack_reference_height():
    # EN terrain II. The top speed from a 5 m reference is 7.5 m/s, above onset.
    with pytest.raises(ValueError, match="10 m"):
        bm.stack_crosswind(bm.Stack(wind=DesignWind(5, 600, 5)))


def test_ship_reference_height():
    with pytest.raises(ValueError, match="10 m"):
        bm.run_ship(bm.MooredShip(wind=DesignWind(30, 3600, 5)))


def test_ship_has_no_assumed_moment():
    # UFC 2020 Eq. 4-2 supplies drag. A 4 m hull cannot have a 10 m lever.
    table = bm.run_ship(bm.MooredShip(100, 400, 0, 4, "hull_dominated")).table
    assert table.rows[0]["F_kN"] == pytest.approx(120.457, abs=0.001)
    assert "M_base_kNm" not in table.columns
    assert all("M_base_kNm" not in row for row in table.rows)


@pytest.mark.parametrize("rack", [bm.PipeRack(offsets=(0.8,)), bm.PipeRack(levels=(4.5,))])
def test_rack_dimensions(rack):
    with pytest.raises(ValueError, match="pipe"):
        bm.run_pipe_rack(rack)


@pytest.mark.parametrize("code", ["ASCE", "DNV"])
def test_stack_strip_regime(reg, code):
    # ASCE 7-02 Fig. 6-19 D sqrt(q) <= 4.09, DNV C205 6.7.1.5 Re < 3e5.
    stack = bm.Stack(height=12, diameter=0.2, wind=DesignWind(18, 600, 10))
    plan = next(p for p in bm.stack_bases(stack, reg) if p.name.startswith(code))
    # The check runs on the evaluated strip speed (#8838 after-merge read, point 2).
    with pytest.raises(ValueError, match=code):
        bm.run_case("stack", [plan], stack.wind, stack.elements())


@pytest.mark.parametrize("reynolds", [np.nan, np.inf, 0, -1, True])
def test_frame_drag_regime(reg, reynolds):
    assert coefficients.dnv_frame_ce(reg, 0.1, 100000) == pytest.approx(1.2)
    with pytest.raises(ValueError, match="reynolds"):
        coefficients.dnv_frame_ce(reg, 0.1, reynolds)


def test_cable_damping():
    # FHWA cable screening definition, m zeta / (rho D^2).
    assert cable_scruton_number(50, 0.003, 1.225, 0.15) == pytest.approx(5.442, abs=0.001)
    with pytest.raises(ValueError):
        cable_scruton_number(50, True, 1.225, 0.15)


@pytest.mark.parametrize("nested", ["<!-- generated:x -->", "<!-- generated:y -->", "<!-- /generated:y -->"])
def test_preserve_notes(tmp_path, nested, monkeypatch):
    page = tmp_path / "notes.md"
    original = f"<!-- generated:x -->\n{nested}\nEngineering note\n<!-- /generated:x -->"
    page.write_text(original)
    monkeypatch.setattr(benchmark_report, "blocks", lambda reg: {"x": "new"})
    with pytest.raises(ValueError):
        benchmark_report.write(page)
    assert page.read_text() == original


def test_spread_ship_reference_height(reg):
    ship = bm.MooredShip(wind=DesignWind(27.220922, 3600, 5))
    with pytest.raises(ValueError, match="10 m"):
        spread.run_spread(spread.ship_structure(reg, ship), spread.averaging_models(reg))


@pytest.mark.parametrize("scalar", [np.float32, np.int32])
def test_numpy_extreme(scalar):
    rows = [{"id": "a", "F": 100.0}, {"id": "b", "F": scalar(200)}]
    result = ResultsTable("id", ["F"], rows).spread()["F"]
    assert (result.maximum, result.max_row, result.ratio) == (200, "b", 2)


def test_reference_force_columns(reg):
    row = next(r for r in expanded_lookup_rows(reg)
               if r["code"] == "API RP 2A-WSD, member" and r["stated_period"] == "1 h")
    # Froya 3 s speed at a 30 m/s hourly mean, API density 1.2198 kg/m3.
    assert row["K_min"] < row["K_max"]
    for bound in ("min", "max"):
        assert row[f"F_{bound}_kN_at_30_m_s"] == pytest.approx(0.5 * 1.2198 * 41.982372**2 / 1000)


@pytest.mark.parametrize("factory", [PowerLawProfile, LogLawProfile])
def test_profile_coefficient(factory):
    with pytest.raises(ValueError):
        factory.from_value("test", True)


@pytest.mark.parametrize("key,value", [("gust.asce7.rigid", False), ("gust.en1991.peak", 0),
                                       ("loads.dnv.air_density", -1), ("loads.asce7.q_constant", True)])
def test_lookup_coefficients(reg, key, value):
    bad = replace(reg, entries={**reg.entries, key: replace(reg[key], value=value)})
    with pytest.raises(ValueError):
        spread.lookup_table(bad, (30,), ("3 s",))


def test_lookup_normalization(reg):
    with pytest.raises(ValueError):
        spread.lookup_table(reg, (0,))


@pytest.mark.parametrize("change", [dict(elements=[]), dict(design=DesignWind(0, 3600, 10))])
def test_spread_normalization(reg, change):
    with pytest.raises(ValueError):
        spread.run_spread(replace(spread.ship_structure(reg), **change), spread.averaging_models(reg))
