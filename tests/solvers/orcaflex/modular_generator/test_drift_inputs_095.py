"""Synthetic OrcaFlex variation and difference-frequency QTF cases."""

import math

import pytest

from digitalmodel.solvers.orcaflex.modular_generator.schema.simulation import Simulation
from digitalmodel.solvers.orcaflex.modular_generator.schema.wave_drift import (
    FULL_QTF_KEY, VesselSlowDrift, VesselTypeWaveDrift,
)
from digitalmodel.solvers.orcaflex.modular_generator.writers import (
    load_variation_document, write_variation_model,
)


@pytest.mark.parametrize("reload", [False, True])
def test_damping_deletion(tmp_path, reload):
    path = tmp_path / "variation.yml"
    path.write_text("BaseFile: base.yml\nRayleighDampingCoefficients: {Deleted: D1}\n")
    with pytest.raises(ValueError):
        if reload:
            load_variation_document(path)
        else:
            write_variation_model(tmp_path / "base.yml",
                                  {"RayleighDampingCoefficients": {"Deleted": "D1"}}, path)


def test_failed_save_preserves_variation(tmp_path, monkeypatch):
    path = tmp_path / "variation.yml"
    base = tmp_path / "base.yml"
    change = {"Environment": {"WindSpeed": 10}}
    write_variation_model(base, change, path)
    original = path.read_bytes()

    def fail(document, stream, **kwargs):
        stream.write("partial")
        raise OSError("disk full")

    monkeypatch.setattr("yaml.dump", fail)
    with pytest.raises(OSError):
        write_variation_model(base, change, path)
    assert path.read_bytes() == original
    assert list(tmp_path.iterdir()) == [path]


def row(a=8, b=8, x=0, y=0, amplitude=1, phase=0):
    return [a, b, x, y, amplitude, phase, *[0] * 10]


def apply(rows, units="degrees", retained=False):
    data = {} if retained else {"full_qtfs": rows}
    block = {FULL_QTF_KEY: rows} if retained else {}
    return VesselTypeWaveDrift(method="full_qtf", **data).apply(
        {"RAOPhaseUnitsConvention": units, "Draughts": [{"WaveDrift": block}]}, "T"
    )


def test_radians_mean_drift():
    # Orcina, Vessel types, Conventions. A real negative coefficient has phase pi.
    apply([row(phase=math.pi)], "radians")
    with pytest.raises(ValueError):
        apply([row(phase=180)], "radians")
    with pytest.raises(ValueError):
        apply([row(phase=math.pi)])


def test_conjugate_drift():
    # Orcina, Wave drift and sum frequency QTFs. Q21 = conjugate(Q12).
    triangle = [row(), row(8, 10, amplitude=2), row(10, 10)]
    apply([*triangle, row(10, 8, amplitude=2, phase=360)])
    with pytest.raises(ValueError):
        apply([*triangle, row(10, 8, amplitude=5)])


def test_direction_grid():
    rows = [row(), row(y=90), row(x=90, y=90)]
    apply([*rows, row(x=90)])
    with pytest.raises(ValueError):
        apply(rows)


@pytest.mark.parametrize("bad", [row(amplitude=math.nan), row(phase=90), row(amplitude=True)])
def test_retained_rows(bad):
    with pytest.raises(ValueError):
        apply([bad], retained=True)


@pytest.mark.parametrize("duration", [math.inf, math.nan, True])
def test_invalid_stage(duration):
    with pytest.raises(ValueError):
        Simulation(stages=[8, duration])


@pytest.mark.parametrize("schema, fields", [
    (Simulation, {"time_step": True}),
    (Simulation, {"north_direction": True}),
    (VesselSlowDrift, {"dividing_period": True}),
    (VesselTypeWaveDrift, {"method": "full_qtf", "full_qtfs": [row(amplitude=True)]}),
])
def test_boolean_quantities(schema, fields):
    with pytest.raises(ValueError):
        schema(**fields)


@pytest.mark.parametrize("retained", [False, True])
def test_unidirectional_table(retained):
    # Orcina, Wave drift and sum frequency QTFs: a table may hold equal
    # direction pairs only. Each heading gives a whole lower triangle.
    rows = [row(a, b, x, x) for x in (0, 90) for a, b in ((8, 8), (8, 10), (10, 10))]
    apply(rows, retained=retained)
    with pytest.raises(ValueError):
        apply([*rows, row(x=0, y=90)], retained=retained)
