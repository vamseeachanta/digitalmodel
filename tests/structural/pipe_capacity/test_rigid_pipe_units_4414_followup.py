import ast
from pathlib import Path

import pytest

from digitalmodel.structural.pipe_capacity.custom.DNV_OS_F101 import RigidPipe as rp


def check_installation(pipe):
    pipe.updateThicknessFabricationTolerance(0.1)
    pipe.updateCorrosionAllowance(0.2)
    pipe.updateErosionAllowance(0.0)
    pipe.updateOvality()
    pipe.temperatureDeratingValues(25)
    pipe.updateStrengthValues()
    pipe.DNVThickness()
    pipe.pressureContainment("installation", "high")

    assert pipe.Parameters.loadPressure.pli == 1.75
    assert pipe.incidentPressureburstcheckMargin == pytest.approx(-0.4808238636363635)
    assert pipe.testPressureburstCheckMargin == pytest.approx(0.09090909090909098)
    assert pipe.incidentPressureburstCheckPass is False
    assert pipe.testPressureburstCheckPass is True


def test_psi_ini_converts_each_pressure_before_containment(tmp_path, monkeypatch):
    package = rp.ConfigurationManager(rp.configuration_manager.fileName)
    ksi = package.get_configured_values().loadPressure
    units = ast.literal_eval(package.cf["defaults"]["units"])
    units["loadPressure"] = "psi"
    package.cf["defaults"]["units"] = repr(units)
    for field, value in ksi.items():
        if field != "fluidTemperature":
            package.cf["loadPressure"][field] = str(value * 1000)

    ini = tmp_path / "psi.ini"
    with ini.open("w", encoding="utf-8") as stream:
        package.cf.write(stream)
    monkeypatch.setattr(rp, "configuration_manager", rp.ConfigurationManager(ini))

    pipe = rp.DNVOSF101Pipe(42, 0.625)
    assert pipe.Parameters.loadPressure == ksi
    assert pipe.Parameters.loadPressure.fluidTemperature == 25
    assert ast.literal_eval(pipe.Parameters.defaults.units)["loadPressure"] == "ksi"
    check_installation(pipe)


@pytest.mark.parametrize("prefix", ["legacy", "guides/legacy"])
def test_legacy_ini_declares_ksi(prefix):
    domains = Path(__file__).resolve().parents[3] / "docs" / "domains"
    ini = domains / prefix / "apirp2rd/COD/DNV-OS-F101/Rev2/DNV-OS-F101.ini"
    parameters = rp.ConfigurationManager(ini).get_configured_values()
    assert ast.literal_eval(parameters.defaults.units)["loadPressure"] == "ksi"
    assert parameters.loadPressure.pli == 1.75


def test_legacy_ini_constructs_pipe_with_package_gammae(monkeypatch):
    package = rp.configuration_manager.get_configured_values()
    expected = ast.literal_eval(package.resistanceFactors.gammae)
    domains = Path(__file__).resolve().parents[3] / "docs" / "domains"
    ini = domains / "legacy/apirp2rd/COD/DNV-OS-F101/Rev2/DNV-OS-F101.ini"
    monkeypatch.setattr(rp, "configuration_manager", rp.ConfigurationManager(ini))

    pipe = rp.DNVOSF101Pipe(42, 0.625)
    assert pipe.Parameters.resistanceFactors.gammae == expected


@pytest.mark.parametrize("raw", [True, False], ids=["ini-loader", "configured-pipe"])
def test_supplied_ksi_parameters_run_containment(raw):
    if raw:
        parameters = rp.configuration_manager.get_configured_values()
    else:
        parameters = rp.DNVOSF101Pipe(42, 0.625).Parameters
        parameters.defaults.units = ast.literal_eval(parameters.defaults.units)
    pipe = rp.DNVOSF101Pipe(42, 0.625, Parameters=parameters)
    assert pipe.Parameters is parameters
    check_installation(pipe)


@pytest.mark.parametrize("units", ["{'loadPressure': 'psi'}", {"loadPressure": "psi"}])
def test_supplied_psi_is_rejected(units):
    parameters = rp.configuration_manager.get_configured_values()
    parameters.defaults.units = units
    with pytest.raises(ValueError, match="psi") as error:
        rp.DNVOSF101Pipe(42, 0.625, Parameters=parameters)
    assert "loadPressure in ksi" in str(error.value)


@pytest.mark.parametrize("units", [{}, None], ids=["missing-key", "missing-units"])
def test_supplied_parameters_require_a_pressure_unit(units):
    parameters = rp.configuration_manager.get_configured_values()
    if units is None:
        del parameters.defaults.units
    else:
        parameters.defaults.units = units
    with pytest.raises(ValueError, match="loadPressure in ksi"):
        rp.DNVOSF101Pipe(42, 0.625, Parameters=parameters)
