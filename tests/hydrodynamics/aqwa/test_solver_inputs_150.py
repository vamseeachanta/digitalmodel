"""Offline checks of solver inputs and evidence with synthetic records."""
import sys

import numpy as np
import pandas as pd
import pytest

from digitalmodel.hydrodynamics.aqwa import aqwa_cli
from digitalmodel.hydrodynamics.aqwa.aqwa_analysis_damping import AqwaDamping
from digitalmodel.hydrodynamics.aqwa.aqwa_analysis_raos import AqwaRAOs
from digitalmodel.hydrodynamics.aqwa.aqwa_reader import AqwaReader
from digitalmodel.hydrodynamics.aqwa.damping_physics import critical_dof
from digitalmodel.hydrodynamics.aqwa.mes_files import MesFiles
from digitalmodel.hydrodynamics.aqwa.qa_gates import validate_native_result


def test_mixed_component_grids():
    radiation = dict.fromkeys(("B33", "B44", "B55"), [100, 100])
    viscous = dict(radiation, frequencies=[0.25, 0.5], B33=[1087.559, 2175.118])
    with pytest.raises(ValueError, match="viscous"):
        AqwaDamping().combine_damping([0.5, 1.0], radiation, viscous)


def test_natural_period():
    df = pd.DataFrame({d: [0.11] for d in ("ROLL(RX)", "PITCH(RY)", "HEAVE(Z)")})
    periods = AqwaRAOs().get_natural_periods(df)["period"]
    assert periods["roll"] == pytest.approx(2 * np.pi / 0.11, abs=0.0005)


@pytest.mark.parametrize("content", ["", "Analysis: {analysis_root_folder: null}\nanalysis_settings: {method: raos}"])
def test_cli_configuration_exit(tmp_path, monkeypatch, content):
    config = tmp_path / "config.yml"
    config.write_text(content)
    monkeypatch.setattr(sys, "argv", ["aqwa", "--config", str(config)])
    with pytest.raises(SystemExit) as exc:
        aqwa_cli.main()
    assert exc.value.code == 1


def test_license_summary(tmp_path):
    (tmp_path / "run.MES").write_text("E!THERE IS NO LICENCE AVAILABLE FOR AQWA\n")
    _, errors, status = MesFiles().read_mes_files(tmp_path)
    assert errors and status["run.MES"] == "X"


def test_license_gate():
    result = dict(returncode=0, mes_status="PASS", errors=[], warnings=[], body_count=1,
                  expected_body_count=1, failure_kind="license", input_sha256={"dat": "a"*64})
    with pytest.raises(ValueError, match="AQ-04"):
        validate_native_result(result)


def test_descending_resonance_grid():
    with pytest.raises(ValueError, match="increasing"):
        critical_dof(np.array([1.5, 1, 0.5]), [10000, 20000, 50000], 1e6, 1e6, 0, "heave")


def test_complex_heave():
    # Harmonic E2 uses the peak displacement 2*abs(0.8j) m.
    result = AqwaDamping().derive_viscous_damping_statistical(
        [0.5], {"heave": {"amplitude": np.array([0.8j]), "unit": "m/m"}},
        {"heave": [{"cd": 1, "area": 10, "lever_arm": 0}]},
        wave_amplitude={"value": 2, "unit": "m"},
    )
    assert result["B33"][0] == pytest.approx(4 * 1025 * 10 * 0.5 * 1.6 / (3 * np.pi))


def test_csv_paths():
    reader = AqwaReader()
    reader.workbench_bat, reader.aqwareader_exe = "batch", "reader"

    def output(case, selector):
        cfg = {"Analysis": {"result_folder": "results"}}
        args = reader.get_args_for_data(case + "/ship.plt", cfg, selector, "csv")
        return args[args.index("--OutFile") + 1]

    assert output("ballast", [1, 1, 1, 3]) != output("laden", [1, 1, 1, 3])
    assert output("laden", [1, 11, 1, 3]) != output("laden", [1, 1, 11, 3])


def test_mean_change():
    cfg = {"change_of_data": {"flag": True, "reference": "mean",
                              "label_substitution": {"before": "x", "after": "dx"}}}
    change = AqwaReader().get_change_of_data_result_group({"t": [0, 1], "x": [0, 8]}, cfg)
    assert change["dx"] == [-4, 4]
