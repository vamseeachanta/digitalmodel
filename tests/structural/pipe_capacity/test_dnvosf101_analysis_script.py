"""Regression checks for the DNV-OS-F101 analysis script."""

import os
import runpy
import subprocess
import sys
from pathlib import Path

import pytest

import digitalmodel
from digitalmodel.structural.pipe_capacity.custom.DNV_OS_F101.RigidPipe import (
    DNVOSF101Pipe,
)

ROOT = Path(__file__).resolve().parents[3]
SCRIPT = ROOT / "scripts/python/digitalmodel/analysis/DNVOSF101Analysis.py"


def expected_lines(temperature):
    assert Path(digitalmodel.__file__).resolve().is_relative_to(ROOT / "src")
    pipe = DNVOSF101Pipe(42, 0.625)
    pipe.updateThicknessFabricationTolerance(0.1)
    pipe.updateCorrosionAllowance(0.2)
    pipe.updateErosionAllowance(0.0)
    pipe.updateOvality()
    pipe.temperatureDeratingValues(temperature)
    pipe.updateStrengthValues()
    pipe.DNVThickness()
    thickness = pipe.thickness1["installation"]
    pipe.pressureContainment("installation", "high")
    pipe.collapse(thickness, "UOE")
    pipe.localBucklingUnderExternalPressure(thickness, "UOE")
    pipe.propagationBuckling(thickness, "UOE", "high", "ULS", "Cold")
    pipe.localBucklingCombinedLoadingLoadControlled(
        thickness, "UOE", "installation", "high", "ULS", "Cold", "Other"
    )
    pipe.localBucklingCombinedLoadingDisplacementControlled(
        thickness, "UOE", "installation", "high", "ULS", "Cold", "Other"
    )
    return [
        f"Incident pressure burst margin is: {pipe.incidentPressureburstcheckMargin}",
        f"Incident pressure burst Check Pass is: {pipe.incidentPressureburstCheckPass}",
        f"Test pressure burst margin is: {pipe.testPressureburstCheckMargin}",
        f"Test pressure burst Check Pass is: {pipe.testPressureburstCheckPass}",
        f"collapse pressure is: {pipe.collapsePressure}",
        f"Local Buckling Under External Pressure margin is: {pipe.localBucklingExternalPressureCheckMargin}",
        f"Local Buckling Under External Pressure Check Pass is: {pipe.localBucklingExternalPressureCheckPass}",
        f"Propagation Buckling margin is: {pipe.propagationBucklingCheckMargin}",
        f"Propagation Buckling Check Pass is: {pipe.propagationBucklingCheckPass}",
        f"Local Buckling due to Combined Loading Load Controlled margin is: {pipe.localBucklingCombinedLoadingLoadControlledCheckMargin}",
        f"Local Buckling due to Combined Loading Load Controlled Check Pass is: {pipe.localBucklingCombinedLoadingLoadControlledCheckPass}",
        f"Local Buckling due to Combined Loading Displacement controlled margin is: {pipe.localBucklingCombinedLoadingDisplacementControlledCheckMargin}",
        f"Local Buckling due to Combined Loading Displacement controlled Check Pass is: {pipe.localBucklingCombinedLoadingDisplacementControlledCheckPass}",
    ]


@pytest.mark.parametrize("temperature", [25, 150])
def test_analysis_script(tmp_path, monkeypatch, capsys, temperature):
    monkeypatch.chdir(tmp_path)
    main = runpy.run_path(str(SCRIPT))["main"]
    assert capsys.readouterr().out == ""
    pipe = main(temperature)
    lines = capsys.readouterr().out.splitlines()
    if temperature == 25:
        assert lines[:2] == [
            "Incident pressure burst margin is: -0.4808238636363635",
            "Incident pressure burst Check Pass is: False",
        ]
    if temperature == 150:
        # C-Mn at 150 C: (65 ksi - 50 MPa / 6.894757293168361 MPa/ksi) * 0.96.
        assert pipe.minimumYieldStrength == pytest.approx(55.43818858895, abs=1e-10)
    assert lines == expected_lines(temperature)


def test_default_entry_point(tmp_path):
    result = subprocess.run(
        [sys.executable, "-B", str(SCRIPT)],
        cwd=tmp_path,
        env={**os.environ, "PYTHONPATH": str(ROOT / "src")},
        capture_output=True,
        text=True,
        check=True,
    )
    assert result.stdout.splitlines() == expected_lines(25)
