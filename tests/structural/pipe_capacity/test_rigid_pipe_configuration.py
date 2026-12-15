"""Configuration and pressure resistance of the packaged DNV-OS-F101 pipe."""

import os
import subprocess
import sys
from pathlib import Path
from textwrap import dedent

import pytest

from digitalmodel.structural.pipe_capacity.custom.DNV_OS_F101.ConfigurationManager import (
    ConfigurationManager,
)


@pytest.mark.parametrize("temperature_c, expected_pb_ksi", [(25, 6.265506), (150, 5.566479)])
def test_default_pipe_from_unrelated_cwd(tmp_path, temperature_c, expected_pb_ksi):
    # Start a fresh interpreter because other tests import RigidPipe during collection.
    src = Path(__file__).resolve().parents[3] / "src"
    script = dedent("""\
        import sys
        from pathlib import Path
        import digitalmodel
        from digitalmodel.structural.pipe_capacity.custom.DNV_OS_F101.RigidPipe import DNVOSF101Pipe

        assert Path(digitalmodel.__file__).resolve().is_relative_to(sys.argv[2])
        pipe = DNVOSF101Pipe(12.0, 0.5)
        assert pipe.Parameters.pressureTestSafetyFactors.system["low"] == 1.03
        pipe.temperatureDeratingValues(float(sys.argv[1]))
        pipe.updateStrengthValues()
        pipe.pressureContainmentResistance(0.5)
        print(pipe.pressureContainmentResistance)
        """)
    result = subprocess.run(
        [sys.executable, "-B", "-c", script, str(temperature_c), str(src)],
        cwd=tmp_path,
        env={**os.environ, "PYTHONPATH": str(src)},
        stdout=subprocess.PIPE,
        text=True,
        check=True,
    )
    assert float(result.stdout) == pytest.approx(expected_pb_ksi, rel=1e-6)


def test_missing_configuration_raises_at_load(tmp_path):
    with pytest.raises(FileNotFoundError):
        ConfigurationManager(tmp_path / "missing.ini")


@pytest.mark.parametrize("contents", ["# No named sections\n", "[DEFAULT]\nvalue = 1\n"])
def test_configuration_without_sections_raises_at_load(tmp_path, contents):
    config = tmp_path / "empty.ini"
    config.write_text(contents, encoding="utf-8")
    with pytest.raises(ValueError):
        ConfigurationManager(config)
