"""Exercise the guide's queue with a recorded launch, without OrcaFlex."""

import hashlib
import re
import shlex
import sys
from pathlib import Path
from unittest.mock import call, patch

import pytest

GUIDE = Path(__file__).resolve().parents[2] / "docs/orcaflex/demo-troubleshoot.md"


@pytest.fixture
def queue(tmp_path, monkeypatch):
    text = GUIDE.read_text(encoding="utf-8")
    (code,) = re.findall(r"```python\n(.*?)\n```", text, re.DOTALL)
    (command,) = re.findall(r"^python (demo_queue\.py .+)$", text, re.MULTILINE)
    (checksum,) = re.findall(r"^sha256sum (.+)$", text, re.MULTILINE)
    monkeypatch.chdir(tmp_path)
    monkeypatch.setattr(sys, "argv", shlex.split(command))
    assert sys.argv[1:] == shlex.split(checksum)
    return compile(code, str(GUIDE), "exec")


@pytest.fixture
def demo(tmp_path, monkeypatch):
    demo = tmp_path / "Demo viewer" / "OrcaFlexDemo64.exe"
    demo.parent.mkdir()
    demo.touch()
    monkeypatch.setenv("ORCAFLEX_DEMO", str(demo))
    return demo


def test_queue_pairs_files_and_reports_transfer_digests(queue, demo, tmp_path, capsys):
    data = tmp_path / "E08/basecase.dat"
    sim = tmp_path / "D02/D02 Pull in analysis.sim"
    for path in (data, sim):
        path.parent.mkdir()
        path.write_bytes(path.name.encode())
        Path(f"{path}.sig").touch()

    with patch("subprocess.run") as launch:
        exec(queue, {})
        assert launch.call_args_list == [
            call([demo, data], check=True),
            call([demo, sim], check=True),
        ]
        assert capsys.readouterr().out.splitlines() == [
            f"{path.name} {hashlib.sha256(path.name.encode()).hexdigest()}"
            for path in (data, sim)
        ]


def test_queue_skips_unsigned_and_missing_inputs(queue, demo, tmp_path, capsys):
    data = tmp_path / "E08/basecase.dat"
    data.parent.mkdir()
    data.touch()
    with patch("subprocess.run") as launch:
        exec(queue, {})
    launch.assert_not_called()
    assert capsys.readouterr().out.splitlines() == [
        "basecase.dat missing signature file",
        "D02 Pull in analysis.sim missing or unsupported input",
    ]


def test_queue_rejects_licensed_executable(queue, tmp_path, monkeypatch):
    licensed = tmp_path / "OrcaFlex.exe"
    licensed.touch()
    monkeypatch.setenv("ORCAFLEX_DEMO", str(licensed))
    with patch("subprocess.run") as launch, pytest.raises(SystemExit, match="Demo"):
        exec(queue, {})
    launch.assert_not_called()
