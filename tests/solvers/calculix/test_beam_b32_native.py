"""Synthetic SI cantilever; preordered connectivity, no Gmsh-path qualification.

Native qualification requires an explicit CalculiX 2.23 executable. The 1% tip
and 1e-5 load-relative force criteria follow issue #1673's approved revision 2.
"""

import os
import subprocess
from types import SimpleNamespace

import numpy as np
import pytest

from . import beam_b32_helpers as beam


@pytest.mark.parametrize("kind", ["B32", "B31"])
@pytest.mark.parametrize("count", [2, 5, 10])
def test_deck_contract(tmp_path, kind, count):
    text = beam.write_cantilever(tmp_path / "beam.inp", kind, count).read_text()
    lines = text.splitlines()
    stride = 2 if kind == "B32" else 1
    start = lines.index("*NODE") + 1
    nodes = [list(map(float, row.split(",")))
             for row in lines[start:start + stride * count + 1]]
    assert [row[0] for row in nodes] == list(range(1, stride * count + 2))
    assert np.array(nodes)[:, 1] == pytest.approx(np.linspace(0, 1, len(nodes)))
    assert np.array(nodes)[:, 2:] == pytest.approx(np.zeros((len(nodes), 2)))
    start = lines.index(f"*ELEMENT, TYPE={kind}, ELSET=EBEAM_{kind}") + 1
    for i, row in enumerate(lines[start:start + count]):
        ids = list(map(int, row.split(",")))
        assert ids == [i + 1, *range(stride * i + 1, stride * i + stride + 2)]
        assert len(set(ids[1:])) == stride + 1
    assert text.count("*BEAM SECTION") == 1
    assert f"MATERIAL=STEEL, SECTION=RECT\n0.02, 0.02" in text
    assert "*ELASTIC\n210000000000.0, 0.3" in text
    assert "*NSET, NSET=ROOT\n1\n" in text
    assert f"*NSET, NSET=TIP\n{len(nodes)}\n" in text
    assert all(f"ROOT, {dof}, {dof}, 0.0" in text for dof in range(1, 7))
    assert text.count("*CLOAD") == 1 and "TIP, 2, 10.0\n" in text
    assert text.endswith("*NODE PRINT, NSET=TIP\nU\n"
                         "*NODE PRINT, NSET=ROOT\nRF\n*END STEP\n")


def table(quantity="displacements", name="TIP", row="21 0 1.19D-03 0"):
    return f"\n {quantity} (x,y,z) for set {name} and time 1.0\n\n {row}\n\n"


@pytest.mark.parametrize("quantity, name, node", [
    ("displacements", "TIP", 21), ("forces", "ROOT", 1),
])
def test_named_table_selection(quantity, name, node):
    text = table(name="TIP_OTHER") + table("forces", "UNRELATED")
    text += table(quantity, name, f"{node} 0 1.19D-03 0")
    text += table("displacements", "OTHER", "99 1 999 3")
    assert beam.read_vector(text, quantity, name, node) == (0, .00119, 0)


@pytest.mark.parametrize("text", [
    "", table(name="TIP_OTHER"), table() + table(), table(row=""),
    table(row="21 0 1"), table(row="21 0 NaN 0"),
    table(row="21 0 inf 0"), table(row="21 0 -inf 0"),
    table(row="21 0 1 0\n21 0 1 0"), table(row="99 0 1 0"),
    table(row="21 0 1 0 9"), table(row="21 0 invalid 0"),
    table(row="21 0 1 0\n99 0 0 0"),
])
def test_invalid_tables_fail(text):
    with pytest.raises(ValueError):
        beam.read_vector(text, "displacements", "TIP", 21)


@pytest.mark.parametrize("status, banner, accepted", [
    (0, "This is Version 2.23", True),
    (201, "This is Version 2.23", True),
    (0, "This is Version 2.21", False),
    (201, "This is Version 2.21", False),
    *[(status, "This is Version 2.23", False) for status in [1, 2, 127, 139, 255]],
    (0, "", False), (201, "", False), (0, "Version 2.230", False),
])
def test_release_probe(monkeypatch, status, banner, accepted):
    def run(args, **kwargs):
        assert args == ["chosen-ccx", "-v"]
        assert kwargs["timeout"] == 10 and kwargs["capture_output"]
        return SimpleNamespace(returncode=status, stdout=banner, stderr="")
    monkeypatch.setattr(beam.subprocess, "run", run)
    if accepted:
        beam.probe_release("chosen-ccx")
    else:
        with pytest.raises(ValueError, match="2.23"):
            beam.probe_release("chosen-ccx")


@pytest.mark.parametrize("on_path", [None, "ccx"])
def test_gate_unset_skips(monkeypatch, on_path):
    monkeypatch.delenv("CALCULIX_NATIVE_TESTS", raising=False)
    monkeypatch.setattr(beam.shutil, "which", lambda _: on_path)
    with pytest.raises(pytest.skip.Exception, match="opt-in unset|absent from PATH"):
        beam.native_executable()


@pytest.mark.parametrize("target", ["unset", "missing", "directory"])
def test_gate_missing_executable_fails(monkeypatch, tmp_path, target):
    monkeypatch.setenv("CALCULIX_NATIVE_TESTS", "1")
    monkeypatch.delenv("CALCULIX_NATIVE_EXECUTABLE", raising=False)
    if target != "unset":
        monkeypatch.setenv("CALCULIX_NATIVE_EXECUTABLE",
                           str(tmp_path if target == "directory" else tmp_path / "missing"))
    with pytest.raises(pytest.fail.Exception, match="CALCULIX_NATIVE_EXECUTABLE"):
        beam.native_executable()


@pytest.mark.parametrize("failure", [None, ValueError("wrong release"),
    OSError("probe failed"), subprocess.TimeoutExpired("ccx", 10)])
def test_gate_probes_explicit_file(monkeypatch, tmp_path, failure):
    executable = tmp_path / "ccx"
    executable.touch()
    monkeypatch.setenv("CALCULIX_NATIVE_TESTS", "1")
    monkeypatch.setenv("CALCULIX_NATIVE_EXECUTABLE", str(executable))
    def no_path_lookup(_):
        pytest.fail("Opted-in gate searched PATH")
    def probe(path):
        assert path == executable.resolve()
        if failure:
            raise failure
    monkeypatch.setattr(beam.shutil, "which", no_path_lookup)
    monkeypatch.setattr(beam, "probe_release", probe)
    if failure:
        with pytest.raises(pytest.fail.Exception, match="probe failed"):
            beam.native_executable()
    else:
        assert beam.native_executable() == executable.resolve()


@pytest.mark.parametrize("kind", ["B32", "B31"])
@pytest.mark.parametrize("count", [2, 5, 10])
def test_native_cantilever(tmp_path, kind, count):
    executable = beam.native_executable()
    path = beam.write_cantilever(tmp_path / "beam.inp", kind, count)
    result = subprocess.run([str(executable), "-i", path.stem], cwd=tmp_path,
                            capture_output=True, text=True, timeout=60,
                            env={**os.environ, "OMP_NUM_THREADS": "1"})
    output = result.stdout + result.stderr
    (tmp_path / "solver-output.txt").write_text(output)
    assert result.returncode == 0, output
    assert "*ERROR" not in output.upper(), output
    data = path.with_suffix(".dat").read_text()
    tip_node = (2 if kind == "B32" else 1) * count + 1
    tip = beam.read_vector(data, "displacements", "TIP", tip_node)
    root = beam.read_vector(data, "forces", "ROOT", 1)
    length, width, height, youngs, poisson, load = 1., .02, .02, 210e9, .3, 10.
    inertia = width * height**3 / 12
    reference = load * length**3 / (3 * youngs * inertia)
    shear = load * length / ((5 / 6) * youngs / (2 * (1 + poisson)) * width * height)
    error = abs(tip[1] - reference) / reference
    residuals = np.array(root) + [0., load, 0.]
    print(f"{kind} n={count}: tip={tip[1]:.9e} m; error={error:.6%}; "
          f"reference={reference:.9e} m; shear={shear:.9e} m; "
          f"root residuals={residuals.tolist()} N")
    assert tip[1] * load > 0
    if kind == "B32":
        assert np.all(np.abs(residuals) <= 1e-5 * abs(load)), residuals
        if count == 10:
            assert error < .01, f"B32 tip error {error:.6%} exceeds 1%"
