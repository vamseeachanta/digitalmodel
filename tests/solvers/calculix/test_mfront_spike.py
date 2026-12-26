"""MFront through the CalculiX chain: single-element uniaxial tension (#3862)."""

import datetime
import os
import shutil
import subprocess

import numpy as np
import pytest

from digitalmodel.solvers.calculix import CalculiXResultParser, INPWriter
from digitalmodel.solvers.calculix.mfront import (
    ccx_loads_external_behaviours,
    is_mfront_available,
    linear_hardening_stress,
    mfront_material_name,
)

E, NU, S0, H = 200000.0, 0.3, 250.0, 2000.0  # MPa; H = d(stress)/d(plastic strain)
STRAINS = (0.0005, 0.001, 0.005, 0.01)
CUBE = np.array([(x, y, z) for z in (0, 1) for y in (0, 1) for x in (0, 1)], float)
HEX = np.array([[0, 1, 3, 2, 4, 5, 7, 6]])  # CalculiX C3D8 order

# TFEL 4.2.1 maps *USER MATERIAL constants in declaration order, then the
# elastic ones: H, s0, YoungModulus, PoissonRatio (CALCULIXmat[0..3] in the
# generated BehaviourData). *DEPVAR 7 = ElasticStrain (6) + plastic strain p.
BEHAVIOUR = """@DSL IsotropicPlasticMisesFlow;
@Behaviour IsotropicLinearHardening;
@MaterialProperty stress H;
@MaterialProperty stress s0;
@FlowRule{
  f = seq - H * p - s0;
  df_dseq = 1;
  df_dp = -H;
}
"""


def test_analytic_curve_by_hand():
    # Yield strain 250/200000 = 0.00125. Tangent E*H/(E+H) = 1980.198 MPa,
    # so 0.01 gives 250 + 1980.198 * 0.00875 = 267.327 MPa.
    got = linear_hardening_stress(np.array([0.01, 0.00125]), E, S0, H)
    assert got == pytest.approx([267.327, 250.0], rel=1e-5)
    assert linear_hardening_stress([0.001], E, S0, H)[0] == pytest.approx(200.0)
    assert linear_hardening_stress(np.array([0], np.int32), np.int32(200000), S0, 0)[0] == 0
    assert linear_hardening_stress([0.02], E, S0, 0.0)[0] == pytest.approx(S0)


@pytest.mark.parametrize("strain", [
    [np.nan], [-0.001], [], [True], [np.bool_(True)], None, [1 + 1j], "0.01",
    np.ma.masked_array([0.01], mask=[True]), [datetime.timedelta(1)],
    np.array([1], "datetime64[D]"),
])
def test_curve_refuses_bad_strain(strain):
    with pytest.raises((TypeError, ValueError)):
        linear_hardening_stress(strain, E, S0, H)


@pytest.mark.parametrize("bad", [np.nan, 0.0, -1.0, True, np.bool_(1), None, 1j, "200"])
@pytest.mark.parametrize("slot", range(3))
def test_curve_refuses_bad_scalars(slot, bad):
    args = [E, S0, H]
    args[slot] = bad
    if slot == 2 and bad == 0.0:
        return  # H = 0 is perfect plasticity
    with pytest.raises((TypeError, ValueError)):
        linear_hardening_stress([0.01], *args)


def test_material_name_and_user_material_block(tmp_path):
    name = mfront_material_name("CalculiXBehaviour", "IsotropicLinearHardening")
    assert name == "@CALCULIXBEHAVIOUR_ISOTROPICLINEARHARDENING"
    for bad in ("lib_x", "", None, True, "a b", "1x"):
        with pytest.raises((TypeError, ValueError)):
            mfront_material_name(bad, "F")
        with pytest.raises((TypeError, ValueError)):
            mfront_material_name("LIB", bad)
    writer = INPWriter(CUBE, {"Hexahedron 8": {"connectivity": HEX}})
    for args in (("STEEL", [E]), (name, []), (name, [np.nan]), (name, [True]),
                 (name, [E], True), (name, [E], -1), (name, [E], 1.5)):
        with pytest.raises((TypeError, ValueError)):
            writer.add_user_material(*args)
    writer.add_user_material(name, np.array([E, NU, H, S0, 1, 2, 3, 4, 5]), depvar=7)
    text = writer.write(tmp_path / "m.inp").read_text()
    block = text.split("*MATERIAL")[1].split("*SOLID")[0]
    assert block.splitlines() == [
        f", NAME={name}", "*USER MATERIAL, CONSTANTS=9",
        "200000.0, 0.3, 2000.0, 250.0, 1.0, 2.0, 3.0, 4.0", "5.0", "*DEPVAR", "7"]


def run_tension(tmp_path, strain, add_material, env=None):
    writer = INPWriter(CUBE, {"Hexahedron 8": {"connectivity": HEX}})
    add_material(writer)
    for axis, name in enumerate(("X0", "Y0", "Z0")):
        writer.add_node_set(name, np.flatnonzero(CUBE[:, axis] == 0).tolist())
        writer.add_boundary_condition(name, axis + 1)
    writer.add_node_set("X1", np.flatnonzero(CUBE[:, 0] == 1).tolist())
    writer.add_step(increments=(0.05, 1.0, 1e-5, 0.1))
    writer.add_boundary_condition("X1", 1, strain)
    path = writer.write(tmp_path / "tension.inp")
    run = subprocess.run(["ccx", "-i", path.stem], cwd=tmp_path, capture_output=True,
                         text=True, timeout=120, env={**os.environ, **(env or {})})
    assert run.returncode == 0 and "*ERROR" not in run.stdout.upper(), run.stdout[-2000:]
    stresses = CalculiXResultParser(path.stem, tmp_path).parse_frd_file()["stresses"]
    return np.array([s["sxx"] for s in stresses.values()])


@pytest.mark.skipif(not shutil.which("ccx"), reason="ccx unavailable")
@pytest.mark.parametrize("strain", STRAINS)
def test_builtin_plastic_matches_curve(tmp_path, strain):
    """Harness check: the built-in *PLASTIC model gives the same analytic curve."""
    def material(writer):
        writer.add_material("STEEL", E, NU)
        writer.add_plasticity("STEEL", [(S0, 0.0), (S0 + H, 1.0)])
    sxx = run_tension(tmp_path, strain, material)
    expected = linear_hardening_stress([strain], E, S0, H)[0]
    assert np.abs(sxx / expected - 1).max() < 0.01


@pytest.mark.integration
@pytest.mark.skipif(not (is_mfront_available() and shutil.which("ccx")
                         and ccx_loads_external_behaviours(shutil.which("ccx"))),
                    reason="MFront or a ccx built with Makefile_MFront unavailable")
@pytest.mark.parametrize("strain", STRAINS)
def test_mfront_behaviour_matches_curve(tmp_path, strain):
    (tmp_path / "IsotropicLinearHardening.mfront").write_text(BEHAVIOUR)
    subprocess.run(["mfront", "--obuild", "--interface=calculix",
                    "IsotropicLinearHardening.mfront"], cwd=tmp_path, check=True,
                   capture_output=True, timeout=600)
    name = mfront_material_name("CALCULIXBEHAVIOUR", "IsotropicLinearHardening")
    sxx = run_tension(
        tmp_path, strain, lambda w: w.add_user_material(name, [H, S0, E, NU], depvar=7),
        env={"LD_LIBRARY_PATH": f"{tmp_path / 'src'}:{os.environ.get('LD_LIBRARY_PATH', '')}"})
    expected = linear_hardening_stress([strain], E, S0, H)[0]
    assert np.abs(sxx / expected - 1).max() < 0.01


def test_detects_external_behaviour_support(tmp_path):
    with_loader, without = tmp_path / "a", tmp_path / "b"
    with_loader.write_bytes(b"\x7fELF..dlopen..")
    without.write_bytes(b"\x7fELF..umat..")
    assert ccx_loads_external_behaviours(with_loader)
    assert not ccx_loads_external_behaviours(without)


def test_detects_loader_in_linked_ccx_library(tmp_path, monkeypatch):
    # Makefile_MFront links ccx against libccx_<version>_helfer.so, and the
    # dlopen call sits in that library, not in the ccx executable.
    bindir, libdir = tmp_path / "bin", tmp_path / "lib"
    bindir.mkdir()
    libdir.mkdir()
    ccx = bindir / "ccx"
    ccx.write_bytes(b"\x7fELF..libccx_2.21_helfer.so\x00..umat..")
    monkeypatch.setenv("LD_LIBRARY_PATH", "")
    assert not ccx_loads_external_behaviours(ccx)  # library not found
    (libdir / "libccx_2.21_helfer.so").write_bytes(b"\x7fELF..umat..")
    monkeypatch.setenv("LD_LIBRARY_PATH", f"{tmp_path / 'none'}:{libdir}")
    assert not ccx_loads_external_behaviours(ccx)  # library has no loader
    (libdir / "libccx_2.21_helfer.so").write_bytes(b"\x7fELF..dlopen..")
    assert ccx_loads_external_behaviours(ccx)
    monkeypatch.setenv("LD_LIBRARY_PATH", "")
    (bindir / "libccx_2.21_helfer.so").write_bytes(b"\x7fELF..dlopen..")
    assert ccx_loads_external_behaviours(ccx)  # next to the executable


def user_material_lines(writer, tmp_path):
    """The deck lines from ``*USER MATERIAL`` up to the next keyword."""
    lines = writer.write(tmp_path / "u.inp").read_text().splitlines()
    start = next(i for i, line in enumerate(lines) if line.startswith("*USER MATERIAL"))
    end = next(i for i in range(start + 1, len(lines)) if lines[i].startswith("*"))
    return lines[start], lines[start + 1:end]


@pytest.mark.parametrize("count", [1, 7, 8, 9, 15, 16, 17, 24])
def test_user_material_gives_ccx_all_the_lines_it_reads(tmp_path, count):
    # usermaterials.f (ccx 2.21 checked here) reads int(CONSTANTS/8)+1
    # data lines; at a multiple of 8 the last one holds only the temperature.
    writer = INPWriter(CUBE, {"Hexahedron 8": {"connectivity": HEX}})
    constants = np.arange(1, count + 1, dtype=np.int64)
    writer.add_user_material("@CALCULIXBEHAVIOUR_NORTON", constants, depvar=1)
    keyword, data = user_material_lines(writer, tmp_path)
    assert keyword == f"*USER MATERIAL, CONSTANTS={count}"
    assert len(data) == count // 8 + 1
    fields = [float(f) for line in data for f in line.split(",")]
    assert fields[:count] == list(range(1, count + 1))
    assert len(fields) == count + (count % 8 == 0)  # then the temperature, 0.0
    assert fields[count:] in ([], [0.0])


LONG = [1.234567890123456e-05, 8.123456789012345e-13, 1.234567890123456e20,
        -1.23456789012345e-05, 2.2000000000000003e-05, -2.2250738585072014e-308,
        -1.7976931348623157e308, 5e-324, np.float32(0.3), np.int64(2**63 - 1),
        np.uint64(2**64 - 1), 200000.0, -0.0, 0.1]


def test_user_material_fields_fit_the_ccx_20_character_read(tmp_path):
    # usermaterials.f reads textpart(i)(1:20) with f20.0; a longer field is cut,
    # so 1.234567890123456e-05 was read as 1.234567890123456 (gfortran checked).
    writer = INPWriter(CUBE, {"Hexahedron 8": {"connectivity": HEX}})
    writer.add_user_material("@CALCULIXBEHAVIOUR_NORTON", np.array(LONG, dtype=object))
    _, data = user_material_lines(writer, tmp_path)
    fields = [f.strip() for line in data for f in line.split(",")]
    assert all(len(f) <= 20 for f in fields), fields
    read = [float(f[:20]) for f in fields]
    want = [float(v) for v in LONG]
    assert np.allclose(read, want, rtol=1e-12, atol=0), list(zip(fields, want))
    assert fields[-3:] == ["200000.0", "-0.0", "0.1"]  # short values stay exact


@pytest.mark.parametrize("bad", [[np.nan], [None], [None, None], [1.0, np.inf],
                                 np.ma.masked_array([1.0, 2.0], mask=[0, 1])])
def test_user_material_refuses_missing_or_non_finite(bad):
    writer = INPWriter(CUBE, {"Hexahedron 8": {"connectivity": HEX}})
    with pytest.raises((TypeError, ValueError)):
        writer.add_user_material("@CALCULIXBEHAVIOUR_NORTON", bad)


def test_plasticity_on_a_user_material_is_refused():
    # *PLASTIC is not written for a *USER MATERIAL, so the rows would be dropped.
    writer = INPWriter(CUBE, {"Hexahedron 8": {"connectivity": HEX}})
    writer.add_user_material("@CALCULIXBEHAVIOUR_NORTON", [1.0])
    with pytest.raises(ValueError):
        writer.add_plasticity("@CALCULIXBEHAVIOUR_NORTON", [(250.0, 0.0), (2250.0, 1.0)])


@pytest.mark.skipif(not shutil.which("ccx"), reason="ccx unavailable")
@pytest.mark.parametrize("count", [8, 16])
def test_ccx_reads_user_material_at_a_multiple_of_8(tmp_path, count):
    writer = INPWriter(CUBE, {"Hexahedron 8": {"connectivity": HEX}})
    writer.add_user_material("@CALCULIXBEHAVIOUR_NORTON", np.arange(1.0, count + 1), 1)
    writer.add_node_set("X0", np.flatnonzero(CUBE[:, 0] == 0).tolist())
    writer.add_boundary_condition("X0", 1)
    writer.add_step()
    path = writer.write(tmp_path / "u.inp")
    # A stock ccx stops later on the external name; only the read is checked.
    run = subprocess.run(["ccx", "-i", path.stem], cwd=tmp_path, capture_output=True,
                         text=True, timeout=120)
    assert "ERROR reading *USER MATERIAL" not in run.stdout, run.stdout[-2000:]
