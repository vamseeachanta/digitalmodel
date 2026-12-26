"""Rotational added inertia of the lumped parts of an assembly (#7305).

Orcina, "6D buoy theory: Lumped buoy added mass, damping and drag",
https://www.orcina.com/webhelp/OrcaFlex/Content/html/6Dbuoytheory,Lumpedbuoyaddedmass,dampinganddrag.htm
(retrieved 26 Dec 2026), diagonal values: the added moment of inertia load
is m_A = -Ca^r Delta_I omega', with Delta_I = PW I_ref the instantaneous
reference inertia and omega' the buoy angular acceleration (relative to
earth); there is no rotational analogue of the Cm Delta_M a_f term. The
reference inertia is the buoy's ``HydrodynamicInertia`` (te.m2) and Ca^r its
``AddedInertiaCoefficient``
(``docs/domains/orcaflex/reference/6d-buoys-lumped-properties.md``).

Cited case: the lumped buoy 'Arch' of the public OrcaFlex example A02
"Steep S" (converted copy in ``docs/domains/orcaflex/examples/modular/A02/``):
HydrodynamicInertia [1622, 459, 1938] te.m2, AddedInertiaCoefficient
[0, 0.5, 0.2], so the local diagonal is [0, 229.5, 387.6] te.m2. The buoy
is turned, so the parent-axes tensor is checked by its invariants (trace
and eigenvalues), which do not depend on the turn.
"""

from __future__ import annotations

import copy
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.marine_ops.installation import lift_structure_cases as lsc

ROOT = Path(__file__).resolve().parents[3]
A02 = ROOT / "docs/domains/orcaflex/examples/modular/A02/A02 Steep S"
F01 = ROOT / "docs/domains/orcaflex/examples/modular/F01/F01 Manifold block"


@pytest.fixture(scope="module")
def arch():
    return lsc.assembly_lumped_hydrodynamics(A02, "Arch")


def test_arch_rotational_added_inertia_has_the_cited_invariants(arch):
    tensor = np.array(arch["rotational_added_inertia_tensor_kg_m2"])
    assert np.trace(tensor) == pytest.approx(229_500.0 + 387_600.0, rel=1e-12)
    assert sorted(np.linalg.eigvalsh(tensor)) == pytest.approx(
        [0.0, 229_500.0, 387_600.0], abs=1e-6)
    part = arch["lumped_drag_parts"][0]
    assert part["rotational_added_inertia_tensor_kg_m2"] == arch[
        "rotational_added_inertia_tensor_kg_m2"]


def test_moment_opposes_the_angular_acceleration_along_each_principal_axis(arch):
    tensor = np.array(arch["rotational_added_inertia_tensor_kg_m2"])
    values, vectors = np.linalg.eigh(tensor)
    for value, axis in zip(values, vectors.T):
        out = lsc.assembly_rotational_added_moment(arch, angular_acceleration_rad_s2=0.1 * axis)
        assert out["moment_nm"] == pytest.approx(list(-0.1 * value * axis), abs=1e-6)
        assert out["moment_by_part_nm"]["Arch"] == pytest.approx(out["moment_nm"], abs=1e-12)


def _copy_with(tmp_path, source, name, **values):
    copy_dir = tmp_path / source.name
    (copy_dir / "includes").mkdir(parents=True)
    for path in (source / "includes").iterdir():
        (copy_dir / "includes" / path.name).write_bytes(path.read_bytes())
    buoys_path = copy_dir / "includes" / "08_buoys.yml"
    data = copy.deepcopy(yaml.safe_load(buoys_path.read_text(encoding="utf-8")))
    for b in data["6DBuoys"]:
        if b["Name"] == name:
            b.update(values)
    buoys_path.write_text(yaml.safe_dump(data, sort_keys=False), encoding="utf-8")
    return copy_dir


def test_proportion_wet_scales_the_reference_inertia(tmp_path):
    # Formula check on an edited copy of F01 (values not from a source): Block B
    # given I_ref 10 te.m2 and Ca^r 1 on each axis. With the parent origin at
    # depth -0.5 m, Block B (height 4 m, centre 1.0 m below the origin) is
    # 0.625 wet (h_wet = 2 + 0.5 = 2.5 m of 4 m), so Delta_I = 6250 kg.m2.
    copy_dir = _copy_with(tmp_path, F01, "Block B", HydrodynamicInertia=[10, 10, 10],
                          AddedInertiaCoefficient=[1, 1, 1])
    hydro = lsc.assembly_lumped_hydrodynamics(copy_dir, "Main Buoy", parent_depth_m=-0.5)
    assert hydro["proportion_wet_by_part"]["Block B"] == pytest.approx(0.625)
    assert np.array(hydro["rotational_added_inertia_tensor_kg_m2"]) == pytest.approx(
        6250.0 * np.eye(3), rel=1e-12)
    out = lsc.assembly_rotational_added_moment(hydro, angular_acceleration_rad_s2=[0.0, 0.0, 0.2])
    assert out["moment_nm"] == pytest.approx([0.0, 0.0, -1250.0], rel=1e-12)
    assert list(out["moment_by_part_nm"]) == ["Block B"]


def test_f01_parts_carry_zero_rotational_added_inertia():
    # F01: every lumped part has HydrodynamicInertia and AddedInertiaCoefficient 0.
    hydro = lsc.assembly_lumped_hydrodynamics(F01, "Main Buoy")
    assert hydro["rotational_added_inertia_tensor_kg_m2"] == [[0.0] * 3 for _ in range(3)]
    out = lsc.assembly_rotational_added_moment(hydro, angular_acceleration_rad_s2=[0.0, 0.0, 0.1])
    assert out["moment_nm"] == [0.0, 0.0, 0.0]


@pytest.mark.parametrize("value", [[0.0, 0.1], [float("nan"), 0.0, 0.0], ["a", 0.0, 0.0]])
def test_bad_angular_acceleration_is_refused(arch, value):
    with pytest.raises((ValueError, TypeError)):
        lsc.assembly_rotational_added_moment(arch, angular_acceleration_rad_s2=value)


def test_rotational_added_inertia_is_no_longer_listed_as_not_established(arch):
    text = " ".join(arch["not_established"])
    assert "rotational added inertia" not in text
    assert "shielding" in text
    out = lsc.assembly_rotational_added_moment(arch, angular_acceleration_rad_s2=[0.0, 0.0, 0.1])
    assert any("alpha x r" in s for s in out["not_established"])


def test_unspecified_reference_inertia_is_refused(tmp_path):
    copy_dir = _copy_with(tmp_path, A02, "Arch", HydrodynamicInertia=[None, 459, 1938])
    with pytest.raises(ValueError, match="HydrodynamicInertia"):
        lsc.assembly_lumped_hydrodynamics(copy_dir, "Arch")


def test_parent_tensors_stay_in_the_parent_axes(arch):
    # 'Arch' is the parent: its own axes are the parent axes, so its
    # InitialAttitude (a placement in global axes) does not turn its tensors.
    # Local x has Ca^r 0, so an angular acceleration about x gives no moment.
    assert lsc.assembly_rotational_added_moment(
        arch, angular_acceleration_rad_s2=[1.0, 0.0, 0.0])["moment_nm"] == [0.0, 0.0, 0.0]
    out = lsc.assembly_rotational_added_moment(arch, angular_acceleration_rad_s2=[0.0, 1.0, 0.0])
    assert out["moment_nm"] == pytest.approx([0.0, -229_500.0, 0.0], abs=1e-9)
    assert np.array(arch["rotational_added_inertia_tensor_kg_m2"]) == pytest.approx(
        np.diag([0.0, 229_500.0, 387_600.0]), abs=1e-9)
    # The translational added mass follows the same rule: diagonal along the parent axes.
    added = np.array(arch["added_mass_tensor_kg"])
    assert added == pytest.approx(np.diag(np.diag(added)), abs=1e-9)
