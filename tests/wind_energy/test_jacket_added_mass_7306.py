"""Marine-growth and flooded mass in ``frame_summary`` (#7306).

Rules read from the OpenFAST HydroDyn input-file guide
(openfast.readthedocs.io, source/user/hydrodyn/input_files.html, read 1 Jan 2027):
- 4.11.2.3.10 Filled Members: a member is flooded from its lower end joint to
  the fill level FillFSLoc, or fully when that level is above its top joint;
  the fluid volume uses the outer diameter less twice the wall thickness.
- 4.11.2.3.11 Marine Growth: thickness and density are interpolated linearly
  between the MGDpth rows; the smallest and largest MGDpth bound the region,
  outside it the thickness is zero; growth is not added to member ends.
Each hand case below is a closed form worked in its comment.
"""
import math

import pytest

from digitalmodel.wind_energy.jacket_frames import DEFAULT_DIRECTORY, frame_summary, load_frames


def _frame(joints, members, growth, fills):
    return {
        "joints": [{"id": i, "x_m": x, "y_m": y, "z_m": z} for i, (x, y, z) in joints.items()],
        "cross_sections": [{"id": 1, "outer_diameter_m": 1.0, "wall_thickness_m": 0.05,
                            "density_kg_m3": 7850.0}],
        "members": [{"id": i, "joint_1": a, "joint_2": b, "section_1": 1, "section_2": 1}
                    for i, (a, b) in members.items()],
        "hydrodynamics": {
            "members": [{"id": i, "joint_1": a, "joint_2": b, "coefficient_model": "simple"}
                        for i, (a, b) in members.items()],
            "filled_members": fills,
            "marine_growth": [{"z_m": z, "thickness_m": t, "density_kg_m3": rho}
                              for z, t, rho in growth],
        },
    }


def test_constant_band_and_partial_fill_by_hand():
    # Vertical member z -10 to 0 m, D 1.0 m, t 0.05 m.
    # Growth 0.1 m at 1100 kg/m3 between z -8 and -2 m: 6 m x 1100 pi (1.0 x 0.1 + 0.1^2) = 726 pi kg.
    # Fill to z -4 m at 1025 kg/m3: 6 m x 1025 x pi 0.9^2 / 4 = 1245.375 pi kg.
    frame = _frame({1: (0, 0, -10), 2: (0, 0, 0)}, {1: (1, 2)},
                   [(-8.0, 0.1, 1100.0), (-2.0, 0.1, 1100.0)],
                   [{"members": [1], "free_surface_z_m": -4.0, "fill_density_kg_m3": 1025.0}])
    summary = frame_summary(frame)
    assert summary["marine_growth_mass_kg"] == pytest.approx(726 * math.pi, rel=1e-12)
    assert summary["flooded_mass_kg"] == pytest.approx(1245.375 * math.pi, rel=1e-12)
    assert summary["mass_kg"] == pytest.approx(10 * math.pi * (1 - 0.81) / 4 * 7850, rel=1e-12)


def test_linear_thickness_integral_by_hand():
    # Growth t = 0.02 (z + 10) m from 0 at z -10 to 0.2 m at z 0, 1000 kg/m3, D 1.0 m.
    # Mass = 1000 pi integral of (D t + t^2) dz = 1000 pi x 50 [t^2/2 + t^3/3] from 0 to 0.2
    #      = 1000 pi x 50 x (0.02 + 0.008/3) = 3400 pi / 3 kg.
    frame = _frame({1: (0, 0, -10), 2: (0, 0, 0)}, {1: (2, 1)},
                   [(0.0, 0.2, 1000.0), (-10.0, 0.0, 1000.0)], [])
    summary = frame_summary(frame)
    assert summary["marine_growth_mass_kg"] == pytest.approx(3400 * math.pi / 3, rel=1e-12)
    assert summary["flooded_mass_kg"] == 0.0


def test_sloped_horizontal_and_outside_members_by_hand():
    # Band z -8 to -2 m, 0.1 m at 1100 kg/m3: 121 pi kg per metre of D 1.0 m member.
    # Member 1 (0,0,-10) to (0,8,-4): 10 m long, z -10 to -4, in the band from z -8: 20/3 m.
    # Member 2 horizontal at z -5, 3 m long: 3 m in the band.
    # Member 3 at z -1 to 0: above the band, no growth.
    # Fill level z -7 m: member 1 floods from its lower joint over 3/6 of 10 m = 5 m;
    # member 2 lies above the fill level, empty; member 3 is not in the fill group.
    frame = _frame({1: (0, 0, -10), 2: (0, 8, -4), 3: (3, 0, -5), 4: (0, 0, -5),
                    5: (0, 0, -1), 6: (0, 0, 0)},
                   {1: (2, 1), 2: (3, 4), 3: (5, 6)},
                   [(-8.0, 0.1, 1100.0), (-2.0, 0.1, 1100.0)],
                   [{"members": [1, 2], "free_surface_z_m": -7.0, "fill_density_kg_m3": 1025.0}])
    summary = frame_summary(frame)
    assert summary["marine_growth_mass_kg"] == pytest.approx(121 * math.pi * (20 / 3 + 3), rel=1e-12)
    assert summary["flooded_mass_kg"] == pytest.approx(5 * 1025 * math.pi * 0.81 / 4, rel=1e-12)


def test_member_without_hydrodynamics_gets_no_growth():
    frame = _frame({1: (0, 0, -10), 2: (0, 0, 0)}, {1: (1, 2)},
                   [(-8.0, 0.1, 1100.0), (-2.0, 0.1, 1100.0)], [])
    frame["hydrodynamics"]["members"] = []
    assert frame_summary(frame)["marine_growth_mass_kg"] == 0.0


def test_frame_without_hydrodynamics_states_not_established():
    frame = _frame({1: (0, 0, -10), 2: (0, 0, 0)}, {1: (1, 2)}, [], [])
    del frame["hydrodynamics"]
    summary = frame_summary(frame)
    assert summary["marine_growth_mass_kg"] == "not established"
    assert summary["flooded_mass_kg"] == "not established"


def _midpoint_reference(row, steps=2000):
    """Independent check: midpoint sum along each member with HydroDyn's rules."""
    joints = {j["id"]: (j["x_m"], j["y_m"], j["z_m"]) for j in row["joints"]}
    sections = {s["id"]: s for s in row["cross_sections"]}
    frame_members = {m["id"]: m for m in row["members"]}
    table = sorted((g["z_m"], g["thickness_m"], g["density_kg_m3"])
                   for g in row["hydrodynamics"]["marine_growth"])
    fill = {m: g for g in row["hydrodynamics"]["filled_members"] for m in g["members"]}
    growth = flooded = 0.0
    for member in row["hydrodynamics"]["members"]:
        frame_member = frame_members[member["id"]]
        a, b = joints[frame_member["joint_1"]], joints[frame_member["joint_2"]]
        length = math.dist(a, b)
        s = sections[frame_member["section_1"]]
        d, t = s["outer_diameter_m"], s["wall_thickness_m"]
        group = fill.get(member["id"])
        for k in range(steps):
            z = a[2] + (b[2] - a[2]) * (k + 0.5) / steps
            dl = length / steps
            if table[0][0] <= z <= table[-1][0]:
                for (z0, t0, r0), (z1, t1, r1) in zip(table, table[1:]):
                    if z0 <= z <= z1:
                        f = (z - z0) / (z1 - z0)
                        tg, rho = t0 + f * (t1 - t0), r0 + f * (r1 - r0)
                        growth += rho * math.pi * ((d + 2 * tg) ** 2 - d**2) / 4 * dl
                        break
            if group and z < group["free_surface_z_m"]:
                flooded += group["fill_density_kg_m3"] * math.pi * (d - 2 * t) ** 2 / 4 * dl
    return growth, flooded


def test_oc4_added_masses_match_independent_sum():
    oc4 = {row["id"]: row for row in load_frames(DEFAULT_DIRECTORY)}
    row = next(r for r in oc4.values() if "hydrodynamics" in r)
    summary = frame_summary(row)
    growth, flooded = _midpoint_reference(row)
    assert summary["marine_growth_mass_kg"] == pytest.approx(growth, rel=1e-3)
    assert summary["flooded_mass_kg"] == pytest.approx(flooded, rel=1e-3)
    assert summary["marine_growth_mass_kg"] > 0 and summary["flooded_mass_kg"] > 0


def test_cases_carry_the_added_masses():
    from digitalmodel.wind_energy.jacket_frames import expand_frame_cases
    from tests.wind_energy.test_jacket_frames_7306 import SEA_STATES

    row = next(r for r in load_frames(DEFAULT_DIRECTORY) if "hydrodynamics" in r)
    case = expand_frame_cases([row], sea_states=SEA_STATES[:1], headings_deg=[0.0])[0]
    summary = frame_summary(row)
    assert case["geometry"]["marine_growth_mass_kg"] == summary["marine_growth_mass_kg"]
    assert case["geometry"]["flooded_mass_kg"] == summary["flooded_mass_kg"]
