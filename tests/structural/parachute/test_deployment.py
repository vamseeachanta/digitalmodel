# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""End-to-end opening load, frame response and hardware checks."""

import json
import math

import pytest

from digitalmodel.structural.parachute.deployment import (
    DeploymentInputs,
    assess_deployment,
)


def test_peak_chute_load_alone_drives_all_four_supports():
    report = assess_deployment()
    assert [(c["speed_mph"], c["config"]) for c in report["cases"]] == [
        (200, "single"),
        (250, "single"),
        (250, "dual"),
    ]
    assert "comparison" in report["cases"][0]["scope"]
    assert "hypothetical" in report["cases"][2]["scope"]
    for case, count, radius in zip(report["cases"], (1, 1, 2), (6, 6, 5)):
        velocity = case["speed_mph"] * 22 / 15
        steady = count * 0.5 * 0.002378 * velocity**2 * math.pi * radius**2 * 1.4
        assert case["steady_lbf"] == pytest.approx(steady)
        assert case["opening_lbf"] == pytest.approx(1.5 * steady)
        assert case["opening_g"] == pytest.approx(1.5 * steady / 3600)
        reactions = case["reactions"]
        assert set(reactions) == {7, 10, 12, 14}
        assert sum(r["fy_lbf"] for r in reactions.values()) == pytest.approx(
            1.5 * steady
        )
        assert reactions[7]["fx_lbf"] == pytest.approx(-reactions[10]["fx_lbf"])
        assert reactions[12]["mz_lbf_in"] == pytest.approx(-reactions[14]["mz_lbf_in"])
    json.dumps(report, allow_nan=False)


def test_every_member_end_carries_signed_actions_and_checks():
    for case in assess_deployment()["cases"]:
        members = case["members"]
        assert set(members) == set(range(16))
        assert case["governing_member"] in {9, 11}
        for member in members.values():
            start, end = member["ends"]
            assert start["node"] != end["node"]
            assert start["axial_lbf"] == pytest.approx(-end["axial_lbf"])
            for row in (start, end):
                assert {
                    "shear_y_lbf",
                    "shear_z_lbf",
                    "bending_y_lbf_in",
                    "bending_z_lbf_in",
                    "torsion_lbf_in",
                } <= row.keys()
                assert set(row["checks"]) == {
                    "von_mises_yield",
                    "von_mises_asd",
                    "asme_intensity",
                }
            assert member["unity"] == max(
                c["unity"] for row in member["ends"] for c in row["checks"].values()
            )
        # A coaxial pull puts the full load through both arm ends.
        arm = members[0]["ends"][0]
        assert arm["node"] == 1
        assert arm["axial_lbf"] == pytest.approx(-case["opening_lbf"])
        area = math.pi * (1.75**2 - 1.51**2) / 4
        vm = arm["checks"]["von_mises_yield"]
        assert vm["unity"] == pytest.approx(case["opening_lbf"] / (area * 63000))


def test_each_connection_reports_its_own_governing_check():
    for case in assess_deployment()["cases"]:
        joints = case["connections"]
        assert set(joints) == set(range(15))
        for node, joint in joints.items():
            assert joint["unity"] == max(c["unity"] for c in joint["checks"].values())
            assert joint["passes"] == (joint["unity"] <= 1)
            if node in (1, 2, 4):
                assert {"pin_shear", "pin_bending", "pin_bearing"} <= joint[
                    "checks"
                ].keys()
            else:
                assert any(check.startswith("weld_") for check in joint["checks"])
        for node in (7, 10, 12, 14):
            assert {"bolt_combined", "plate_bearing"} <= joints[node]["checks"].keys()
        for left, right in ((7, 10), (12, 14)):
            assert joints[left]["unity"] == pytest.approx(joints[right]["unity"])
        pin = joints[2]["checks"]["pin_shear"]
        assert pin["unity"] == pytest.approx(
            case["opening_lbf"] / (2 * math.pi * 0.25**2 * 54000)
        )
        assert joints[case["governing_connection"]]["unity"] == max(
            joint["unity"] for joint in joints.values()
        )
        assert not case["passes"]


@pytest.mark.parametrize(
    "invalid",
    [
        {"single_diameter_ft": 0},
        {"dual_diameter_ft": -1},
        {"cx": 0.9},
        {"cd": math.nan},
        {"rho_slug_ft3": math.inf},
        {"intensity_allowable_psi": 0},
        {"tube_od_in": 1, "tube_wall_in": 0.5},
        {"weight_lbf": 0},
    ],
)
def test_invalid_inputs_cannot_produce_zero_unities(invalid):
    with pytest.raises(ValueError):
        assess_deployment(DeploymentInputs(**invalid))


def test_steady_drag_and_pass_status_respond_to_changed_inputs():
    trial = DeploymentInputs(cx=1, cd=0.01, tube_od_in=2, tube_wall_in=0.125)
    case = assess_deployment(trial)["cases"][0]
    assert case["passes"]
    assert case["steady_lbf"] == case["opening_lbf"]
    arm = case["members"][0]["ends"][0]
    area = math.pi * (2**2 - 1.75**2) / 4
    assert arm["checks"]["von_mises_yield"]["demand_psi"] == pytest.approx(
        case["opening_lbf"] / area
    )


def test_documented_ratios_and_support_forces_match_the_default_run():
    """Guard against changing the trial geometry or limits without updating the results."""
    from pathlib import Path

    document = (
        Path(__file__).resolve().parents[3]
        / "src/digitalmodel/structural/parachute/docs/deployment.md"
    ).read_text(encoding="utf-8")
    for case in assess_deployment()["cases"]:
        end = case["members"][9]["ends"][1]
        rail = case["connections"][7]["checks"]
        lower = case["connections"][12]["checks"]
        ratios = [
            end["checks"]["von_mises_yield"]["unity"],
            end["checks"]["asme_intensity"]["unity"],
            rail["bolt_combined"]["unity"],
            lower["bolt_combined"]["unity"],
            case["connections"][1]["checks"]["pin_bending"]["unity"],
        ]
        loads = [f"{case[key]:,.0f}" for key in ("steady_lbf", "opening_lbf")]
        assert " | ".join(loads + [f"{u:.2f}" for u in ratios]) in document
        components = ("fx_lbf", "fy_lbf", "fz_lbf")
        reactions = [
            ", ".join(f"{r[k]:.0f}" for k in components).replace("-", "−")
            for r in (case["reactions"][n] for n in (7, 10, 12, 14))
        ]
        assert " | ".join(reactions) in document
