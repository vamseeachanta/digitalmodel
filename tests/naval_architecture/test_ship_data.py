# ABOUTME: Tests for ship hydrostatic data tables
# ABOUTME: Validates principal dimensions and cross curves for DDG-51, FFG-7, CVN-65, AOE-6
"""Tests for ship_data module — hydrostatic tables for 4 vessel classes."""

import pytest


class TestShipRegistry:
    """Ship principal dimensions registry."""

    def test_ddg51_exists(self):
        from digitalmodel.naval_architecture.ship_data import get_ship

        ship = get_ship("DDG-51")
        assert ship is not None
        assert ship["lwl_ft"] == pytest.approx(466, abs=5)

    def test_ffg7_exists(self):
        from digitalmodel.naval_architecture.ship_data import get_ship

        ship = get_ship("FFG-7")
        assert ship is not None
        assert ship["lwl_ft"] == pytest.approx(408, abs=5)

    def test_cvn65_exists(self):
        from digitalmodel.naval_architecture.ship_data import get_ship

        ship = get_ship("CVN-65")
        assert ship is not None
        assert ship["loa_ft"] == pytest.approx(1088, abs=10)

    def test_aoe6_exists(self):
        from digitalmodel.naval_architecture.ship_data import get_ship

        ship = get_ship("AOE-6")
        assert ship is not None

    def test_unknown_ship_returns_none(self):
        from digitalmodel.naval_architecture.ship_data import get_ship

        assert get_ship("UNKNOWN-99") is None

    def test_list_ships(self):
        from digitalmodel.naval_architecture.ship_data import list_ships

        ships = list_ships()
        assert len(ships) >= 4
        assert "DDG-51" in ships


class TestDDG51Hydrostatics:
    """DDG-51 hydrostatic data from EN400."""

    def test_cross_curves_exist(self):
        from digitalmodel.naval_architecture.ship_data import (
            get_cross_curves,
        )

        curves = get_cross_curves("DDG-51")
        assert curves is not None
        assert "heel_angles_deg" in curves
        assert "kn_values_ft" in curves

    def test_kn_at_10_deg(self):
        from digitalmodel.naval_architecture.ship_data import (
            get_cross_curves,
        )

        curves = get_cross_curves("DDG-51")
        # EN400 p.153: KN at 10° = 5.08 ft for 8600 LT
        idx = curves["heel_angles_deg"].index(10)
        assert curves["kn_values_ft"][idx] == pytest.approx(5.08, abs=0.1)

    def test_ddg51_high_angle_kn(self):
        from digitalmodel.naval_architecture.ship_data import get_cross_curves

        # USNA EN400 AY2021, Example 4.1, 8600 LT.
        kn = get_cross_curves("DDG-51")["kn_values_ft"]
        assert kn[-5:] == [22.96, 24.97, 26.04, 26.28, 25.45]
        assert kn[-1] - 23.84 == pytest.approx(1.61)

    def test_mixed_curves_of_form_withheld(self):
        from digitalmodel.naval_architecture.ship_data import get_curves_of_form

        # EN400 Exercise 3.5 gives the 16 ft row for FFG-7.
        assert get_curves_of_form("DDG-51") is None


class TestIMOComplianceWithShipData:
    """Integration: run IMO checks on ship data."""

    def test_ddg51_passes_imo_intact(self):
        from digitalmodel.naval_architecture.ship_data import (
            get_ship,
            get_cross_curves,
        )
        from digitalmodel.naval_architecture.stability import (
            gz_from_cross_curves,
        )
        from digitalmodel.naval_architecture.damage_stability import (
            check_imo_intact_stability,
        )

        ship = get_ship("DDG-51")
        curves = get_cross_curves("DDG-51")
        kg = ship["kg_ft"]

        # Convert ft to meters for IMO check
        ft_to_m = 0.3048
        angles = curves["heel_angles_deg"]
        gz_m = []
        for i, angle in enumerate(angles):
            kn = curves["kn_values_ft"][i]
            gz = gz_from_cross_curves(angle, kn, kg)
            gz_m.append(gz * ft_to_m)

        gm_m = ship["gm_ft"] * ft_to_m
        result = check_imo_intact_stability(
            angles, gz_m, gm_m,
            downflooding_not_limiting="test assumption: the table has no opening data",
        )
        assert result["overall_pass"] is True


def test_supplied_numpy_kg_controls_gm():
    import numpy as np
    from digitalmodel.naval_architecture.ship_data import estimate_vessel_hydrostatics

    r = estimate_vessel_hydrostatics(dict(loa_ft=200, beam_ft=40, draft_ft=15, kg_ft=np.float32(20)))
    assert r["gm_ft"] == pytest.approx(7.95 + 9.846 - 20, abs=.001)


def test_infinite_registry_displacement_cannot_trigger_estimates(monkeypatch):
    from digitalmodel.naval_architecture import ship_data, ship_dimensions
    from digitalmodel.naval_architecture.curves_of_form import displacement_at_draft
    from digitalmodel.naval_architecture.hull_properties import hull_hydrostatics

    registry = {}
    monkeypatch.setattr(ship_data, "_SHIPS", registry)
    monkeypatch.setattr(ship_dimensions, "_SHIPS", registry)
    dims = dict(hull_id="example", name="example", loa_ft=200, beam_ft=40,
                draft_ft=15, displacement_lt=float("inf"))
    ship_dimensions.merge_template_into_registry([dims])
    with pytest.raises(ValueError, match="displacement_lt"):
        displacement_at_draft("example", 15)
    with pytest.raises(ValueError, match="displacement_lt"):
        hull_hydrostatics("example")


@pytest.mark.parametrize("key", ["loa_ft", "beam_ft", "draft_ft", "displacement_lt", "kg_ft", "cb"])
def test_invalid_supplied_hydrostatic_values_are_never_defaulted(key):
    from datetime import datetime, timedelta

    import numpy as np
    from digitalmodel.naval_architecture.ship_data import estimate_vessel_hydrostatics

    dims = dict(loa_ft=np.int32(200), beam_ft=np.int32(40), draft_ft=np.int32(15),
                displacement_lt=np.int32(2000), kg_ft=np.int32(20), cb=np.float32(0.6))
    # Displacement takes precedence over a valid supplied Cb.
    assert estimate_vessel_hydrostatics(dims)["cb"] == pytest.approx(2000 * 35 / (200 * 40 * 15))
    for value in (np.inf, -np.inf, np.nan, 0, -1, None, True, np.bool_(True),
                  np.ma.masked, np.ma.array(1, mask=True), timedelta(days=1),
                  np.timedelta64(1, "D"), datetime(2020, 1, 1), np.datetime64("2020-01-01"),
                  1 + 0j, "1", "bad"):
        with pytest.raises(ValueError, match=key):
            estimate_vessel_hydrostatics({**dims, key: value})
