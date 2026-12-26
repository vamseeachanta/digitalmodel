"""Comprehensive tests for reservoir modeling module.

Tests cover:
- WellData dataclass construction and defaults
- ProductionData dataclass construction
- MaterialBalance calculations (cumulative production, tank material balance)
- WellTestAnalysis (buildup test analysis, R-squared)
- ReservoirSimulation (grid setup, depletion simulation)
- ProductionForecast (Arps decline: exponential, hyperbolic, harmonic)
- ReservoirCharacterization (net pay, property maps)
- ReservoirModel (integrated analysis, export summary, well management)
"""

import re
import numpy as np
import pandas as pd
import pytest
import warnings
from datetime import datetime, timedelta

from digitalmodel.marine_ops.reservoir.properties import (
    ReservoirProperties,
    RockProperties,
    FluidProperties,
    PVTProperties,
)
from digitalmodel.marine_ops.reservoir.modeling import (
    WellData,
    ProductionData,
    MaterialBalance,
    WellTestAnalysis,
    ReservoirSimulation,
    ProductionForecast,
    ReservoirCharacterization,
    ReservoirModel,
)


# ---------------------------------------------------------------------------
# Fixtures
# ---------------------------------------------------------------------------

def _make_rock(**overrides):
    """Create RockProperties with typical sandstone values."""
    defaults = dict(
        porosity=0.20,
        permeability=100.0,
        net_to_gross=0.8,
        thickness=50.0,
        compressibility=3e-6,
    )
    defaults.update(overrides)
    return RockProperties(**defaults)


def _make_fluids(**overrides):
    """Create FluidProperties with typical GOM values."""
    defaults = dict(
        oil_density=35.0,
        gas_density=0.7,
        oil_viscosity=2.0,
        oil_formation_volume_factor=1.2,
        gas_formation_volume_factor=0.005,
        water_compressibility=3e-6,
        solution_gor=500.0,
    )
    defaults.update(overrides)
    return FluidProperties(**defaults)


def _make_pvt(**overrides):
    """Create PVTProperties with typical deepwater values."""
    defaults = dict(
        pressure=4000.0,
        temperature=200.0,
        initial_pressure=5000.0,
        z_factor=0.85,
    )
    defaults.update(overrides)
    return PVTProperties(**defaults)


def _make_reservoir(**overrides):
    """Create ReservoirProperties with full typical GOM deepwater values."""
    rock = overrides.pop("rock", _make_rock())
    fluids = overrides.pop("fluids", _make_fluids())
    pvt = overrides.pop("pvt", _make_pvt())
    defaults = dict(
        rock=rock,
        fluids=fluids,
        pvt=pvt,
        area=640.0,          # 1 section
        depth=12000.0,
        water_saturation=0.25,
    )
    defaults.update(overrides)
    return ReservoirProperties(**defaults)


def _make_well(**overrides):
    """Create WellData with realistic coordinates."""
    defaults = dict(
        well_id="W-001",
        x_coord=1000.0,
        y_coord=2000.0,
        measured_depth=12500.0,
        well_type="producer",
        completion_type="cased",
        drainage_area=160.0,
        skin_factor=2.0,
        wellbore_radius=0.25,
    )
    defaults.update(overrides)
    return WellData(**defaults)


def _make_production_series(
    well_id="W-001",
    start_date=None,
    n_points=12,
    qi=1000.0,
    decline_rate=0.0005,
):
    """Create a declining production series for testing."""
    if start_date is None:
        start_date = datetime(2024, 1, 1)
    data = []
    for i in range(n_points):
        date = start_date + timedelta(days=30 * i)
        rate = qi * np.exp(-decline_rate * 30 * i)
        data.append(
            ProductionData(
                well_id=well_id,
                date=date,
                oil_rate=rate,
                gas_rate=rate * 0.5,  # 500 scf/STB GOR
                water_rate=rate * 0.1,
                flowing_pressure=3000.0 - i * 50,
            )
        )
    return data


# ===========================================================================
# WellData Tests
# ===========================================================================

class TestWellData:
    """Tests for WellData dataclass."""

    def test_basic_construction(self):
        wd = WellData(well_id="A-1", x_coord=100, y_coord=200, measured_depth=10000)
        assert wd.well_id == "A-1"
        assert wd.x_coord == 100.0
        assert wd.y_coord == 200.0
        assert wd.measured_depth == 10000.0

    def test_tvd_defaults_to_md(self):
        wd = WellData(well_id="A-1", x_coord=0, y_coord=0, measured_depth=10000)
        assert wd.true_vertical_depth == 10000.0

    def test_tvd_explicit(self):
        wd = WellData(
            well_id="A-1", x_coord=0, y_coord=0,
            measured_depth=12000, true_vertical_depth=10500,
        )
        assert wd.true_vertical_depth == 10500.0

    def test_default_well_type(self):
        wd = WellData(well_id="A-1", x_coord=0, y_coord=0, measured_depth=5000)
        assert wd.well_type == "producer"

    def test_default_completion_type(self):
        wd = WellData(well_id="A-1", x_coord=0, y_coord=0, measured_depth=5000)
        assert wd.completion_type == "cased"

    def test_default_skin_factor(self):
        wd = WellData(well_id="A-1", x_coord=0, y_coord=0, measured_depth=5000)
        assert wd.skin_factor == 0.0

    def test_default_wellbore_radius(self):
        wd = WellData(well_id="A-1", x_coord=0, y_coord=0, measured_depth=5000)
        assert wd.wellbore_radius == 0.25

    def test_injector_well(self):
        wd = WellData(
            well_id="INJ-1", x_coord=500, y_coord=500,
            measured_depth=9000, well_type="injector",
        )
        assert wd.well_type == "injector"

    def test_fractured_completion(self):
        wd = WellData(
            well_id="F-1", x_coord=0, y_coord=0,
            measured_depth=8000, completion_type="fractured",
        )
        assert wd.completion_type == "fractured"


# ===========================================================================
# ProductionData Tests
# ===========================================================================

class TestProductionData:
    """Tests for ProductionData dataclass."""

    def test_basic_construction(self):
        pd_obj = ProductionData(
            well_id="W-001", date=datetime(2024, 6, 1), oil_rate=500.0,
        )
        assert pd_obj.well_id == "W-001"
        assert pd_obj.oil_rate == 500.0

    def test_default_rates_are_zero(self):
        pd_obj = ProductionData(well_id="W-001", date=datetime(2024, 1, 1))
        assert pd_obj.oil_rate == 0.0
        assert pd_obj.gas_rate == 0.0
        assert pd_obj.water_rate == 0.0

    def test_optional_fields_none_by_default(self):
        pd_obj = ProductionData(well_id="W-001", date=datetime(2024, 1, 1))
        assert pd_obj.flowing_pressure is None
        assert pd_obj.static_pressure is None
        assert pd_obj.gor is None
        assert pd_obj.wor is None
        assert pd_obj.choke_size is None

    def test_full_construction(self):
        pd_obj = ProductionData(
            well_id="W-002",
            date=datetime(2024, 3, 15),
            oil_rate=800.0,
            gas_rate=400.0,
            water_rate=120.0,
            flowing_pressure=2800.0,
            static_pressure=4200.0,
            gor=500.0,
            wor=0.15,
            choke_size=24.0,
        )
        assert pd_obj.gas_rate == 400.0
        assert pd_obj.gor == 500.0
        assert pd_obj.choke_size == 24.0


# ===========================================================================
# MaterialBalance Tests
# ===========================================================================

class TestMaterialBalance:
    """Tests for MaterialBalance class."""

    def test_initialization(self):
        rp = _make_reservoir()
        mb = MaterialBalance(rp)
        assert mb.reservoir is rp
        assert mb.production_history == []
        assert mb.pressure_history == []

    def test_add_production_data(self):
        rp = _make_reservoir()
        mb = MaterialBalance(rp)
        prod = _make_production_series(n_points=5)
        mb.add_production_data(prod)
        assert len(mb.production_history) == 5

    def test_production_data_sorted_by_date(self):
        rp = _make_reservoir()
        mb = MaterialBalance(rp)
        # Add out-of-order
        d1 = ProductionData(well_id="W-001", date=datetime(2024, 6, 1), oil_rate=100)
        d2 = ProductionData(well_id="W-001", date=datetime(2024, 1, 1), oil_rate=200)
        mb.add_production_data([d1, d2])
        assert mb.production_history[0].date < mb.production_history[1].date

    def test_add_pressure_data(self):
        rp = _make_reservoir()
        mb = MaterialBalance(rp)
        mb.add_pressure_data(datetime(2024, 1, 1), 5000.0)
        mb.add_pressure_data(datetime(2024, 6, 1), 4800.0)
        assert len(mb.pressure_history) == 2
        assert mb.pressure_history[0][1] == 5000.0

    def test_pressure_data_sorted(self):
        rp = _make_reservoir()
        mb = MaterialBalance(rp)
        mb.add_pressure_data(datetime(2024, 6, 1), 4800.0)
        mb.add_pressure_data(datetime(2024, 1, 1), 5000.0)
        assert mb.pressure_history[0][0] < mb.pressure_history[1][0]

    def test_cumulative_production_empty(self):
        rp = _make_reservoir()
        mb = MaterialBalance(rp)
        result = mb.calculate_cumulative_production()
        assert len(result['oil']) == 0
        assert len(result['gas']) == 0
        assert len(result['water']) == 0

    def test_cumulative_production_with_data(self):
        rp = _make_reservoir()
        mb = MaterialBalance(rp)
        prod = _make_production_series(n_points=6, qi=500.0)
        mb.add_production_data(prod)
        result = mb.calculate_cumulative_production()
        # Cumulative should be positive for positive rates
        assert result['oil'] > 0
        assert result['gas'] > 0
        assert result['water'] > 0

    def test_tank_material_balance_returns_expected_keys(self):
        rp = _make_reservoir()
        mb = MaterialBalance(rp)
        prod = _make_production_series(n_points=6, qi=500.0)
        mb.add_production_data(prod)
        result = mb.tank_material_balance(current_pressure=4500.0)
        expected_keys = {
            'pressure_drop', 'oil_expansion_factor', 'gas_expansion_factor',
            'water_expansion_factor', 'rock_expansion_factor',
            'ooip_estimate', 'cumulative_oil', 'cumulative_gas', 'cumulative_water',
        }
        assert expected_keys == set(result.keys())

    def test_tank_material_balance_pressure_drop(self):
        rp = _make_reservoir()
        mb = MaterialBalance(rp)
        prod = _make_production_series(n_points=6, qi=500.0)
        mb.add_production_data(prod)
        result = mb.tank_material_balance(current_pressure=4500.0)
        # initial_pressure = 5000, current = 4500 => drop = 500
        assert result['pressure_drop'] == pytest.approx(500.0)

    def test_tank_material_balance_no_initial_pressure(self):
        pvt = PVTProperties(pressure=4000.0, temperature=200.0, initial_pressure=None)
        # PVTProperties.__post_init__ sets initial_pressure = pressure when None
        # So initial_pressure will be 4000 not None. Let's force it.
        pvt.initial_pressure = None
        rp = _make_reservoir(pvt=pvt)
        mb = MaterialBalance(rp)
        prod = _make_production_series(n_points=3)
        mb.add_production_data(prod)
        with pytest.raises(ValueError, match="Initial pressure required"):
            mb.tank_material_balance(current_pressure=3500.0)

    def test_tank_material_balance_no_production(self):
        """With no production, tank material balance has zero withdrawal."""
        rp = _make_reservoir()
        mb = MaterialBalance(rp)
        result = mb.tank_material_balance(current_pressure=rp.pvt.initial_pressure)
        assert result['pressure_drop'] == pytest.approx(0.0)
        assert result['cumulative_oil'] == pytest.approx(0.0)
        assert result['cumulative_gas'] == pytest.approx(0.0)
        assert result['cumulative_water'] == pytest.approx(0.0)
        assert result['ooip_estimate'] is None

    def test_tank_material_balance_ooip_positive(self):
        rp = _make_reservoir()
        mb = MaterialBalance(rp)
        prod = _make_production_series(n_points=12, qi=1000.0)
        mb.add_production_data(prod)
        result = mb.tank_material_balance(
            current_pressure=4000.0, initial_oil_fvf=1.19, water_fvf=1.0)
        # Np = 304,218.30 STB (trapezoid of 1000 exp(-0.015 i), 30-day steps),
        # Wp = 0.1 Np, gas = 500 scf/STB = Rs. F = 1.2 Np + 1.0 Wp = 395,483.78 rb.
        # Eo = 0.01, Efw = 1.19 (3e-6 x 0.25 + 3e-6) / 0.75 x 1000 = 0.00595.
        assert result['ooip_estimate'] == pytest.approx(24795221.600347195, rel=1e-6)

    def test_expansion_factors_reasonable(self):
        rp = _make_reservoir()
        mb = MaterialBalance(rp)
        prod = _make_production_series(n_points=3)
        mb.add_production_data(prod)
        result = mb.tank_material_balance(current_pressure=4500.0)
        # Oil FVF used directly
        assert result['oil_expansion_factor'] == pytest.approx(1.2)
        # Water expansion should be > 1 for pressure depletion
        assert result['water_expansion_factor'] > 1.0
        # Rock expansion should be > 1
        assert result['rock_expansion_factor'] > 1.0


class TestTankMaterialBalanceHavlenaOdeh:
    """Undersaturated oil OOIP, N = Np Bo / (Eo + Efw) (issue #5977).

    Havlena and Odeh, JPT 15(8) 896 (1963), doi:10.2118/559-PA:
    Eo = Bo - Boi, Efw = Boi (cw Swi + cf) / (1 - Swi) dp.
    """

    @staticmethod
    def _mb(Bo=1.52, cw=3.7e-6, cf=3.7e-6, Swi=0.23, Np=100000.0, days=100.0,
            gas_rate=0.0, water_rate=0.0):
        reservoir = ReservoirProperties(
            rock=RockProperties(porosity=0.21, permeability=100.0, compressibility=cf),
            fluids=FluidProperties(oil_formation_volume_factor=Bo, water_compressibility=cw),
            pvt=PVTProperties(pressure=4600.0, temperature=180.0, initial_pressure=5000.0),
            water_saturation=Swi,
        )
        mb = MaterialBalance(reservoir)
        rate = Np / days
        start = datetime(2024, 1, 1)
        mb.add_production_data([
            ProductionData(well_id="W1", date=start + timedelta(days=d), oil_rate=rate,
                           gas_rate=gas_rate, water_rate=water_rate)
            for d in (0.0, days)
        ])
        return mb

    def test_ooip_matches_textbook_hand_calculation(self):
        # F = 152,000 rb; Eo = 0.010; Efw = 1.51 (8.51e-7 + 3.7e-6) / 0.77 x 400
        result = self._mb().tank_material_balance(4600.0, initial_oil_fvf=1.51)
        assert result['ooip_estimate'] == pytest.approx(11201281.984043334, rel=1e-6)

    def test_unit_boi_control_case(self):
        mb = self._mb(Bo=1.004, cw=0.0, Swi=0.0, Np=20000.0)
        result = mb.tank_material_balance(4600.0, initial_oil_fvf=1.0)
        assert result['ooip_estimate'] == pytest.approx(3664233.576642333, rel=1e-6)

    def test_numpy_int32_boi_accepted(self):
        mb = self._mb(Bo=1.004, cw=0.0, Swi=0.0, Np=20000.0)
        result = mb.tank_material_balance(np.int32(4600), initial_oil_fvf=np.int32(1))
        assert result['ooip_estimate'] == pytest.approx(3664233.576642333, rel=1e-6)

    def test_missing_boi_gives_no_estimate_and_warns(self):
        with pytest.warns(UserWarning, match="initial_oil_fvf"):
            result = self._mb().tank_material_balance(4600.0)
        assert result['ooip_estimate'] is None

    def test_solution_gas_is_not_counted_twice(self):
        # Gp = 500 Mscf/d x 100 d = 50,000 Mscf = 100,000 STB x 500 scf/STB = Np Rs,
        # so (Rp - Rs) Bg = 0 and N is the oil-only 11,201,281.98 STB.
        mb = self._mb(gas_rate=500.0)
        mb.reservoir.fluids.solution_gor = 500.0
        mb.reservoir.fluids.gas_formation_volume_factor = 0.005
        result = mb.tank_material_balance(4600.0, initial_oil_fvf=1.51)
        assert result['ooip_estimate'] == pytest.approx(11201281.984043341, rel=1e-6)

    def test_free_gas_withholds_estimate(self):
        # 600 Mscf/d gives 60,000,000 scf > Np Rs = 50,000,000 scf.
        mb = self._mb(gas_rate=600.0)
        mb.reservoir.fluids.solution_gor = 500.0
        with pytest.warns(UserWarning, match="free gas"):
            result = mb.tank_material_balance(4600.0, initial_oil_fvf=1.51)
        assert result['ooip_estimate'] is None

    def test_gas_with_default_zero_solution_gor_withholds_estimate(self):
        with pytest.warns(UserWarning, match="free gas"):
            result = self._mb(gas_rate=1.0).tank_material_balance(
                4600.0, initial_oil_fvf=1.51)
        assert result['ooip_estimate'] is None

    def test_produced_water_counted_with_bw(self):
        # Wp = 100 x 100 = 10,000 STB; F = 152,000 + 10,000 x 1.0 = 162,000 rb.
        result = self._mb(water_rate=100.0).tank_material_balance(
            4600.0, initial_oil_fvf=1.51, water_fvf=1.0)
        assert result['ooip_estimate'] == pytest.approx(11938208.430361982, rel=1e-6)

    def test_produced_water_without_bw_withholds_estimate(self):
        with pytest.warns(UserWarning, match="water_fvf"):
            result = self._mb(water_rate=100.0).tank_material_balance(
                4600.0, initial_oil_fvf=1.51)
        assert result['ooip_estimate'] is None

    @pytest.mark.parametrize("column", ["gas_rate", "water_rate", "oil_rate"])
    def test_nan_rate_withholds_estimate(self, column):
        mb = self._mb()
        setattr(mb.production_history[1], column, float("nan"))
        with pytest.warns(UserWarning, match="NaN"):
            result = mb.tank_material_balance(4600.0, initial_oil_fvf=1.51, water_fvf=1.0)
        assert result['ooip_estimate'] is None

    @pytest.mark.parametrize("column", ["gas_rate", "water_rate"])
    def test_fully_missing_rate_column_withholds_estimate(self, column):
        mb = self._mb()
        for record in mb.production_history:
            setattr(record, column, None)
        with pytest.warns(UserWarning, match="missing"):
            result = mb.tank_material_balance(4600.0, initial_oil_fvf=1.51, water_fvf=1.0)
        assert result['ooip_estimate'] is None

    def test_zero_rock_compressibility_is_kept(self):
        # Efw = 0, so N = 20,000 x 1.004 / 0.004 = 5,020,000 STB.
        mb = self._mb(Bo=1.004, cw=0.0, cf=0.0, Swi=0.0, Np=20000.0)
        result = mb.tank_material_balance(4600.0, initial_oil_fvf=1.0)
        assert result['ooip_estimate'] == pytest.approx(5020000.0, rel=1e-6)
        assert result['rock_expansion_factor'] == 1.0

    def test_missing_rock_compressibility_uses_default(self):
        # cf = 3e-6 1/psi: Efw = 3e-6 x 400 = 0.0012; N = 20,080 / 0.0052.
        mb = self._mb(Bo=1.004, cw=0.0, cf=None, Swi=0.0, Np=20000.0)
        result = mb.tank_material_balance(4600.0, initial_oil_fvf=1.0)
        assert result['ooip_estimate'] == pytest.approx(3861538.4615384615, rel=1e-6)
        assert result['rock_expansion_factor'] == pytest.approx(1.0012)

    @pytest.mark.parametrize("cf", [float("nan"), -1e-6])
    def test_invalid_rock_compressibility_rejected(self, cf):
        with pytest.raises(ValueError, match="rock compressibility"):
            self._mb(cf=cf).tank_material_balance(4600.0, initial_oil_fvf=1.51)

    @pytest.mark.parametrize("bw", [float("nan"), 0.0, -1.0])
    def test_invalid_water_fvf_rejected(self, bw):
        with pytest.raises(ValueError, match="water_fvf"):
            self._mb().tank_material_balance(4600.0, initial_oil_fvf=1.51, water_fvf=bw)

    def test_numpy_int32_water_fvf_accepted(self):
        result = self._mb(water_rate=100.0).tank_material_balance(
            np.int32(4600), initial_oil_fvf=1.51, water_fvf=np.int32(1))
        assert result['ooip_estimate'] == pytest.approx(11938208.430361982, rel=1e-6)

    @pytest.mark.parametrize("boi", [float("nan"), float("inf"), 0.0, -1.2])
    def test_invalid_boi_rejected(self, boi):
        with pytest.raises(ValueError, match="initial_oil_fvf"):
            self._mb().tank_material_balance(4600.0, initial_oil_fvf=boi)

    @pytest.mark.parametrize("swi", [float("nan"), 1.0, -0.1])
    def test_invalid_initial_water_saturation_rejected(self, swi):
        mb = self._mb()
        mb.reservoir.water_saturation = swi
        with pytest.raises(ValueError, match="water saturation"):
            mb.tank_material_balance(4600.0, initial_oil_fvf=1.51)

    @staticmethod
    def _gas_case(**bubble_points):
        # Review case: Gp = Np Rs, pressure 5,000 -> 4,600 psi.
        mb = TestTankMaterialBalanceHavlenaOdeh._mb(gas_rate=500.0)
        mb.reservoir.fluids.solution_gor = 500.0
        mb.reservoir.fluids.gas_formation_volume_factor = 0.005
        for field, value in bubble_points.items():
            target = mb.reservoir.pvt if field == "bubble_point" else mb.reservoir.fluids
            setattr(target, field, value)
        return mb

    @pytest.mark.parametrize("field", ["bubble_point", "bubble_point_pressure"])
    def test_pressure_below_bubble_point_withholds_estimate(self, field):
        # 4,600 psi < 4,700 psi: Rs < Rsi, Rsi is not given, so N is not established.
        mb = self._gas_case(**{field: 4700.0})
        with pytest.warns(UserWarning, match="bubble_point"):
            result = mb.tank_material_balance(4600.0, initial_oil_fvf=1.51)
        assert result['ooip_estimate'] is None

    @pytest.mark.parametrize("field", ["bubble_point", "bubble_point_pressure"])
    def test_initial_pressure_below_bubble_point_withholds_estimate(self, field):
        # Initial 5,000 psi < 5,100 psi: the tank started saturated.
        mb = self._gas_case(**{field: 5100.0})
        with pytest.warns(UserWarning, match="bubble_point"):
            result = mb.tank_material_balance(4600.0, initial_oil_fvf=1.51)
        assert result['ooip_estimate'] is None

    @pytest.mark.parametrize("bubble_points", [
        {"bubble_point": 4500.0},
        {"bubble_point_pressure": 4500.0},
        {"bubble_point": 4500.0, "bubble_point_pressure": 4600.0},
        {"bubble_point": np.int32(4600)},
    ])
    def test_pressure_at_or_above_bubble_point_keeps_estimate(self, bubble_points):
        # 4,600 psi >= the bubble point, so the oil-only 11,201,281.98 STB stands.
        mb = self._gas_case(**bubble_points)
        with warnings.catch_warnings():
            warnings.simplefilter("error")
            result = mb.tank_material_balance(4600.0, initial_oil_fvf=1.51)
        assert result['ooip_estimate'] == pytest.approx(11201281.984043341, rel=1e-6)

    def test_one_bubble_point_below_is_enough_to_withhold(self):
        mb = self._gas_case(bubble_point=4500.0, bubble_point_pressure=4700.0)
        with pytest.warns(UserWarning, match="fluids.bubble_point_pressure"):
            result = mb.tank_material_balance(4600.0, initial_oil_fvf=1.51)
        assert result['ooip_estimate'] is None

    @pytest.mark.parametrize("field", ["bubble_point", "bubble_point_pressure"])
    def test_nan_bubble_point_withholds_estimate(self, field):
        mb = self._gas_case(**{field: float("nan")})
        with pytest.warns(UserWarning, match="cannot be checked"):
            result = mb.tank_material_balance(4600.0, initial_oil_fvf=1.51)
        assert result['ooip_estimate'] is None

    def test_nan_pressure_with_bubble_point_withholds_estimate(self):
        mb = self._gas_case(bubble_point=4500.0)
        with pytest.warns(UserWarning, match="bubble_point"):
            result = mb.tank_material_balance(float("nan"), initial_oil_fvf=1.51)
        assert result['ooip_estimate'] is None

    @pytest.mark.parametrize("gas_saturation", [0.10, float("nan")])
    def test_free_gas_saturation_withholds_estimate(self, gas_saturation):
        # Swi 0.23 + So 0.67 + Sg 0.10 = 1: gas outside the oil phase.
        mb = self._mb()
        mb.reservoir.gas_saturation = gas_saturation
        mb.reservoir.oil_saturation = 0.67
        with pytest.warns(UserWarning, match="gas_saturation"):
            result = mb.tank_material_balance(4600.0, initial_oil_fvf=1.51)
        assert result['ooip_estimate'] is None

    def test_round_off_gas_saturation_keeps_estimate(self):
        # Sg = 1 - 0.18 - 0.82 = 1.1e-16 in floating point, not free gas.
        # Efw = 1.51 (3.7e-6 x 0.18 + 3.7e-6) x 400 / 0.82 = 0.0032159317;
        # N = 152,000 / 0.0132159317 = 11,501,270.09 STB.
        mb = self._mb(Swi=0.18)
        mb.reservoir.oil_saturation = 0.82
        mb.reservoir.gas_saturation = 1.0 - 0.18 - 0.82
        assert mb.reservoir.gas_saturation > 0.0
        with warnings.catch_warnings():
            warnings.simplefilter("error")
            result = mb.tank_material_balance(4600.0, initial_oil_fvf=1.51)
        assert result['ooip_estimate'] == pytest.approx(11501270.08569848, rel=1e-6)


    @staticmethod
    def _mid_pressure_case(pressure, mid_gas_rate=500.0, end_gas_rate=500.0):
        # pb = 4,500 psi; endpoints 5,000 and 4,600 psi; a pressure recorded on
        # day 50 (20 Feb 2024). Oil stays 1,000 STB/d, so Np = 100,000 STB.
        mb = TestTankMaterialBalanceHavlenaOdeh._gas_case(bubble_point=4500.0)
        mid = datetime(2024, 2, 20)
        mb.add_pressure_data(mid, pressure)
        mb.production_history[0].gas_rate = mid_gas_rate
        mb.production_history[1].gas_rate = end_gas_rate
        mb.add_production_data([ProductionData("W1", mid, 1000.0, mid_gas_rate)])
        return mb

    def test_recorded_pressure_below_bubble_point_withholds_estimate(self):
        # Review case: 4,400 psi on day 50 < 4,500 psi. Gp by then
        # is 600 x 50 x 1,000 = 30e6 scf > Np Rs = 50,000 x 500 = 25e6 scf.
        mb = self._mid_pressure_case(4400.0, mid_gas_rate=600.0, end_gas_rate=200.0)
        with pytest.warns(UserWarning, match="recorded on 2024-02-20"):
            result = mb.tank_material_balance(4600.0, initial_oil_fvf=1.51)
        assert result['ooip_estimate'] is None

    @pytest.mark.parametrize("pressure", [4550.0, np.int32(4500)])
    def test_recorded_pressures_above_bubble_point_keep_estimate(self, pressure):
        # Every pressure >= 4,500 psi and Gp = 500 Mscf/d x 100 d = Np Rs at all
        # times, so the oil-only 11,201,281.98 STB stands.
        mb = self._mid_pressure_case(pressure)
        with warnings.catch_warnings():
            warnings.simplefilter("error")
            result = mb.tank_material_balance(4600.0, initial_oil_fvf=1.51)
        assert result['cumulative_oil'] == pytest.approx(100000.0)
        assert result['cumulative_gas'] == pytest.approx(50000.0)
        assert result['ooip_estimate'] == pytest.approx(11201281.984043341, rel=1e-6)

    def test_nan_recorded_pressure_withholds_estimate(self):
        mb = self._mid_pressure_case(float("nan"))
        with pytest.warns(UserWarning, match="recorded on 2024-02-20"):
            result = mb.tank_material_balance(4600.0, initial_oil_fvf=1.51)
        assert result['ooip_estimate'] is None

    def test_recorded_pressure_without_bubble_point_is_not_checked(self):
        # No bubble point given: nothing to compare with, as before.
        mb = self._mb()
        mb.add_pressure_data(datetime(2024, 2, 20), 1000.0)
        result = mb.tank_material_balance(4600.0, initial_oil_fvf=1.51)
        assert result['ooip_estimate'] == pytest.approx(11201281.984043334, rel=1e-6)

    def test_survey_later_on_last_production_day_is_checked(self):
        # Records at 00:00 on 2024-01-01 and 2024-04-10; a 4,400 psi survey at
        # 10:00 on 2024-04-10 is on a production day and below pb = 4,500 psi.
        mb = self._gas_case(bubble_point=4500.0)
        mb.add_pressure_data(datetime(2024, 4, 10, 10, 0), 4400.0)
        with pytest.warns(UserWarning, match="recorded on 2024-04-10"):
            result = mb.tank_material_balance(4600.0, initial_oil_fvf=1.51)
        assert result['ooip_estimate'] is None

    def test_survey_earlier_on_first_production_day_is_checked(self):
        # Records at 08:00; a 4,400 psi survey at 00:00 on the first day.
        mb = self._gas_case(bubble_point=4500.0)
        for record in mb.production_history:
            record.date = record.date + timedelta(hours=8)
        mb.add_pressure_data(datetime(2024, 1, 1), 4400.0)
        with pytest.warns(UserWarning, match="recorded on 2024-01-01"):
            result = mb.tank_material_balance(4600.0, initial_oil_fvf=1.51)
        assert result['ooip_estimate'] is None

    def test_survey_outside_production_days_is_not_checked(self):
        # A 4,400 psi survey the day after the last record is out of range.
        mb = self._gas_case(bubble_point=4500.0)
        mb.add_pressure_data(datetime(2024, 4, 11), 4400.0)
        with warnings.catch_warnings():
            warnings.simplefilter("error")
            result = mb.tank_material_balance(4600.0, initial_oil_fvf=1.51)
        assert result['ooip_estimate'] == pytest.approx(11201281.984043341, rel=1e-6)

    def test_survey_without_date_is_not_checked(self):
        # A NaT survey date cannot be placed in the production period.
        mb = self._gas_case(bubble_point=4500.0)
        mb.pressure_history.append((pd.NaT, 4400.0))
        with warnings.catch_warnings():
            warnings.simplefilter("error")
            result = mb.tank_material_balance(4600.0, initial_oil_fvf=1.51)
        assert result['ooip_estimate'] == pytest.approx(11201281.984043341, rel=1e-6)

    @pytest.mark.parametrize("missing", [None, pd.NA])
    def test_missing_recorded_pressure_without_bubble_point_keeps_estimate(
            self, missing):
        mb = self._mb()
        mb.add_pressure_data(datetime(2024, 2, 20), missing)
        result = mb.tank_material_balance(4600.0, initial_oil_fvf=1.51)
        assert result['ooip_estimate'] == pytest.approx(11201281.984043334, rel=1e-6)

    @pytest.mark.parametrize("missing", [None, pd.NA])
    def test_missing_recorded_pressure_with_bubble_point_withholds_estimate(
            self, missing):
        mb = self._gas_case(bubble_point=4500.0)
        mb.add_pressure_data(datetime(2024, 2, 20), missing)
        with pytest.warns(UserWarning, match="recorded on 2024-02-20"):
            result = mb.tank_material_balance(4600.0, initial_oil_fvf=1.51)
        assert result['ooip_estimate'] is None

    def test_earlier_gas_excess_withholds_estimate(self):
        # Review case: every pressure clears pb = 4,500 psi. By
        # day 50 Gp = 600 x 50 x 1,000 = 30e6 scf > Np Rs = 50,000 x 500 =
        # 25e6 scf; the next 50 days add (600 + 200) / 2 x 50 x 1,000 = 20e6,
        # so the final Gp = 50e6 = Np Rs hides the excess.
        mb = self._mid_pressure_case(4550.0, mid_gas_rate=600.0, end_gas_rate=200.0)
        with pytest.warns(UserWarning, match="2024-02-20"):
            result = mb.tank_material_balance(4600.0, initial_oil_fvf=1.51)
        assert result['cumulative_gas'] == pytest.approx(50000.0)
        assert result['ooip_estimate'] is None

    def test_earlier_gas_shortfall_keeps_estimate(self):
        # Control: 400 then 600 Mscf/d. Day 50: Gp = (400 + 400) / 2 x 50 x
        # 1,000 = 20e6 <= 25e6 scf; day 100: 20e6 + (400 + 600) / 2 x 50 x
        # 1,000 = 45e6 <= 50e6 scf. N stays 11,201,281.98 STB.
        mb = self._mid_pressure_case(4550.0, mid_gas_rate=400.0, end_gas_rate=600.0)
        mb.production_history[0].gas_rate = 400.0
        with warnings.catch_warnings():
            warnings.simplefilter("error")
            result = mb.tank_material_balance(4600.0, initial_oil_fvf=1.51)
        assert result['cumulative_gas'] == pytest.approx(45000.0)
        assert result['ooip_estimate'] == pytest.approx(11201281.984043341, rel=1e-6)

    @pytest.mark.parametrize("day0_gas, day100_gas, peak_gas", [
        (600.0, 400.0, "2.75e+07"),
        (1000.0, np.int32(0), "3.75e+07"),
    ])
    def test_gas_excess_inside_interval_withholds_estimate(
            self, day0_gas, day100_gas, peak_gas):
        # Review cases A and B: oil 1,000 STB/d, Rs = 500, records
        # on days 0 and 100 only. h = gas x 1,000 - 500 x 1,000 scf/d falls
        # from h0 > 0 to h1 < 0, so Gp - Np Rs peaks at tau = h0 x 100 /
        # (h0 - h1) = 50 d (20 Feb 2024). A: Gp = 600 x 50 - 200 x 50^2 / 200
        # = 27,500 Mscf = 27.5e6 scf > Np Rs = 25e6. B: Gp = 1,000 x 50 -
        # 1,000 x 50^2 / 200 = 37,500 Mscf = 37.5e6 scf > 25e6. The final
        # Gp = 50,000 Mscf = Np Rs in both, so a check at records only passed.
        mb = self._gas_case(bubble_point=4500.0)
        mb.production_history[0].gas_rate = day0_gas
        mb.production_history[1].gas_rate = day100_gas
        with pytest.warns(UserWarning,
                          match=rf"{re.escape(peak_gas)} scf by 2024-02-20 00:00"):
            result = mb.tank_material_balance(4600.0, initial_oil_fvf=1.51)
        assert result['cumulative_gas'] == pytest.approx(50000.0)
        assert result['ooip_estimate'] is None

    def test_interior_peak_below_solution_gas_keeps_estimate(self):
        # Control: 200, 600, 400 Mscf/d on days 0, 50, 100. Day 50: Gp =
        # 400 x 50 = 20,000 Mscf, excess 20e6 - 25e6 = -5e6 scf. Second
        # interval: h0 = 1e5, h1 = -1e5 scf/d, tau = 25 d, peak excess =
        # -5e6 + 1e5 x 25 / 2 = -3.75e6 scf < 0. Final Gp = 20,000 + 25,000 =
        # 45,000 Mscf. N stays 11,201,281.98 STB.
        mb = self._mid_pressure_case(4550.0, mid_gas_rate=600.0, end_gas_rate=400.0)
        mb.production_history[0].gas_rate = 200.0
        with warnings.catch_warnings():
            warnings.simplefilter("error")
            result = mb.tank_material_balance(4600.0, initial_oil_fvf=1.51)
        assert result['cumulative_gas'] == pytest.approx(45000.0)
        assert result['ooip_estimate'] == pytest.approx(11201281.984043341, rel=1e-6)

    def test_fractional_day_history_is_not_truncated(self):
        # Review case: 1,000 STB/d for 36 hours. Np = 1,500 STB,
        # F = 1,500 x 1.52 = 2,280 rb, N = 2,280 / 0.0135698753246753 =
        # 168,019.23 STB (truncating to 1 day gave 1,000 STB, 112,012.82 STB).
        mb = self._mb(Np=1500.0, days=1.5)
        with warnings.catch_warnings():
            warnings.simplefilter("error")
            result = mb.tank_material_balance(4600.0, initial_oil_fvf=1.51)
        assert result['cumulative_oil'] == pytest.approx(1500.0)
        assert result['ooip_estimate'] == pytest.approx(168019.22976065, rel=1e-6)

    def test_fractional_day_gas_check_uses_same_time(self):
        # 36 hours at Rs = 500 and 500 Mscf/d: Gp = 750 Mscf = 750,000 scf =
        # Np Rs = 1,500 x 500, so no excess and N = 168,019.23 STB.
        mb = self._mb(Np=1500.0, days=1.5, gas_rate=500.0)
        mb.reservoir.fluids.solution_gor = 500.0
        mb.production_history[1].gas_rate = np.int32(500)
        with warnings.catch_warnings():
            warnings.simplefilter("error")
            result = mb.tank_material_balance(4600.0, initial_oil_fvf=1.51)
        assert result['cumulative_gas'] == pytest.approx(750.0)
        assert result['ooip_estimate'] == pytest.approx(168019.22976065, rel=1e-6)

    def test_two_wells_withhold_estimate(self):
        # Review case: W1 and W2 each give 100,000 STB, so the
        # tank N is 304,000 / 0.0135698753246753 = 22,402,563.97 STB; the single
        # trapezoid would give half. Not supported, so no estimate.
        mb = self._mb()
        mb.add_production_data([ProductionData("W2", r.date, 1000.0)
                                for r in mb.production_history])
        with pytest.warns(UserWarning, match="2 wells"):
            result = mb.tank_material_balance(4600.0, initial_oil_fvf=1.51)
        assert result['ooip_estimate'] is None


# ===========================================================================
# WellTestAnalysis Tests
# ===========================================================================

class TestWellTestAnalysis:
    """Tests for WellTestAnalysis class."""

    def _make_buildup_data(self, n_points=20):
        """Generate synthetic buildup pressure data.

        Simulates a pressure buildup with a characteristic log-linear
        rise that a Horner plot analysis expects.
        """
        rp = _make_reservoir()
        wd = _make_well()
        wta = WellTestAnalysis(rp, wd)
        # Generate buildup-like data: pressure increasing with log(time)
        for i in range(1, n_points + 1):
            t = i * 0.5  # 0.5 hour intervals
            # Pressure rising as buildup: P = P_initial + m * log10(t)
            p = 3000.0 + 200.0 * np.log10(t + 0.1)
            wta.add_test_data(t, p)
        return wta

    def test_initialization(self):
        rp = _make_reservoir()
        wd = _make_well()
        wta = WellTestAnalysis(rp, wd)
        assert wta.reservoir is rp
        assert wta.well is wd
        assert wta.test_data == []

    def test_add_test_data(self):
        rp = _make_reservoir()
        wd = _make_well()
        wta = WellTestAnalysis(rp, wd)
        wta.add_test_data(1.0, 3000.0)
        wta.add_test_data(2.0, 3100.0)
        assert len(wta.test_data) == 2

    def test_test_data_keeps_insertion_order(self):
        # The first record added is pwf, so storage must not reorder it
        # behind an earlier shut-in time; the analysis sorts shut-in records.
        rp = _make_reservoir()
        wd = _make_well()
        wta = WellTestAnalysis(rp, wd)
        wta.add_test_data(5.0, 3200.0)
        wta.add_test_data(1.0, 3000.0)
        wta.add_test_data(3.0, 3100.0)
        assert wta.test_data == [(5.0, 3200.0), (1.0, 3000.0), (3.0, 3100.0)]

    def test_insufficient_data_raises(self):
        rp = _make_reservoir()
        wd = _make_well()
        wta = WellTestAnalysis(rp, wd)
        wta.add_test_data(1.0, 3000.0)
        wta.add_test_data(2.0, 3100.0)
        with pytest.raises(ValueError, match="Insufficient test data"):
            wta.analyze_buildup_test()

    def test_buildup_analysis_returns_expected_keys(self):
        wta = self._make_buildup_data(n_points=20)
        result = wta.analyze_buildup_test(flow_rate_stb_d=100.0, producing_time_hours=24.0)
        expected_keys = {
            'permeability', 'skin_factor', 'slope', 'intercept',
            'extrapolated_pressure', 'flow_efficiency', 'r_squared',
        }
        assert expected_keys == set(result.keys())

    def test_buildup_permeability_positive(self):
        wta = self._make_buildup_data(n_points=30)
        result = wta.analyze_buildup_test(flow_rate_stb_d=100.0, producing_time_hours=24.0)
        assert result['permeability'] > 0

    def test_buildup_r_squared_reasonable(self):
        wta = self._make_buildup_data(n_points=30)
        result = wta.analyze_buildup_test(flow_rate_stb_d=100.0, producing_time_hours=24.0)
        # Synthetic data should give a decent R-squared
        assert result['r_squared'] > 0.5

    def test_buildup_extrapolated_pressure(self):
        wta = self._make_buildup_data(n_points=20)
        result = wta.analyze_buildup_test(flow_rate_stb_d=100.0, producing_time_hours=24.0)
        # Extrapolated pressure should be a finite number
        assert np.isfinite(result['extrapolated_pressure'])

    def test_calculate_r_squared_perfect_fit(self):
        rp = _make_reservoir()
        wd = _make_well()
        wta = WellTestAnalysis(rp, wd)
        x = np.array([1.0, 2.0, 3.0, 4.0])
        y = np.array([2.0, 4.0, 6.0, 8.0])  # Perfect linear y = 2x
        coeffs = np.polyfit(x, y, 1)
        r2 = wta._calculate_r_squared(x, y, coeffs)
        assert r2 == pytest.approx(1.0, abs=1e-10)

    def test_calculate_r_squared_poor_fit(self):
        rp = _make_reservoir()
        wd = _make_well()
        wta = WellTestAnalysis(rp, wd)
        x = np.array([1.0, 2.0, 3.0, 4.0, 5.0])
        y = np.array([10.0, 1.0, 10.0, 1.0, 10.0])  # Random-looking
        coeffs = np.polyfit(x, y, 1)
        r2 = wta._calculate_r_squared(x, y, coeffs)
        assert r2 < 0.5

    def test_calculate_r_squared_constant_y(self):
        rp = _make_reservoir()
        wd = _make_well()
        wta = WellTestAnalysis(rp, wd)
        x = np.array([1.0, 2.0, 3.0])
        y = np.array([5.0, 5.0, 5.0])
        coeffs = np.polyfit(x, y, 1)
        r2 = wta._calculate_r_squared(x, y, coeffs)
        # ss_tot = 0, should return 0.0
        assert r2 == 0.0

    def test_buildup_with_default_viscosity(self):
        """When oil_viscosity is None, default of 1.0 cp should be used."""
        rp = _make_reservoir(fluids=FluidProperties(oil_viscosity=None))
        wd = _make_well()
        wta = WellTestAnalysis(rp, wd)
        for i in range(1, 21):
            t = i * 0.5
            p = 3000.0 + 150.0 * np.log10(t + 0.1)
            wta.add_test_data(t, p)
        result = wta.analyze_buildup_test(flow_rate_stb_d=100.0, producing_time_hours=24.0)
        assert result['permeability'] > 0


def _ideal_horner_buildup(q_stb_d, tp_hours, k_md=50.0, p_star=4000.0):
    """WellTestAnalysis loaded with an ideal Horner buildup.

    Slope m = 162.6 q B mu / (k h) (Horner 1951; Earlougher, SPE
    Monograph 5, Ch. 5) using the fixture fluids (B 1.2, mu 2.0 cp) and
    rock (h 50 ft); pressure p = p* - m log10((tp + dt) / dt).
    """
    rp = _make_reservoir()
    m = 162.6 * q_stb_d * 1.2 * 2.0 / (k_md * 50.0)
    wta = WellTestAnalysis(rp, _make_well())
    for dt in np.logspace(-1, 2, 30):
        wta.add_test_data(float(dt), p_star - m * np.log10((tp_hours + dt) / dt))
    return wta


class TestBuildupRateAndProducingTime:
    """Issue #5979: rate and producing time are inputs, not 100 STB/d, 24 h."""

    @pytest.mark.parametrize("q, tp", [(100.0, 24.0), (200.0, 24.0), (200.0, 72.0)])
    def test_permeability_recovered(self, q, tp):
        wta = _ideal_horner_buildup(q, tp)
        result = wta.analyze_buildup_test(flow_rate_stb_d=q, producing_time_hours=tp)
        assert result["permeability"] == pytest.approx(50.0, rel=1e-9)
        assert result["extrapolated_pressure"] == pytest.approx(4000.0, rel=1e-9)

    def test_inputs_set_on_constructor(self):
        ref = _ideal_horner_buildup(200.0, 72.0)
        wta = WellTestAnalysis(ref.reservoir, ref.well, flow_rate_stb_d=np.int32(200),
                               producing_time_hours=np.int32(72))
        wta.test_data = list(ref.test_data)
        assert wta.analyze_buildup_test()["permeability"] == pytest.approx(50.0, rel=1e-9)

    def test_missing_inputs_raise(self):
        wta = _ideal_horner_buildup(100.0, 24.0)
        with pytest.raises(ValueError, match="flow_rate_stb_d"):
            wta.analyze_buildup_test(producing_time_hours=24.0)
        with pytest.raises(ValueError, match="producing_time_hours"):
            wta.analyze_buildup_test(flow_rate_stb_d=100.0)

    @pytest.mark.parametrize("bad", [float("nan"), 0.0, -5.0, float("inf")])
    def test_bad_inputs_raise(self, bad):
        wta = _ideal_horner_buildup(100.0, 24.0)
        with pytest.raises(ValueError):
            wta.analyze_buildup_test(flow_rate_stb_d=bad, producing_time_hours=24.0)
        with pytest.raises(ValueError):
            wta.analyze_buildup_test(flow_rate_stb_d=100.0, producing_time_hours=bad)


def _horner_buildup_with_skin(skin, tp_hours, q_stb_d=100.0, k_md=50.0, p_star=4000.0):
    """Ideal infinite-acting buildup whose first record is the flowing pressure.

    pwf comes from the drawdown equation at the end of the flow period,
    pwf = pi - m [log10(k tp/(phi mu ct rw^2)) - 3.23 + s/1.151],
    independent of the Horner skin equation under test. The shut-in records
    follow pws = p* - m log10((tp + dt)/dt) with p* = pi. Fixture rock,
    fluids and well, and the module's ct = cw + cf + 1e-5.
    """
    rp = _make_reservoir()
    wd = _make_well()
    m = 162.6 * q_stb_d * 1.2 * 2.0 / (k_md * 50.0)
    ct = 3e-6 + 3e-6 + 1e-5
    log_term = np.log10(k_md * tp_hours / (0.20 * 2.0 * ct * 0.25 ** 2))
    pwf = p_star - m * (log_term - 3.23 + skin / 1.151)
    wta = WellTestAnalysis(rp, wd, flow_rate_stb_d=q_stb_d, producing_time_hours=tp_hours)
    wta.add_test_data(0.001, float(pwf))
    for dt in np.logspace(0, 2, 20):
        wta.add_test_data(float(dt), p_star - m * np.log10((tp_hours + dt) / dt))
    return wta


# Flow efficiency (p* - pwf - dp_skin)/(p* - pwf), dp_skin = m s/1.151,
# m = 15.6096 psi/cycle, log10(k/(phi mu ct rw^2)) = 8.096910013, p* = 4000 psi.
# tp = 24 h,  s = -1.5: drawdown 77.172405 psi, ideal 97.515064 psi.
# tp = 240 h, s = -1.5: drawdown 92.782005 psi, ideal 113.124664 psi.
_FLOW_EFFICIENCY = {
    (24.0, 2.0): 0.782382481394,
    (24.0, 0.0): 1.0,
    (24.0, -1.5): 1.263600161970,
    (240.0, 2.0): 0.806603271452,
    (240.0, 0.0): 1.0,
    (240.0, -1.5): 1.219252197390,
}


class TestBuildupSkinUsesP1hr:
    """Issue #5978: Horner skin uses p1hr, not the extrapolated p*."""

    @pytest.mark.parametrize("tp", [24.0, 240.0])
    @pytest.mark.parametrize("skin", [2.0, 0.0, -1.5])
    def test_skin_recovered(self, skin, tp):
        result = _horner_buildup_with_skin(skin, tp).analyze_buildup_test()
        assert result["skin_factor"] == pytest.approx(skin, abs=1e-6)

    @pytest.mark.parametrize("tp", [24.0, 240.0])
    @pytest.mark.parametrize("skin", [2.0, 0.0, -1.5])
    def test_flow_efficiency_from_pressures(self, skin, tp):
        result = _horner_buildup_with_skin(skin, tp).analyze_buildup_test()
        assert result["flow_efficiency"] == pytest.approx(
            _FLOW_EFFICIENCY[(tp, skin)], rel=1e-9)

    def test_stimulated_well_flow_efficiency_above_one(self):
        fe = _horner_buildup_with_skin(-1.5, 24.0).analyze_buildup_test()["flow_efficiency"]
        assert fe > 1.0

    def test_review_repro_finite_tp_correction(self):
        # Second reader's case: pwf from drawdown at tp = 24 h, s = 2.
        w = _horner_buildup_with_skin(2.0, 24.0)
        w.test_data[0] = (0.001, 3875.361391318627)
        assert w.analyze_buildup_test()["skin_factor"] == pytest.approx(2.0, abs=1e-6)

    def test_pwf_above_p_star_raises(self):
        wta = _horner_buildup_with_skin(2.0, 24.0)
        wta.test_data[0] = (wta.test_data[0][0], 4100.0)
        with pytest.raises(ValueError, match="drawdown"):
            wta.analyze_buildup_test()

    def test_numpy_int32_inputs(self):
        ref = _horner_buildup_with_skin(2.0, 24.0)
        wta = WellTestAnalysis(ref.reservoir, ref.well, flow_rate_stb_d=np.int32(100),
                               producing_time_hours=np.int32(24))
        wta.test_data = [(t, p) for t, p in ref.test_data]
        assert wta.analyze_buildup_test()["skin_factor"] == pytest.approx(2.0, abs=1e-6)

    @pytest.mark.parametrize("bad", [float("nan"), float("inf"), 0.0, -100.0])
    def test_bad_flowing_pressure_raises(self, bad):
        wta = _horner_buildup_with_skin(2.0, 24.0)
        wta.test_data[0] = (wta.test_data[0][0], bad)
        with pytest.raises(ValueError, match="flowing pressure"):
            wta.analyze_buildup_test()

    # Round 3, point 1: record 0 (pwf) is not a shut-in observation.
    @pytest.mark.parametrize("n_records", [4, 5, 6, 7])
    @pytest.mark.parametrize("skin", [2.0, -1.5])
    def test_short_test_excludes_pwf_from_fit(self, skin, n_records):
        w = _horner_buildup_with_skin(skin, 24.0)
        w.test_data = w.test_data[:n_records]
        r = w.analyze_buildup_test()
        assert r["skin_factor"] == pytest.approx(skin, abs=1e-6)
        assert r["permeability"] == pytest.approx(50.0, rel=1e-9)
        assert r["flow_efficiency"] == pytest.approx(
            _FLOW_EFFICIENCY[(24.0, skin)], rel=1e-9)

    def test_review_repro_six_records(self):
        w = _horner_buildup_with_skin(2.0, 24.0)
        w.test_data = w.test_data[:6]
        r = w.analyze_buildup_test()
        assert r["skin_factor"] == pytest.approx(2.0, abs=1e-6)
        assert r["flow_efficiency"] == pytest.approx(0.782382481394, rel=1e-9)

    def test_pwf_placeholder_time_does_not_matter(self):
        ref = _horner_buildup_with_skin(2.0, 24.0)
        ref.test_data = ref.test_data[:6]
        for t0 in (0.0, 0.001, 0.5):
            w = _horner_buildup_with_skin(2.0, 24.0)
            w.test_data = [(t0, ref.test_data[0][1])] + ref.test_data[1:6]
            assert w.analyze_buildup_test()["skin_factor"] == pytest.approx(2.0, abs=1e-6)

    def test_one_distinct_shut_in_time_raises(self):
        w = _horner_buildup_with_skin(2.0, 24.0)
        w.test_data = [w.test_data[0], w.test_data[1], w.test_data[1]]
        with pytest.raises(ValueError, match="two distinct shut-in times"):
            w.analyze_buildup_test()

    def test_three_records_two_shut_in_times(self):
        w = _horner_buildup_with_skin(2.0, 24.0)
        w.test_data = w.test_data[:3]
        assert w.analyze_buildup_test()["skin_factor"] == pytest.approx(2.0, abs=1e-6)

    @pytest.mark.parametrize("bad", [0.0, -1.0, float("nan")])
    def test_bad_shut_in_time_raises(self, bad):
        w = _horner_buildup_with_skin(2.0, 24.0)
        w.test_data[3] = (bad, w.test_data[3][1])
        with pytest.raises(ValueError, match="shut-in times"):
            w.analyze_buildup_test()

    def test_nan_shut_in_pressure_raises(self):
        w = _horner_buildup_with_skin(2.0, 24.0)
        w.test_data[5] = (w.test_data[5][0], float("nan"))
        with pytest.raises(ValueError, match="shut-in pressures"):
            w.analyze_buildup_test()

    # Round 3, point 2: drawdown within rounding of p* is zero drawdown.
    @pytest.mark.parametrize("tp", [24.0, 240.0])
    @pytest.mark.parametrize("pwf", [4000.0, 4100.0])
    def test_zero_or_negative_drawdown_raises(self, pwf, tp):
        w = _horner_buildup_with_skin(2.0, tp)
        w.test_data[0] = (0.001, pwf)
        with pytest.raises(ValueError, match="drawdown"):
            w.analyze_buildup_test()

    def test_small_real_drawdown_accepted(self):
        # pwf 0.01 psi below p*: drawdown 0.01 psi is well above 4e-6 psi.
        w = _horner_buildup_with_skin(2.0, 24.0)
        w.test_data[0] = (0.001, 3999.99)
        assert np.isfinite(w.analyze_buildup_test()["flow_efficiency"])

    # Round 5, point 1: an ill-conditioned fit cannot resolve a zero drawdown.
    @pytest.mark.parametrize("tp,dt0", [(5000.0, 99.0), (240.0, 96.0), (24.0, 1.0)])
    def test_review_repro_close_times_zero_drawdown_raises(self, tp, dt0):
        # Second reader's case: both readings on the line with p* = pwf =
        # 4000 psi, 0.1 s apart. Before the fix FE was 12,547,763.87 at
        # 5000 h and 25,235,175.17 at 240 h.
        ref = _horner_buildup_with_skin(2.0, tp)
        w = WellTestAnalysis(ref.reservoir, ref.well, flow_rate_stb_d=100.0,
                             producing_time_hours=tp)
        w.add_test_data(0.0, 4000.0)
        for dt in (dt0, dt0 + 0.1 / 3600):
            w.add_test_data(dt, 4000.0 - 15.6096 * np.log10((tp + dt) / dt))
        with pytest.raises(ValueError, match="drawdown"):
            w.analyze_buildup_test()

    def test_close_times_real_drawdown_accepted(self):
        # Same 0.1 s spacing at 1 h, pwf 124.638609 psi below p*. Horner
        # coordinates 1.1581e-5 apart give weights about +/-1.2071e5, so the
        # bound is 1e-9 x (3875.36 + 2.4142e5 x 4000) = 0.966 psi, well
        # below the drawdown.
        tp = 24.0
        w = WellTestAnalysis(_make_reservoir(), _make_well(),
                             flow_rate_stb_d=np.int32(100),
                             producing_time_hours=np.int32(24))
        w.add_test_data(0.0, 3875.361391318627)
        for dt in (1.0, 1.0 + 0.1 / 3600):
            w.add_test_data(dt, 4000.0 - 15.6096 * np.log10((tp + dt) / dt))
        r = w.analyze_buildup_test()
        assert r["permeability"] == pytest.approx(50.0, rel=1e-4)
        assert np.isfinite(r["flow_efficiency"])

    def test_equal_horner_coordinates_raise(self):
        # Distinct times whose Horner coordinates round to the same value.
        w = WellTestAnalysis(_make_reservoir(), _make_well(),
                             flow_rate_stb_d=100.0, producing_time_hours=24.0)
        w.add_test_data(0.0, 3875.0)
        w.add_test_data(1e20, 4000.0)
        w.add_test_data(2e20, 4000.0)
        with pytest.raises(ValueError, match="Horner coordinates"):
            w.analyze_buildup_test()

    # Round 4, point 1: pwf is the first record added, whatever its time.
    def test_review_repro_reading_before_placeholder(self):
        # Second reader's case: a reading on the ideal line 1 s after
        # shut-in, earlier than the 0.001 h pwf placeholder. Before the fix
        # the sort made it pwf (3922.942917 psi): skin -1.508503, FE 1.265491.
        w = _horner_buildup_with_skin(2.0, 24.0)
        dt = 1.0 / 3600
        w.add_test_data(dt, 4000 - 15.6096 * np.log10((24 + dt) / dt))
        r = w.analyze_buildup_test()
        assert r["skin_factor"] == pytest.approx(2.0, abs=1e-6)
        assert r["flow_efficiency"] == pytest.approx(0.782382481394, rel=1e-9)
        assert r["permeability"] == pytest.approx(50.0, rel=1e-9)

    @pytest.mark.parametrize("tp", [24.0, 240.0])
    @pytest.mark.parametrize("skin", [2.0, -1.5])
    @pytest.mark.parametrize("t_pwf", [0.0, 0.001, 50.0, 1e6, float("nan")])
    def test_pwf_time_ignored_shut_in_any_order(self, skin, tp, t_pwf):
        ref = _horner_buildup_with_skin(skin, tp)
        pwf = ref.test_data[0][1]
        shut_in = ref.test_data[1:]
        w = WellTestAnalysis(ref.reservoir, ref.well, flow_rate_stb_d=100.0,
                             producing_time_hours=tp)
        w.add_test_data(t_pwf, pwf)
        for t, p in reversed(shut_in):
            w.add_test_data(np.int32(t) if t == int(t) else t, p)
        r = w.analyze_buildup_test()
        assert r["skin_factor"] == pytest.approx(skin, abs=1e-6)
        assert r["flow_efficiency"] == pytest.approx(
            _FLOW_EFFICIENCY[(tp, skin)], rel=1e-9)


# ===========================================================================
# ReservoirSimulation Tests
# ===========================================================================

class TestReservoirSimulation:
    """Tests for ReservoirSimulation class."""

    def test_initialization(self):
        rp = _make_reservoir()
        sim = ReservoirSimulation(rp)
        assert sim.grid_size == (10, 10, 1)
        assert sim.pressure_field is None
        assert sim.saturation_field is None

    def test_setup_grid_default(self):
        rp = _make_reservoir()
        sim = ReservoirSimulation(rp)
        sim.setup_grid(5, 5, 2)
        assert sim.grid_size == (5, 5, 2)
        assert sim.pressure_field is not None
        assert sim.pressure_field.shape == (5, 5, 2)

    def test_setup_grid_initial_pressure(self):
        rp = _make_reservoir()
        sim = ReservoirSimulation(rp)
        sim.setup_grid(3, 3)
        # initial_pressure = 5000 from our pvt fixture
        assert np.all(sim.pressure_field == pytest.approx(5000.0))

    def test_setup_grid_saturation_fields(self):
        rp = _make_reservoir()
        sim = ReservoirSimulation(rp)
        sim.setup_grid(4, 4)
        assert 'water' in sim.saturation_field
        assert 'oil' in sim.saturation_field
        assert 'gas' in sim.saturation_field
        assert sim.saturation_field['water'].shape == (4, 4, 1)

    def test_setup_grid_saturation_values(self):
        rp = _make_reservoir()
        sim = ReservoirSimulation(rp)
        sim.setup_grid(3, 3)
        # water_saturation=0.25, oil=0.75, gas=0.0 from fixture
        assert np.all(sim.saturation_field['water'] == pytest.approx(0.25))
        assert np.all(sim.saturation_field['oil'] == pytest.approx(0.75))
        assert np.all(sim.saturation_field['gas'] == pytest.approx(0.0))

    def test_depletion_simulation_auto_grid(self):
        """If grid not set, run_depletion_simulation sets up default 10x10."""
        rp = _make_reservoir()
        sim = ReservoirSimulation(rp)
        result = sim.run_depletion_simulation(production_rate=500, simulation_days=180)
        assert sim.grid_size == (10, 10, 1)
        assert 'time_days' in result

    def test_depletion_simulation_keys(self):
        rp = _make_reservoir()
        sim = ReservoirSimulation(rp)
        sim.setup_grid(5, 5)
        result = sim.run_depletion_simulation(production_rate=500, simulation_days=365)
        expected_keys = {
            'time_days', 'pressure_psi', 'production_rate_stb_day',
            'cumulative_production_stb', 'final_pressure', 'recovery_factor',
        }
        assert expected_keys == set(result.keys())

    def test_depletion_pressure_decline(self):
        rp = _make_reservoir()
        sim = ReservoirSimulation(rp)
        sim.setup_grid(5, 5)
        result = sim.run_depletion_simulation(production_rate=500, simulation_days=365)
        # Pressure should decline over time
        assert result['pressure_psi'][-1] < result['pressure_psi'][0]

    def test_depletion_cumulative_production_monotonic(self):
        rp = _make_reservoir()
        sim = ReservoirSimulation(rp)
        sim.setup_grid(5, 5)
        result = sim.run_depletion_simulation(production_rate=200, simulation_days=365)
        cum_prod = result['cumulative_production_stb']
        # Cumulative production should be non-decreasing
        for i in range(1, len(cum_prod)):
            assert cum_prod[i] >= cum_prod[i - 1]

    def test_depletion_recovery_factor_bounded(self):
        rp = _make_reservoir()
        sim = ReservoirSimulation(rp)
        sim.setup_grid(5, 5)
        result = sim.run_depletion_simulation(production_rate=200, simulation_days=365)
        rf = result['recovery_factor']
        assert rf >= 0

    def test_depletion_time_steps(self):
        rp = _make_reservoir()
        sim = ReservoirSimulation(rp)
        result = sim.run_depletion_simulation(production_rate=100, simulation_days=360)
        # 30-day steps for 360 days => 12 steps (0, 30, 60, ... 330)
        assert len(result['time_days']) == 12

    def test_depletion_economic_limit(self):
        """When pressure drops below 500 psi, production should stop."""
        # Use small pore volume to trigger rapid depletion
        rock = _make_rock(porosity=0.05, thickness=5.0)
        rp = _make_reservoir(rock=rock, area=10.0)
        sim = ReservoirSimulation(rp)
        sim.setup_grid(5, 5)
        result = sim.run_depletion_simulation(production_rate=5000, simulation_days=3650)
        # If pressure dropped below 500, some production entries should be 0
        if result['final_pressure'] < 500:
            assert 0 in result['production_rate_stb_day']

    def test_setup_grid_no_initial_pressure(self):
        """When initial_pressure is None, default 3000 psi is used."""
        pvt = PVTProperties(pressure=2000.0, temperature=180.0)
        pvt.initial_pressure = None
        rp = _make_reservoir(pvt=pvt)
        sim = ReservoirSimulation(rp)
        sim.setup_grid(3, 3)
        assert np.all(sim.pressure_field == pytest.approx(3000.0))


# ===========================================================================
# ProductionForecast Tests
# ===========================================================================

class TestProductionForecast:
    """Tests for ProductionForecast class."""

    def _make_forecaster_with_data(self, n_points=12, qi=1000.0, decline_rate=0.001):
        """Create a ProductionForecast instance with synthetic declining data."""
        pf = ProductionForecast()
        data = _make_production_series(
            n_points=n_points, qi=qi, decline_rate=decline_rate,
        )
        pf.add_production_data(data)
        return pf

    def test_initialization(self):
        pf = ProductionForecast()
        assert pf.production_data == []
        assert pf.forecast_parameters == {}

    def test_add_production_data(self):
        pf = ProductionForecast()
        data = _make_production_series(n_points=5)
        pf.add_production_data(data)
        assert len(pf.production_data) == 5

    def test_production_data_sorted(self):
        pf = ProductionForecast()
        d1 = ProductionData(well_id="W-001", date=datetime(2024, 12, 1), oil_rate=100)
        d2 = ProductionData(well_id="W-001", date=datetime(2024, 1, 1), oil_rate=200)
        pf.add_production_data([d1, d2])
        assert pf.production_data[0].date < pf.production_data[1].date

    def test_insufficient_data_raises(self):
        pf = ProductionForecast()
        pf.add_production_data([
            ProductionData(well_id="W", date=datetime(2024, 1, 1), oil_rate=100),
        ])
        with pytest.raises(ValueError, match="Insufficient production data"):
            pf.arps_decline_analysis()

    def test_exponential_decline_keys(self):
        pf = self._make_forecaster_with_data()
        result = pf.arps_decline_analysis(decline_type='exponential')
        expected_keys = {
            'initial_rate', 'decline_rate', 'hyperbolic_exponent',
            'decline_type', 'r_squared',
        }
        assert expected_keys == set(result.keys())

    def test_exponential_decline_exponent_zero(self):
        pf = self._make_forecaster_with_data()
        result = pf.arps_decline_analysis(decline_type='exponential')
        assert result['hyperbolic_exponent'] == 0

    def test_exponential_decline_positive_initial_rate(self):
        pf = self._make_forecaster_with_data()
        result = pf.arps_decline_analysis(decline_type='exponential')
        assert result['initial_rate'] > 0

    def test_exponential_decline_positive_decline_rate(self):
        pf = self._make_forecaster_with_data(decline_rate=0.002)
        result = pf.arps_decline_analysis(decline_type='exponential')
        assert result['decline_rate'] > 0

    def test_exponential_decline_r_squared(self):
        pf = self._make_forecaster_with_data(n_points=20, decline_rate=0.001)
        result = pf.arps_decline_analysis(decline_type='exponential')
        # Exponential data fit with exponential model should be good
        assert result['r_squared'] > 0.9

    def test_harmonic_decline(self):
        pf = self._make_forecaster_with_data(n_points=12, qi=800.0, decline_rate=0.0003)
        result = pf.arps_decline_analysis(decline_type='harmonic')
        assert result['hyperbolic_exponent'] == 1
        assert result['initial_rate'] > 0
        assert result['decline_rate'] > 0

    def test_hyperbolic_decline(self):
        pf = self._make_forecaster_with_data(n_points=12)
        result = pf.arps_decline_analysis(decline_type='hyperbolic')
        assert result['hyperbolic_exponent'] == 0.5
        assert result['decline_type'] == 'hyperbolic'

    def test_unknown_decline_type_raises(self):
        pf = self._make_forecaster_with_data()
        with pytest.raises(ValueError, match="Unknown decline type"):
            pf.arps_decline_analysis(decline_type='linear')

    def test_forecast_without_analysis_raises(self):
        pf = ProductionForecast()
        with pytest.raises(ValueError, match="Must run decline analysis"):
            pf.forecast_production()

    def test_forecast_exponential_keys(self):
        pf = self._make_forecaster_with_data()
        pf.arps_decline_analysis(decline_type='exponential')
        result = pf.forecast_production(forecast_days=3650)
        expected_keys = {
            'time_days', 'oil_rate_stb_day', 'cumulative_oil_stb', 'eur_stb',
        }
        assert expected_keys == set(result.keys())

    def test_forecast_rates_decline_over_time(self):
        pf = self._make_forecaster_with_data(decline_rate=0.001)
        pf.arps_decline_analysis(decline_type='exponential')
        result = pf.forecast_production(forecast_days=1825)
        rates = result['oil_rate_stb_day']
        assert rates[-1] < rates[0]

    def test_forecast_cumulative_increases(self):
        pf = self._make_forecaster_with_data()
        pf.arps_decline_analysis(decline_type='exponential')
        result = pf.forecast_production(forecast_days=1825)
        cum = result['cumulative_oil_stb']
        for i in range(1, len(cum)):
            assert cum[i] >= cum[i - 1]

    def test_forecast_eur_positive(self):
        pf = self._make_forecaster_with_data()
        pf.arps_decline_analysis(decline_type='exponential')
        result = pf.forecast_production(forecast_days=3650)
        assert result['eur_stb'] > 0

    def test_forecast_harmonic(self):
        pf = self._make_forecaster_with_data(n_points=12, qi=600.0, decline_rate=0.0005)
        pf.arps_decline_analysis(decline_type='harmonic')
        result = pf.forecast_production(forecast_days=1825)
        assert len(result['oil_rate_stb_day']) > 0
        assert result['eur_stb'] > 0

    def test_forecast_hyperbolic(self):
        pf = self._make_forecaster_with_data(n_points=12)
        pf.arps_decline_analysis(decline_type='hyperbolic')
        result = pf.forecast_production(forecast_days=1825)
        assert len(result['oil_rate_stb_day']) > 0

    def test_forecast_duration_affects_length(self):
        pf = self._make_forecaster_with_data()
        pf.arps_decline_analysis(decline_type='exponential')
        short = pf.forecast_production(forecast_days=365)
        long = pf.forecast_production(forecast_days=3650)
        assert len(long['time_days']) > len(short['time_days'])

    def test_zero_rate_data_filtered(self):
        """Production data with zero oil_rate should be excluded from analysis."""
        pf = ProductionForecast()
        data = []
        start = datetime(2024, 1, 1)
        for i in range(5):
            data.append(ProductionData(
                well_id="W-001",
                date=start + timedelta(days=30 * i),
                oil_rate=1000.0 * np.exp(-0.001 * 30 * i),
            ))
        # Add zero-rate records
        for i in range(5, 8):
            data.append(ProductionData(
                well_id="W-001",
                date=start + timedelta(days=30 * i),
                oil_rate=0.0,
            ))
        pf.add_production_data(data)
        # Should not raise - zero-rate entries filtered out, leaving 5 points
        result = pf.arps_decline_analysis(decline_type='exponential')
        assert result['initial_rate'] > 0


# ===========================================================================
# ReservoirCharacterization Tests
# ===========================================================================

class TestReservoirCharacterization:
    """Tests for ReservoirCharacterization class."""

    def _make_log_data(self, n_depths=100):
        """Create synthetic well log data."""
        depths = np.linspace(10000, 10100, n_depths)
        porosity = np.random.uniform(0.05, 0.30, n_depths)
        sw = np.random.uniform(0.15, 0.60, n_depths)
        vsh = np.random.uniform(0.0, 0.60, n_depths)
        perm = np.random.uniform(1.0, 500.0, n_depths)
        return pd.DataFrame({
            'DEPTH': depths,
            'POROSITY': porosity,
            'SW': sw,
            'VSH': vsh,
            'PERMEABILITY': perm,
        })

    def test_initialization(self):
        rp = _make_reservoir()
        rc = ReservoirCharacterization(rp)
        assert rc.reservoir is rp
        assert rc.wells == []
        assert rc.log_data == {}
        assert rc.core_data == {}

    def test_add_well(self):
        rp = _make_reservoir()
        rc = ReservoirCharacterization(rp)
        w = _make_well()
        rc.add_well(w)
        assert len(rc.wells) == 1
        assert rc.wells[0].well_id == "W-001"

    def test_add_log_data(self):
        rp = _make_reservoir()
        rc = ReservoirCharacterization(rp)
        logs = self._make_log_data()
        rc.add_log_data("W-001", logs)
        assert "W-001" in rc.log_data
        assert len(rc.log_data["W-001"]) == 100

    def test_calculate_net_pay_missing_well(self):
        rp = _make_reservoir()
        rc = ReservoirCharacterization(rp)
        with pytest.raises(ValueError, match="No log data available"):
            rc.calculate_net_pay("NONEXISTENT")

    def test_calculate_net_pay_keys(self):
        rp = _make_reservoir()
        rc = ReservoirCharacterization(rp)
        logs = self._make_log_data()
        rc.add_log_data("W-001", logs)
        result = rc.calculate_net_pay("W-001")
        expected_keys = {
            'gross_thickness', 'net_thickness', 'net_to_gross',
            'average_porosity', 'average_water_saturation',
            'average_permeability', 'hydrocarbon_saturation',
        }
        assert expected_keys == set(result.keys())

    def test_calculate_net_pay_gross_thickness(self):
        rp = _make_reservoir()
        rc = ReservoirCharacterization(rp)
        logs = self._make_log_data(n_depths=50)
        rc.add_log_data("W-001", logs)
        result = rc.calculate_net_pay("W-001")
        assert result['gross_thickness'] > 0

    def test_calculate_net_pay_net_less_than_gross(self):
        rp = _make_reservoir()
        rc = ReservoirCharacterization(rp)
        logs = self._make_log_data(n_depths=100)
        rc.add_log_data("W-001", logs)
        result = rc.calculate_net_pay("W-001")
        assert result['net_thickness'] <= result['gross_thickness']

    def test_net_to_gross_bounded(self):
        rp = _make_reservoir()
        rc = ReservoirCharacterization(rp)
        logs = self._make_log_data(n_depths=100)
        rc.add_log_data("W-001", logs)
        result = rc.calculate_net_pay("W-001")
        assert 0 <= result['net_to_gross'] <= 1

    def test_hydrocarbon_saturation_complement(self):
        rp = _make_reservoir()
        rc = ReservoirCharacterization(rp)
        logs = self._make_log_data(n_depths=100)
        rc.add_log_data("W-001", logs)
        result = rc.calculate_net_pay("W-001")
        # hc_sat = 1 - sw
        assert result['hydrocarbon_saturation'] == pytest.approx(
            1 - result['average_water_saturation'], abs=1e-10
        )

    def test_custom_cutoffs(self):
        rp = _make_reservoir()
        rc = ReservoirCharacterization(rp)
        # Uniform data: all porosity = 0.15, all SW = 0.4, all VSH = 0.2
        n = 50
        depths = np.linspace(10000, 10050, n)
        logs = pd.DataFrame({
            'DEPTH': depths,
            'POROSITY': np.full(n, 0.15),
            'SW': np.full(n, 0.40),
            'VSH': np.full(n, 0.20),
            'PERMEABILITY': np.full(n, 100.0),
        })
        rc.add_log_data("W-001", logs)

        # With cutoff 0.1 porosity and 0.5 SW - all pass
        result_loose = rc.calculate_net_pay("W-001", porosity_cutoff=0.1, saturation_cutoff=0.5)
        assert result_loose['net_to_gross'] == pytest.approx(1.0, abs=0.05)

        # With cutoff 0.2 porosity - none pass (0.15 < 0.2)
        result_tight = rc.calculate_net_pay("W-001", porosity_cutoff=0.2, saturation_cutoff=0.5)
        assert result_tight['net_thickness'] == pytest.approx(0.0, abs=0.1)

    def test_generate_property_maps_insufficient_wells(self):
        rp = _make_reservoir()
        rc = ReservoirCharacterization(rp)
        rc.add_well(_make_well(well_id="W-001"))
        rc.add_well(_make_well(well_id="W-002", x_coord=2000))
        with warnings.catch_warnings(record=True) as w:
            warnings.simplefilter("always")
            result = rc.generate_property_maps()
            assert len(w) == 1
            assert "at least 3 wells" in str(w[0].message)
        assert result == {}

    def test_generate_property_maps_with_wells(self):
        rp = _make_reservoir()
        rc = ReservoirCharacterization(rp)
        wells = [
            _make_well(well_id="W-001", x_coord=1000, y_coord=1000),
            _make_well(well_id="W-002", x_coord=3000, y_coord=1000),
            _make_well(well_id="W-003", x_coord=2000, y_coord=3000),
        ]
        for w in wells:
            rc.add_well(w)
        result = rc.generate_property_maps()
        assert 'x_grid' in result
        assert 'y_grid' in result
        assert 'porosity_grid' in result
        assert 'thickness_grid' in result
        assert 'well_locations' in result

    def test_generate_property_maps_grid_shapes(self):
        rp = _make_reservoir()
        rc = ReservoirCharacterization(rp)
        wells = [
            _make_well(well_id="W-001", x_coord=0, y_coord=0),
            _make_well(well_id="W-002", x_coord=5000, y_coord=0),
            _make_well(well_id="W-003", x_coord=2500, y_coord=5000),
        ]
        for w in wells:
            rc.add_well(w)
        result = rc.generate_property_maps()
        assert result['porosity_grid'].shape == (20, 20)
        assert result['thickness_grid'].shape == (20, 20)

    def test_generate_property_maps_with_log_data(self):
        """Wells with log data should use net pay; others use default rock props."""
        rp = _make_reservoir()
        rc = ReservoirCharacterization(rp)
        wells = [
            _make_well(well_id="W-001", x_coord=0, y_coord=0),
            _make_well(well_id="W-002", x_coord=5000, y_coord=0),
            _make_well(well_id="W-003", x_coord=2500, y_coord=5000),
        ]
        for w in wells:
            rc.add_well(w)
        # Add log data for one well
        n = 50
        logs = pd.DataFrame({
            'DEPTH': np.linspace(10000, 10050, n),
            'POROSITY': np.full(n, 0.22),
            'SW': np.full(n, 0.30),
            'VSH': np.full(n, 0.10),
            'PERMEABILITY': np.full(n, 150.0),
        })
        rc.add_log_data("W-001", logs)
        result = rc.generate_property_maps()
        # Should succeed and have finite values
        assert np.all(np.isfinite(result['porosity_grid']))


# ===========================================================================
# ReservoirModel Tests
# ===========================================================================

class TestReservoirModel:
    """Tests for ReservoirModel class."""

    def test_initialization(self):
        rp = _make_reservoir()
        model = ReservoirModel(rp, model_name="Test Field")
        assert model.model_name == "Test Field"
        assert model.properties is rp
        assert isinstance(model.material_balance, MaterialBalance)
        assert isinstance(model.simulation, ReservoirSimulation)
        assert isinstance(model.forecast, ProductionForecast)
        assert isinstance(model.characterization, ReservoirCharacterization)

    def test_default_model_name(self):
        rp = _make_reservoir()
        model = ReservoirModel(rp)
        assert model.model_name == "Reservoir Model"

    def test_add_well(self):
        rp = _make_reservoir()
        model = ReservoirModel(rp)
        w = _make_well()
        model.add_well(w)
        assert "W-001" in model.wells
        assert len(model.characterization.wells) == 1

    def test_add_multiple_wells(self):
        rp = _make_reservoir()
        model = ReservoirModel(rp)
        model.add_well(_make_well(well_id="W-001"))
        model.add_well(_make_well(well_id="W-002", x_coord=3000, well_type="injector"))
        assert len(model.wells) == 2

    def test_add_well_test(self):
        rp = _make_reservoir()
        model = ReservoirModel(rp)
        wd = _make_well()
        wta = WellTestAnalysis(rp, wd)
        model.add_well_test("W-001", wta)
        assert "W-001" in model.well_tests

    def test_last_updated_changes(self):
        rp = _make_reservoir()
        model = ReservoirModel(rp)
        initial_time = model.last_updated
        import time
        time.sleep(0.01)
        model.add_well(_make_well())
        assert model.last_updated >= initial_time

    def test_integrated_analysis_basic_keys(self):
        rp = _make_reservoir()
        model = ReservoirModel(rp)
        result = model.run_integrated_analysis()
        assert 'model_name' in result
        assert 'analysis_date' in result
        assert 'reservoir_properties' in result
        assert 'wells' in result

    def test_integrated_analysis_reservoir_properties(self):
        rp = _make_reservoir()
        model = ReservoirModel(rp)
        result = model.run_integrated_analysis()
        rp_result = result['reservoir_properties']
        assert 'ooip' in rp_result
        assert 'ogip' in rp_result
        assert 'pore_volume' in rp_result
        assert 'hydrocarbon_pore_volume' in rp_result

    def test_integrated_analysis_well_counts(self):
        rp = _make_reservoir()
        model = ReservoirModel(rp)
        model.add_well(_make_well(well_id="P-1", well_type="producer"))
        model.add_well(_make_well(well_id="P-2", x_coord=2000, well_type="producer"))
        model.add_well(_make_well(well_id="I-1", x_coord=3000, well_type="injector"))
        result = model.run_integrated_analysis()
        assert result['wells']['total_wells'] == 3
        assert result['wells']['producers'] == 2
        assert result['wells']['injectors'] == 1

    def test_integrated_analysis_with_well_tests(self):
        rp = _make_reservoir()
        model = ReservoirModel(rp)
        wd = _make_well()
        wta = WellTestAnalysis(rp, wd, flow_rate_stb_d=100.0, producing_time_hours=24.0)
        # Add sufficient test data
        for i in range(1, 25):
            t = i * 0.5
            p = 3000.0 + 200.0 * np.log10(t + 0.1)
            wta.add_test_data(t, p)
        model.add_well_test("W-001", wta)
        result = model.run_integrated_analysis()
        assert 'well_tests' in result
        assert 'W-001' in result['well_tests']
        # Should have permeability, not an error
        assert 'permeability' in result['well_tests']['W-001']

    def test_integrated_analysis_with_failed_well_test(self):
        """Well test with insufficient data should result in error dict."""
        rp = _make_reservoir()
        model = ReservoirModel(rp)
        wd = _make_well()
        wta = WellTestAnalysis(rp, wd)
        wta.add_test_data(1.0, 3000.0)  # Only 1 data point
        model.add_well_test("W-001", wta)
        result = model.run_integrated_analysis()
        assert 'error' in result['well_tests']['W-001']

    def test_integrated_analysis_with_material_balance(self):
        rp = _make_reservoir()
        model = ReservoirModel(rp)
        prod = _make_production_series(n_points=6, qi=500.0)
        model.material_balance.add_production_data(prod)
        result = model.run_integrated_analysis()
        assert 'material_balance' in result

    def test_export_summary_keys(self):
        rp = _make_reservoir()
        model = ReservoirModel(rp, model_name="Export Test")
        summary = model.export_summary()
        assert 'model_info' in summary
        assert 'reservoir_properties' in summary
        assert 'reserves' in summary
        assert 'wells' in summary

    def test_export_summary_model_info(self):
        rp = _make_reservoir()
        model = ReservoirModel(rp, model_name="GOM Field A")
        summary = model.export_summary()
        assert summary['model_info']['name'] == "GOM Field A"
        assert 'created' in summary['model_info']
        assert 'last_updated' in summary['model_info']

    def test_export_summary_reservoir_properties(self):
        rp = _make_reservoir()
        model = ReservoirModel(rp)
        summary = model.export_summary()
        rp_summary = summary['reservoir_properties']
        assert rp_summary['porosity'] == 0.20
        assert rp_summary['permeability'] == 100.0
        assert rp_summary['thickness'] == 50.0
        assert rp_summary['area'] == 640.0
        assert rp_summary['water_saturation'] == 0.25

    def test_export_summary_reserves(self):
        rp = _make_reservoir()
        model = ReservoirModel(rp)
        summary = model.export_summary()
        # OOIP should be calculated from properties
        assert summary['reserves']['ooip_stb'] is not None
        assert summary['reserves']['ooip_stb'] > 0

    def test_export_summary_well_list(self):
        rp = _make_reservoir()
        model = ReservoirModel(rp)
        model.add_well(_make_well(well_id="A-1"))
        model.add_well(_make_well(well_id="A-2", x_coord=2000))
        summary = model.export_summary()
        assert summary['wells']['count'] == 2
        assert set(summary['wells']['well_ids']) == {"A-1", "A-2"}

    def test_export_summary_iso_dates(self):
        rp = _make_reservoir()
        model = ReservoirModel(rp)
        summary = model.export_summary()
        # Should be parseable ISO format strings
        datetime.fromisoformat(summary['model_info']['created'])
        datetime.fromisoformat(summary['model_info']['last_updated'])


@pytest.mark.parametrize(
    "model,b",
    [
        ("exponential", 0.0),
        ("hyperbolic", 0.4),
        ("harmonic", 1.0),
    ],
)
def test_arps_fit_and_off_grid_integral(model, b):
    """Recover an exact decline on irregular dates, including a partial day."""
    forecast = ProductionForecast()
    start = datetime(2024, 1, 1)
    qi, d = 400, 0.02
    days = np.array([0.0, 1.5, 5.0, 13.0, 30.0])
    rates = qi / (1 + b * d * days) ** (1 / b) if b else qi * np.exp(-d * days)
    forecast.add_production_data(
        [
            ProductionData("W", start + timedelta(days=t), oil_rate=q)
            for t, q in zip(days, rates)
        ]
    )
    params = forecast.arps_decline_analysis(model, b_factor=b)
    assert params["initial_rate"] == pytest.approx(qi)
    assert params["decline_rate"] == pytest.approx(d)
    assert params["r_squared"] == pytest.approx(1)

    result = forecast.forecast_production(37)
    assert result["time_days"] == [0, 30, 37]
    assert result["cumulative_oil_stb"][0] == 0
    if b == 0:
        expected = qi / d * (1 - np.exp(-37 * d))
    elif b == 1:
        expected = qi / d * np.log(1 + 37 * d)
    else:
        expected = qi / (d * (1 - b)) * (1 - (1 + b * d * 37) ** (1 - 1 / b))
    assert result["eur_stb"] == pytest.approx(expected)
    assert result["cumulative_oil_stb"][-1] == result["eur_stb"]
    assert forecast.forecast_production(7)["time_days"] == [0, 7]
    assert forecast.forecast_production(0)["eur_stb"] == 0


@pytest.mark.parametrize("model,b", [("harmonic", 1.0), ("hyperbolic", 0.5)])
def test_arps_rate_r_squared(model, b):
    """Arps (1945) q(t) = qi / (1 + b Di t)^(1/b), rate-space R²."""
    times = np.arange(6) * 30
    rates = 800 / (1 + b * 0.003 * times) ** (1 / b)
    forecaster = ProductionForecast()
    forecaster.add_production_data([
        ProductionData("well", datetime(2020, 1, 1) + timedelta(days=int(t)), oil_rate=q)
        for t, q in zip(times, rates)
    ])
    fit = forecaster.arps_decline_analysis(model)
    assert fit["r_squared"] == pytest.approx(1)
    assert fit["decline_rate"] == pytest.approx(0.003)
    rates[-1] += 30
    forecaster.production_data[-1].oil_rate = rates[-1]
    fit = forecaster.arps_decline_analysis(model)
    predicted = fit["initial_rate"] / (1 + b * fit["decline_rate"] * times) ** (1 / b)
    expected = 1 - sum((rates - predicted)**2) / sum((rates - rates.mean())**2)
    assert fit["r_squared"] == pytest.approx(expected)


def _monthly_forecaster(values):
    """24 monthly records from 2019-03; issue #6251 used qi 2500, Di 0.30/yr."""
    dates = [datetime(2019 + (2 + i) // 12, (2 + i) % 12 + 1, 1) for i in range(len(values))]
    forecaster = ProductionForecast()
    forecaster.add_production_data(
        [ProductionData("W", d, oil_rate=q) for d, q in zip(dates, values)]
    )
    return forecaster


def _exact_exponential():
    days = np.array([(datetime(2019 + (2 + i) // 12, (2 + i) % 12 + 1, 1)
                      - datetime(2019, 3, 1)).days for i in range(24)], dtype=float)
    return list(2500 * np.exp(-0.30 / 365 * days))


@pytest.mark.parametrize("model", ["exponential", "harmonic", "hyperbolic"])
@pytest.mark.parametrize("index", [0, 1, 23])
@pytest.mark.parametrize("bad", [np.nan, np.float32("nan"), np.inf, -np.inf])
def test_arps_fit_refuses_non_finite_rate(model, index, bad):
    """A NaN or infinite rate is bad data, not a shut-in month (#6251)."""
    values = _exact_exponential()
    values[index] = bad
    with pytest.raises(ValueError, match="finite"):
        _monthly_forecaster(values).arps_decline_analysis(model)


def test_arps_fit_refuses_all_nan_rates():
    """A wholly missing rate column is refused as non-finite, not as too short."""
    with pytest.raises(ValueError, match="finite"):
        _monthly_forecaster([float("nan")] * 24).arps_decline_analysis()


def test_arps_fit_still_skips_zero_and_takes_numpy_integers():
    """Zero (shut-in) months are still left out; int32 rates are accepted."""
    values = _exact_exponential()
    values[1] = 0.0
    fit = _monthly_forecaster(values).arps_decline_analysis()
    assert fit["initial_rate"] == pytest.approx(2500, rel=1e-9)
    assert fit["decline_rate"] == pytest.approx(0.30 / 365, rel=1e-9)
    ints = [np.int32(round(q)) for q in _exact_exponential()]
    fit = _monthly_forecaster(ints).arps_decline_analysis()
    assert fit["initial_rate"] == pytest.approx(2500, rel=1e-3)
    assert fit["decline_rate"] == pytest.approx(0.30 / 365, rel=1e-2)


class TestBuildupRefusesNumpyTimes:
    """Round 5, point 1: a NumPy time must not be cast to a bare unit count."""

    @staticmethod
    def _buildup(make_dt):
        w = WellTestAnalysis(_make_reservoir(), _make_well(), flow_rate_stb_d=100.0,
                             producing_time_hours=24.0)
        w.add_test_data(0.001, 3875.361391318627)
        for dt in np.logspace(0, 2, 20):
            w.add_test_data(make_dt(dt), 4000.0 - 15.6096 * np.log10((24 + dt) / dt))
        return w

    @pytest.mark.parametrize("make_dt", [
        lambda dt: np.timedelta64(int(round(dt * 3600)), "s"),
        lambda dt: np.timedelta64(int(round(dt * 60)), "m"),
        lambda dt: np.timedelta64(int(round(dt)), "h"),
        lambda dt: np.datetime64("2026-12-24") + np.timedelta64(int(round(dt * 3600)), "s"),
        lambda dt: np.array(np.timedelta64(int(round(dt * 3600)), "s")),
        lambda dt: np.bool_(True),
        lambda dt: True,
    ], ids=["td64_s", "td64_m", "td64_h", "dt64", "td64_0d", "bool_", "bool"])
    def test_numpy_time_shut_in_raises(self, make_dt):
        with pytest.raises(TypeError, match="shut-in time"):
            self._buildup(make_dt).analyze_buildup_test()

    def test_timedelta64_pressure_raises(self):
        w = self._buildup(float)
        w.test_data[5] = (w.test_data[5][0], np.timedelta64(3990, "s"))
        with pytest.raises(TypeError, match="pressure"):
            w.analyze_buildup_test()

    def test_explicit_hours_conversion_works(self):
        w = self._buildup(lambda dt: np.timedelta64(int(round(dt * 3600)), "s")
                          / np.timedelta64(1, "h"))
        r = w.analyze_buildup_test()
        assert r["permeability"] == pytest.approx(50.0, rel=1e-5)
        assert r["skin_factor"] == pytest.approx(2.0, abs=1e-3)

    @pytest.mark.parametrize("make_dt", [np.float32, np.float64, np.int32],
                             ids=["float32", "float64", "int32"])
    def test_numpy_real_shut_in_times_accepted(self, make_dt):
        w = self._buildup(lambda dt: make_dt(round(dt)) if make_dt is np.int32 else make_dt(dt))
        r = w.analyze_buildup_test()
        assert np.isfinite(r["skin_factor"])

    def test_pwf_time_datetime64_ignored(self):
        w = self._buildup(float)
        w.test_data[0] = (np.datetime64("2026-12-24"), w.test_data[0][1])
        assert w.analyze_buildup_test()["skin_factor"] == pytest.approx(2.0, abs=1e-6)


class TestBuildupRateAndTpTypes:
    """Round 6, point 1: rate and tp are type-checked like the records."""

    @pytest.mark.parametrize("bad", [
        True, np.bool_(True), np.timedelta64(86400000000000, "ns"),
        np.datetime64("2026-12-24"), "100", np.complex128(100), np.ma.masked,
        timedelta(hours=24), datetime(2026, 12, 24),
    ], ids=["bool", "bool_", "td64_ns", "dt64", "str", "complex", "masked",
            "timedelta", "datetime"])
    @pytest.mark.parametrize("arg", ["flow_rate_stb_d", "producing_time_hours"])
    def test_non_real_rate_or_tp_raises(self, arg, bad):
        wta = _ideal_horner_buildup(100.0, 24.0)
        kwargs = {"flow_rate_stb_d": 100.0, "producing_time_hours": 24.0, arg: bad}
        with pytest.raises(TypeError, match=arg):
            wta.analyze_buildup_test(**kwargs)

    @pytest.mark.parametrize("bad", [True, np.timedelta64(24, "h")], ids=["bool", "td64"])
    def test_non_real_tp_on_constructor_raises(self, bad):
        ref = _ideal_horner_buildup(100.0, 24.0)
        wta = WellTestAnalysis(ref.reservoir, ref.well, flow_rate_stb_d=100.0,
                               producing_time_hours=bad)
        wta.test_data = list(ref.test_data)
        with pytest.raises(TypeError, match="producing_time_hours"):
            wta.analyze_buildup_test()

    @pytest.mark.parametrize("arg", ["flow_rate_stb_d", "producing_time_hours"])
    def test_none_still_reports_missing_input(self, arg):
        wta = _ideal_horner_buildup(100.0, 24.0)
        kwargs = {"flow_rate_stb_d": 100.0, "producing_time_hours": 24.0}
        del kwargs[arg]
        with pytest.raises(ValueError, match=f"{arg} is required"):
            wta.analyze_buildup_test(**kwargs)

    @pytest.mark.parametrize("bad", [None, np.ma.masked, np.complex128(3990), "3990"],
                             ids=["none", "masked", "complex", "str"])
    def test_non_real_record_raises(self, bad):
        w = TestBuildupRefusesNumpyTimes._buildup(float)
        w.test_data[5] = (w.test_data[5][0], bad)
        with pytest.raises(TypeError, match="pressure"):
            w.analyze_buildup_test()
