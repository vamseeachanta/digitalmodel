"""Reservoir Modeling Module.

This module provides classes and functions for reservoir simulation,
material balance calculations, well test analysis, and production forecasting.

Classes:
    ReservoirModel: Main reservoir model container
    MaterialBalance: Material balance calculations
    WellTestAnalysis: Well test interpretation
    ReservoirSimulation: Numerical reservoir simulation
    ProductionForecast: Production forecasting tools
    ReservoirCharacterization: Reservoir characterization workflows
"""

import numpy as np
import pandas as pd
from typing import Optional, Union, Dict, Any, List, Tuple, Callable
from dataclasses import dataclass, field
from abc import ABC, abstractmethod
import warnings
from datetime import datetime, timedelta

from ..arps import arps_cumulative, arps_rate
from .properties import ReservoirProperties, RockProperties, FluidProperties, PVTProperties

_trapezoid = getattr(np, "trapezoid", None) or np.trapz

# Relative perturbation of each input below which p* - pwf is not resolved:
# 1e-9 of 4000 psi is 4e-6 psi, far below gauge resolution and about 4.5e6
# times double-precision rounding. It is applied to pwf and, through the
# sensitivity of the fitted intercept to each fitted pressure and Horner
# coordinate, to p*. A well-spaced fit keeps the bound near 1e-9 of the
# pressures; closely spaced shut-in times make p* ill-conditioned and widen
# the bound with it.
_DRAWDOWN_RTOL = 1e-9


@dataclass
class WellData:
    """Well data container.
    
    Attributes:
        well_id: Well identifier
        x_coord: X coordinate (ft)
        y_coord: Y coordinate (ft)
        measured_depth: Measured depth (ft)
        true_vertical_depth: True vertical depth (ft)
        completion_date: Well completion date
        well_type: Well type ('producer', 'injector', 'observation')
        completion_type: Completion type ('openhole', 'cased', 'fractured')
        drainage_area: Well drainage area (acres)
        skin_factor: Skin factor (dimensionless)
        wellbore_radius: Wellbore radius (ft)
    """
    well_id: str
    x_coord: float
    y_coord: float
    measured_depth: float
    true_vertical_depth: Optional[float] = None
    completion_date: Optional[datetime] = None
    well_type: str = "producer"
    completion_type: str = "cased"
    drainage_area: Optional[float] = None
    skin_factor: float = 0.0
    wellbore_radius: float = 0.25  # 6 inch wellbore
    
    def __post_init__(self):
        """Set TVD if not provided."""
        if self.true_vertical_depth is None:
            self.true_vertical_depth = self.measured_depth


@dataclass
class ProductionData:
    """Production data container.
    
    Attributes:
        well_id: Well identifier
        date: Production date
        oil_rate: Oil production rate (STB/day)
        gas_rate: Gas production rate (Mscf/day)
        water_rate: Water production rate (STB/day)
        flowing_pressure: Flowing bottomhole pressure (psi)
        static_pressure: Static bottomhole pressure (psi)
        gor: Gas-oil ratio (scf/STB)
        wor: Water-oil ratio (STB/STB)
        choke_size: Choke size (64ths)
    """
    well_id: str
    date: datetime
    oil_rate: float = 0.0
    gas_rate: float = 0.0
    water_rate: float = 0.0
    flowing_pressure: Optional[float] = None
    static_pressure: Optional[float] = None
    gor: Optional[float] = None
    wor: Optional[float] = None
    choke_size: Optional[float] = None


class MaterialBalance:
    """Material balance calculations for reservoir analysis.
    
    This class implements various material balance methods including:
    - Tank-type material balance
    - Havlena-Odeh method
    - Aquifer material balance
    - Gas reservoir material balance
    """
    
    def __init__(self, reservoir_properties: ReservoirProperties):
        """Initialize material balance calculator.
        
        Args:
            reservoir_properties: Reservoir properties
        """
        self.reservoir = reservoir_properties
        self.production_history: List[ProductionData] = []
        self.pressure_history: List[Tuple[datetime, float]] = []
    
    def add_production_data(self, production_data: List[ProductionData]):
        """Add production data for material balance.
        
        Args:
            production_data: List of production data points
        """
        self.production_history.extend(production_data)
        self.production_history.sort(key=lambda x: x.date)
    
    def add_pressure_data(self, date: datetime, pressure: float):
        """Add pressure measurement.
        
        Args:
            date: Measurement date
            pressure: Reservoir pressure (psi)
        """
        self.pressure_history.append((date, pressure))
        self.pressure_history.sort(key=lambda x: x[0])
    
    def calculate_cumulative_production(self) -> Dict[str, np.ndarray]:
        """Calculate cumulative production.
        
        Returns:
            Dictionary with cumulative oil, gas, and water production
        """
        if not self.production_history:
            return {'oil': np.array([]), 'gas': np.array([]), 'water': np.array([])}
        
        df = pd.DataFrame([
            {
                'date': p.date,
                'oil_rate': p.oil_rate,
                'gas_rate': p.gas_rate,
                'water_rate': p.water_rate
            } for p in self.production_history
        ])
        
        df = df.sort_values('date').reset_index(drop=True)
        # A missing rate (None) becomes NaN, so its cumulative is NaN, not an error.
        for column in ('oil_rate', 'gas_rate', 'water_rate'):
            df[column] = pd.to_numeric(df[column], errors='coerce').astype(float)
        # Elapsed days with the fraction kept (seconds / 86,400): .dt.days
        # would truncate a 36-hour history to 1 day.
        df['days'] = (df['date'] - df['date'].iloc[0]).dt.total_seconds() / 86400.0
        
        # Calculate cumulative production using trapezoidal rule
        cum_oil = _trapezoid(df['oil_rate'], df['days'])
        cum_gas = _trapezoid(df['gas_rate'], df['days'])
        cum_water = _trapezoid(df['water_rate'], df['days'])
        
        return {
            'oil': cum_oil,
            'gas': cum_gas,
            'water': cum_water
        }
    
    def tank_material_balance(self, current_pressure: float,
                              initial_oil_fvf: Optional[float] = None,
                              water_fvf: Optional[float] = None) -> Dict[str, float]:
        """Perform tank-type material balance.

        The OOIP estimate is the Havlena-Odeh form for an undersaturated oil
        reservoir (above the bubble point, no gas cap or aquifer):
        N = F / (Eo + Efw), with F = Np Bo + Wp Bw, Eo = Bo - Boi and
        Efw = Boi (cw Swi + cf) / (1 - Swi) dp (Havlena and Odeh, JPT 15(8)
        896, 1963, doi:10.2118/559-PA). Swi is ``reservoir.water_saturation``.

        Above the bubble point the produced gas is the gas dissolved in the
        produced oil (Rp = Rs), so its term (Rp - Rs) Bg is zero and Bo already
        carries it. Produced gas above Np Rs at any time (both cumulated to
        that time with straight-line rates between records; checked at each
        record and at the peak of Gp - Np Rs inside each interval) means free
        gas, which this balance does not cover: no estimate is made. Produced gas below Np Rs is taken
        as incomplete gas reporting (for example unmetered or flared gas): the
        estimate does not use Gp, so it rests on the assumed undersaturated
        phase behaviour, not on the gas data.

        The balance needs every pressure at or above the bubble point and no
        free gas in the tank. Below the bubble point Rs falls and the
        denominator would need the (Rsi - Rs) Bg term, which needs Rsi. So no
        estimate is made when the initial pressure, the current pressure or a
        pressure recorded with ``add_pressure_data`` on a calendar day from
        the first to the last production day (inclusive, any time of day) is
        below ``pvt.bubble_point`` or ``fluids.bubble_point_pressure`` (either
        one, when given; a missing recorded pressure counts as below), or when
        ``reservoir.gas_saturation`` is above 1e-9 (the margin absorbs
        round-off when Sg is derived as 1 - Sw - So). Only one well is
        supported: the cumulatives are a single trapezoid over all records,
        so production from more than one well ID gives no estimate.
        Elapsed time keeps fractions of a day (seconds / 86,400).
        Produced water needs Bw. Without a supported withdrawal the method
        warns and ``ooip_estimate`` is None.

        Args:
            current_pressure: Current reservoir pressure (psi)
            initial_oil_fvf: Oil FVF at initial pressure, Boi (rb/STB). Without
                it no OOIP estimate is made (``ooip_estimate`` is None).
            water_fvf: Water FVF, Bw (rb/STB). Needed only when water was
                produced.

        Returns:
            Dictionary with OOIP, drive mechanism analysis
        """
        initial_pressure = self.reservoir.pvt.initial_pressure
        if initial_pressure is None:
            raise ValueError("Initial pressure required for material balance")
        initial_oil_fvf = self._positive_fvf("initial_oil_fvf", initial_oil_fvf)
        water_fvf = self._positive_fvf("water_fvf", water_fvf)
        swi = float(self.reservoir.water_saturation)
        if not (0.0 <= swi < 1.0):
            raise ValueError(
                f"Initial water saturation must be in [0, 1), got {swi}")
        cw = float(self.reservoir.fluids.water_compressibility)
        cf = self.reservoir.rock.compressibility
        # None means not given: use 3e-6 1/psi. An explicit zero is kept.
        cf = 3e-6 if cf is None else float(cf)
        for name, value in (("water compressibility", cw), ("rock compressibility", cf)):
            if not np.isfinite(value) or value < 0.0:
                raise ValueError(f"{name} must be finite and >= 0, got {value}")

        # Calculate pressure depletion
        pressure_drop = initial_pressure - current_pressure

        # Get cumulative production
        cum_prod = self.calculate_cumulative_production()
        cumulative_oil = self._cumulative_value(cum_prod['oil'])
        cumulative_gas = self._cumulative_value(cum_prod['gas'])
        cumulative_water = self._cumulative_value(cum_prod['water'])

        # Calculate expansion terms
        oil_expansion = self.reservoir.fluids.oil_formation_volume_factor
        gas_expansion = self.reservoir.pvt.calculate_gas_expansion_factor()
        water_expansion = 1 + cw * pressure_drop
        rock_expansion = 1 + cf * pressure_drop

        ooip_estimate = None
        if cumulative_oil > 0 or not np.isfinite(cumulative_oil):
            reason = self._unsupported_withdrawal(
                cumulative_oil, cumulative_gas, cumulative_water,
                initial_oil_fvf, water_fvf, current_pressure)
            if reason is not None:
                warnings.warn(
                    f"tank_material_balance gives no OOIP estimate "
                    f"(ooip_estimate is None): {reason}", UserWarning, stacklevel=2)
            else:
                # F = Np Bo + Wp Bw; the solution-gas term (Rp - Rs) Bg is zero.
                withdrawal = cumulative_oil * oil_expansion
                if cumulative_water > 0:
                    withdrawal += cumulative_water * water_fvf
                eo = oil_expansion - initial_oil_fvf
                efw = initial_oil_fvf * (cw * swi + cf) / (1.0 - swi) * pressure_drop
                expansion_factor = eo + efw
                if expansion_factor > 0:
                    ooip_estimate = withdrawal / expansion_factor

        return {
            'pressure_drop': pressure_drop,
            'oil_expansion_factor': oil_expansion,
            'gas_expansion_factor': gas_expansion,
            'water_expansion_factor': water_expansion,
            'rock_expansion_factor': rock_expansion,
            'ooip_estimate': ooip_estimate,
            'cumulative_oil': cumulative_oil,
            'cumulative_gas': cumulative_gas,
            'cumulative_water': cumulative_water
        }

    @staticmethod
    def _positive_fvf(name: str, value: Optional[float]) -> Optional[float]:
        """Return a formation volume factor as float; None stays None."""
        if value is None:
            return None
        value = float(value)
        if not np.isfinite(value) or value <= 0.0:
            raise ValueError(f"{name} must be finite and > 0, got {value}")
        return value

    def _free_gas_in_tank(self, current_pressure: float) -> Optional[str]:
        """Say why the tank may hold free gas; None when it is undersaturated."""
        pressures = [("initial", float(self.reservoir.pvt.initial_pressure)),
                     ("current", float(current_pressure))]
        if self.production_history:
            # Calendar days, so a survey later on the last production day (or
            # earlier on the first) is still inside the production period.
            start = self.production_history[0].date.date()
            end = self.production_history[-1].date.date()
            # A missing recorded pressure (None, pd.NA) becomes NaN: it fails
            # the bubble-point check below and is ignored when pb is not given.
            pressures += [(f"recorded on {date:%Y-%m-%d}",
                           np.nan if pd.isna(value) else value)
                          for date, value in self.pressure_history
                          if not pd.isna(date) and start <= date.date() <= end]
        for label, bubble_point in (
                ("pvt.bubble_point", self.reservoir.pvt.bubble_point),
                ("fluids.bubble_point_pressure",
                 self.reservoir.fluids.bubble_point_pressure)):
            if bubble_point is None:
                continue
            bubble_point = float(bubble_point)
            if not np.isfinite(bubble_point):
                return f"{label} is {bubble_point}; saturation cannot be checked"
            for which, pressure in pressures:
                pressure = float(pressure)
                # Written as "not >=" so a NaN pressure also fails the check.
                if not pressure >= bubble_point:
                    return (f"{which} pressure {pressure:g} psi is below {label} = "
                            f"{bubble_point:g} psi; Rs falls below Rsi and the "
                            f"undersaturated balance does not apply (needs Rsi)")
        gas_saturation = self.reservoir.gas_saturation
        if gas_saturation is not None:
            gas_saturation = float(gas_saturation)
            # 1e-9 absorbs round-off when gas is derived as 1 - Sw - So.
            if not (gas_saturation <= 1e-9):
                return (f"gas_saturation is {gas_saturation:g}; free gas in the "
                        f"tank is outside the undersaturated oil balance")
        return None

    def _unsupported_withdrawal(self, oil: float, gas: float, water: float,
                                initial_oil_fvf: Optional[float],
                                water_fvf: Optional[float],
                                current_pressure: float = np.inf) -> Optional[str]:
        """Say why the undersaturated oil balance cannot use this history.

        Gas is in Mscf, oil and water in STB. Returns None when supported.
        """
        for label, value in (("oil", oil), ("gas", gas), ("water", water)):
            if not np.isfinite(value) or value < 0.0:
                return (f"cumulative {label} is {value} (missing, NaN or "
                        f"negative rates)")
        if initial_oil_fvf is None:
            return "needs initial_oil_fvf (Boi)"
        well_ids = {record.well_id for record in self.production_history}
        if len(well_ids) > 1:
            # The cumulative is one trapezoid over all records, not a sum of
            # per-well integrals, so it is not the tank total.
            return (f"production from {len(well_ids)} wells; the tank balance "
                    f"needs per-well cumulatives summed, which this method does "
                    f"not compute")
        reason = self._free_gas_in_tank(current_pressure)
        if reason is not None:
            return reason
        if gas > 0.0:
            rs = float(self.reservoir.fluids.solution_gor)
            if not np.isfinite(rs) or rs < 0.0:
                return f"gas was produced but solution_gor is {rs}"
            # Check Gp <= Np Rs at every record and at the peak inside each
            # interval: a later low gas rate can hide an earlier excess.
            points = self._running_cumulatives(rs)
            for when, cum_oil, cum_gas in points:
                if cum_gas * 1000.0 > cum_oil * rs * (1.0 + 1e-9):
                    return (f"produced gas {cum_gas * 1000.0:.6g} scf by "
                            f"{when:%Y-%m-%d %H:%M} exceeds the solution gas "
                            f"Np Rs = {cum_oil * rs:.6g} scf; free gas is outside "
                            f"the undersaturated balance")
        if water > 0.0 and water_fvf is None:
            return "water was produced; needs water_fvf (Bw)"
        return None

    def _running_cumulatives(self, rs: float
                             ) -> List[Tuple[datetime, float, float]]:
        """Return (time, cumulative oil STB, cumulative gas Mscf) to check.

        Same trapezoids and elapsed days as ``calculate_cumulative_production``:
        each record, plus the point inside an interval where the running
        excess Gp - Np Rs peaks. With straight-line rates the excess rate
        h = gas x 1,000 - Rs x oil (scf/d) is linear, so when h0 > 0 > h1 the
        excess peaks at tau = h0 dt / (h0 - h1) after the interval start.
        """
        records = sorted(self.production_history, key=lambda r: r.date)
        dates = [r.date for r in records]
        days = np.array([(d - dates[0]).total_seconds() / 86400.0 for d in dates])
        oil = pd.to_numeric(pd.Series([r.oil_rate for r in records]),
                            errors='coerce').to_numpy(dtype=float)
        gas = pd.to_numeric(pd.Series([r.gas_rate for r in records]),
                            errors='coerce').to_numpy(dtype=float)

        points = [(dates[0], 0.0, 0.0)]
        cum_oil = cum_gas = 0.0
        for i in range(len(records) - 1):
            dt = days[i + 1] - days[i]
            o0, o1, g0, g1 = oil[i], oil[i + 1], gas[i], gas[i + 1]
            h0 = g0 * 1000.0 - rs * o0
            h1 = g1 * 1000.0 - rs * o1
            if dt > 0.0 and h0 > 0.0 > h1:
                tau = h0 * dt / (h0 - h1)
                points.append((
                    dates[i] + timedelta(days=float(tau)),
                    cum_oil + o0 * tau + (o1 - o0) * tau ** 2 / (2.0 * dt),
                    cum_gas + g0 * tau + (g1 - g0) * tau ** 2 / (2.0 * dt)))
            cum_oil += dt * (o0 + o1) / 2.0
            cum_gas += dt * (g0 + g1) / 2.0
            points.append((dates[i + 1], cum_oil, cum_gas))
        return points

    @staticmethod
    def _cumulative_value(value: Union[float, np.ndarray]) -> float:
        """Return the final cumulative amount, treating empty histories as zero."""
        array = np.asarray(value, dtype=float)
        if array.size == 0:
            return 0.0
        if array.ndim == 0:
            return float(array)
        return float(array[-1])


class WellTestAnalysis:
    """Well test analysis and interpretation.
    
    This class provides methods for analyzing pressure transient data
    including buildup tests, drawdown tests, and interference tests.
    """
    
    def __init__(self, reservoir_properties: ReservoirProperties, well_data: WellData,
                 flow_rate_stb_d: Optional[float] = None,
                 producing_time_hours: Optional[float] = None):
        """Initialize well test analyzer.
        
        Args:
            reservoir_properties: Reservoir properties
            well_data: Well data
            flow_rate_stb_d: Stabilized rate before shut-in (STB/d)
            producing_time_hours: Producing time before shut-in, tp (hours)
        """
        self.reservoir = reservoir_properties
        self.well = well_data
        self.flow_rate_stb_d = flow_rate_stb_d
        self.producing_time_hours = producing_time_hours
        self.test_data: List[Tuple[float, float]] = []  # (time, pressure)
    
    def add_test_data(self, time_hours: float, pressure_psi: float):
        """Add pressure test data point.
        
        The first record added is the flowing pressure at shut-in, pwf; its
        time is not used. Later records are shut-in pressures at time dt
        since shut-in, in any order. Records are kept in the order added, so
        an early shut-in reading can never displace pwf.
        
        Args:
            time_hours: Time since shut-in (hours); ignored for the first record
            pressure_psi: Pressure measurement (psi)
        """
        self.test_data.append((time_hours, pressure_psi))
    
    def analyze_buildup_test(self, flow_rate_stb_d: Optional[float] = None,
                             producing_time_hours: Optional[float] = None) -> Dict[str, float]:
        """Analyze pressure buildup test (Horner method).
        
        Args:
            flow_rate_stb_d: Rate before shut-in (STB/d); defaults to the
                value given to the constructor. Required.
            producing_time_hours: Producing time before shut-in, tp (hours);
                defaults to the value given to the constructor. Required.
        
        The first record added is taken as the flowing pressure at shut-in,
        pwf, for the skin factor; its time is not used. The remaining records
        are the shut-in pressures; they are ordered by shut-in time and the
        Horner line is fitted to the middle 70 % of them (at least two
        distinct shut-in times).
        
        Returns:
            Dictionary with test results including permeability and skin
        """
        if len(self.test_data) < 3:
            raise ValueError("Insufficient test data for analysis")
        flow_rate = self._positive_input(
            'flow_rate_stb_d',
            self.flow_rate_stb_d if flow_rate_stb_d is None else flow_rate_stb_d)
        tp = self._positive_input(
            'producing_time_hours',
            self.producing_time_hours if producing_time_hours is None else producing_time_hours)
        
        # Convert to numpy arrays. A float cast turns a NumPy time
        # (timedelta64/datetime64) into a bare count of its units, so such
        # values are refused first; the pwf time is not used and not checked.
        for i, (t, p) in enumerate(self.test_data):
            if i > 0:
                self._refuse_numpy_non_real('shut-in time', t)
            self._refuse_numpy_non_real('pressure', p)
        times = np.array([t for t, p in self.test_data[1:]], dtype=float)
        pressures = np.array([p for t, p in self.test_data], dtype=float)
        
        # Record 0 is pwf, the flowing pressure just before shut-in. Its
        # timestamp is a placeholder, so it is not a shut-in observation and
        # stays out of the Horner transform and the fit.
        shut_in_times = times
        shut_in_pressures = pressures[1:]
        if not np.all(np.isfinite(shut_in_times)) or np.any(shut_in_times <= 0):
            raise ValueError("shut-in times (records after the first) must be "
                             "finite and positive")
        order = np.argsort(shut_in_times, kind='stable')
        shut_in_times = shut_in_times[order]
        shut_in_pressures = shut_in_pressures[order]
        
        # Straight line portion: middle 70% of the shut-in records, widened
        # to at least two points when the test is short.
        n_shut_in = len(shut_in_times)
        start_idx = int(0.15 * n_shut_in)
        end_idx = max(int(0.85 * n_shut_in), min(start_idx + 2, n_shut_in))
        fit_times = shut_in_times[start_idx:end_idx]
        if len(np.unique(fit_times)) < 2:
            raise ValueError("Horner fit needs at least two distinct shut-in "
                             f"times, got {np.unique(fit_times).tolist()} h")
        p_buildup = shut_in_pressures[start_idx:end_idx]
        if not np.all(np.isfinite(p_buildup)):
            raise ValueError("shut-in pressures in the Horner fit must be finite")
        
        # Horner time function for buildup analysis
        log_horner = np.log10((tp + fit_times) / fit_times)
        x_dev = log_horner - log_horner.mean()
        s_xx = float(np.sum(x_dev ** 2))
        if not s_xx > 0:
            raise ValueError("Horner coordinates of the fitted shut-in times "
                             "are equal; p* is undefined")
        
        # Fit straight line: P = m * log10((tp + dt)/dt) + b
        coeffs = np.polyfit(log_horner, p_buildup, 1)
        slope = coeffs[0]  # psi/log cycle
        intercept = coeffs[1]
        
        # Calculate permeability using Horner analysis
        # k = 162.6 * q * Bo * μ / (m * h)
        if hasattr(self.reservoir.fluids, 'oil_viscosity') and self.reservoir.fluids.oil_viscosity:
            viscosity = self.reservoir.fluids.oil_viscosity
        else:
            viscosity = 1.0  # Default oil viscosity (cp)
        
        formation_volume_factor = self.reservoir.fluids.oil_formation_volume_factor
        thickness = self.reservoir.rock.thickness or 100  # Default thickness
        permeability = (162.6 * flow_rate * formation_volume_factor * viscosity) / (abs(slope) * thickness)
        
        # Calculate skin factor (Horner buildup, Earlougher, SPE Monograph 5)
        # s = 1.151 * [(p1hr - pwf)/m - log10(k/(phi*mu*ct*rw^2))
        #              + log10((tp + 1)/tp) + 3.23]
        # p1hr is read off the Horner line at dt = 1 h; pwf is the first record.
        # The log10((tp + 1)/tp) term is the finite producing-time correction.
        p_1hr = intercept + slope * np.log10((tp + 1) / 1)
        pwf = float(pressures[0])
        if not np.isfinite(pwf) or pwf <= 0:
            raise ValueError("flowing pressure at shut-in (first record) must be "
                             f"finite and positive, got {pwf}")
        
        # Estimate total compressibility
        ct = (self.reservoir.fluids.water_compressibility + 
              (self.reservoir.rock.compressibility or 3e-6) + 
              1e-5)  # oil compressibility estimate
        
        skin_term = np.log10(permeability / (self.reservoir.rock.porosity * viscosity * ct * self.well.wellbore_radius**2))
        skin_factor = 1.151 * ((p_1hr - pwf) / abs(slope) - skin_term
                               + np.log10((tp + 1) / tp) + 3.23)
        
        # Flow efficiency = actual / ideal productivity
        #   = (p_bar - pwf - dp_skin) / (p_bar - pwf), dp_skin = |m| s / 1.151,
        # with p_bar estimated by the extrapolated pressure p* (intercept).
        # A drawdown the fit cannot resolve is zero: reject it, so rounding
        # in p* cannot yield an unbounded efficiency. The bound is the change
        # in p* - pwf when pwf, every fitted pressure and every Horner
        # coordinate moves by _DRAWDOWN_RTOL of its size. The least-squares
        # intercept is sum(w_i p_i), w_i = 1/n - xbar (x_i - xbar)/Sxx, and a
        # shift d in x_i moves p* by about w_i |m| d on a near-exact line.
        drawdown = intercept - pwf
        weights = 1.0 / len(log_horner) - log_horner.mean() * x_dev / s_xx
        intercept_scale = float(np.sum(np.abs(weights) * (
            np.abs(p_buildup) + abs(slope) * np.abs(log_horner))))
        drawdown_tol = _DRAWDOWN_RTOL * (abs(pwf) + intercept_scale)
        if not drawdown > drawdown_tol:
            raise ValueError("drawdown p* - pwf must be positive for flow "
                             f"efficiency (above {drawdown_tol:.3g} psi), "
                             f"got {drawdown} psi")
        dp_skin = abs(slope) * skin_factor / 1.151
        flow_efficiency = (drawdown - dp_skin) / drawdown
        
        return {
            'permeability': permeability,
            'skin_factor': skin_factor,
            'slope': slope,
            'intercept': intercept,
            'extrapolated_pressure': intercept,
            'flow_efficiency': flow_efficiency,
            'r_squared': self._calculate_r_squared(log_horner, p_buildup, coeffs)
        }
    
    @staticmethod
    def _refuse_numpy_non_real(name: str, value: object) -> None:
        """Raise TypeError for a bool, or a NumPy value that is not int or float."""
        if isinstance(value, bool) or (isinstance(value, (np.generic, np.ndarray))
                                       and np.asarray(value).dtype.kind not in "iuf"):
            raise TypeError(f"{name} must be a real number in hours or psi, "
                            f"got {value!r}; convert a timedelta64 with "
                            "/ np.timedelta64(1, 'h')")
    
    @staticmethod
    def _positive_input(name: str, value: Optional[float]) -> float:
        """Return value as a finite positive float or raise ValueError."""
        if value is None:
            raise ValueError(f"{name} is required for Horner buildup analysis")
        value = float(value)
        if not np.isfinite(value) or value <= 0:
            raise ValueError(f"{name} must be finite and positive, got {value}")
        return value
    
    def _calculate_r_squared(self, x: np.ndarray, y: np.ndarray, coeffs: np.ndarray) -> float:
        """Calculate R-squared for linear fit."""
        y_pred = np.polyval(coeffs, x)
        ss_res = np.sum((y - y_pred) ** 2)
        ss_tot = np.sum((y - np.mean(y)) ** 2)
        return 1 - (ss_res / ss_tot) if ss_tot > 0 else 0.0


class ReservoirSimulation:
    """Simple reservoir simulation capabilities.
    
    This class provides basic numerical reservoir simulation
    for single-phase and multi-phase flow.
    """
    
    def __init__(self, reservoir_properties: ReservoirProperties):
        """Initialize reservoir simulator.
        
        Args:
            reservoir_properties: Reservoir properties
        """
        self.reservoir = reservoir_properties
        self.grid_size = (10, 10, 1)  # Default grid
        self.time_steps = []
        self.pressure_field = None
        self.saturation_field = None
    
    def setup_grid(self, nx: int, ny: int, nz: int = 1):
        """Setup simulation grid.
        
        Args:
            nx: Number of cells in x-direction
            ny: Number of cells in y-direction
            nz: Number of cells in z-direction
        """
        self.grid_size = (nx, ny, nz)
        
        # Initialize pressure field
        initial_pressure = self.reservoir.pvt.initial_pressure or 3000
        self.pressure_field = np.full(self.grid_size, initial_pressure)
        
        # Initialize saturation field
        self.saturation_field = {
            'water': np.full(self.grid_size, self.reservoir.water_saturation),
            'oil': np.full(self.grid_size, self.reservoir.oil_saturation),
            'gas': np.full(self.grid_size, self.reservoir.gas_saturation or 0.0)
        }
    
    def run_depletion_simulation(self, production_rate: float, simulation_days: int = 365) -> Dict[str, Any]:
        """Run simple depletion simulation.
        
        Args:
            production_rate: Oil production rate (STB/day)
            simulation_days: Simulation duration (days)
        
        Returns:
            Dictionary with simulation results
        """
        if self.pressure_field is None:
            self.setup_grid(10, 10, 1)
        
        # Simple tank model simulation
        dt = 30  # 30-day time steps
        time_steps = np.arange(0, simulation_days, dt)
        
        pressure_history = []
        production_history = []
        
        current_pressure = self.reservoir.pvt.initial_pressure or 3000
        
        for day in time_steps:
            # Calculate pressure drop using simple material balance
            pore_volume = self.reservoir.calculate_pore_volume() or 1000  # acre-ft
            pore_volume_bbl = pore_volume * 7758  # Convert to barrels
            
            # Estimate total compressibility
            ct = (self.reservoir.fluids.water_compressibility + 
                  (self.reservoir.rock.compressibility or 3e-6) + 
                  1e-5)  # Total compressibility
            
            # Pressure drop calculation
            dp = (production_rate * dt * self.reservoir.fluids.oil_formation_volume_factor) / (pore_volume_bbl * ct)
            current_pressure -= dp
            
            # Store results
            pressure_history.append(current_pressure)
            production_history.append(production_rate if current_pressure > 500 else 0)  # Economic limit
        
        return {
            'time_days': time_steps.tolist(),
            'pressure_psi': pressure_history,
            'production_rate_stb_day': production_history,
            'cumulative_production_stb': np.cumsum(np.array(production_history) * dt).tolist(),
            'final_pressure': current_pressure,
            'recovery_factor': np.sum(production_history) * dt / (self.reservoir.calculate_ooip() or 1e6)
        }


class ProductionForecast:
    """Production forecasting tools.
    
    This class provides various decline curve analysis methods
    and production forecasting capabilities.
    """
    
    def __init__(self):
        """Initialize production forecaster."""
        self.production_data: List[ProductionData] = []
        self.forecast_parameters = {}
    
    def add_production_data(self, production_data: List[ProductionData]):
        """Add historical production data.
        
        Args:
            production_data: List of production data points
        """
        self.production_data.extend(production_data)
        self.production_data.sort(key=lambda x: x.date)
    
    def arps_decline_analysis(
        self, decline_type: str = "exponential", *, b_factor: float = 0.5
    ) -> Dict[str, Union[float, str]]:
        """Fit qi and nominal daily decline at a specified Arps exponent.

        Use positive rates at elapsed calendar days from the first record.
        The hyperbolic shape is supplied (historical default b=0.5).
        For b>0, q**(-b) is linear in time. The b=0 limit is log-linear.
        Report R² on the original rate scale for every model.
        """
        if len(self.production_data) < 3:
            raise ValueError("Insufficient production data for decline analysis")
        exponents = {"exponential": 0.0, "harmonic": 1.0, "hyperbolic": b_factor}
        if decline_type not in exponents:
            raise ValueError(f"Unknown decline type: {decline_type}")
        b = exponents[decline_type]
        if decline_type == "hyperbolic" and (isinstance(b, bool) or not 0 < b <= 1):
            raise ValueError("b_factor must be in (0, 1]")

        origin = self.production_data[0].date
        if not np.isfinite([p.oil_rate for p in self.production_data]).all():
            raise ValueError("Fit requires finite rates; NaN or inf is not a shut-in")
        data = [p for p in self.production_data if p.oil_rate > 0]
        times = np.array([(p.date - origin) / timedelta(days=1) for p in data])
        rates = np.array([p.oil_rate for p in data], dtype=float)
        if len(data) < 3 or times[-1] == times[0]:
            raise ValueError("Insufficient valid production data over a nonzero time span")

        # Center and scale q**(-b) so the fit remains conditioned near b=0.
        log_ratio = np.log(rates[0] / rates)
        transformed = np.expm1(b * log_ratio) / b if b else log_ratio
        slope, intercept = np.polyfit(times, transformed, 1)
        scale = 1 + b * intercept
        if scale <= 0 or slope < 0:
            raise ValueError("Data do not define a positive, nonincreasing Arps fit")
        qi = rates[0] * np.exp(-np.log1p(b * intercept) / b if b else -intercept)
        decline = slope / scale
        fitted = [arps_rate(qi, decline, b, t) for t in times]
        variation = np.sum((rates - rates.mean()) ** 2)
        r_squared = 1 - np.sum((rates - fitted) ** 2) / variation if variation else 1.0
        self.forecast_parameters = {
            "initial_rate": float(qi),
            "decline_rate": float(decline),
            "hyperbolic_exponent": b,
            "decline_type": decline_type,
            "r_squared": float(r_squared),
        }
        return self.forecast_parameters

    def forecast_production(
        self, forecast_days: int = 3650
    ) -> Dict[str, Union[List[float], float]]:
        """Sample from the fit origin at 30-day intervals and the exact end.

        Cumulative oil is the analytic integral. The legacy eur_stb key
        assumes abandonment at forecast_days, measured from the fit origin.
        """
        if not self.forecast_parameters:
            raise ValueError("Must run decline analysis before forecasting")
        if (
            isinstance(forecast_days, bool)
            or not isinstance(forecast_days, int)
            or forecast_days < 0
        ):
            raise ValueError("forecast_days must be a nonnegative integer")

        qi = self.forecast_parameters["initial_rate"]
        decline = self.forecast_parameters["decline_rate"]
        b = self.forecast_parameters["hyperbolic_exponent"]
        times = [*range(0, forecast_days, 30), forecast_days]
        cumulative = [arps_cumulative(qi, decline, b, t) for t in times]
        return {
            "time_days": times,
            "oil_rate_stb_day": [arps_rate(qi, decline, b, t) for t in times],
            "cumulative_oil_stb": cumulative,
            "eur_stb": cumulative[-1],
        }


class ReservoirCharacterization:
    """Reservoir characterization workflows.
    
    This class provides integrated workflows for reservoir characterization
    combining well logs, core data, and production data.
    """
    
    def __init__(self, reservoir_properties: ReservoirProperties):
        """Initialize reservoir characterization.
        
        Args:
            reservoir_properties: Base reservoir properties
        """
        self.reservoir = reservoir_properties
        self.wells: List[WellData] = []
        self.log_data: Dict[str, pd.DataFrame] = {}
        self.core_data: Dict[str, pd.DataFrame] = {}
    
    def add_well(self, well_data: WellData):
        """Add well to characterization study.
        
        Args:
            well_data: Well data
        """
        self.wells.append(well_data)
    
    def add_log_data(self, well_id: str, log_data: pd.DataFrame):
        """Add well log data.
        
        Args:
            well_id: Well identifier
            log_data: DataFrame with depth and log curves
        """
        self.log_data[well_id] = log_data
    
    def calculate_net_pay(self, well_id: str, porosity_cutoff: float = 0.1, 
                         saturation_cutoff: float = 0.5) -> Dict[str, float]:
        """Calculate net pay for a well.
        
        Args:
            well_id: Well identifier
            porosity_cutoff: Minimum porosity cutoff
            saturation_cutoff: Maximum water saturation cutoff
        
        Returns:
            Dictionary with net pay statistics
        """
        if well_id not in self.log_data:
            raise ValueError(f"No log data available for well {well_id}")
        
        logs = self.log_data[well_id]
        
        # Define net pay criteria
        criteria = (
            (logs.get('POROSITY', 0) >= porosity_cutoff) &
            (logs.get('SW', 1) <= saturation_cutoff) &
            (logs.get('VSH', 1) <= 0.5)  # Shale volume cutoff
        )
        
        net_flags = criteria.astype(int)
        depth_interval = logs['DEPTH'].diff().mean() if 'DEPTH' in logs.columns else 0.5
        
        gross_thickness = len(logs) * depth_interval
        net_thickness = net_flags.sum() * depth_interval
        net_to_gross = net_thickness / gross_thickness if gross_thickness > 0 else 0
        
        # Calculate average properties in net pay
        net_logs = logs[criteria]
        avg_porosity = net_logs.get('POROSITY', pd.Series([0])).mean()
        avg_saturation = net_logs.get('SW', pd.Series([1])).mean()
        avg_permeability = net_logs.get('PERMEABILITY', pd.Series([0])).mean()
        
        return {
            'gross_thickness': gross_thickness,
            'net_thickness': net_thickness,
            'net_to_gross': net_to_gross,
            'average_porosity': avg_porosity,
            'average_water_saturation': avg_saturation,
            'average_permeability': avg_permeability,
            'hydrocarbon_saturation': 1 - avg_saturation
        }
    
    def generate_property_maps(self) -> Dict[str, np.ndarray]:
        """Generate 2D property maps from well data.
        
        Returns:
            Dictionary with interpolated property grids
        """
        if len(self.wells) < 3:
            warnings.warn("Need at least 3 wells for reliable property mapping")
            return {}
        
        # Extract well locations and average properties
        well_coords = []
        porosity_values = []
        thickness_values = []
        
        for well in self.wells:
            well_coords.append((well.x_coord, well.y_coord))
            
            # Get average properties for each well
            if well.well_id in self.log_data:
                net_pay = self.calculate_net_pay(well.well_id)
                porosity_values.append(net_pay['average_porosity'])
                thickness_values.append(net_pay['net_thickness'])
            else:
                porosity_values.append(self.reservoir.rock.porosity)
                thickness_values.append(self.reservoir.rock.thickness or 50)
        
        # Create interpolation grid (simplified - would use proper gridding in practice)
        x_coords = [coord[0] for coord in well_coords]
        y_coords = [coord[1] for coord in well_coords]
        
        x_min, x_max = min(x_coords), max(x_coords)
        y_min, y_max = min(y_coords), max(y_coords)
        
        # Simple gridding (would use kriging or other geostatistical methods in practice)
        grid_size = 20
        x_grid = np.linspace(x_min, x_max, grid_size)
        y_grid = np.linspace(y_min, y_max, grid_size)
        
        porosity_grid = np.full((grid_size, grid_size), np.mean(porosity_values))
        thickness_grid = np.full((grid_size, grid_size), np.mean(thickness_values))
        
        return {
            'x_grid': x_grid,
            'y_grid': y_grid,
            'porosity_grid': porosity_grid,
            'thickness_grid': thickness_grid,
            'well_locations': well_coords
        }


class ReservoirModel:
    """Main reservoir model container.
    
    This class integrates all reservoir modeling components and provides
    a unified interface for reservoir engineering calculations.
    """
    
    def __init__(self, reservoir_properties: ReservoirProperties, model_name: str = "Reservoir Model"):
        """Initialize reservoir model.
        
        Args:
            reservoir_properties: Reservoir properties
            model_name: Model identifier
        """
        self.properties = reservoir_properties
        self.model_name = model_name
        self.material_balance = MaterialBalance(reservoir_properties)
        self.simulation = ReservoirSimulation(reservoir_properties)
        self.forecast = ProductionForecast()
        self.characterization = ReservoirCharacterization(reservoir_properties)
        
        # Model components
        self.wells: Dict[str, WellData] = {}
        self.well_tests: Dict[str, WellTestAnalysis] = {}
        self.created_date = datetime.now()
        self.last_updated = datetime.now()
    
    def add_well(self, well_data: WellData):
        """Add well to reservoir model.
        
        Args:
            well_data: Well data
        """
        self.wells[well_data.well_id] = well_data
        self.characterization.add_well(well_data)
        self.last_updated = datetime.now()
    
    def add_well_test(self, well_id: str, well_test: WellTestAnalysis):
        """Add well test analysis.
        
        Args:
            well_id: Well identifier
            well_test: Well test analysis
        """
        self.well_tests[well_id] = well_test
        self.last_updated = datetime.now()
    
    def run_integrated_analysis(self) -> Dict[str, Any]:
        """Run integrated reservoir analysis.
        
        Returns:
            Dictionary with comprehensive analysis results
        """
        results = {
            'model_name': self.model_name,
            'analysis_date': datetime.now(),
            'reservoir_properties': {
                'ooip': self.properties.calculate_ooip(),
                'ogip': self.properties.calculate_ogip(),
                'pore_volume': self.properties.calculate_pore_volume(),
                'hydrocarbon_pore_volume': self.properties.calculate_hydrocarbon_pore_volume()
            },
            'wells': {
                'total_wells': len(self.wells),
                'producers': len([w for w in self.wells.values() if w.well_type == 'producer']),
                'injectors': len([w for w in self.wells.values() if w.well_type == 'injector'])
            }
        }
        
        # Add well test results if available
        if self.well_tests:
            well_test_results = {}
            for well_id, test in self.well_tests.items():
                try:
                    test_result = test.analyze_buildup_test()
                    well_test_results[well_id] = test_result
                except Exception as e:
                    well_test_results[well_id] = {'error': str(e)}
            
            results['well_tests'] = well_test_results
        
        # Add material balance if production data available
        if self.material_balance.production_history:
            try:
                current_pressure = self.properties.pvt.pressure
                mb_result = self.material_balance.tank_material_balance(current_pressure)
                results['material_balance'] = mb_result
            except Exception as e:
                results['material_balance'] = {'error': str(e)}
        
        return results
    
    def export_summary(self) -> Dict[str, Any]:
        """Export model summary for reporting.
        
        Returns:
            Dictionary with model summary
        """
        summary = {
            'model_info': {
                'name': self.model_name,
                'created': self.created_date.isoformat(),
                'last_updated': self.last_updated.isoformat()
            },
            'reservoir_properties': {
                'porosity': self.properties.rock.porosity,
                'permeability': self.properties.rock.permeability,
                'thickness': self.properties.rock.thickness,
                'area': self.properties.area,
                'pressure': self.properties.pvt.pressure,
                'temperature': self.properties.pvt.temperature,
                'water_saturation': self.properties.water_saturation
            },
            'reserves': {
                'ooip_stb': self.properties.calculate_ooip(),
                'ogip_scf': self.properties.calculate_ogip(),
                'pore_volume_acre_ft': self.properties.calculate_pore_volume()
            },
            'wells': {
                'count': len(self.wells),
                'well_ids': list(self.wells.keys())
            }
        }
        
        return summary
