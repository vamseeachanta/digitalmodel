"""Data center air-side hand calculations and thermal metrics.

* Rack air flow by energy balance, m = P / (cp dT).
* ASHRAE TC 9.9 (Thermal Guidelines for Data Processing Environments, 5th ed.)
  server inlet ranges: recommended 18 to 27 C; class A1 allowable 15 to 32 C;
  A2 10 to 35 C.
* Rack Cooling Index (Herrlin, ASHRAE Transactions 111(2), 2005):
  RCI_HI = [1 - sum(Tx - Tmax_rec, Tx > Tmax_rec) / (n (Tmax_all - Tmax_rec))] x 100 %
  RCI_LO = [1 - sum(Tmin_rec - Tx, Tx < Tmin_rec) / (n (Tmin_rec - Tmin_all))] x 100 %
  100 % means no intake outside the recommended range; below 90 % is "poor".
* Return Temperature Index (Herrlin 2007): RTI = (T_return - T_supply) / dT_equipment x 100 %.
  Below 100 % means bypass (supply air returning unused); above 100 % means recirculation.
"""

from __future__ import annotations

import math
from dataclasses import dataclass
from typing import Iterable

CP_AIR = 1006.0  # J/(kg K)
RHO_AIR = 1.19  # kg/m3 at about 22 C, sea level

ASHRAE_RECOMMENDED = (18.0, 27.0)
ASHRAE_A1_ALLOWABLE = (15.0, 32.0)
ASHRAE_A2_ALLOWABLE = (10.0, 35.0)


def rack_mass_flow(power_w: float, dt_k: float, cp: float = CP_AIR) -> float:
    """Air mass flow (kg/s) that carries ``power_w`` with a rise of ``dt_k``."""
    if power_w < 0 or dt_k <= 0:
        raise ValueError("power must be >= 0 and dt > 0")
    return power_w / (cp * dt_k)


def rci(inlets_c: Iterable[float], rec: tuple[float, float] = ASHRAE_RECOMMENDED,
        allow: tuple[float, float] = ASHRAE_A1_ALLOWABLE) -> tuple[float, float]:
    """Return (RCI_HI, RCI_LO) in percent."""
    t = list(inlets_c)
    if not t:
        raise ValueError("no inlet temperatures")
    if not all(math.isfinite(x) for x in t):
        # A NaN reading fails every comparison and would count as inside the range.
        raise ValueError("inlet temperatures must be finite")
    if (len(rec) != 2 or len(allow) != 2
            or not all(math.isfinite(x) for x in (*rec, *allow))
            or not allow[0] < rec[0] < rec[1] < allow[1]):
        raise ValueError("recommended range must lie strictly inside the finite allowable range")
    n = len(t)
    over = sum(x - rec[1] for x in t if x > rec[1])
    under = sum(rec[0] - x for x in t if x < rec[0])
    hi = (1.0 - over / (n * (allow[1] - rec[1]))) * 100.0
    lo = (1.0 - under / (n * (rec[0] - allow[0]))) * 100.0
    return hi, lo


def rti(t_return_c: float, t_supply_c: float, dt_equipment_k: float) -> float:
    return (t_return_c - t_supply_c) / dt_equipment_k * 100.0


def classify(t_c: float) -> str:
    if ASHRAE_RECOMMENDED[0] <= t_c <= ASHRAE_RECOMMENDED[1]:
        return "recommended"
    if ASHRAE_A1_ALLOWABLE[0] <= t_c <= ASHRAE_A1_ALLOWABLE[1]:
        return "A1 allowable"
    if ASHRAE_A2_ALLOWABLE[0] <= t_c <= ASHRAE_A2_ALLOWABLE[1]:
        return "A2 allowable"
    return "outside A2"


@dataclass(frozen=True)
class RowDesign:
    """Air-side design of one hot-aisle/cold-aisle pod."""

    n_racks: int
    rack_kw: float
    liquid_fraction: float  # share of rack heat taken by direct liquid cooling
    rack_dt_k: float
    supply_c: float
    supply_ratio: float  # cooling supply air / total rack air

    @property
    def rack_air_w(self) -> float:
        return self.rack_kw * 1000.0 * (1.0 - self.liquid_fraction)

    @property
    def rack_kg_s(self) -> float:
        return rack_mass_flow(self.rack_air_w, self.rack_dt_k)

    @property
    def supply_kg_s(self) -> float:
        return self.n_racks * self.rack_kg_s * self.supply_ratio

    @property
    def return_c(self) -> float:
        """Mixed return temperature by energy balance."""
        flow = self.supply_kg_s
        if flow <= 0:
            raise ValueError("return temperature and RTI require positive supply air flow")
        return self.supply_c + self.n_racks * self.rack_air_w / (flow * CP_AIR)

    @property
    def rti_hand(self) -> float:
        return rti(self.return_c, self.supply_c, self.rack_dt_k)

    def as_dict(self) -> dict:
        # With recirculation all return air is rack exhaust.
        inlet = self.return_c - self.rack_dt_k if self.supply_ratio < 1 else self.supply_c
        return {"n_racks": self.n_racks, "rack_kw": self.rack_kw,
                "liquid_fraction": self.liquid_fraction, "rack_air_kw": self.rack_air_w / 1000.0,
                "rack_dt_k": self.rack_dt_k, "rack_kg_s": self.rack_kg_s,
                "rack_m3_s": self.rack_kg_s / RHO_AIR, "supply_c": self.supply_c,
                "supply_ratio": self.supply_ratio, "supply_kg_s": self.supply_kg_s,
                "return_c_hand": self.return_c, "rti_hand_pct": self.rti_hand,
                "server_inlet_c_hand": inlet,
                "rack_exhaust_c_hand": inlet + self.rack_dt_k}
