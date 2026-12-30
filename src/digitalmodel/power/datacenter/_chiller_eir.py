"""Electric chiller curves for the annual cooling screen.

Public source, EnergyPlus v24.2.0, StandardRatings.unit.cc, cases
ChillerIPLVTestAirCooled (216 kW) and ChillerIPLVTestWaterCooled (471.2 kW).
https://github.com/NREL/EnergyPlus/blob/v24.2.0/tst/EnergyPlus/unit/StandardRatings.unit.cc#L1027-L1199
Checked against the tag's file (git blob 406d05f688fc582703c7d36a6929527a2b8c1838):
coefficients and limits L1035-L1090 and L1122-L1177, published SI IPLV
3.88 (L1110) and 5.44 (L1197), rounded to two decimals.
Power relation from StandardRatings.cc, CalcChillerIPLV, ElectricEIR branch.
https://github.com/NREL/EnergyPlus/blob/v24.2.0/src/EnergyPlus/StandardRatings.cc#L503-L679
The fitted modifiers are dimensionless and use temperatures in degC.
The second temperature is the fluid temperature entering the condenser.
"""

from dataclasses import dataclass

from digitalmodel.common import validate


def _positive(name: str, value: float) -> float:
    try:
        return validate.positive(name, value)
    except TypeError as exc:
        raise ValueError(str(exc)) from None


def _biquadratic(coefficients: tuple[float, ...], x: float, y: float) -> float:
    x = float(x)
    a, b, c, d, e, f = coefficients
    return a + b * x + c * x * x + d * y + e * y * y + f * x * y


@dataclass(frozen=True)
class ChillerCurve:
    case: str
    reference_cop: float
    supply_limits: tuple[float, float]
    inlet_field: str
    inlet_limits: tuple[float, float]
    eir_min_inlet: float
    capacity_ft: tuple[float, ...]
    eir_ft: tuple[float, ...]
    eir_plr: tuple[float, float, float, float]
    min_unloading: float

    def check_supply(self, supply: float) -> None:
        supply = _positive("chw_supply_c", supply)
        low, high = self.supply_limits
        if not low <= supply <= high:
            raise ValueError(
                f"chw_supply_c must be in [{low}, {high}] degC for {self.case}"
            )

    def available_kw(self, supply: float, inlet: float, reference_kw: float) -> float:
        """Capacity at the two fluid temperatures [degC]."""
        self.check_supply(supply)
        inlet = _positive(self.inlet_field, inlet)
        reference_kw = _positive("reference_kw", reference_kw)
        low, high = self.inlet_limits
        if not low <= inlet <= high:
            raise ValueError(
                f"{self.inlet_field} must be in [{low}, {high}] degC for {self.case}"
            )
        available = reference_kw * _biquadratic(self.capacity_ft, supply, inlet)
        if not 0 < available < float("inf"):
            raise ValueError("installed_cooling_capacity_kw outside numerical range")
        return available

    def power_kw(
        self, supply: float, inlet: float, available: float, demand_kw: float
    ) -> float:
        """Compressor input for a positive mechanical load [kW]."""
        self.check_supply(supply)
        inlet = _positive(self.inlet_field, inlet)
        available = _positive("available", available)
        demand_kw = _positive("demand_kw", demand_kw)
        if not self.eir_min_inlet <= inlet <= self.inlet_limits[1]:
            raise ValueError(f"{self.inlet_field} outside EIRFT limits for {self.case}")
        # Assumed maximum continuous PLR of 1. No overload credit.
        ratio = min(demand_kw / available, 1.0)
        running = max(ratio, self.min_unloading)
        duty = ratio / running  # assumed cycling without start losses
        a, b, c, d = self.eir_plr
        part_load = a + running * (b + running * (c + running * d))
        eir = _biquadratic(self.eir_ft, supply, inlet) / self.reference_cop
        return available * eir * part_load * duty


AIR = ChillerCurve(
    case="ChillerIPLVTestAirCooled",
    reference_cop=2.81673861898309,
    supply_limits=(4.44, 10.0),
    inlet_field="dry_bulb_c",
    eir_min_inlet=10.0,
    inlet_limits=(23.89, 46.11),
    capacity_ft=(
        0.98898813,
        0.036832851,
        0.000174006,
        -0.000275634,
        -0.000143667,
        -0.000246286,
    ),
    eir_ft=(
        0.814058418,
        0.002335553,
        0.000817786,
        -0.017129784,
        0.000773288,
        -0.000922024,
    ),
    eir_plr=(-0.08117804, 1.433532026, -0.762289434, 0.412199944),
    min_unloading=0.15,
)

WATER = ChillerCurve(
    case="ChillerIPLVTestWaterCooled",
    reference_cop=5.89,
    supply_limits=(7.22, 12.78),
    inlet_field="wet_bulb_c + tower_approach_k",
    eir_min_inlet=12.78,
    inlet_limits=(12.78, 26.67),
    capacity_ft=(
        0.252113,
        0.01324053,
        -0.008637329,
        0.08581056,
        -0.004261176,
        0.008661899,
    ),
    eir_ft=(
        0.4475238,
        -0.02588210,
        -0.001459053,
        0.04342595,
        -0.001000651,
        0.001920106,
    ),
    eir_plr=(0.2778889, 0.2338363, 0.4883748, 0.0),
    min_unloading=0.10,
)
