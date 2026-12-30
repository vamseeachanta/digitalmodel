"""Engine room ventilation air flow by ISO 8861:1998 (hand calculation).

ISO 8861:1998 "Shipbuilding - Engine-room ventilation in diesel-engined ships -
Design requirements and basis of calculations". The method used here:

* combustion air  q_c = q_dp + q_dg + q_b = sum(P * m_ad) / rho      (clause 5.2)
* heat-evacuation air
  q_h = max(sum(Phi) / (rho * c * dT) - [0.4 (q_dp + q_dg) + q_b], 0) (clause 5.3)
* total supply    q   = max(q_c + q_h, 1.5 * q_c)                    (clause 5.1)

q_dp and q_dg are the combustion airflows of the propulsion and generator
engines and q_b that of boilers (``HeatSource.boiler``). The deduction credits
the combustion air that also carries heat out of the room (issue #6274).

Design basis values quoted by the standard: outside air 35 C, design rise
dT = 12.5 K, rho = 1.13 kg/m3, c = 1.01 kJ/(kg K). The specific combustion air
demand m_ad must be supplied for engines; ``HeatSource.m_ad`` defaults to 0 and
an engine with no positive m_ad is refused. When maker data are absent, pass
M_AD_TWO_STROKE = 0.0023 or M_AD_FOUR_STROKE = 0.0020 kg/(kW s).
Generator losses are Phi_g = P_el * (1 - eta) / eta.

Radiated heat from the engines is an input. Maker project guides give it; the
defaults in :func:`typical_engine_room` are assumptions stated in the report.
"""

from __future__ import annotations

from dataclasses import dataclass, field

from digitalmodel.common import validate

RHO_AIR = 1.13  # kg/m3, ISO 8861 at 35 C
CP_AIR = 1.01  # kJ/(kg K), ISO 8861
DT_DESIGN = 12.5  # K, ISO 8861 design temperature rise
T_OUTSIDE_C = 35.0  # C, ISO 8861 design outside air
M_AD_TWO_STROKE = 0.0023  # kg/(kW s)
M_AD_FOUR_STROKE = 0.0020  # kg/(kW s)


@dataclass(frozen=True)
class HeatSource:
    """One heat-emitting item in the engine room."""

    name: str
    radiated_kw: float
    engine_power_kw: float = 0.0  # shaft power drawing combustion air
    m_ad: float = 0.0  # kg/(kW s), combustion air demand
    generator_kwe: float = 0.0
    generator_eta: float = 1.0
    boiler: bool = False  # combustion air deducted in full (q_b), not at 0.4

    @property
    def heat_credit_kg_s(self) -> float:
        """Combustion air credited against heat evacuation, ISO 8861 cl. 5.3."""
        return self.combustion_kg_s * (1.0 if self.boiler else 0.4)

    @property
    def generator_loss_kw(self) -> float:
        if self.generator_kwe <= 0:
            return 0.0
        eta = validate.in_range("generator_eta", self.generator_eta, 0, 1, low_inclusive=False)
        return self.generator_kwe * (1.0 - eta) / eta

    @property
    def heat_kw(self) -> float:
        return self.radiated_kw + self.generator_loss_kw

    @property
    def combustion_kg_s(self) -> float:
        if self.engine_power_kw > 0:
            return self.engine_power_kw * validate.positive("m_ad", self.m_ad)
        return self.engine_power_kw * self.m_ad


@dataclass
class VentilationResult:
    sources: list[HeatSource]
    heat_kw: float
    q_combustion_m3s: float
    q_heat_m3s: float
    q_total_m3s: float
    governing: str
    rho: float = RHO_AIR
    cp: float = CP_AIR
    dt_design: float = DT_DESIGN
    per_source: dict = field(default_factory=dict)
    q_heat_gross_m3s: float = 0.0  # sum(Phi) / (rho c dT) before the deduction
    q_heat_deduction_m3s: float = 0.0  # 0.4 (q_dp + q_dg) + q_b

    @property
    def m_total_kg_s(self) -> float:
        return self.q_total_m3s * self.rho

    @property
    def m_combustion_kg_s(self) -> float:
        return self.q_combustion_m3s * self.rho

    @property
    def m_exhaust_kg_s(self) -> float:
        """Air leaving through casing exhaust openings (supply minus combustion)."""
        return self.m_total_kg_s - self.m_combustion_kg_s

    def mixed_rise_k(self, combustion_air_heated: bool = True) -> float:
        """Bulk air temperature rise by energy balance.

        If the engines draw room air (``combustion_air_heated``), all supply air
        carries heat out and the bulk rise is Phi / (m_total c). If combustion
        air is ducted straight to the turbochargers, only the exhaust share
        carries heat: Phi / (m_exhaust c).
        """
        m = self.m_total_kg_s if combustion_air_heated else self.m_exhaust_kg_s
        return self.heat_kw / (m * self.cp)

    def as_dict(self) -> dict:
        return {
            "heat_kw": self.heat_kw,
            "q_combustion_m3s": self.q_combustion_m3s,
            "q_heat_m3s": self.q_heat_m3s,
            "q_heat_gross_m3s": self.q_heat_gross_m3s,
            "q_heat_deduction_m3s": self.q_heat_deduction_m3s,
            "q_total_m3s": self.q_total_m3s,
            "governing": self.governing,
            "m_total_kg_s": self.m_total_kg_s,
            "m_combustion_kg_s": self.m_combustion_kg_s,
            "m_exhaust_kg_s": self.m_exhaust_kg_s,
            "rise_design_k": self.dt_design,
            "rise_mixed_room_air_combustion_k": self.mixed_rise_k(True),
            "rise_exhaust_ducted_combustion_k": self.mixed_rise_k(False),
            "per_source": self.per_source,
        }


def ventilation(sources: list[HeatSource], dt: float = DT_DESIGN, rho: float = RHO_AIR,
                cp: float = CP_AIR) -> VentilationResult:
    if dt <= 0 or rho <= 0 or cp <= 0:
        raise ValueError("dt, rho and cp must be positive")
    heat = sum(s.heat_kw for s in sources)
    qc = sum(s.combustion_kg_s for s in sources) / rho
    qh_gross = heat / (rho * cp * dt)
    deduction = sum(s.heat_credit_kg_s for s in sources) / rho
    qh = max(qh_gross - deduction, 0.0)
    q = max(qc + qh, 1.5 * qc)
    gov = "q_c + q_h" if qc + qh >= 1.5 * qc else "1.5 q_c"
    per = {s.name: {"heat_kw": s.heat_kw, "combustion_kg_s": s.combustion_kg_s,
                    "generator_loss_kw": s.generator_loss_kw} for s in sources}
    return VentilationResult(sources, heat, qc, qh, q, gov, rho, cp, dt, per, qh_gross, deduction)


def typical_engine_room() -> list[HeatSource]:
    """Generic mid-size cargo ship: one 9 MW two-stroke main engine, two 1 MWe gensets.

    Radiated heat assumptions (not maker data for a specific engine):
    * main engine: 1.2 % of MCR, the order of the "heat radiation" lines in
      two-stroke project guides;
    * genset diesel: 3.0 % of engine output, typical of four-stroke guides;
    * alternator efficiency 0.96.
    """
    me_kw = 9000.0
    gs_kwe, eta = 1000.0, 0.96
    gs_engine_kw = gs_kwe / eta
    me = HeatSource("main_engine", 0.012 * me_kw, me_kw, M_AD_TWO_STROKE)
    gens = [HeatSource(f"genset_{i}", 0.030 * gs_engine_kw, gs_engine_kw, M_AD_FOUR_STROKE,
                       gs_kwe, eta) for i in (1, 2)]
    return [me, *gens]
