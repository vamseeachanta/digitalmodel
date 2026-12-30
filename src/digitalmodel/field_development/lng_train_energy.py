# Copyright (c) 2026 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Energy and mass balance of an LNG liquefaction train: the physics layer.

This module turns a nameplate capacity into the quantities that size the
plant and so drive its cost: refrigeration compression power, driver fuel,
storage cover and ship loadings. It holds no default data. Every input is a
caller value with a citation string, retained verbatim in the result, so the
same physics can be reused by any cost, emissions or layout model.

Relations (SI units, steady state, one train):

* LNG rate ``m = C * 1e9 / (D * 24)`` kg/h for capacity ``C`` mtpa over ``D``
  stream days a year.
* Refrigeration shaft power ``P = m * w / 1e3`` kW with specific power ``w``
  in kWh per tonne of LNG.
* Driver fuel heat rate ``Q = P / eta`` and fuel mass rate
  ``m_f = Q * 3.6 / LHV`` kg/h (kW to MJ/h is * 3.6; LHV in MJ/kg).
* Fuel share of the gas entering liquefaction ``m_f / (m + m_f)``. Only the
  refrigeration drivers are counted: power generation, flare, end-flash and
  pre-treatment losses are outside, so this is a lower bound on plant fuel.
* Storage cover ``V * rho / m`` hours for working volume ``V`` m3 at LNG
  density ``rho`` kg/m3.
* Cargoes a year ``C * 1e9 / (V_ship * rho)``.

Synthetic check (inputs chosen for arithmetic only)::

    >>> from digitalmodel.field_development.lng_train_energy import Cited, train_balance
    >>> r = train_balance(
    ...     capacity_mtpa=Cited(8.76, "synthetic"),
    ...     stream_days=Cited(365, "synthetic"),
    ...     specific_power_kwh_per_t=Cited(250, "synthetic"),
    ...     driver_efficiency=Cited(0.4, "synthetic"),
    ...     lng_lhv_mj_per_kg=Cited(50, "synthetic"),
    ... )
    >>> round(r.lng_t_per_h, 6), round(r.shaft_power_mw, 6), round(r.fuel_t_per_h, 6)
    (1000.0, 250.0, 45.0)
"""

from __future__ import annotations

from collections.abc import Mapping
from dataclasses import asdict, dataclass

from digitalmodel.common.validate import finite, positive

__all__ = ["Cited", "TrainBalance", "cargoes_per_year", "run_inputs", "storage_hours", "train_balance"]


@dataclass(frozen=True)
class Cited:
    """A value with the source it came from."""

    value: float
    source: str

    def __post_init__(self) -> None:
        if not isinstance(self.source, str):
            raise TypeError(f"source must be text, got {type(self.source).__name__}")
        object.__setattr__(self, "value", positive(f"{self.source}: value", self.value))
        if not self.source.strip():
            raise ValueError("a citation is required")


@dataclass(frozen=True)
class TrainBalance:
    capacity_mtpa: float
    lng_t_per_h: float
    shaft_power_mw: float
    fuel_heat_mw: float
    fuel_t_per_h: float
    fuel_share_of_feed: float
    citations: dict[str, str]


def train_balance(
    *,
    capacity_mtpa: Cited,
    stream_days: Cited,
    specific_power_kwh_per_t: Cited,
    driver_efficiency: Cited,
    lng_lhv_mj_per_kg: Cited,
) -> TrainBalance:
    """Refrigeration power and driver fuel for one train. See module docstring."""
    if stream_days.value > 366:
        raise ValueError("stream_days cannot exceed a year")
    if driver_efficiency.value >= 1:
        raise ValueError("driver_efficiency is a fraction below 1")
    lng_kg_h = capacity_mtpa.value * 1e9 / (stream_days.value * 24.0)
    shaft_kw = lng_kg_h / 1e3 * specific_power_kwh_per_t.value
    heat_kw = shaft_kw / driver_efficiency.value
    fuel_kg_h = heat_kw * 3.6 / lng_lhv_mj_per_kg.value
    # Finite inputs can still overflow a float; refuse rather than return inf or nan.
    for name, value in (("LNG rate", lng_kg_h), ("shaft power", shaft_kw), ("fuel heat rate", heat_kw),
                        ("fuel mass rate", fuel_kg_h)):
        finite(name, value)
    return TrainBalance(
        capacity_mtpa=capacity_mtpa.value,
        lng_t_per_h=lng_kg_h / 1e3,
        shaft_power_mw=shaft_kw / 1e3,
        fuel_heat_mw=heat_kw / 1e3,
        fuel_t_per_h=fuel_kg_h / 1e3,
        fuel_share_of_feed=fuel_kg_h / (lng_kg_h + fuel_kg_h),
        citations={
            "capacity_mtpa": capacity_mtpa.source,
            "stream_days": stream_days.source,
            "specific_power_kwh_per_t": specific_power_kwh_per_t.source,
            "driver_efficiency": driver_efficiency.source,
            "lng_lhv_mj_per_kg": lng_lhv_mj_per_kg.source,
        },
    )


def storage_hours(
    *, working_volume_m3: Cited, lng_density_kg_m3: Cited, lng_t_per_h: float
) -> float:
    """Hours of full-rate production that the tanks can hold."""
    lng_t_per_h = positive("lng_t_per_h", lng_t_per_h)
    return finite("storage hours", working_volume_m3.value * lng_density_kg_m3.value / 1e3 / lng_t_per_h)


def cargoes_per_year(
    *, capacity_mtpa: Cited, cargo_m3: Cited, lng_density_kg_m3: Cited
) -> float:
    """Full cargoes a year at nameplate output."""
    return finite("cargoes per year", capacity_mtpa.value * 1e9 / (cargo_m3.value * lng_density_kg_m3.value))


# The cited inputs ``run_inputs`` reads, in the order a missing one is reported.
RUN_INPUT_KEYS = (
    "capacity_mtpa_per_train", "stream_days", "specific_power_kwh_per_t", "driver_efficiency",
    "lng_lhv_mj_per_kg", "trains", "tanks", "tank_volume_m3", "lng_density_kg_m3", "cargo_m3",
)


def run_inputs(inputs: dict) -> dict:
    """Evaluate a cited input set (see ``tests/field_development/data/lng_typical_train_inputs.json``).

    Each input is ``{"value": number, "source": text}``. ``trains`` and
    ``capacity_mtpa_per_train`` describe the plant; storage and cargoes use the
    plant total. A missing input, or one without ``value`` and ``source``,
    raises ValueError naming it before any work is done.
    """
    if not isinstance(inputs, Mapping):
        raise TypeError(f"inputs must be a mapping, got {type(inputs).__name__}")
    missing = [key for key in RUN_INPUT_KEYS if key not in inputs]
    if missing:
        raise ValueError(f"input set is missing: {', '.join(missing)}")
    for key in RUN_INPUT_KEYS:
        item = inputs[key]
        if not isinstance(item, Mapping) or "value" not in item or "source" not in item:
            raise ValueError(f"{key} must be an object with 'value' and 'source', got {item!r}")

    def c(key: str) -> Cited:
        item = inputs[key]
        return Cited(item["value"], item["source"])

    def count(key: str) -> int:
        value = c(key).value
        if not value.is_integer():
            raise ValueError(f"{key} must be a whole number")
        return int(value)

    per_train = train_balance(
        capacity_mtpa=c("capacity_mtpa_per_train"),
        stream_days=c("stream_days"),
        specific_power_kwh_per_t=c("specific_power_kwh_per_t"),
        driver_efficiency=c("driver_efficiency"),
        lng_lhv_mj_per_kg=c("lng_lhv_mj_per_kg"),
    )
    trains = count("trains")
    plant_mtpa = Cited(per_train.capacity_mtpa * trains, "trains x capacity per train")
    tank_volume = Cited(
        c("tank_volume_m3").value * count("tanks"),
        f"{inputs['tanks']['source']}; {inputs['tank_volume_m3']['source']}",
    )
    return {
        "method": "digitalmodel.field_development.lng_train_energy",
        "inputs": inputs,
        "trains": trains,
        "per_train": asdict(per_train),
        "plant_shaft_power_mw": per_train.shaft_power_mw * trains,
        "storage_hours": storage_hours(
            working_volume_m3=tank_volume,
            lng_density_kg_m3=c("lng_density_kg_m3"),
            lng_t_per_h=per_train.lng_t_per_h * trains,
        ),
        "cargoes_per_year": cargoes_per_year(
            capacity_mtpa=plant_mtpa, cargo_m3=c("cargo_m3"), lng_density_kg_m3=c("lng_density_kg_m3")
        ),
    }


def main(argv=None) -> int:
    import argparse
    import json
    from pathlib import Path

    parser = argparse.ArgumentParser(description="LNG train energy and mass balance from cited inputs")
    parser.add_argument("inputs", type=Path)
    parser.add_argument("--out", type=Path)
    args = parser.parse_args(argv)
    result = run_inputs(json.loads(args.inputs.read_text(encoding="utf-8")))
    text = json.dumps(result, indent=2, sort_keys=True)
    if args.out:
        args.out.write_text(text + "\n", encoding="utf-8")
    t = result["per_train"]
    print(
        f"per train: {t['shaft_power_mw']:.0f} MW shaft, fuel {t['fuel_share_of_feed']:.1%} of feed; "
        f"storage {result['storage_hours']:.0f} h; {result['cargoes_per_year']:.0f} cargoes a year"
    )
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
