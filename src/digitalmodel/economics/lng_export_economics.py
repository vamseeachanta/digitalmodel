# Copyright (c) 2026 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""LNG export economics after the plant: operating cost, cargo value, shipping and payback.

This is the layer that follows the LNG out of the terminal. It takes cited
inputs only (each ``{"value": number, "source": text}``) and holds no default
data, so the same arithmetic serves any plant, route or price.

Relations (per MMBtu of LNG loaded unless stated):

* Energy per tonne of LNG ``e`` MMBtu/t (gross heating value). Annual output
  ``E = C * 1e6 * e * u`` MMBtu for capacity ``C`` mtpa and utilisation ``u``.
* Operating cost of the plant, gas excluded:
  - fuel and shrink ``f / (1 - f) * HH`` for a fuel share ``f`` of feed gas
    and Henry Hub price ``HH``;
  - operating and maintenance cost ``o`` USD per MMBtu (labour, maintenance,
    insurance and overheads, which public filings give only as one lump);
  - optional grid power ``p * w / 1e3 / e`` for electric drives at ``p`` USD
    per MWh and ``w`` kWh per tonne.
* Cargo energy ``V * fill * rho / 1e3 * e`` for ship volume ``V`` m3, loaded
  fill fraction, density ``rho`` kg/m3.
* Shipping cost ``(R * T + port_and_canal) / delivered + boil-off value`` for
  charter rate ``R`` USD/day over a round trip of ``T`` days; boil-off is
  ``b`` of the cargo per laden day, valued at the FOB price.
* Delivered-ex-ship cost ``FOB + shipping``, compared with a DES price.
* FOB price under a US-style sale and purchase agreement:
  ``m * HH + fee`` (gas indexed at ``m`` times Henry Hub plus a fixed fee).
* Payback of the plant on the fixed fee: yearly cash ``fee * E_contracted -
  fixed operating cost``. Simple payback is ``capex / cash``; discounted
  payback is the first year in which the present value of the cash reaches
  ``capex`` at discount rate ``r``. Construction time and interest during
  construction are outside, and tax is ignored: a screening figure.

Synthetic check (numbers chosen for arithmetic only)::

    >>> from digitalmodel.economics.lng_export_economics import simple_payback_years
    >>> simple_payback_years(capex_usd=10e9, annual_cash_usd=1e9)
    10.0
"""

from __future__ import annotations

import math
from dataclasses import asdict, dataclass
from numbers import Integral

from digitalmodel.field_development.lng_train_energy import Cited

__all__ = [
    "CargoEconomics",
    "OperatingCost",
    "Payback",
    "annual_output_mmbtu",
    "breakeven_fee_usd_per_mmbtu",
    "cargo_economics",
    "cargo_mmbtu",
    "discounted_payback_years",
    "operating_cost",
    "payback",
    "run_inputs",
    "shipping_cost_per_mmbtu",
    "simple_payback_years",
]


def _frac(c: Cited, name: str) -> float:
    if not 0 < c.value < 1:
        raise ValueError(f"{name} is a fraction between 0 and 1 ({c.source})")
    return c.value


def annual_output_mmbtu(*, capacity_mtpa: Cited, mmbtu_per_tonne: Cited, utilisation: Cited) -> float:
    """MMBtu a year at a share of nameplate capacity."""
    if utilisation.value > 1.2:
        raise ValueError("utilisation above 120% of nameplate is not credible")
    return capacity_mtpa.value * 1e6 * mmbtu_per_tonne.value * utilisation.value


@dataclass(frozen=True)
class OperatingCost:
    fuel_usd_per_mmbtu: float
    fixed_usd_per_mmbtu: float
    power_usd_per_mmbtu: float
    total_usd_per_mmbtu: float
    fixed_usd_per_year: float
    fuel_share_of_feed: float


def operating_cost(
    *,
    henry_hub_usd_per_mmbtu: Cited,
    fuel_share_of_feed: Cited,
    om_usd_per_mmbtu: Cited,
    annual_mmbtu: float,
    grid_power_usd_per_mwh: Cited | None = None,
    grid_kwh_per_tonne: Cited | None = None,
    mmbtu_per_tonne: Cited | None = None,
) -> OperatingCost:
    """Operating cost per MMBtu of LNG, gas excluded. See module docstring."""
    f = _frac(fuel_share_of_feed, "fuel_share_of_feed")
    if not annual_mmbtu > 0:
        raise ValueError("annual_mmbtu must be positive")
    fuel = f / (1 - f) * henry_hub_usd_per_mmbtu.value
    fixed = om_usd_per_mmbtu.value
    fixed_year = fixed * annual_mmbtu
    power = 0.0
    if grid_power_usd_per_mwh is not None:
        if grid_kwh_per_tonne is None or mmbtu_per_tonne is None:
            raise ValueError("grid power needs kWh per tonne and MMBtu per tonne")
        power = grid_power_usd_per_mwh.value * grid_kwh_per_tonne.value / 1e3 / mmbtu_per_tonne.value
    return OperatingCost(fuel, fixed, power, fuel + fixed + power, fixed_year, f)


def cargo_mmbtu(*, cargo_m3: Cited, fill: Cited, lng_density_kg_m3: Cited, mmbtu_per_tonne: Cited) -> float:
    """Energy loaded in one cargo."""
    if fill.value > 1:
        raise ValueError("fill is a fraction of ship volume")
    return cargo_m3.value * fill.value * lng_density_kg_m3.value / 1e3 * mmbtu_per_tonne.value


def shipping_cost_per_mmbtu(
    *,
    loaded_mmbtu: float,
    charter_usd_per_day: Cited,
    one_way_days: Cited,
    boil_off_per_day: Cited,
    port_and_canal_usd: float,
    fob_usd_per_mmbtu: float,
) -> tuple[float, float]:
    """Cost per MMBtu delivered and the delivered MMBtu, for one round trip."""
    # #6299: a zero cargo raised ZeroDivisionError; NaN gave a NaN cost.
    if not (math.isfinite(loaded_mmbtu) and loaded_mmbtu > 0):
        raise ValueError(f"loaded_mmbtu must be finite and > 0, got {loaded_mmbtu}")
    _non_negative("port_and_canal_usd", port_and_canal_usd)
    _non_negative("fob_usd_per_mmbtu", fob_usd_per_mmbtu)
    b = _frac(boil_off_per_day, "boil_off_per_day")
    lost = loaded_mmbtu * (1 - (1 - b) ** one_way_days.value)
    delivered = loaded_mmbtu - lost
    charter = charter_usd_per_day.value * 2 * one_way_days.value
    return (charter + port_and_canal_usd + lost * fob_usd_per_mmbtu) / delivered, delivered


@dataclass(frozen=True)
class CargoEconomics:
    route: str
    loaded_mmbtu: float
    delivered_mmbtu: float
    fob_usd_per_mmbtu: float
    shipping_usd_per_mmbtu: float
    delivered_cost_usd_per_mmbtu: float
    destination_price_usd_per_mmbtu: float
    margin_usd_per_mmbtu: float
    fob_value_usd: float
    destination_value_usd: float


def cargo_economics(
    *,
    route: str,
    loaded_mmbtu: float,
    henry_hub_usd_per_mmbtu: Cited,
    hh_multiplier: Cited,
    fixed_fee_usd_per_mmbtu: Cited,
    charter_usd_per_day: Cited,
    one_way_days: Cited,
    boil_off_per_day: Cited,
    port_and_canal_usd: Cited | None,
    destination_price_usd_per_mmbtu: Cited,
) -> CargoEconomics:
    """What one cargo costs to deliver ex ship and is worth at the destination.

    The destination price should be a delivered-ex-ship (DES) price, such as
    JKM, so that no regasification cost needs adding.
    """
    fob = hh_multiplier.value * henry_hub_usd_per_mmbtu.value + fixed_fee_usd_per_mmbtu.value
    ship, delivered = shipping_cost_per_mmbtu(
        loaded_mmbtu=loaded_mmbtu,
        charter_usd_per_day=charter_usd_per_day,
        one_way_days=one_way_days,
        boil_off_per_day=boil_off_per_day,
        port_and_canal_usd=0.0 if port_and_canal_usd is None else port_and_canal_usd.value,
        fob_usd_per_mmbtu=fob,
    )
    landed = fob + ship
    price = destination_price_usd_per_mmbtu.value
    return CargoEconomics(
        route=route,
        loaded_mmbtu=loaded_mmbtu,
        delivered_mmbtu=delivered,
        fob_usd_per_mmbtu=fob,
        shipping_usd_per_mmbtu=ship,
        delivered_cost_usd_per_mmbtu=landed,
        destination_price_usd_per_mmbtu=price,
        margin_usd_per_mmbtu=price - landed,
        fob_value_usd=fob * loaded_mmbtu,
        destination_value_usd=price * delivered,
    )


def _non_negative(name: str, value: float) -> None:
    if not (math.isfinite(value) and value >= 0):
        raise ValueError(f"{name} must be finite and >= 0, got {value}")


def _finite_value(name: str, value: float) -> None:
    if not math.isfinite(value):
        raise ValueError(f"{name} must be finite, got {value}")


def simple_payback_years(*, capex_usd: float, annual_cash_usd: float) -> float:
    """Capital divided by a level yearly cash flow; infinite if the cash is not positive."""
    _non_negative("capex_usd", capex_usd)
    _finite_value("annual_cash_usd", annual_cash_usd)
    if annual_cash_usd <= 0:
        return math.inf
    return capex_usd / annual_cash_usd


def discounted_payback_years(*, capex_usd: float, annual_cash_usd: float, rate: float, horizon: int = 60) -> float:
    """Years until discounted level cash repays the capital, interpolated within the year."""
    _non_negative("capex_usd", capex_usd)
    _finite_value("annual_cash_usd", annual_cash_usd)
    _non_negative("rate", rate)
    if isinstance(horizon, bool) or not isinstance(horizon, Integral) or horizon < 1:
        raise ValueError(f"horizon must be an integer >= 1, got {horizon}")
    if annual_cash_usd <= 0:
        return math.inf
    if rate <= 0:
        return simple_payback_years(capex_usd=capex_usd, annual_cash_usd=annual_cash_usd)
    pv = 0.0
    for year in range(1, horizon + 1):
        step = annual_cash_usd / (1 + rate) ** year
        if pv + step >= capex_usd:
            return year - 1 + (capex_usd - pv) / step
        pv += step
    return math.inf


def breakeven_fee_usd_per_mmbtu(
    *, capex_usd: float, contracted_mmbtu_per_year: float, fixed_opex_usd_per_year: float, rate: float, years: int
) -> float:
    """Fixed fee that repays the capital within ``years`` at discount rate ``rate``."""
    _non_negative("capex_usd", capex_usd)
    _non_negative("fixed_opex_usd_per_year", fixed_opex_usd_per_year)
    _non_negative("rate", rate)
    _finite_value("contracted_mmbtu_per_year", contracted_mmbtu_per_year)
    _finite_value("years", years)
    if contracted_mmbtu_per_year <= 0 or years <= 0:
        raise ValueError("contracted volume and years must be positive")
    annuity = years if rate <= 0 else (1 - (1 + rate) ** -years) / rate
    return (capex_usd / annuity + fixed_opex_usd_per_year) / contracted_mmbtu_per_year


@dataclass(frozen=True)
class Payback:
    capex_usd: float
    contracted_mmbtu_per_year: float
    fee_revenue_usd_per_year: float
    fixed_opex_usd_per_year: float
    annual_cash_usd: float
    simple_years: float
    discounted_years: float
    discount_rate: float
    cumulative_cash_usd_bn: list[float]


def payback(
    *,
    capex_usd: Cited,
    contracted_mmbtu_per_year: float,
    fixed_fee_usd_per_mmbtu: Cited,
    fixed_opex_usd_per_year: float,
    discount_rate: Cited,
    years: int = 25,
) -> Payback:
    """Payback of the plant on its fixed liquefaction fee (gas and fuel pass through)."""
    revenue = contracted_mmbtu_per_year * fixed_fee_usd_per_mmbtu.value
    cash = revenue - fixed_opex_usd_per_year
    r = _frac(discount_rate, "discount_rate")
    cumulative = [(-capex_usd.value + cash * y) / 1e9 for y in range(0, years + 1)]
    return Payback(
        capex_usd=capex_usd.value,
        contracted_mmbtu_per_year=contracted_mmbtu_per_year,
        fee_revenue_usd_per_year=revenue,
        fixed_opex_usd_per_year=fixed_opex_usd_per_year,
        annual_cash_usd=cash,
        simple_years=simple_payback_years(capex_usd=capex_usd.value, annual_cash_usd=cash),
        discounted_years=discounted_payback_years(capex_usd=capex_usd.value, annual_cash_usd=cash, rate=r),
        discount_rate=r,
        cumulative_cash_usd_bn=cumulative,
    )


def run_inputs(inputs: dict) -> dict:
    """Evaluate a cited input set (see ``tests/field_development/data/lng_export_inputs.json``).

    ``plant`` holds the terminal, ``prices`` the gas and contract prices,
    ``ship`` the carrier and ``routes`` a list of destinations, each with its
    own one-way days, optional port and canal cost and a DES destination price.
    ``fee_cases`` lists fixed fees to test the payback against.
    """

    def c(group: dict, key: str) -> Cited:
        item = group[key]
        return Cited(float(item["value"]), str(item["source"]))

    plant, prices, ship = inputs["plant"], inputs["prices"], inputs["ship"]
    e_t = c(plant, "mmbtu_per_tonne")
    annual = annual_output_mmbtu(
        capacity_mtpa=c(plant, "capacity_mtpa"), mmbtu_per_tonne=e_t, utilisation=c(plant, "utilisation")
    )
    capex = c(plant, "capex_usd")
    opex = operating_cost(
        henry_hub_usd_per_mmbtu=c(prices, "henry_hub_usd_per_mmbtu"),
        fuel_share_of_feed=c(plant, "fuel_share_of_feed"),
        om_usd_per_mmbtu=c(plant, "om_usd_per_mmbtu"),
        annual_mmbtu=annual,
    )
    loaded = cargo_mmbtu(
        cargo_m3=c(ship, "cargo_m3"),
        fill=c(ship, "fill"),
        lng_density_kg_m3=c(ship, "lng_density_kg_m3"),
        mmbtu_per_tonne=e_t,
    )
    routes = [
        asdict(
            cargo_economics(
                route=r["name"],
                loaded_mmbtu=loaded,
                henry_hub_usd_per_mmbtu=c(prices, "henry_hub_usd_per_mmbtu"),
                hh_multiplier=c(prices, "hh_multiplier"),
                fixed_fee_usd_per_mmbtu=c(prices, "fixed_fee_usd_per_mmbtu"),
                charter_usd_per_day=c(ship, "charter_usd_per_day"),
                one_way_days=c(r, "one_way_days"),
                boil_off_per_day=c(ship, "boil_off_per_day"),
                port_and_canal_usd=c(r, "port_and_canal_usd") if "port_and_canal_usd" in r else None,
                destination_price_usd_per_mmbtu=c(r, "destination_price_usd_per_mmbtu"),
            )
        )
        for r in inputs["routes"]
    ]
    contracted = annual * c(plant, "contracted_share").value
    rate = _frac(c(plant, "discount_rate"), "discount_rate")
    term = int(c(plant, "contract_years").value)
    breakeven = {
        "contract_years": term,
        "discount_rate": rate,
        "simple_fee_usd_per_mmbtu": breakeven_fee_usd_per_mmbtu(
            capex_usd=capex.value, contracted_mmbtu_per_year=contracted,
            fixed_opex_usd_per_year=opex.fixed_usd_per_year, rate=0.0, years=term),
        "discounted_fee_usd_per_mmbtu": breakeven_fee_usd_per_mmbtu(
            capex_usd=capex.value, contracted_mmbtu_per_year=contracted,
            fixed_opex_usd_per_year=opex.fixed_usd_per_year, rate=rate, years=term),
    }
    fob = c(prices, "hh_multiplier").value * c(prices, "henry_hub_usd_per_mmbtu").value + c(prices, "fixed_fee_usd_per_mmbtu").value
    sales = {
        "fob_usd_per_mmbtu": fob,
        "annual_sales_usd": fob * annual,
        "capex_over_annual_sales_years": capex.value / (fob * annual),
        "cargo_fob_value_usd": fob * loaded,
    }
    cases = []
    for fee in inputs["fee_cases"]:
        p = payback(
            capex_usd=capex,
            contracted_mmbtu_per_year=contracted,
            fixed_fee_usd_per_mmbtu=Cited(float(fee["value"]), str(fee["source"])),
            fixed_opex_usd_per_year=opex.fixed_usd_per_year,
            discount_rate=c(plant, "discount_rate"),
        )
        cases.append({"fee_usd_per_mmbtu": float(fee["value"]), "label": fee.get("label", ""), **asdict(p)})
    return {
        "method": "digitalmodel.economics.lng_export_economics",
        "inputs": inputs,
        "annual_mmbtu": annual,
        "cargo_loaded_mmbtu": loaded,
        "cargoes_per_year": annual / loaded,
        "operating_cost": asdict(opex),
        "contracted_mmbtu_per_year": contracted,
        "sales": sales,
        "breakeven": breakeven,
        "routes": routes,
        "payback": cases,
    }


def _finite(node):
    """Replace infinities (no payback) with None so the JSON stays standard."""
    if isinstance(node, float) and not math.isfinite(node):
        return None
    if isinstance(node, dict):
        return {k: _finite(v) for k, v in node.items()}
    if isinstance(node, list):
        return [_finite(v) for v in node]
    return node


def main(argv=None) -> int:
    import argparse
    import json
    from pathlib import Path

    parser = argparse.ArgumentParser(description="LNG export economics from cited inputs")
    parser.add_argument("inputs", type=Path)
    parser.add_argument("--out", type=Path)
    args = parser.parse_args(argv)
    result = run_inputs(json.loads(args.inputs.read_text(encoding="utf-8")))
    text = json.dumps(_finite(result), indent=2, sort_keys=True, allow_nan=False)
    if args.out:
        args.out.write_text(text + "\n", encoding="utf-8")
    o = result["operating_cost"]
    print(f"opex {o['total_usd_per_mmbtu']:.2f} USD/MMBtu (fuel {o['fuel_usd_per_mmbtu']:.2f}, fixed {o['fixed_usd_per_mmbtu']:.2f}); "
          f"cargo {result['cargo_loaded_mmbtu'] / 1e6:.2f} million MMBtu")
    for r in result["routes"]:
        print(f"{r['route']}: landed {r['delivered_cost_usd_per_mmbtu']:.2f}, price {r['destination_price_usd_per_mmbtu']:.2f}, "
              f"margin {r['margin_usd_per_mmbtu']:.2f} USD/MMBtu")
    for p in result["payback"]:
        print(f"fee {p['fee_usd_per_mmbtu']:.2f}: payback {p['simple_years']:.1f} y simple, {p['discounted_years']} y at {p['discount_rate']:.0%}")
    b = result["breakeven"]
    print(f"breakeven fee over {b['contract_years']} y: {b['simple_fee_usd_per_mmbtu']:.2f} simple, {b['discounted_fee_usd_per_mmbtu']:.2f} at {b['discount_rate']:.0%}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
