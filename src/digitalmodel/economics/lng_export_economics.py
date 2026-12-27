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
  payback interpolates within the year when discounted receipts reach
  ``capex``. Neither recovery time extends beyond the supplied contract. Construction time and interest during
  construction are outside, and tax is ignored: a screening figure.

Synthetic check (numbers chosen for arithmetic only)::

    >>> from digitalmodel.economics.lng_export_economics import simple_payback_years
    >>> simple_payback_years(capex_usd=10e9, annual_cash_usd=1e9)
    10.0
"""

from __future__ import annotations

import math
from dataclasses import asdict, dataclass
from numbers import Integral, Real

from digitalmodel.common.limits import within_limit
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


def _number(name: str, value: Real, *, minimum: float | None = None) -> float:
    if isinstance(value, bool) or not isinstance(value, Real):
        raise ValueError(f"{name} must be a real number")
    try:
        x = float(value)
    except OverflowError as exc:
        raise ValueError(f"{name} is out of range") from exc
    if not math.isfinite(x):
        raise ValueError(f"{name} must be finite")
    if minimum is not None and x < minimum:
        raise ValueError(f"{name} must be >= {minimum}")
    return x


def _positive(name: str, value: Real) -> float:
    x = _number(name, value)
    if x <= 0:
        raise ValueError(f"{name} must be positive")
    return x


def _cited(name: str, item: Cited) -> float:
    if not isinstance(item, Cited):
        raise ValueError(f"{name} needs a cited value")
    return _positive(name, item.value)


def _frac(c: Cited, name: str) -> float:
    value = _cited(name, c)
    if value >= 1:
        raise ValueError(f"{name} must be below 1")
    return value


def _periods(name: str, value: int) -> int:
    # Bound the annual series allocated by payback, including for JSON input.
    if isinstance(value, bool) or not isinstance(value, Integral) or not 1 <= value <= 10_000:
        raise ValueError(f"{name} must be an integer from 1 to 10000")
    return int(value)


def annual_output_mmbtu(*, capacity_mtpa: Cited, mmbtu_per_tonne: Cited, utilisation: Cited) -> float:
    """MMBtu a year at a share of nameplate capacity."""
    u = _cited("utilisation", utilisation)
    if u > 1.2:
        raise ValueError("utilisation above 120% of nameplate is not credible")
    capacity = _cited("capacity_mtpa", capacity_mtpa)
    energy = _cited("mmbtu_per_tonne", mmbtu_per_tonne)
    return _positive("annual_mmbtu", capacity * 1e6 * energy * u)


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
    annual = _positive("annual_mmbtu", annual_mmbtu)
    fuel = f / (1 - f) * _cited("henry_hub_usd_per_mmbtu", henry_hub_usd_per_mmbtu)
    fixed = _cited("om_usd_per_mmbtu", om_usd_per_mmbtu)
    fixed_year = _positive("fixed_usd_per_year", fixed * annual)
    power = 0.0
    if any(v is not None for v in (grid_power_usd_per_mwh, grid_kwh_per_tonne, mmbtu_per_tonne)):
        price = _cited("grid_power_usd_per_mwh", grid_power_usd_per_mwh)
        demand = _cited("grid_kwh_per_tonne", grid_kwh_per_tonne)
        energy = _cited("mmbtu_per_tonne", mmbtu_per_tonne)
        power = _positive("power_usd_per_mmbtu", price * demand / 1e3 / energy)
    total = _positive("total_usd_per_mmbtu", fuel + fixed + power)
    return OperatingCost(fuel, fixed, power, total, fixed_year, f)


def cargo_mmbtu(*, cargo_m3: Cited, fill: Cited, lng_density_kg_m3: Cited, mmbtu_per_tonne: Cited) -> float:
    """Energy loaded in one cargo."""
    fraction = _cited("fill", fill)
    if fraction > 1:
        raise ValueError("fill is a fraction of ship volume")
    volume = _cited("cargo_m3", cargo_m3)
    density = _cited("lng_density_kg_m3", lng_density_kg_m3)
    energy = _cited("mmbtu_per_tonne", mmbtu_per_tonne)
    return _positive("cargo_mmbtu", volume * fraction * density / 1e3 * energy)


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
    loaded = _positive("loaded_mmbtu", loaded_mmbtu)
    port = _number("port_and_canal_usd", port_and_canal_usd, minimum=0)
    fob = _number("fob_usd_per_mmbtu", fob_usd_per_mmbtu, minimum=0)
    b = _frac(boil_off_per_day, "boil_off_per_day")
    days = _cited("one_way_days", one_way_days)
    log_retained = days * math.log1p(-b)
    delivered = _positive("delivered_mmbtu", loaded * math.exp(log_retained))
    lost = -loaded * math.expm1(log_retained)
    charter = _cited("charter_usd_per_day", charter_usd_per_day) * 2 * days
    cost = (charter + port + lost * fob) / delivered
    return _positive("shipping_cost_per_mmbtu", cost), delivered


@dataclass(frozen=True)
class CargoEconomics:
    route: str
    loaded_mmbtu: float
    delivered_mmbtu: float
    fob_usd_per_mmbtu: float
    shipping_usd_per_mmbtu: float
    delivered_cost_usd_per_mmbtu: float
    destination_price_usd_per_mmbtu: float
    margin_usd_per_mmbtu: float | None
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
    JKM, so that no regasification cost needs adding. Without a cited port
    cost, shipping and landed costs exclude port charges and margin is unknown.
    """
    if not isinstance(route, str) or not route.strip():
        raise ValueError("route needs a name")
    loaded_mmbtu = _positive("loaded_mmbtu", loaded_mmbtu)
    gas = _cited("henry_hub_usd_per_mmbtu", henry_hub_usd_per_mmbtu)
    fob = _cited("hh_multiplier", hh_multiplier) * gas + _cited("fixed_fee_usd_per_mmbtu", fixed_fee_usd_per_mmbtu)
    port = 0.0 if port_and_canal_usd is None else _cited("port_and_canal_usd", port_and_canal_usd)
    ship, delivered = shipping_cost_per_mmbtu(
        loaded_mmbtu=loaded_mmbtu,
        charter_usd_per_day=charter_usd_per_day,
        one_way_days=one_way_days,
        boil_off_per_day=boil_off_per_day,
        port_and_canal_usd=port,
        fob_usd_per_mmbtu=fob,
    )
    landed = _positive("delivered_cost_usd_per_mmbtu", fob + ship)
    price = _cited("destination_price_usd_per_mmbtu", destination_price_usd_per_mmbtu)
    return CargoEconomics(
        route=route,
        loaded_mmbtu=loaded_mmbtu,
        delivered_mmbtu=delivered,
        fob_usd_per_mmbtu=fob,
        shipping_usd_per_mmbtu=ship,
        delivered_cost_usd_per_mmbtu=landed,
        destination_price_usd_per_mmbtu=price,
        margin_usd_per_mmbtu=None if port_and_canal_usd is None else price - landed,
        fob_value_usd=_positive("fob_value_usd", fob * loaded_mmbtu),
        destination_value_usd=_positive("destination_value_usd", price * delivered),
    )


def simple_payback_years(*, capex_usd: float, annual_cash_usd: float) -> float:
    """Capital divided by a level yearly cash flow; infinite if the cash is not positive."""
    capex_usd = _number("capex_usd", capex_usd, minimum=0)
    annual_cash_usd = _number("annual_cash_usd", annual_cash_usd)
    if annual_cash_usd <= 0:
        return math.inf
    return capex_usd / annual_cash_usd


def _simple_in_term(years: float, horizon: int) -> float:
    """Report equality at expiry as the term, even if the ratio rounded up."""
    if not within_limit(years, horizon):
        return math.inf
    return float(horizon) if within_limit(horizon, years) else years


def discounted_payback_years(*, capex_usd: float, annual_cash_usd: float, rate: float, horizon: int = 60) -> float:
    """Interpolate recovery within the horizon (1 to 10000 periods), else return infinity."""
    capex_usd = _number("capex_usd", capex_usd, minimum=0)
    annual_cash_usd = _number("annual_cash_usd", annual_cash_usd)
    rate = _number("rate", rate, minimum=0)
    horizon = _periods("horizon", horizon)
    if annual_cash_usd <= 0:
        return math.inf
    if capex_usd == 0:
        return 0.0
    if rate == 0:
        return _simple_in_term(capex_usd / annual_cash_usd, horizon)
    pv = 0.0
    step = annual_cash_usd
    for year in range(1, horizon + 1):
        step /= 1 + rate
        if step == 0:
            break
        total = pv + step
        # Apply the rounding allowance only at expiry. Earlier years still
        # need the full capital before we interpolate a recovery time.
        if year == horizon:
            if not within_limit(capex_usd, total):
                return math.inf
            if within_limit(total, capex_usd):
                return float(horizon)
        if total >= capex_usd:
            return year - 1 + (capex_usd - pv) / step
        pv = total
    return math.inf


def breakeven_fee_usd_per_mmbtu(
    *, capex_usd: float, contracted_mmbtu_per_year: float, fixed_opex_usd_per_year: float, rate: float, years: int
) -> float:
    """Fixed fee that repays the capital within ``years`` at discount rate ``rate``."""
    capex_usd = _number("capex_usd", capex_usd, minimum=0)
    fixed = _number("fixed_opex_usd_per_year", fixed_opex_usd_per_year, minimum=0)
    rate = _number("rate", rate, minimum=0)
    volume = _positive("contracted_mmbtu_per_year", contracted_mmbtu_per_year)
    years = _periods("years", years)
    # End-of-period annuity, checked against NumPy Financial v1.0.0, pmt, Examples.
    annuity = years if rate == 0 else -math.expm1(-years * math.log1p(rate)) / rate
    return _number("breakeven_fee_usd_per_mmbtu", (capex_usd / annuity + fixed) / volume)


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
    """Fixed-fee payback within years (1 to 10000). Infinity means no recovery in term."""
    capital = _cited("capex_usd", capex_usd)
    volume = _positive("contracted_mmbtu_per_year", contracted_mmbtu_per_year)
    fee = _cited("fixed_fee_usd_per_mmbtu", fixed_fee_usd_per_mmbtu)
    fixed = _number("fixed_opex_usd_per_year", fixed_opex_usd_per_year, minimum=0)
    years = _periods("years", years)
    revenue = _positive("fee_revenue_usd_per_year", volume * fee)
    cash = revenue - fixed
    r = _frac(discount_rate, "discount_rate")
    cumulative = [_number("cumulative_cash_usd_bn", (-capital + cash * y) / 1e9) for y in range(years + 1)]
    simple = simple_payback_years(capex_usd=capital, annual_cash_usd=cash)
    return Payback(
        capex_usd=capital,
        contracted_mmbtu_per_year=volume,
        fee_revenue_usd_per_year=revenue,
        fixed_opex_usd_per_year=fixed,
        annual_cash_usd=cash,
        simple_years=_simple_in_term(simple, years),
        discounted_years=discounted_payback_years(
            capex_usd=capital, annual_cash_usd=cash, rate=r, horizon=years),
        discount_rate=r,
        cumulative_cash_usd_bn=cumulative,
    )


def run_inputs(inputs: dict) -> dict:
    """Evaluate a cited input set (see ``tests/field_development/data/lng_export_inputs.json``).

    ``plant`` holds the terminal, ``prices`` the gas and contract prices,
    ``ship`` the carrier and ``routes`` a list of destinations, each with its
    own one-way days, optional port and canal cost and a DES destination price.
    A grid drive needs both ``prices.grid_power_usd_per_mwh`` and
    ``plant.grid_kwh_per_tonne``. Without port costs the margin is unknown.
    ``fee_cases`` lists fixed fees to test over the plant contract term.
    """

    def read(item: dict, key: str) -> Cited:
        if not isinstance(item, dict):
            raise ValueError(f"{key} needs a value and source")
        source = item.get("source")
        if not isinstance(source, str) or not source.strip():
            raise ValueError(f"{key} needs a source")
        return Cited(_positive(key, item.get("value")), source)

    def c(group: dict, key: str) -> Cited:
        return read(group.get(key), key)

    if not isinstance(inputs, dict):
        raise ValueError("inputs must be a mapping")
    for key in ("plant", "prices", "ship"):
        if not isinstance(inputs.get(key), dict):
            raise ValueError(f"{key} must be a mapping")
    for key in ("routes", "fee_cases"):
        rows = inputs.get(key)
        if not isinstance(rows, list) or not all(isinstance(row, dict) for row in rows):
            raise ValueError(f"{key} must be a list of records")
    plant, prices, ship = inputs["plant"], inputs["prices"], inputs["ship"]
    e_t = c(plant, "mmbtu_per_tonne")
    annual = annual_output_mmbtu(
        capacity_mtpa=c(plant, "capacity_mtpa"), mmbtu_per_tonne=e_t, utilisation=c(plant, "utilisation")
    )
    capex = c(plant, "capex_usd")
    grid = {}
    if "grid_power_usd_per_mwh" in prices or "grid_kwh_per_tonne" in plant:
        grid = {
            "grid_power_usd_per_mwh": c(prices, "grid_power_usd_per_mwh"),
            "grid_kwh_per_tonne": c(plant, "grid_kwh_per_tonne"),
            "mmbtu_per_tonne": e_t,
        }
    opex = operating_cost(
        henry_hub_usd_per_mmbtu=c(prices, "henry_hub_usd_per_mmbtu"),
        fuel_share_of_feed=c(plant, "fuel_share_of_feed"),
        om_usd_per_mmbtu=c(plant, "om_usd_per_mmbtu"),
        annual_mmbtu=annual,
        **grid,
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
                route=r.get("name"),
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
    share = c(plant, "contracted_share").value
    if share > 1:
        raise ValueError("contracted_share cannot exceed 1")
    contracted = annual * share
    rate = _frac(c(plant, "discount_rate"), "discount_rate")
    term = c(plant, "contract_years").value
    if not term.is_integer():
        raise ValueError("contract_years must be a whole number")
    term = _periods("contract_years", int(term))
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
    annual_sales = _positive("annual_sales_usd", fob * annual)
    sales = {
        "fob_usd_per_mmbtu": fob,
        "annual_sales_usd": annual_sales,
        "capex_over_annual_sales_years": _positive("capex_over_annual_sales_years", capex.value / annual_sales),
        "cargo_fob_value_usd": _positive("cargo_fob_value_usd", fob * loaded),
    }
    cases = []
    for index, fee in enumerate(inputs["fee_cases"]):
        cited_fee = read(fee, f"fee_cases[{index}]")
        p = payback(
            capex_usd=capex,
            contracted_mmbtu_per_year=contracted,
            fixed_fee_usd_per_mmbtu=cited_fee,
            fixed_opex_usd_per_year=opex.fixed_usd_per_year,
            discount_rate=c(plant, "discount_rate"),
            years=term,
        )
        cases.append({"fee_usd_per_mmbtu": cited_fee.value, "label": fee.get("label", ""), **asdict(p)})
    return {
        "method": "digitalmodel.economics.lng_export_economics",
        "inputs": inputs,
        "annual_mmbtu": annual,
        "cargo_loaded_mmbtu": loaded,
        "cargoes_per_year": _positive("cargoes_per_year", annual / loaded),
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
        value = r["margin_usd_per_mmbtu"]
        margin = "NOT_EVALUATED (port cost missing)" if value is None else f"{value:.2f} USD/MMBtu"
        print(f"{r['route']}: landed {r['delivered_cost_usd_per_mmbtu']:.2f}, price {r['destination_price_usd_per_mmbtu']:.2f}, "
              f"margin {margin}")

    def recovery(years):
        return "no recovery in term" if math.isinf(years) else f"{years:.3f} y"

    for p in result["payback"]:
        print(f"fee {p['fee_usd_per_mmbtu']:.2f}: payback {recovery(p['simple_years'])} simple, "
              f"{recovery(p['discounted_years'])} at {p['discount_rate']:.0%}")
    b = result["breakeven"]
    print(f"breakeven fee over {b['contract_years']} y: {b['simple_fee_usd_per_mmbtu']:.2f} simple, {b['discounted_fee_usd_per_mmbtu']:.2f} at {b['discount_rate']:.0%}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
