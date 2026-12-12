"""Shared inputs and helpers for the Deckhand server tests."""

from __future__ import annotations

import asyncio
import copy
from contextlib import asynccontextmanager

import pytest
from fastmcp import Client

from digitalmodel.deckhand_server.server import build_server
from digitalmodel.deckhand_server.settings import Limits

COMMIT = "0123456789abcdef0123456789abcdef01234567"

VALID_CALLS = {
    "sn_fatigue_life": {
        "detail_class": "F",
        "environment": "air",
        "thickness_mm": 25.0,
        "stress_histogram": [{"stress_range_mpa": 90.0, "cycles": 10000}],
        "histogram_period_years": 1,
        "design_life_years": 25,
        "allowable_damage": 1.0,
    },
    "weather_window": {
        "hs_series_m": [1.0, 1.0, 2.5, 1.0, 1.5, 1.0, 1.0, 3.0],
        "time_step_hours": 3,
        "hs_limit_m": 1.5,
        "required_duration_hours": 12,
    },
    "cathodic_protection_anode_design": {
        "component": "structure",
        "b401_edition": "2010",
        "surface_area_m2": 8000,
        "initial_current_density_ma_m2": 200,
        "mean_current_density_ma_m2": 100,
        "final_current_density_ma_m2": 130,
        "initial_coating_breakdown_factor": 1,
        "mean_coating_breakdown_factor": 1,
        "final_coating_breakdown_factor": 1,
        "design_life_years": 25,
        "seawater_resistivity_ohm_m": 0.30,
        "anode_type": "stand_off",
        "anode_net_mass_kg": 200,
        "anode_length_m": 2.0,
        "anode_equivalent_radius_m": 0.1076,
        "stand_off_clearance_m": 0.30,
        "anode_utilisation_factor": 0.9,
    },
    "decline_and_eur": {
        "first_month": "2020-01",
        "monthly_oil_rate_bopd": [1000.0 * 0.97**month for month in range(24)],
        "model": "exponential",
        "economic_limit_bopd": 50,
        "max_forecast_months": 600,
    },
    "bsee_production_lookup": {
        "lookup_by": "field",
        "code": "GC478",
        "first_year": 2023,
        "last_year": 2024,
    },
}


@pytest.fixture
def valid_calls() -> dict[str, dict]:
    """One accepted set of arguments per tool; safe to change."""
    return copy.deepcopy(VALID_CALLS)


@pytest.fixture
def commit() -> str:
    """Commit the test servers report."""
    return COMMIT


@pytest.fixture
def call():
    """Call tools in turn on one new server; return (is_error, payload) pairs."""

    def run(*calls: tuple[str, dict], limits: Limits = Limits()) -> list[tuple]:
        async def session() -> list[tuple]:
            answers = []
            async with Client(build_server(limits, COMMIT)) as client:
                for name, arguments in calls:
                    answer = await client.call_tool(
                        name, arguments, raise_on_error=False
                    )
                    payload = (
                        answer.content[0].text
                        if answer.is_error
                        else answer.structured_content
                    )
                    answers.append((answer.is_error, payload))
            return answers

        return asyncio.run(session())

    return run


@pytest.fixture
def lifespan():
    """Context manager that runs an ASGI application's start-up and shutdown."""

    @asynccontextmanager
    async def running(app):
        to_app: asyncio.Queue = asyncio.Queue()
        from_app: asyncio.Queue = asyncio.Queue()
        scope = {"type": "lifespan", "asgi": {"version": "3.0"}, "state": {}}
        task = asyncio.create_task(app(scope, to_app.get, from_app.put))
        await to_app.put({"type": "lifespan.startup"})
        assert (await from_app.get())["type"] == "lifespan.startup.complete"
        try:
            yield
        finally:
            await to_app.put({"type": "lifespan.shutdown"})
            assert (await from_app.get())["type"] == "lifespan.shutdown.complete"
            await task

    return running
