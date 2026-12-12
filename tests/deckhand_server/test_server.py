"""Tool contract, result envelope, ceilings and logging."""

from __future__ import annotations

import asyncio
import io
import json
import logging
import os
import subprocess
import sys
import threading
import time

import pytest
from fastmcp import Client

from digitalmodel.deckhand_server import logs
from digitalmodel.deckhand_server.envelope import NOTICE, input_hash
from digitalmodel.deckhand_server.limits import CallGate, LimitReached, RateWindow
from digitalmodel.deckhand_server.server import build_server
from digitalmodel.deckhand_server.settings import (
    Limits,
    Settings,
    SettingsError,
    StdioSettings,
)
from digitalmodel.deckhand_server.tools import TOOLS

TOOL_NAMES = [
    "sn_fatigue_life",
    "weather_window",
    "cathodic_protection_anode_design",
    "decline_and_eur",
    "bsee_production_lookup",
]


# --- Contract ----------------------------------------------------------------


def test_server_offers_the_five_read_only_tools_and_nothing_else(commit):
    async def listing():
        async with Client(build_server(Limits(), commit)) as client:
            return (
                client.initialize_result.serverInfo.name,
                await client.list_tools(),
                await client.list_resources(),
                await client.list_resource_templates(),
                await client.list_prompts(),
            )

    name, tools, resources, templates, prompts = asyncio.run(listing())
    assert name == "Deckhand Tools"
    assert [tool.name for tool in tools] == TOOL_NAMES
    assert (resources, templates, prompts) == ([], [], [])
    for tool in tools:
        assert tool.annotations.readOnlyHint is True
        assert tool.annotations.destructiveHint is False
        is_lookup = tool.name == "bsee_production_lookup"
        assert tool.annotations.openWorldHint is is_lookup
        assert tool.inputSchema["additionalProperties"] is False


def _numeric_nodes(node):
    if isinstance(node, dict):
        if node.get("type") in ("number", "integer"):
            yield node
        for value in node.values():
            yield from _numeric_nodes(value)
    elif isinstance(node, list):
        for value in node:
            yield from _numeric_nodes(value)


@pytest.mark.parametrize("spec", TOOLS, ids=lambda spec: spec.name)
def test_every_number_has_bounds_and_every_list_a_length(spec):
    schema = spec.input_model.model_json_schema()
    numbers = list(_numeric_nodes(schema))
    assert numbers
    for node in numbers:
        assert {"minimum", "exclusiveMinimum"} & node.keys(), node
        assert "maximum" in node, node
    for properties in [schema["properties"]] + [
        definition["properties"] for definition in schema.get("$defs", {}).values()
    ]:
        for name, node in properties.items():
            assert node.get("description"), name
            if node.get("type") == "array":
                assert node["maxItems"] <= 480
            if node.get("type") == "string":
                assert "enum" in node or "pattern" in node, name


@pytest.mark.parametrize("name", TOOL_NAMES)
def test_envelope_carries_inputs_provenance_basis_and_notice(
    call, valid_calls, commit, name
):
    arguments = valid_calls[name]
    ((is_error, payload),) = call((name, arguments))
    assert not is_error
    assert payload["notice"] == NOTICE
    assert NOTICE == "Screening result. Verify with a qualified engineer before use."
    assert payload["inputs"] == arguments
    assert payload["input_hash"] == f"sha256:{input_hash(name, arguments)}"
    code = payload["code"]
    assert (code["package"], code["commit"]) == ("digitalmodel", commit)
    assert code["version"][0].isdigit()
    assert payload["method"]["references"]
    assert payload["assumptions"] and payload["validity_range"]
    assert set(payload["links"]) == {
        "calculator",
        "standards_page",
        "article",
        "changelog",
    }
    assert commit in payload["links"]["changelog"]


def test_reported_functions_exist():
    import importlib

    for spec in TOOLS:
        for dotted in spec.functions:
            parts = dotted.split(".")
            for split in range(len(parts) - 1, 0, -1):
                try:
                    target = importlib.import_module(".".join(parts[:split]))
                except ModuleNotFoundError:
                    continue
                break
            for attribute in parts[split:]:
                target = getattr(target, attribute)
            assert callable(target), dotted


def test_unknown_tool_is_an_error(call):
    ((is_error, _),) = call(("run_shell", {"command": "id"}))
    assert is_error


def test_unexpected_exception_is_masked(call, valid_calls, monkeypatch):
    def broken(_):
        raise ValueError("secret input 12345")

    spec = TOOLS[1]
    monkeypatch.setattr(
        "digitalmodel.deckhand_server.server.TOOLS",
        (type(spec)(**{**vars(spec), "compute": broken}),),
    )
    ((is_error, message),) = call((spec.name, valid_calls[spec.name]))
    assert is_error
    assert message == "The calculation could not be completed for these inputs."


# --- Ceilings ----------------------------------------------------------------


def test_rate_window_slides():
    now = [0.0]
    window = RateWindow(2, clock=lambda: now[0])
    assert [window.allow(), window.allow(), window.allow()] == [True, True, False]
    now[0] = 59.9
    assert not window.allow()
    now[0] = 60.0
    assert window.allow()


def test_calls_per_minute_counts_refused_calls_and_all_tools(call, valid_calls):
    answers = call(
        ("weather_window", {}),
        ("weather_window", valid_calls["weather_window"]),
        ("sn_fatigue_life", valid_calls["sn_fatigue_life"]),
        limits=Limits(calls_per_minute=2),
    )
    assert [is_error for is_error, _ in answers] == [True, False, True]
    assert "calls-per-minute limit" in answers[2][1]


@pytest.mark.parametrize("invalid_limit", ["1.5", True, None])
def test_type_invalid_call_is_logged_once_and_counts_toward_limit(
    call, valid_calls, log_stream, invalid_limit
):
    """Exercise protocol schema rejection with otherwise complete arguments."""
    name = "weather_window"
    invalid = valid_calls[name] | {"hs_limit_m": invalid_limit}
    answers = call(
        (name, invalid),
        (name, valid_calls[name]),
        (name, valid_calls[name]),
        limits=Limits(calls_per_minute=2),
    )
    assert [is_error for is_error, _ in answers] == [True, False, True]
    assert "hs_limit_m" in answers[0][1]
    calls = [
        json.loads(line) for line in log_stream.getvalue().splitlines()
        if json.loads(line).get("event") == "call"
    ]
    assert [(entry["tool"], entry["status"]) for entry in calls] == [
        (name, "invalid_input"), (name, "ok"), (name, "rate_limited")
    ]
    assert calls[0]["input_hash"] == input_hash(name, invalid)
    assert all("inputs" not in entry for entry in calls)


def test_gate_queues_then_turns_calls_away():
    async def scenario():
        gate = CallGate(
            Limits(max_concurrent_calls=1, max_queued_calls=1, queue_wait_s=30)
        )
        release = threading.Event()
        first = asyncio.create_task(gate.run(release.wait, 30))
        await asyncio.sleep(0.05)
        second = asyncio.create_task(gate.run(lambda: "queued"))
        await asyncio.sleep(0.05)
        with pytest.raises(LimitReached) as refused:
            await gate.run(lambda: "turned away")
        release.set()
        return refused.value.status, await first, await second

    assert asyncio.run(scenario()) == ("busy", True, "queued")


def test_gate_gives_up_waiting_in_the_queue():
    async def scenario():
        gate = CallGate(Limits(max_concurrent_calls=1, queue_wait_s=0.05))
        release = threading.Event()
        first = asyncio.create_task(gate.run(release.wait, 30))
        await asyncio.sleep(0.05)
        with pytest.raises(LimitReached) as refused:
            await gate.run(lambda: None)
        release.set()
        await first
        return refused.value.status

    assert asyncio.run(scenario()) == "busy"


def test_timed_out_call_keeps_its_slot_until_the_thread_ends():
    async def scenario():
        gate = CallGate(
            Limits(max_concurrent_calls=1, max_queued_calls=0, call_timeout_s=0.05)
        )
        release = threading.Event()
        statuses = []
        for _ in range(2):
            with pytest.raises(LimitReached) as refused:
                await gate.run(release.wait, 30)
            statuses.append(refused.value.status)
        release.set()
        deadline = time.monotonic() + 10
        while gate._slots.locked() and time.monotonic() < deadline:
            await asyncio.sleep(0.01)
        return statuses, await gate.run(lambda: "free again")

    assert asyncio.run(scenario()) == (["timeout", "busy"], "free again")


# --- Settings ----------------------------------------------------------------

GOOD_ENV = {
    "DECKHAND_PATH_TOKEN": "t" * 43,
    "DECKHAND_BUILD_COMMIT": "0123abc",
}


def test_settings_read_limits_from_the_environment():
    settings = Settings.from_env(
        GOOD_ENV | {"DECKHAND_CALLS_PER_MINUTE": "7", "DECKHAND_QUEUE_WAIT_S": "1.5"}
    )
    assert (settings.limits.calls_per_minute, settings.limits.queue_wait_s) == (7, 1.5)
    assert settings.mcp_path == f"/{'t' * 43}/mcp"


@pytest.mark.parametrize(
    "change",
    [
        {"DECKHAND_PATH_TOKEN": ""},
        {"DECKHAND_PATH_TOKEN": "short"},
        {"DECKHAND_PATH_TOKEN": "t" * 31 + "/{x}"},
        {"DECKHAND_BUILD_COMMIT": ""},
        {"DECKHAND_BUILD_COMMIT": "unknown"},
        {"DECKHAND_CALLS_PER_MINUTE": "0"},
        {"DECKHAND_CALLS_PER_MINUTE": "many"},
        {"DECKHAND_CALL_TIMEOUT_S": "61"},
        {"DECKHAND_CALL_TIMEOUT_S": "nan"},
    ],
)
def test_settings_that_stop_the_server(change):
    with pytest.raises(SettingsError) as error:
        Settings.from_env(GOOD_ENV | change)
    token = change.get("DECKHAND_PATH_TOKEN")
    assert not token or token not in str(error.value)


def test_command_line_refuses_to_start_without_settings(monkeypatch, capsys):
    from digitalmodel.deckhand_server.__main__ import main

    monkeypatch.delenv("DECKHAND_PATH_TOKEN", raising=False)
    assert main(["--transport", "http"]) == 2
    assert "did not start" in capsys.readouterr().err


def test_new_token_is_accepted_by_the_settings(capsys):
    from digitalmodel.deckhand_server.__main__ import main

    assert main(["--new-token"]) == 0
    token = capsys.readouterr().out.strip()
    Settings.from_env(GOOD_ENV | {"DECKHAND_PATH_TOKEN": token})


# --- Logging -----------------------------------------------------------------


@pytest.fixture
def log_stream():
    """Deckhand's logging on a buffer; the previous logging is put back after."""
    loggers = [logging.getLogger()] + [
        logger
        for logger in logging.Logger.manager.loggerDict.values()
        if isinstance(logger, logging.Logger)
    ]
    saved = [(lg, lg.handlers[:], lg.level, lg.propagate) for lg in loggers]
    stream = io.StringIO()
    logs.configure_logging(stream)
    yield stream
    for logger, handlers, level, propagate in saved:
        logger.handlers[:] = handlers
        logger.setLevel(level)
        logger.propagate = propagate


def test_log_has_one_line_per_call_and_no_inputs(call, valid_calls, log_stream):
    marker = "SECRETMARKER"
    good = valid_calls["sn_fatigue_life"]
    good["stress_histogram"][0]["stress_range_mpa"] = 91.234567
    answers = call(
        ("sn_fatigue_life", good),
        ("weather_window", {"hs_series_m": [marker], marker: marker}),
        (
            "bsee_production_lookup",
            valid_calls["bsee_production_lookup"] | {"code": "ZQ987"},
        ),
        (marker, {marker: marker}),
    )
    assert [is_error for is_error, _ in answers] == [False, True, True, True]
    text = log_stream.getvalue()
    for secret in (marker, "91.234567", "ZQ987", "GC478"):
        assert secret not in text
    lines = [json.loads(line) for line in text.splitlines()]
    assert "ToolError" not in text  # a refusal is one line, not two
    calls = [line for line in lines if line["event"] == "call"]
    assert [(line["tool"], line["status"]) for line in calls] == [
        ("sn_fatigue_life", "ok"),
        ("weather_window", "invalid_input"),
        ("bsee_production_lookup", "refused"),
    ]
    for line in calls:
        assert set(line) == {
            "time",
            "event",
            "key",
            "tool",
            "input_hash",
            "duration_ms",
            "status",
        }
    assert calls[0]["input_hash"] == input_hash("sn_fatigue_life", good)


def test_concurrent_log_writers_keep_both_records_at_rollover(tmp_path, log_stream):
    base = tmp_path / "calls.log"
    env = dict(
        os.environ,
        DECKHAND_LOG_FILE=str(base),
        DECKHAND_BUILD_COMMIT="abcdef0",
        DECKHAND_LOG_MAX_BYTES="10000",
    )
    settings = StdioSettings.from_env(env)
    logs.configure_logging(log_stream, settings.log_file, settings.log_max_bytes)
    try:
        logs.log_call(writer="parent")
        child = subprocess.run(
            [sys.executable, "-c", """
from digitalmodel.deckhand_server import logs
from digitalmodel.deckhand_server.settings import StdioSettings
settings = StdioSettings.from_env()
logs.configure_logging(log_file=settings.log_file, max_bytes=settings.log_max_bytes)
for sequence in range(2):
    logs.log_call(writer="child", sequence=sequence, padding="x" * 6000)
"""],
            env=env, capture_output=True, check=True, timeout=30,
            creationflags=getattr(subprocess, "CREATE_NO_WINDOW", 0),
        )
        assert b"Logging error" not in child.stderr
    finally:
        for handler in logging.getLogger().handlers:
            handler.close()

    records = [
        json.loads(line)
        for file in tmp_path.glob("calls*")
        for line in file.read_text(encoding="utf-8").splitlines()
    ]
    assert sorted((r["writer"], r.get("sequence", 0)) for r in records) == [
        ("child", 0),
        ("child", 1),
        ("parent", 0),
    ]
    assert len(list(tmp_path.glob("*.log"))) == 2


def test_library_records_lose_message_and_traceback(log_stream):
    try:
        raise ValueError("value 12345")
    except ValueError:
        logging.getLogger("mcp.server").exception("bad request: %s", "value 12345")
    record = json.loads(log_stream.getvalue())
    record.pop("time")
    assert record == {
        "event": "library",
        "logger": "mcp.server",
        "level": "ERROR",
        "exception": "ValueError",
    }
