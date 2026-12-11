"""The local stdio server: the transport the AIECO1 pilot uses (route (a), r1.8).

Claude Code, Claude Desktop and Codex start the server themselves and speak MCP
over its standard input and output. These tests start it the same way, as a
child process, and run the done-when question of the design review against it:
"How much oil did Green Canyon 478 produce in 2024?"
"""

from __future__ import annotations

import asyncio
import json
import os
import re
import sys
from pathlib import Path

import pytest
from fastmcp import Client
from fastmcp.client.transports import StdioTransport

from digitalmodel.deckhand_server.envelope import NOTICE
from digitalmodel.deckhand_server.settings import (
    SettingsError,
    StdioSettings,
    git_head,
)

REPO = Path(__file__).resolve().parents[2]
SKILL = REPO / "src/digitalmodel/deckhand_server/skills/deckhand-tools/SKILL.md"
SHA = "0123456789abcdef0123456789abcdef01234567"

#: Green Canyon 478, 2024, re-summed from worldenergydata's
#: examples/workflows/bsee-production-summary/ogora2024_GC478.csv (Section 6).
GC478_2024 = {"oil_bbl": 10_010_908, "gas_mcf": 6_516_887, "water_bbl": 693_499}


# --- Settings ------------------------------------------------------------------


def test_stdio_needs_no_token_or_address(tmp_path):
    settings = StdioSettings.from_env({"DECKHAND_BUILD_COMMIT": SHA}, root=tmp_path)
    assert settings.tester_key == 0
    assert settings.log_file is None


@pytest.mark.parametrize(
    "env",
    [
        {"DECKHAND_TESTER_KEY": "6"},
        {"DECKHAND_TESTER_KEY": "-1"},
        {"DECKHAND_TESTER_KEY": "one"},
        {"DECKHAND_BUILD_COMMIT": "not-a-commit"},
        {"DECKHAND_LOG_FILE": "no/such/folder/calls.log"},
        {"DECKHAND_LOG_MAX_BYTES": "100"},
    ],
)
def test_stdio_settings_that_stop_the_server(env, tmp_path):
    base = {"DECKHAND_BUILD_COMMIT": SHA}
    if "DECKHAND_LOG_FILE" in env:
        env = {"DECKHAND_LOG_FILE": str(tmp_path / env["DECKHAND_LOG_FILE"])}
    with pytest.raises(SettingsError):
        StdioSettings.from_env(base | env, root=tmp_path)


def test_stdio_refuses_to_start_outside_a_checkout_without_a_commit(tmp_path):
    with pytest.raises(SettingsError):
        StdioSettings.from_env({}, root=tmp_path)


def test_check_lists_the_tools_and_exits(monkeypatch, capsys):
    from digitalmodel.deckhand_server.__main__ import main

    monkeypatch.setenv("DECKHAND_BUILD_COMMIT", SHA)
    monkeypatch.setenv("DECKHAND_TESTER_KEY", "2")
    monkeypatch.delenv("DECKHAND_LOG_FILE", raising=False)
    assert main(["--check"]) == 0
    report = json.loads(capsys.readouterr().out)
    assert report["server"] == "Deckhand Tools"
    assert len(report["tools"]) == 5
    assert (report["commit"], report["tester_key"]) == (SHA, 2)


# --- Commit from the checkout ----------------------------------------------------


def _git_dir(root: Path) -> Path:
    git = root / ".git"
    (git / "refs/heads/feat").mkdir(parents=True)
    return git


def test_git_head_reads_a_loose_branch_ref(tmp_path):
    git = _git_dir(tmp_path)
    (git / "HEAD").write_text("ref: refs/heads/feat/x\n")
    (git / "refs/heads/feat/x").write_text(SHA + "\n")
    assert git_head(tmp_path) == SHA


def test_git_head_reads_packed_refs_and_a_detached_head(tmp_path):
    git = _git_dir(tmp_path)
    (git / "HEAD").write_text("ref: refs/heads/main\n")
    (git / "packed-refs").write_text(f"# pack-refs\n{SHA} refs/heads/main\n")
    assert git_head(tmp_path) == SHA
    (git / "HEAD").write_text(SHA[::-1] + "\n")
    assert git_head(tmp_path) == SHA[::-1]


def test_git_head_follows_a_worktree_to_the_common_dir(tmp_path):
    main = tmp_path / "main"
    common = _git_dir(main)
    (common / "refs/heads/feat/y").write_text(SHA + "\n")
    worktree_git = common / "worktrees/wt"
    worktree_git.mkdir(parents=True)
    (worktree_git / "HEAD").write_text("ref: refs/heads/feat/y\n")
    (worktree_git / "commondir").write_text("../..\n")
    wt = tmp_path / "wt"
    wt.mkdir()
    (wt / ".git").write_text(f"gitdir: {worktree_git}\n")
    assert git_head(wt) == SHA


def test_git_head_of_this_checkout_is_a_commit():
    head = git_head(REPO)
    if head is None:
        pytest.skip("not run from a git checkout")
    assert re.fullmatch(r"[0-9a-f]{40}", head)


# --- End to end over stdio ---------------------------------------------------------


def _transport(log_file: Path, key: str = "0") -> StdioTransport:
    env = dict(os.environ)
    env.pop("DECKHAND_BUILD_COMMIT", None)
    env |= {
        "DECKHAND_TESTER_KEY": key,
        "DECKHAND_LOG_FILE": str(log_file),
        "PYTHONPATH": str(REPO / "src"),
        "PYTHONUTF8": "1",
    }
    return StdioTransport(
        command=sys.executable,
        args=["-m", "digitalmodel.deckhand_server"],
        env=env,
        cwd=str(REPO),
    )


@pytest.fixture(scope="module")
def stdio_session(tmp_path_factory):
    """Start the server as a client would, ask the pilot question, keep the answers."""
    log_file = tmp_path_factory.mktemp("stdio") / "deckhand-calls.log"

    async def session():
        async with Client(_transport(log_file), timeout=120) as client:
            name = client.initialize_result.serverInfo.name
            instructions = client.initialize_result.instructions
            tools = await client.list_tools()
            answer = await client.call_tool(
                "bsee_production_lookup",
                {"lookup_by": "field", "code": "GC478", "first_year": 2024,
                 "last_year": 2024},
            )  # fmt: skip
            refused = await client.call_tool(
                "bsee_production_lookup",
                {"lookup_by": "field", "code": "GC478", "first_year": 1990,
                 "last_year": 1990},
                raise_on_error=False,
            )  # fmt: skip
            return name, instructions, tools, answer, refused

    name, instructions, tools, answer, refused = asyncio.run(session())
    (process_log,) = log_file.parent.glob("deckhand-calls.*.log")
    return {
        "name": name,
        "instructions": instructions,
        "tools": tools,
        "answer": answer,
        "refused": refused,
        "log": process_log.read_text(encoding="utf-8"),
    }


def test_stdio_server_offers_the_five_tools(stdio_session):
    assert stdio_session["name"] == "Deckhand Tools"
    assert [tool.name for tool in stdio_session["tools"]] == [
        "sn_fatigue_life",
        "weather_window",
        "cathodic_protection_anode_design",
        "decline_and_eur",
        "bsee_production_lookup",
    ]
    assert NOTICE in stdio_session["instructions"]
    assert "oil, gas and water totals together" in stdio_session["instructions"]


def test_done_when_green_canyon_478_in_2024(stdio_session):
    envelope = stdio_session["answer"].structured_content
    assert envelope["notice"] == NOTICE
    result = envelope["result"]
    assert result["total"] == GC478_2024
    (year,) = result["annual_production"]
    assert year["months_covered"] == 12
    (source,) = result["source"]["files"]
    assert source["source_url"].endswith("/ogora2024delimit.zip")
    assert re.fullmatch(r"\d{4}-\d\d-\d\dT\d\d:\d\d:\d\dZ", source["retrieved_utc"])
    assert re.fullmatch(r"[0-9a-f]{7,40}", envelope["code"]["commit"])


def test_done_when_log_shows_key_0_and_status_ok(stdio_session):
    calls = [
        json.loads(line)
        for line in stdio_session["log"].splitlines()
        if '"event": "call"' in line
    ]
    assert [(c["key"], c["tool"], c["status"]) for c in calls] == [
        (0, "bsee_production_lookup", "ok"),
        (0, "bsee_production_lookup", "refused"),
    ]
    assert "GC478" not in stdio_session["log"]  # inputs are never logged


def test_a_refusal_reaches_the_client_as_an_error(stdio_session):
    refused = stdio_session["refused"]
    assert refused.is_error
    assert "Input refused" in refused.content[0].text


# --- The pilot skill ----------------------------------------------------------------


def _front_matter(text: str) -> dict[str, str]:
    match = re.match(r"^---\n(.*?)\n---\n", text, re.DOTALL)
    assert match, "SKILL.md must open with YAML front matter"
    fields = {}
    for line in match.group(1).splitlines():
        key, _, value = line.partition(":")
        fields[key.strip()] = value.strip()
    return fields


def test_skill_follows_the_agent_skills_format():
    text = SKILL.read_text(encoding="utf-8")
    fields = _front_matter(text)
    assert fields["name"] == SKILL.parent.name == "deckhand-tools"
    assert re.fullmatch(r"[a-z0-9-]{1,64}", fields["name"])
    assert 0 < len(fields["description"]) <= 1024
    assert set(fields) == {"name", "description"}


def test_skill_asks_for_the_three_totals_and_the_notice_word_for_word():
    text = SKILL.read_text(encoding="utf-8")
    assert NOTICE in text
    assert "oil (bbl), gas (Mcf) and water (bbl) totals" in text
    assert "retrieval date" in text
