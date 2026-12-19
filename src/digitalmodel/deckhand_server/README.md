# Deckhand Tools

Deckhand Tools is a read-only [MCP](https://modelcontextprotocol.io/) server with five
engineering screening tools from this library, plus one skill that tells the assistant
how to use the results. Every result carries the notice "Screening result. Verify with a
qualified engineer before use."

The server runs **locally as a stdio child process**. Claude
Code, Claude Desktop and Codex each start it themselves as a child process and talk to it
over standard input and output. Nothing listens on a port. There is no public address,
tunnel or server credential.

**When a public HTTPS endpoint would be needed.** Only the web surfaces need one. A
custom connector in Claude on the web (claude.ai) is called from Anthropic's cloud, and a
custom MCP server in ChatGPT on the web is called from OpenAI's cloud. Neither can start
a process on the engineer's machine, so both need a server reachable over the internet
by HTTPS. Web connectors are outside this pilot. If they are wanted later (testers who will
not install anything, or a directory listing), `--transport http` below keeps the
stateless HTTP server of the 10 Dec build. It would then need a host with a stable
address; hosting is outside this pilot.

## Tools

| Tool | Answers | Existing code it calls |
|---|---|---|
| `sn_fatigue_life` | Miner damage, life, PASS or FAIL and curve parameters for a welded detail (DNV-RP-C203) | `fatigue.weld_fatigue_quickcheck.weld_fatigue_quickcheck` |
| `weather_window` | Calm windows, workability, PASS or FAIL for an Hs series of up to 300 points | `weather_window.workflow.assess_weather_window` |
| `cathodic_protection_anode_design` | Current demand, anode mass and anode count (DNV-RP-B401) | `cathodic_protection.anode_sizing.design_cp_system`, with capacity and driving voltage from `b401_tables` |
| `decline_and_eur` | Arps parameters, forecast and EUR from monthly oil rates | `marine_ops.reservoir.modeling.ProductionForecast.arps_decline_analysis` and `production_engineering.marginal_well_economics.monthly_rate` |
| `bsee_production_lookup` | Annual oil, gas and water by field or lease, with source file and retrieval date | Table in `data/`, read by `bsee.load_table` |

Table 1. The five tools. Code paths are relative to `digitalmodel`.

Limits worth knowing before relying on a tool:

- **Flanges.** `cathodic_protection_anode_design` takes `component: "flange"`. The user
  supplies the exposed area of both flanges and their bolting; the tool calculates no
  flange geometry. It does not check flange strength, bolt load or leak tightness.
- **Anode geometry.** Depleted anode geometry follows the library, which applies
  DNV-RP-B401 (October 2010, amended April 2011) Sec. 7.9.3 to 7.9.6 for every
  edition: 0.9 L for stand-off and long flush anodes, a semi-cylinder for a long
  flush anode, and the initial footprint for a short flush anode. The clause numbers
  of the 2017 and 2021 editions were not checked. Stand-off inputs requiring a
  proximity correction are refused; the tool does not silently return an
  uncorrected result.
- **Decline.** Hyperbolic decline is not offered.
  `ProductionForecast.arps_decline_analysis` returns fixed guesses for it instead of a
  fit. For harmonic decline that function returns a fixed r-squared of 0.8, so the tool
  reports no r-squared.
- **Fatigue.** Tubular joints are not covered. Bins below 1e4 allowable cycles are
  refused, as are bins where the B1 curve gives fewer cycles than the detail class;
  bins below 1e5 carry a warning.
- **BSEE data.** The table covers 2005 to September 2026, retrieved on 25 November 2026.
  There is no live query and no synthetic fallback.

The skill is `skills/deckhand-tools/SKILL.md`, in the open Agent Skills format that
Claude and Codex both read. It says which tool answers which question, asks for missing
inputs instead of guessing, and asks for the oil, gas and water totals together, the BSEE
file and retrieval date, and the notice word for word.

## Run steps

FastMCP is constrained to `>=2.12.4,<2.13`. The server uses private FastMCP
handlers to log schema-invalid calls; FastMCP 2.14.7 lacks the required handler
and fails at start-up. Compatibility with later minor versions is not established.

All commands run from the repository root. Steps 1 and 2 are done once per checkout.

**1. Install the project into its own `.venv`.** Nothing is installed globally. Use
Python 3.12: on 3.14 the locked Pillow has no wheel and the install fails.

```bash
uv sync --frozen --python 3.12
```

**2. Check the server and warm the import cache.** The first import of a fresh `.venv`
compiles the library and took about 110 s on the build machine; later starts take 5 to
8 s. Run this once so the first client start does not time out.

```bash
.venv/Scripts/python -m digitalmodel.deckhand_server --check     # Windows
.venv/bin/python -m digitalmodel.deckhand_server --check         # Linux, macOS
```

It prints the server name, the five tools, the commit and the tester key, and exits.

**3. Add the server to each client.** The script prints the snippet with this
checkout's absolute paths filled in. It changes no setting itself.

```bash
.venv/Scripts/python scripts/deckhand/client_config.py claude-code
.venv/Scripts/python scripts/deckhand/client_config.py claude-desktop
.venv/Scripts/python scripts/deckhand/client_config.py codex
```

| Client | Where the server goes | Where the skill goes |
|---|---|---|
| Claude Code | `claude mcp add deckhand-tools --scope user -e ... -- <python> -m digitalmodel.deckhand_server` (printed in full), or a one-session `--mcp-config` file | copy `skills/deckhand-tools` to `~/.claude/skills/` |
| Claude Desktop | Settings > Developer > Edit Config: merge the printed block into `mcpServers`, then restart the app | `client_config.py skill-zip --out deckhand-tools-skill.zip`, then Settings > Capabilities > Skills > Upload (code execution on) |
| Codex CLI, IDE extension, ChatGPT desktop app | the printed `[mcp_servers.deckhand-tools]` table in `~/.codex/config.toml`, or the printed `codex mcp add` command; all three share this file | copy `skills/deckhand-tools` to `~/.codex/skills/` |

Table 2. Where each client takes the server and the skill.

On Windows the Claude Code and Codex snippets look like this (paths differ per machine):

```json
{
  "mcpServers": {
    "deckhand-tools": {
      "type": "stdio",
      "command": "C:\\work\\digitalmodel\\.venv\\Scripts\\python.exe",
      "args": ["-m", "digitalmodel.deckhand_server"],
      "env": {
        "DECKHAND_TESTER_KEY": "0",
        "DECKHAND_LOG_FILE": "C:\\work\\digitalmodel\\deckhand-calls.log",
        "PYTHONUTF8": "1"
      }
    }
  }
}
```

```toml
[mcp_servers.deckhand-tools]
command = 'C:\work\digitalmodel\.venv\Scripts\python.exe'
args = ["-m", "digitalmodel.deckhand_server"]
env = { DECKHAND_TESTER_KEY = '0', DECKHAND_LOG_FILE = 'C:\work\digitalmodel\deckhand-calls.log', PYTHONUTF8 = '1' }
startup_timeout_sec = 60
tool_timeout_sec = 120
```

**4. Ask the pilot question** in a new chat that does not name Deckhand:
"How much oil did Green Canyon 478 produce in 2024?"

The server needs no other setting. The commit each result reports is read from this
checkout's git files; `DECKHAND_BUILD_COMMIT` overrides it.

| Variable | Default | Meaning |
|---|---|---|
| `DECKHAND_TESTER_KEY` | 0 | Number written with every call in the log: 0 for internal tests, 1 to 5 for the pilot testers |
| `DECKHAND_LOG_FILE` | none | Base path for per-process logs. For example, `calls.log` produces `calls.<pid>.log`. The folder must exist |
| `DECKHAND_LOG_MAX_BYTES` | 1000000 | Each process rotates its log at this size and keeps two old files |
| `DECKHAND_BUILD_COMMIT` | from git | Commit reported in every result |
| `DECKHAND_CALLS_PER_MINUTE` | 60 | Tool calls in any 60 s |
| `DECKHAND_MAX_CONCURRENT_CALLS` | 4 | Calculations at the same time |
| `DECKHAND_MAX_QUEUED_CALLS` | 8 | Calls that may wait for a slot |
| `DECKHAND_QUEUE_WAIT_S` | 5 | Longest wait for a slot |
| `DECKHAND_CALL_TIMEOUT_S` | 60 | Longest calculation; 60 is also the maximum |

Table 3. Settings of the stdio server.

## Done-when tests

The local stdio acceptance criteria are:

1. Three runs of the question, each in a new chat that does not name Deckhand, in each of
   Claude Code or Claude Desktop, and in Codex, with local MCP access available.
2. Every run calls `bsee_production_lookup`.
3. Every answer gives the three 2024 totals for 12 months: **10,010,908 bbl oil,
   6,516,887 Mcf gas and 693,499 bbl water**, names the BSEE file (`ogora2024delimit.zip`)
   and its retrieval date (25 Nov 2026), and shows the notice word for word.
4. The call log shows those calls under key 0 with status `ok`.
5. Nothing is pushed and nothing is spent. The ChatGPT desktop app result is recorded but
   does not decide the pass.

**Automated, no assistant involved.** This starts the server over stdio exactly as a
client does and checks points 2 to 4 for the server side:

```bash
.venv/Scripts/python -m pytest tests/deckhand_server -p no:randomly
```

`test_stdio.py::test_done_when_green_canyon_478_in_2024` and
`test_done_when_log_shows_key_0_and_status_ok` are the two done-when checks.

**With the assistants, from the command line, without changing any client setting.**
Write a one-session config, then run each line three times:

```bash
.venv/Scripts/python scripts/deckhand/client_config.py mcp-json --out deckhand-tools.mcp.json

claude -p "How much oil did Green Canyon 478 produce in 2024?" \
  --mcp-config deckhand-tools.mcp.json --strict-mcp-config \
  --allowedTools mcp__deckhand-tools__bsee_production_lookup

codex exec --ephemeral --skip-git-repo-check -s read-only \
  -c "mcp_servers.deckhand-tools.command='<repo>/.venv/Scripts/python.exe'" \
  -c 'mcp_servers.deckhand-tools.args=["-m","digitalmodel.deckhand_server"]' \
  -c "mcp_servers.deckhand-tools.env={DECKHAND_TESTER_KEY='0',DECKHAND_LOG_FILE='<repo>/deckhand-calls.log'}" \
  -c 'mcp_servers.deckhand-tools.startup_timeout_sec=60' \
  "How much oil did Green Canyon 478 produce in 2024?"
```

For the skill to load in these runs, run them from a folder that holds
`.claude/skills/deckhand-tools` (Claude Code) or `.agents/skills/deckhand-tools` (Codex).
Then read the log:

```bash
grep '"event": "call"' deckhand-calls.*.log*
```

**In the apps.** After step 3, ask the question in three new chats in Claude Desktop and
in the ChatGPT desktop app (Codex), and read the same log.

## Testers

With the stdio server each tester runs it on their own machine: a clone of this branch,
steps 1 to 3, and their own key (`client_config.py claude-desktop --key 3`). A local
server uses local MCP access; client eligibility is not established by these tests.
Testers who should not install anything need the public endpoint above, which is
out of the pilot.

## How it is kept read-only and small

- **No write, shell or network access.** The server offers no tool that takes a path, a
  command or an address. `tests/deckhand_server/test_read_only.py` checks the source, and
  checks that running each tool opens no file, process or socket. The only file the
  server writes is the optional call log.
- **Inputs.** Every number has bounds and every code is from a list or a pattern. Unknown
  fields, text in place of numbers, NaN and infinity are refused. Nothing is clipped.
- **Protocol stream.** The real standard output carries only the protocol; anything a
  library prints goes to standard error.
- **Logs.** One JSON line per call: time, tester key, tool, input hash, duration and
  status. Inputs, library messages and paths are not logged. A hash does not hide an
  input that is easy to guess, such as a field code.
- **Ceilings.** Calls per minute, concurrent calls, queue and call time are capped for the
  one process, as in Table 3.

## HTTP server (not used by the pilot)

`--transport http` runs the stateless Streamable HTTP server of the 10 Dec build, with
plain JSON replies, on one secret path. It is kept for a later public endpoint.

```bash
export DECKHAND_PATH_TOKEN="$(python -m digitalmodel.deckhand_server --new-token)"
export DECKHAND_BUILD_COMMIT="$(git rev-parse HEAD)"
.venv/bin/python -m digitalmodel.deckhand_server --transport http   # 127.0.0.1:8765
```

It answers only on `/<DECKHAND_PATH_TOKEN>/mcp` and returns 404 elsewhere; GET returns
405. Its extra ceilings are `DECKHAND_HTTP_REQUESTS_PER_MINUTE` (600),
`DECKHAND_MAX_HTTP_CONNECTIONS` (64), `DECKHAND_MAX_BODY_BYTES` (65536) and
`DECKHAND_BODY_TIMEOUT_S` (10).

## Refresh the BSEE data

Download BSEE's OGOR-A annual files with a `manifest.json` (name, source_url, sha256,
downloaded_utc), then run:

```bash
python scripts/deckhand/build_bsee_annual.py --source <folder>
```

The script stops if a file does not match its recorded sha256.
