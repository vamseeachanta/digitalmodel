# Deckhand server

Deckhand is a read-only [MCP](https://modelcontextprotocol.io/) server. It lets an
assistant such as Claude run five engineering screening tools from this library.
Every result carries the notice "Screening result. Verify with a qualified engineer
before use."

This folder is the server code for a private pilot. It contains no deployment, tunnel,
account or sign-in.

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
- **Decline.** Hyperbolic decline is not offered.
  `ProductionForecast.arps_decline_analysis` returns fixed guesses for it instead of a
  fit. For harmonic decline that function returns a fixed r-squared of 0.8, so the tool
  reports no r-squared.
- **Fatigue.** Tubular joints are not covered. Bins below 1e4 allowable cycles are
  refused; bins below 1e5 carry a warning.
- **BSEE data.** The table covers 2005 to September 2026, retrieved on 25 November 2026.
  There is no live query and no synthetic fallback.

## Run it locally

From the repository root, with the project's dependencies installed. No extra package is
needed: `fastmcp` is a project dependency and brings the web server.

Linux or macOS:

```bash
export PYTHONPATH=src
export DECKHAND_PATH_TOKEN="$(python -m digitalmodel.deckhand_server --new-token)"
export DECKHAND_BUILD_COMMIT="$(git rev-parse HEAD)"
echo "http://127.0.0.1:8765/$DECKHAND_PATH_TOKEN/mcp"
python -m digitalmodel.deckhand_server
```

PowerShell:

```powershell
$env:PYTHONPATH = "src"
$env:DECKHAND_PATH_TOKEN = python -m digitalmodel.deckhand_server --new-token
$env:DECKHAND_BUILD_COMMIT = git rev-parse HEAD
"http://127.0.0.1:8765/$env:DECKHAND_PATH_TOKEN/mcp"
python -m digitalmodel.deckhand_server
```

The server does not start without both variables. It listens on `127.0.0.1:8765`;
`--host` and `--port` change that. Stop it with Ctrl+C.

To try it from Claude Code on the same machine, use the address printed above:

```bash
claude mcp add --transport http deckhand "http://127.0.0.1:8765/<token>/mcp"
```

Or from Python:

```python
import asyncio
from fastmcp import Client


async def main():
    async with Client("http://127.0.0.1:8765/<token>/mcp") as client:
        answer = await client.call_tool(
            "bsee_production_lookup",
            {"lookup_by": "field", "code": "GC478", "first_year": 2023, "last_year": 2024},
        )
        print(answer.structured_content["result"]["total"])


asyncio.run(main())
```

## Run the tests

```bash
PYTHONPATH=src python -m pytest tests/deckhand_server
```

## How it is kept read-only and small

- **No write, shell or network access.** The server offers no tool that takes a path, a
  command or an address. `tests/deckhand_server/test_read_only.py` checks the source, and
  checks that running each tool opens no file, process or socket. This is a property of
  the code, not a sandbox: the container and its firewall rule still have to isolate it.
- **Inputs.** Every number has bounds and every code is from a list or a pattern. Unknown
  fields, text in place of numbers, NaN and infinity are refused. Nothing is clipped.
- **One secret path.** The server answers only on `/<DECKHAND_PATH_TOKEN>/mcp` and returns
  404 elsewhere. Anyone who has the full address can call the tools, so treat it as a
  password.
- **Transport.** Stateless Streamable HTTP with plain JSON replies. GET returns 405.
- **Logs.** One JSON line per call on standard error: time, tool, input hash, duration and
  status. Inputs, library messages and the path are not logged. The server writes no
  file; the container runtime keeps and rotates the log. A hash does not hide an input
  that is easy to guess, such as a field code.

| Variable | Default | Meaning |
|---|---|---|
| `DECKHAND_CALLS_PER_MINUTE` | 60 | Tool calls in any 60 s, all users together |
| `DECKHAND_MAX_CONCURRENT_CALLS` | 4 | Calculations at the same time |
| `DECKHAND_MAX_QUEUED_CALLS` | 8 | Calls that may wait for a slot |
| `DECKHAND_QUEUE_WAIT_S` | 5 | Longest wait for a slot |
| `DECKHAND_CALL_TIMEOUT_S` | 60 | Longest calculation; 60 is also the maximum |
| `DECKHAND_HTTP_REQUESTS_PER_MINUTE` | 600 | Requests on the secret path in any 60 s |
| `DECKHAND_MAX_HTTP_CONNECTIONS` | 64 | Open connections |
| `DECKHAND_MAX_BODY_BYTES` | 65536 | Largest request |
| `DECKHAND_BODY_TIMEOUT_S` | 10 | Longest wait for a request body |

Table 2. Ceilings. They are global because callers are anonymous, and they hold for one
server process: run one process only.

## Refresh the BSEE data

Download BSEE's OGOR-A annual files with a `manifest.json` (name, source_url, sha256,
downloaded_utc), then run:

```bash
python scripts/deckhand/build_bsee_annual.py --source <folder>
```

The script stops if a file does not match its recorded sha256.
