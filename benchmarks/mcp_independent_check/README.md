# Independent MCP check

**20 confirmed, 11 wrong, 1 inconclusive** among 32 tools listed on 19 December 2026.
Eight gave an incorrect decision or refusal at equality. Three others missed unit errors.
[Faults and input review](review.md) · [Results by field](results.csv) · [Captured inputs and selected responses](observations.json)

From the repository root, run the offline replay with Python 3.11 or later.

```sh
python3 -B benchmarks/mcp_independent_check/check.py
```

Replay recomputes the reference values and checks the saved table. A zero exit means the findings reproduce. Add `--strict` to fail on the findings themselves. For a fresh run, set `MCP_URL` to the public Streamable HTTP endpoint and run

```sh
python3 -B benchmarks/mcp_independent_check/check.py --live "$MCP_URL" > fresh.csv
```

Live mode lists tools, then sends one POST per case at up to 150 requests per minute. It exits nonzero for findings, missing previously listed tools or unknown tools. It leaves the capture untouched.

The capture used the connected AceEngineer MCP service at revision `ee5c5ae32c1cd21ff98b58feb0eb8978806d25bd`. Direct shell DNS was unavailable. Two later tools in the website checkout have cases ready but were absent from discovery. No response is inferred for either.

[Reference calculations](cases.py) use the standard library. Each tool has an ordinary case, a limit case and three input checks. Ten extra probes bring the total to 170. Inputs were checked against the website golden and parity fixtures. Confirmation applies only to the fields and conditions tested.

For accepted scale probes, “unit impact” compares the result with the intended input in the correct units. The signed percentage is 100 × (returned − expected) / expected. Blank means zero denominator, missing value or nonnumeric comparison. Tolerances are 1e−8 relative or 1e−10 absolute. Counts, decisions and BSEE volumes must match exactly. The anode mass is rounded to 0.01 kg. The fatigue comparison retains both interpretations described in the review.

Screening result. Verify with a qualified engineer before use.
