# Weather-Window (Workability) Screening

Screens a marine operation against a metocean Hs record to answer: **what fraction of the time can the operation run, and is there a continuous window long enough to complete it?**

A weather window is a continuous spell where the significant wave height is at or below the operational limit (`hs_limit_m`). The workflow runs a persistence analysis (reusing the tested `digitalmodel.orcaflex.weather_window.analyse_persistence`) and reports:

- **workability** (`workability_pct`) — the percentage of record hours inside windows at least as long as the operation's `required_duration_hours` (usable windows only);
- **calm hours** (`calm_hours_pct`) — the percentage of record hours with `Hs ≤ hs_limit`, whatever the window length;
- **window durations** — mean / p10 / p90 / longest continuous window;
- **window fit** — whether any window is long enough for the operation's `required_duration_hours`, and how many such viable windows occur.

The screen **passes** when at least one weather window is long enough for the operation (and, if given, `workability_pct` meets `required_workability_pct`); otherwise `screening_status: fail`. The target is judged on usable-window workability, not on calm hours, so a record with many short calm spells cannot pass a workability target it cannot use. Window fit and both percentages use unrounded window durations. The result's `workability_basis` field states these definitions.

The example screens a 48 h operation (Hs limit 2.0 m) against an illustrative 7-day record: calm hours are 73 %, but the longest continuous window is only 36 h, so workability for the 48 h operation is 0 % → `fail` on both window fit and the 50 % workability target (split the operation, use a vessel that can suspend, or wait for a calmer period).

Run with `uv run python -m digitalmodel examples/workflows/weather-window/input.yml`.

Reference: DNV-OS-H101 / DNV-ST-N001 (Marine Operations); DNV-RP-H103; Noble Denton 0027/ND; API RP 2MET.
