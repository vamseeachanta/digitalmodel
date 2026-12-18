# Weather-Window (Workability) Screening

Screens a marine operation against a metocean Hs record to answer: **what fraction of the time can the operation run, and is there a continuous window long enough to complete it?**

A weather window is a continuous spell where the significant wave height is at or below the operational limit (`hs_limit_m`). The workflow runs a persistence analysis (reusing the tested `digitalmodel.orcaflex.weather_window.analyse_persistence`) and reports:

- **workability** — the fraction of record hours in windows long enough for the operation;
- **window durations** — mean / p10 / p90 / longest continuous window;
- **window fit** — whether any window is long enough for the operation's `required_duration_hours`, and how many such viable windows occur.

The screen **passes** when at least one weather window is long enough for the operation (and, if given, the workability meets `required_workability_pct`); otherwise `screening_status: fail`.

In the 7-day example, Hs is at or below 2.0 m for 73% of the record. The longest window lasts 36 h, so workability for a continuous 48 h operation is 0% and the screen fails. Use `calm_hours_pct` to report all calm hours regardless of duration.

Run with `uv run python -m digitalmodel examples/workflows/weather-window/input.yml`.

Reference: DNV-OS-H101 / DNV-ST-N001 (Marine Operations); DNV-RP-H103; Noble Denton 0027/ND; API RP 2MET.
