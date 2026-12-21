# Article outline: Open-source metocean statistics: what to adopt and what to check

Status: outline, not published. Report style. Sources:
[evaluation](../../domains/metocean/metocean-stats-evaluation.md),
[adoption](../../domains/metocean/metocean-stats-adoption.md),
[issue texts](../../domains/metocean/metocean-stats-issue-texts.md),
[procedure](../../standards/open-source-library-evaluation.md),
and the notes in `docs/domains/metocean/` (return period, wait on weather,
statistics).

## Answer (opening paragraph)

MET Norway's metocean-stats (MIT) covers annual-maxima, peaks-over-threshold
and joint Hs-Tp statistics and staged weather windows, and on public records it
matches independent implementations to within 0.2 %. It is worth adopting. It
is not worth adopting unchecked: three defects in its legacy functions change
results silently, and the method choice moves a 100-year Hs by 19 %, far more
than any implementation difference.

## 1. Why use an open library for design statistics

- Return levels and waiting times feed design and cost; reproducibility matters
  more than novelty.
- A maintained, tested, permissively licensed library removes duplicate code
  and makes results checkable by others.
- What "checked" means: same input, independent comparator, stated tolerance.

## 2. What metocean-stats covers

- Table: area, entry point, method (condensed from evaluation Table 1).
- Maturity: releases, tests, dependencies, the numpy 2 requirement of 1.3.0.

## 3. Benchmark cases

- NORA10 test record (3-hourly, 22 years) and NDBC 44025 (hourly, 2014 to 2023).
- Data handling: gap filling, month screening, inclusive limits.

## 4. Extremes: results

- Table: 50- and 100-year Hs by method (AM GEV, AM Gumbel MLE and MoM, POT
  GPD, POT Weibull, POT exponential, IDM Weibull).
- Finding 1: implementations agree (GEV 0.0 %, block definition 0.15 %).
- Finding 2: method choice spans 12.8 to 15.2 m at 100 years (19 %).
- Finding 3: a Gumbel fitted to all records instead of annual maxima reads `T`
  as a record count and gives about half the 50-year value. Generic warning,
  with the reproducer.
- Figure: return-level plot, all methods on one axis, with the GEV CI band.

## 5. Weather windows: results

- Definition: waiting time from a random start to the next unbroken window of
  the operation length; inclusive against strict limits.
- Table: replay against the `(1/operability - 1) * D` formula: 49 to 75 % low.
- Why: storm clustering; the formula has no persistence input. Two synthetic
  climates with equal operability and different storm lengths (6.3 against
  14.8 h waiting, formula 6.0 h for both).
- Figure: waiting-time distribution by start month, replay against formula.

## 6. What to check before adopting

- Checklist from the procedure: benchmark, licence, maintenance, dependency
  pins, silent defaults (T = 1 substituted by 1.6, hard-coded attributes,
  step and hour units in legacy windows).
- The three upstream issues, summarised, with their status (to be filed).

## 7. Adopt, keep or retire: the decision table

- Condensed decision table (adoption note Table 2): which in-house functions
  now call the library, which stay and why, which are deprecated.
- The adapter pattern in five lines.

## 8. Conclusions

- Adopt the library for EVA and, once on 1.3.0, for weather windows.
- State the method and the limit convention with every number.
- Replace the operability formula with a replay whenever a time series exists.
- Contribute fixes upstream.

## References (to be completed with access dates)

- metocean-stats repository and documentation (MET Norway).
- NORA10 hindcast description; NOAA NDBC standard meteorological data.
- Coles, An Introduction to Statistical Modeling of Extreme Values.
- NIST/SEMATECH e-Handbook, section 1.3.6.6.16 (Gumbel).
- DNV-RP-C205 and DNV-ST-N001 (weather windows and operations).

## Open items before drafting

- Confirm the figures can be regenerated from scripts in the repository, not
  from throwaway environments.
- Recheck numbers against metocean-stats 1.3.0 after the numpy 2 migration.
- Decide whether upstream issue status is reported by number once filed.
