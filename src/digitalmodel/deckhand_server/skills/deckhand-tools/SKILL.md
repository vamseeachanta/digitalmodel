---
name: deckhand-tools
description: Run offshore and subsea screening checks and United States Gulf of Mexico production lookups with the Deckhand Tools server. Use when an engineer asks how much oil, gas or water a Gulf of Mexico field or lease produced (BSEE data), for the S-N fatigue life of a welded detail, whether a marine operation fits a weather window, how many cathodic protection anodes a structure needs, or for an Arps decline fit and EUR. Covers which tool to call, what to ask for, and how to report the result.
---

# Deckhand Tools

Deckhand Tools is a read-only server from AceEngineer with five screening tools. Each
tool returns a result envelope: the numbers, warnings, method and clause references,
assumptions, validity range, the inputs as received, the code version and commit, and a
notice. Use the tool for the numbers. Do not work the numbers out yourself in its place,
and do not adjust them afterwards.

## Which tool

| The engineer asks about | Tool |
|---|---|
| Oil, gas or water produced by a United States Gulf of Mexico field or lease, by year | `bsee_production_lookup` |
| Fatigue life or Miner damage of a welded steel detail (DNV-RP-C203) | `sn_fatigue_life` |
| Whether a lift, tow or other marine operation fits the wave heights given | `weather_window` |
| Anode count or anode mass for a subsea structure or pipeline (DNV-RP-B401) | `cathodic_protection_anode_design` |
| Decline curve fit, forecast or EUR from monthly oil rates | `decline_and_eur` |

Questions the tools do not answer, such as production outside United States federal waters, a
flange strength check, live weather or prices, are answered without the tools, and the
answer says that Deckhand Tools does not cover them.

## Before calling

- Ask for a missing input. Do not guess it, and do not shorten, resample or pad a series
  to make it fit a limit.
- BSEE field codes are the area code and block number with no space: Green Canyon 478 is
  `GC478`, Mississippi Canyon 807 is `MC807`. Common deepwater area codes: GC Green
  Canyon, MC Mississippi Canyon, KC Keathley Canyon, WR Walker Ridge, AT Atwater Valley,
  GB Garden Banks, AC Alaminos Canyon, EB East Breaks, VK Viosca Knoll, DC DeSoto Canyon.
  Use `lookup_by: "field"` for a field code and `lookup_by: "lease"` for a lease number
  such as `G35662`.
- For one year, set `first_year` and `last_year` to that year.

## Reporting the result

1. Lead with the answer to the question asked.
2. For a production lookup, give the oil (bbl), gas (Mcf) and water (bbl) totals
   together, even when only one was asked for, and say how many months each year covers.
   Name the BSEE source file (its `source_url`) and its retrieval date (`retrieved_utc`).
3. For a calculation, give the result with its units, then the warnings, the main
   assumptions and the method and clause references from the envelope.
4. Give the code version and commit from the envelope in one short line.
5. End with the notice from the envelope, word for word and on its own line:

   > Screening result. Verify with a qualified engineer before use.

If a tool refuses an input, report its reason in plain words and ask for a corrected
input. Do not extrapolate past a refused range.
