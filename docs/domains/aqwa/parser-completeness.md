# AQWA listing parser completeness

Frequency extraction and displacement RAO extraction use structural section
boundaries or end of input. Blank lines and repeated displacement page titles
retain continuation rows. Velocity, acceleration, wave-direction tables and
the existing major-section markers end a displacement span. Heading extraction
uses the parsed displacement records across all displacement sections.
An optional independent frequency count also detects a frequency omitted from
every observed table; observation-only calls retain their existing behavior.

## Revision history

| Revision | Date | Change and reason |
| --- | --- | --- |
| Initial | 2026-10-28 | Remove remaining extent heuristics and reject inconsistent returned grids to prevent silent truncation; refs #2107. |
| Independent count | 2026-11-16 | Reject mismatches against a caller-supplied deck count while preserving observation-only calls; refs #2107. |
| Deck-aware grid | 2026-12-19 | Read declared frequencies and headings from the run's own Deck 6 and reject listed grids that differ; refs #2107. |
| Callers find the deck | 2026-12-20 | The diffraction command line, batch processor and run extractor find and pass the deck and report the check with every result; refs #2107. |

`parse_all` requires each coefficient table's frequency keys to equal the
extracted frequency keys. Displacement keys must equal the Cartesian product
of those frequencies and the observed displacement headings. A mismatch raises
`ValueError` naming the table/grid, missing keys and surplus keys before success
is reported. Membership is compared directly; no rows are padded. Existing
frequency units, numeric row formats, DOF mapping, phases and normalization are
preserved.

The independent hand calculation specified in #2107 uses
`omega_j = (100+j)/1000 rad/s`, `j = 0..255`, headings `[-90, 0, 90]` degrees,
`period = 2*pi/omega_j`, and six amplitude/phase pairs per row. For zero-based
DOF `k`, amplitude is `10*j+k+1` and phase is zero. Decimal frequency strings and
the expected Cartesian key set are constructed before parsing. These ordinal
probes have no physical-result meaning. They check every value at all 768 keys,
including the final yaw amplitude of 2556, beyond the former 50000-character
table cap and with later headings beyond the former 10000-character window.
Those former limits are defect reproduction thresholds from #2107, not limits
on accepted input.

## Verification

| Focused test file | Before: collected / passed / failed / skipped | After: collected / passed / failed / skipped |
| --- | --- | --- |
| `test_aqwa_lis_coefficient_grid.py` | 9 / 9 / 0 / 0 | 9 / 9 / 0 / 0 |
| `test_aqwa_lis_frequency_extraction.py` | 7 / 7 / 0 / 0 | 7 / 7 / 0 / 0 |
| `test_aqwa_rao_table_extent.py` | Initial probes: 17 / 0 / 17 / 0 | 22 / 22 / 0 / 0 |

Counts are from the focused parser tests. Optional shipped-listing skips:
none; both listings were available. The initial probes failed before parser
changes. Additional boundary and membership probes were then added. Missing RAO
rows, surplus RAO frequencies, missing/surplus coefficient frequencies and an
equal-size substituted coefficient grid all raise table/grid diagnostics;
complete controls pass. End-of-input, repeated page-title, multiple
displacement-section, explicit next-section and adjacent velocity/acceleration
variants pass.

For the initial structural-boundary revision, normal collection could not start
because the test configuration imports dependencies outside this parser. A temporary isolated
harness loads the parser directly, rejects licensed API imports and runs every
test in the three focused files without unrelated package initializers or test
configuration. This establishes parser behavior, not full-package integration.

### Independent declaration checks

`AQWALISParser.parse_all(*, expected_frequency_count=None)` accepts an optional
positive integer from an independent input deck declaration. Booleans,
non-integers, zero and negative counts raise `ValueError` identifying the
declaration before table extraction. A count mismatch raises `ValueError` with
expected and observed counts before a result is returned. Existing cross-table
membership checks still apply, and no partial result or padding is returned.

For a synthetic input deck declaring 256 frequencies:

```python
from pathlib import Path
from digitalmodel.hydrodynamics.diffraction.aqwa_lis_parser import AQWALISParser

parser = AQWALISParser(Path("ordinal.LIS"))
result = parser.parse_all(expected_frequency_count=256)
```

The caller must obtain 256 independently from the input deck. Never derive
`expected_frequency_count` from this listing or its parsed rows: doing so cannot
detect a shared omission. No automatic deck interpretation is added here.

Normal repository collection passed for all four focused parser test files,
with pytest caching disabled and temporary output outside the repository.
The three existing files collected 46 cases at the unchanged parser baseline:
44 passed and two skipped because a private listing was unavailable. Before
implementation, the new declaration file collected 15 cases: 14 failed and one
passed. After implementation, the combined suite collected 61 cases: 59 passed
and the same two private-listing cases skipped. The new controls return all
256 frequencies and both 256-entry coefficient tables. Consistent 255-row and
surplus listings fail against independent declarations. Invalid declarations,
the one-frequency boundary, explicit `None`, keyword-only use and the unchanged
no-argument return contract are covered. The existing continuation and absent
heading assertions remain unchanged.

### Deck-aware frequency and heading checks

`parse_aqwa_lis_file(lis, dat_file=deck, structure=1)` reads the `FDRn` block
of the run's own `.DAT` deck with
`digitalmodel.hydrodynamics.aqwa.dat_frequency.read_frequency_grid_file` and
passes its frequencies (rad/s) and directions (degrees) to
`parse_all(expected_frequencies_rad_s=..., expected_headings_deg=...)`.
`AQWAConverter(folder, name, dat_file=deck)` applies the same check to every
listing parse it makes. Without `dat_file` the behavior is unchanged.

Deck 6 cards follow AQWA Reference Manual 2025 R1, sections 10.3 and 10.4
(`HRTZ`, `FREQ`, `PERD`, `DIRN`, with generated ranges). The reader fails
closed on a missing `FDRn` block, an absent structure, an unknown or malformed
card, and a structure that declares no frequency or no direction cards.
`FILE`, `CSTR` and `CPDB` cards point at an external database that is not
followed, so a deck using only those raises rather than skipping the check.

Each declared frequency must match one listed frequency within 0.0005 rad/s,
half a unit of the listing's printed 0.001 rad/s place, and the counts must
agree. The set of listed RAO headings must equal the declared directions within
0.005 degrees, half a unit of the printed 0.01 degree place. Both resolutions
are those of the shipped `examples/03_dat/001_ship_raos/001_SHIP_RAOS.LIS`.
A mismatch raises `ValueError` listing the values declared but not listed and
listed but not declared. This now detects a frequency absent from every table,
an equal-sized substituted frequency grid and an entire missing heading group.

The shipped `001_ship_raos.dat` and `001_SHIP_RAOS.LIS` pair (8 `HRTZ`
frequencies, 9 directions from -180 to 180 degrees by 45) passes the check.
`tests/hydrodynamics/diffraction/test_aqwa_deck_declared_grid.py` covers that
pair and synthetic deck and listing pairs: a matching grid, an `END` carried on
the last data card, an omitted frequency, a substituted frequency, a missing
and a surplus heading, printed rounding at and beyond the tolerances, invalid
declarations, the deck reader's failure modes and the converter path.

### Callers find the deck

`digitalmodel.hydrodynamics.diffraction.aqwa_deck_check` finds the deck of a
listing and reports the comparison as `deck_check` with every parse:
`status`, `deck`, `reason`, and the declared and listed frequency and heading
counts. A mismatch raises `ValueError`; it is never a status.

| Status | Meaning |
| --- | --- |
| `checked` | Listed frequencies and headings equal the Deck 6 declaration. |
| `frequencies checked` | Listed frequencies equal the declaration; headings were not compared. |
| `not checked against the deck` | No comparison was made; `reason` names why. |

The deck is the `.dat` file beside the listing with the same stem, compared
without case (`001_SHIP_RAOS.LIS` finds `001_ship_raos.dat`). Two decks that
differ only in case raise. The callers use it as follows:

| Caller | Deck used | Result carries |
| --- | --- | --- |
| `diffraction convert-aqwa`, `diffraction compare` | `--deck PATH`, else the deck beside the listing | a status line; the result notes |
| `BatchProcessor` (`diffraction batch`) | `dat_file` of the configuration, else the deck beside the listing | `BatchResult.deck_check`, in the exported report; status `warning` unless `checked` |
| `AQWAResultExtractor` | the run's recorded `input_file` (`.dat`), else the deck beside the listing | `AQWAExtractionResult.deck_check`; a recorded deck that is missing fails extraction |
| `AQWAConverter(find_deck=True)` | the deck beside the listing | `converter.deck_check`; the result notes and source files |

A deck named by the caller (`--deck`, `dat_file`) is compared strictly, as in
`parse_aqwa_lis_file(dat_file=...)`: every limit below raises. A deck that was
found, or recorded by the runner, is compared under these limits:

| Deck | Status | Why |
| --- | --- | --- |
| More than one structure (`ELMn` or `FDRn` headers, or Deck 1 `STRC` cards) | `not checked against the deck` | The listing parser reads one table per quantity and does not attribute it to a structure. |
| `SYMX` or `SYMY` option (columns 7-10) | `frequencies checked` | The listed heading set under a symmetry option has not been checked against a real listing. |
| Structure grid only in `FILE`/`CSTR`/`CPDB` | `not checked against the deck` | The external database is not read. |
| No deck found | `not checked against the deck` | Nothing to compare. |

`tests/hydrodynamics/diffraction/test_aqwa_deck_check.py` covers each status
and each caller with a hand-counted listing of 3 frequencies and 2 headings
(3 added-mass, 3 damping and 6 RAO rows): a matching deck, a deck with 4
frequencies, a deck with 3 headings, symmetric, two-structure and
external-database decks, a malformed deck, and the shipped `001_ship_raos`
pair (8 frequencies, 9 headings), which is `checked`.

## Open completeness contract

An absent entire heading group cannot be inferred from observed headings.
Likewise, a frequency absent from all returned tables cannot be inferred from
their agreement. The optional count detects a count mismatch only when a caller
supplies an independent declaration; omitted or `None` declarations check
internal consistency only. Equal-sized substituted frequency grids cannot be
detected by a count alone; the deck-aware check above detects them when a
caller supplies `dat_file` or a deck is found beside the listing. A listing
with no deck checks internal consistency only and is reported as `not checked
against the deck`. Headings of runs with symmetry options and every table of
multi-structure runs are reported, not compared: no listing of either layout
has been checked against its deck. Duplicate-key semantics and
unsupported listing layouts are not qualified by these probes. No licensed
solver was imported or invoked, no solver accuracy checks were performed, and no hydrodynamic accuracy
qualification is claimed.
