# Public vessel specification reference

This document describes only the `vessel_specs_*` files.
Refs [issue 1773](https://github.com/vamseeachanta/digitalmodel/issues/1773).
The arrays in `assets/data/` cover 36 heavy-lift vessels and 18 pipelay vessels
and barges. Operators, surveys and public reports describe different years and
configurations. These historical references support GTM demonstrations only.
Check the source edition before comparing vessels. The arrays do not establish
current availability, class status or safe operating limits. Existing GTM
class data and scripts remain unchanged.

## Fields and units

Every schema property documents its meaning and unit with `description` and
`x-unit`. All listed fields are required; an unknown technical value is `null`.
The schemas forbid undeclared fields. The readback notes below explain
unit conversions and rounding.

| Field                                    | Unit                | Meaning                                                                                      |
| ---------------------------------------- | ------------------- | -------------------------------------------------------------------------------------------- |
| `vessel_name`                            | dimensionless       | Publicly marketed vessel name                                                                |
| `owner`                                  | dimensionless       | Fleet owner/operator brand on the source, not legal ownership certification                  |
| `source_url`                             | dimensionless       | Primary retrieved public HTTPS source                                                        |
| `retrieved_utc`                          | UTC                 | RFC3339 retrieval instant of that primary source                                             |
| `field_sources`                          | dimensionless       | Map of every non-null fact field to a retrieved manifest URL                                 |
| `dp_class`                               | dimensionless       | Normalised IMO equipment-class vocabulary: DP-1, DP-2, DP-3 or null                          |
| `dp_notation_source`                     | dimensionless       | Normalised class and printed page locator or null; source link in `field_sources`            |
| `crane_capacity_tonnes`                  | metric tonnes       | Headline crane lifting capacity, with the stated basis; not topsides-lifting-system capacity |
| `crane_capacity_basis`                   | dimensionless       | `combined` vessel crane capacity or `individual` crane capacity                              |
| `deck_area_m2`                           | square metres       | Published usable deck area, never hull length multiplied by breadth                          |
| `bollard_pull_tonnes`                    | metric tonnes-force | Published bollard pull                                                                       |
| `lay_methods`                            | dimensionless       | Explicitly stated S-lay/J-lay/reel-lay methods; unknown is null                              |
| `tensioner_capacity_tonnes`              | metric tonnes-force | Published total installed capacity; optional tensioners excluded                             |
| `max_pipe_diameter_inches`               | inches              | Maximum outside diameter in the published equipment range                                    |
| `water_depth_min_m`, `water_depth_max_m` | metres              | Explicit operating bounds for the stated methods; not vessel draught or achieved records     |
| `record_water_depth_m`                   | metres              | Achieved pipelay record, kept separate from operating limits                                 |

Table 1. Schema field meanings; technical fields apply only to their respective dataset.

## Source readback and provenance

`vessel_specs_provenance.json` records 55 documents across four collections
on 2026-10-11, 2026-11-14, 2026-12-18 and 2026-12-21 UTC. They include 9 fleet
pages, 33 PDFs and 13 robots policies. Each record includes the URL, UTC retrieval
time, SHA-256 digest, size, source vintage and terms. Only extracted facts
and source links are included. No reuse licence is assumed.

The first two collections used one connection, a descriptive User-Agent,
a 30-second timeout, one retry maximum and a three-second same-site pause.
The initial two robots policies
allowed the requested pages. No site refused access on 2026-10-11.
The 2026-11-14 UTC batch retained three further robots policies allowing the selected
URLs; three access stops are recorded below. Two policies advertise crawl delays:

- Jan De Nul: 10 seconds advertised; 4.221, 3.909 seconds between consecutive
  manifest retrieval instants (robots policy, fleet page, specification sheet).
- DEME: 30 seconds advertised; 3.948, 3.666 seconds between consecutive
  manifest retrieval instants (robots policy, Orion page, Gulliver page).

The November helper applied its fixed three-second same-site pause. The batch
did not meet either advertised crawl delay; robots permission for the URLs does
not establish compliance with those delays. The intervals above describe recorded
observations, not measured request-start spacing.
The November review recorded this requirement.

> Follow-up: `scripts/fetch_vessel_specs.py` must honor advertised crawl delays before further collection.

The December helper now waits for the greater of the configured minimum
and the site's crawl delay for its user agent before each repeat request,
including retries. Until robots.txt is available, the minimum applies.
A malformed or non-integer delay anywhere in the policy stops that site.
The historical retrieval observations are unchanged.

The 18 December readback used the helper's policy and transport functions
sequentially with the documents held in memory. Rechecked Allseas and
Saipem policies and the Pioneering Spirit sheet matched their existing
digests. The manifest keeps the original retrieval for each identical URL.
McDermott and Subsea7 again returned HTTP 403 for robots.txt. Their entries
use independently published surveys, reports and an archived annual filing.
Only sources used for the data and their access policies appear in the manifest.

The committed `scripts/fetch_vessel_specs.py` reads source URLs and human
statements from the manifest and emits the same manifest structure, with new
retrieval observations and a product token and version only in its User-Agent.
Run it once into a new empty directory **outside the checkout**:

```sh
python scripts/fetch_vessel_specs.py "$VESSEL_SOURCE_OUTPUT"
```

Set `VESSEL_SOURCE_OUTPUT` to an external data directory. Numbered `.document`
files correspond to the manifest's source order; PDF text is extracted with
`pdftotext -layout` when installed, otherwise extraction is reported as skipped.
The helper stops a site on robots disallow, HTTP refusal or challenge, without
workarounds; redirects also stop access pending policy review. It refuses
existing output and never overwrites documents. Tests inject an offline
transport; the command is never run by tests. Documents and extracted text
are retained outside Git and shall not be committed to this public repository.
Factual transcription remains a separate readback with a page locator.

| Vessel            | Observed specification                                                                           | Source locator                                                                                                                                                                                          |
| ----------------- | ------------------------------------------------------------------------------------------------ | ------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- |
| Thialf            | 14,200 metric tonnes combined crane lifting capacity                                             | [Heerema fleet page](https://www.heerema.com/heerema-marine-contractors/fleet/thialf), Main data / Lift Capacity; tandem basis in June 2020 sheet, page 2                                               |
| Thialf            | DP-3                                                                                             | [June 2020 operator sheet](https://www.heerema.com/hubfs/HMC%20Equipment%20Folder%20-%20Thialf.pdf), printed page 3                                                                                     |
| Sleipnir          | 20,000 metric tonnes combined; two 10,000-tonne cranes                                           | [Heerema fleet page](https://www.heerema.com/heerema-marine-contractors/fleet/sleipnir), Main data and vessel description                                                                               |
| Solitaire         | 1,050 t tension capacity; 2–60 inches outside diameter; DP-3                                     | [2026 operator sheet](https://www.allseas.com/sites/d10p.allseas.com/files/2026-02/solitaire-vessel-specs-2026_0.pdf), printed page 09                                                                  |
| Solitaire         | S-lay; achieved depth 2,775 m                                                                    | [Operator fleet page](https://www.allseas.com/en/who-we-are/our-fleet/solitaire), Setting the pipelay standard                                                                                          |
| Lorelay           | 165 t installed tension capacity; 2–41 inches outside diameter; DP-3                             | [2026 operator sheet](https://www.allseas.com/sites/d10p.allseas.com/files/2026-02/lorelay-vessel-specs-2026.pdf), printed page 11                                                                      |
| Pioneering Spirit | 2,000 t tension capacity; 6–68 inches outside diameter; DP-3                                     | [2026 operator sheet](https://www.allseas.com/sites/d10p.allseas.com/files/2026-02/pioneering-spirit-vessel-specs-2026.pdf), printed page 08                                                            |
| Pioneering Spirit | S-lay                                                                                            | [Operator fleet page](https://www.allseas.com/en/who-we-are/our-fleet/pioneering-spirit), Unmatched pipelay capacity                                                                                    |
| Les Alizés        | Name and operator                                                                                | [Fleet page](https://www.jandenul.com/fleet/heavy-lift-vessels), Les Alizés entry and site identity                                                                                                     |
| Les Alizés        | Individual crane 5,000 t at 34.7 m radius; deck 9,300 m²; DP-2                                   | [2026 operator sheet](https://www.jandenul.com/sites/default/files/public/Les%20Aliz%C3%A9s%20%28EN%29_2026_0.pdf), PDF page 2 (unnumbered), Technical specifications / Classification and Crane system |
| Orion             | Individual main crane 5,000 ton as labelled; deck 8,000 m²; DP-3; name and operator              | [Fleet page](https://www.deme-group.com/technologies/orion), Facts / Crane, Operational conditions, Power & propulsion; page title and site identity                                                    |
| Gulliver          | Combined tandem crane capacity 4,000 t; name and operator                                        | [Fleet page](https://www.deme-group.com/technologies/gulliver), Facts / Lifting capacity; page title and site identity                                                                                  |
| Castorone         | Maximum pipe diameter 48 inches without coating (60 inches including coating); name and operator | [Fleet page](https://www.saipem.com/en/solutions-energy-transition/fleet-and-yards/castorone), Pipelaying capacity; page title and site identity                                                        |

Table 2. Readback anchors; exact URLs and per-source retrieval instants appear in JSON.

Lorelay's optional fourth 100 t tensioner is excluded from its installed total.
The Pioneering Spirit sheet describes an approximate achieved depth; it does
not establish a precise operating limit and is not converted into one.
The Heerema headline lift ratings are not radius-dependent crane load charts.
Thialf's positioning class is normalised to the IMO equipment-class
vocabulary as DP-3; `dp_notation_source` retains only that value and its page locator.
Neither field asserts the vessel's current class status: the sheet is dated
June 2020. The live fleet page corroborates the lift rating.
All three pipe ranges explicitly state outside diameter (`OD`), in inches;
none of those printed lines adds a coating qualifier. Their upper bounds
match the maximum-outside-diameter field definition; 60, 41 and 68 are confirmed.
Castorone's JSON value is 48 inches without coating; the separate 60-inch limit
includes coating and is excluded from the pipe-diameter field.
The source calls the uncoated limit "pipe size" rather than explicitly stating
outside diameter; the field retains that source terminology limitation.
The 2025 Castorone sheet confirms S-lay and DP-3. The fleet page mentions
a future J-lay tower. Tension remains null because the sheet lists three
400 t tensioners and the 2025 annual report gives 750 t for the system.
The equipment depth ratings do not establish the pipelay depth range.
Les Alizés and Orion have no numbered printed-page positioning locator, so
`dp_notation_source` remains null. Gulliver's deck area and DP class remain null.
Gulliver is listed by both DEME and Jan De Nul in the retrieved fleet pages;
`owner` retains the DEME source brand without establishing exclusive ownership.
Orion's capacity is transcribed without conversion from the source's `ton` label;
the metric-tonne interpretation is assumed, not independently established.

Related legacy research was found in
`data/vessels/raw/install__crane_deck.json` and `install__particulars.json`.
Those records contain unparsed brochure citations and flagged identifiers.
They were used as source leads only; none of their numbers were copied.
The research issue links in issue 1773 now point to unrelated hydrodynamics work.

## December readback

Use `field_sources` for the exact URL of each fact. A multi-method vessel's
maximum diameter may apply to just one method. A null limit is unknown.
Never substitute zero, an achieved depth, draught or a crane's subsea reach.

### Heavy lift

- [Heerema's June 2020 Balder sheet](https://www.heerema.com/hubfs/HMC%20Equipment%20Folder%20-%20Balder.pdf#page=2)
  gives a 6,300 t tandem lift and DP-3 on PDF page 2. The sheet lists
  deck loads. Usable deck area is not established.
- [Offshore's 2008 heavy-lift survey sheet](https://img.offshore-mag.com/files/base/ebm/os/document/2019/06/0108_heavy_lift_poster.5cf5785d0e47b.pdf?dl=0108_heavy_lift_poster.5cf5785d0e47b.pdf)
  lists Heerema's Hermod in row 19. The dual-crane lift at 100 ft is
  8,000 short tons × 0.90718474 = 7,257.47792 t, rounded to 7,257 t.
  Deck area and DP class are not established for this configuration.
- [Jan De Nul's 2026 Voltaire sheet](https://www.jandenul.com/sites/default/files/public/Voltaire_2026.pdf#page=2)
  gives a 3,200 t individual main crane, 7,000 m² cargo deck and DP-2 on
  PDF page 2. The filename identifies the edition. The PDF creation date is
  25 February 2026 and the publication date is not established.

Bollard pull is not established for Balder, Hermod or Voltaire. The Balder
and Voltaire sheets have no printed page numbers. The catalogue keeps these
published ratings separate from assumed crane curves.

- Pioneering Spirit uses the 5,000 t special-purpose crane at 35 m radius
  on printed page 8. The topsides and jacket lifting systems are separate.
- Bokalift 1 and Bokalift 2 use the cargo deck and positioning particulars
  on PDF page 1 and the main block ratings on page 2. Rambiz uses the
  tandem lift on page 2 of the Scaldis sheet.
- Van Oord's June 2024 fleet list, PDF page 6, supplies the Svanen and
  Aeolus crane figures. Aeolus uses the later 1,650 rating and retains the
  2018 leaflet's deck and positioning data. Boreas uses the February 2022
  leaflet. Both leaflets give technical particulars on page 2. The Van Oord
  ton labels are interpreted as metric, as for Orion.
- [Cadeler's June 2026 Wind Orca sheet](https://www.cadeler.com/assets/uploads/PDFs/Vessels-Specifications/ORCA_Tech_specs.pdf#page=2)
  gives an individual main-hook rating of 1,600 t at 40 m radius, a main
  deck area of 4,300 m² and DP-2 on PDF page 2. The catalogue records this
  lift point separately from assumed crane curves. Bollard pull is not established.
- Wind Pace, Wind Peak, Wind Scylla and Wind Zaratan use the June 2026
  Cadeler sheets, page 2, for main hook, main deck area and DP class.
- The 2023 TU Delft thesis, Appendix A, printed page 115, lists Aegir,
  Derrick Lay Vessel 2000, Alfa Lift, Seaway Strashnov, Seven Borealis,
  Fairplayer, Lone and Svenja. Use the first crane column. For the last
  three, each figure applies to one of two cranes.
- The 2008 Offshore heavy lift survey lists DB30, DB50 and DB101 maxima
  of 3,080, 4,400 and 3,500 short tons. Convert by 0.90718474 and round to
  whole tonnes. These maxima include restricted lift configurations.
  McDermott's 2012 Form 10-K, printed page 28, corroborates the three ratings.
- Saipem's 2025 annual report, printed page 52, provides Saipem 3000's
  headline lift. Its older sheet, printed page 7, supplies the individual
  crane basis, DP class and 288 t total bollard pull. The deck figure is
  approximate and is omitted. Other bollard pulls remain unknown.

### Other heavy-lift candidates

- DLB 4500, Orca, OHT Challenge and OHT Innovation each lack a verified
  dated sheet for that exact vessel name. Their ratings are not established.
  The Wind Orca entry does not establish a separate vessel named Orca.
- [Ndurance](https://boskalis.com/media/wbanffyp/ndurance.pdf#page=1) is a
  cable layer and [Seven Navica](https://www.subsea7.com/content/dam/subsea7-corporate2018/Datasheets/Vessel/2025/Seven_Navica-300dpi.pdf.downloadasset.pdf#page=1)
  is a pipelay vessel. A heavy-lift configuration is not established for either.
- Neptune and Thor have entries in the [April 2024 ERM study](https://www.norskindustri.no/siteassets/dokumenter/bransjer/offshore/2024-global-supply-chain-study---havvind.pdf#page=126)
  on pages 126 and 128. Both remain outside this three-vessel addition.
  The study omits DP class, so the full configuration is not established.

### Pipelay and dual-purpose vessels

- The 2013 Offshore pipelay survey gives S-lay for Lorelay and Audacia.
  The Allseas sheets take precedence for equipment and DP class. Audacia's
  sheet is printed page 10.
- In the same survey, rows 19 and 22 give DB50 and DB30 pipe ranges and
  minimum depths of 400 and 20 ft respectively. Use 0.3048 m per foot.
  Neither row gives a fixed maximum. DB30's 550 kips converts to 249.5
  tonnes-force at 0.45359237 tonnes-force per kip, rounded to one decimal.
  DB50's two tension figures lack a single unambiguous installed total.
  McDermott's 2012 filing lists DB101 in the pipelay/derrick category
  without a diameter. Its pipelay row records historical identity only.
- Aegir uses the 2013 survey's 300–11,500 ft range. Its 32-inch maximum
  applies to J-lay, while reel-lay reaches 16 inches. BOEM 2019-070,
  Table F.3 on printed page 298, supplies the tension figures for Aegir
  and Seven Borealis and the latter's methods and DP class.
- BOEM sections 6.3.1–6.3.3 give the upper depths for Castoro 12,
  Castoro Sei and North Ocean 105. Castoro 12 also uses Saipem's sheet
  for S-lay, diameter and tension, and the 2025 report for its 1.4 m minimum.
  Report page 52 also gives the J-lay depths for Saipem 7000 and FDS 2.
- Saipem vessel sheets, PDF page 2, give the main crane and pipelay
  particulars. Saipem 7000 uses the tandem crane rating and 750 t tensioner
  system. Clamp loads are excluded. Constellation's 4,200 m² deck assumes
  reels removed. Its 16-inch and 800 t values describe rigid reel-lay.
  Endeavour uses the clear deck and the 260 t system total. Both totals
  appear on page 52 of the annual report. FDS and FDS 2 use rigid J-lay
  limits. Optional S-lay equipment and tower holding loads are excluded.

## November collection history

These access stops and the selection cap apply only to the November batch.
The December collection covers the previously omitted vessels.

- Batch two retained the first four sourceable rows in the approved alternating
  selection: Castorone, Les Alizés, Orion, Gulliver. The projected fifth row would
  exceed the collection cap and was omitted. That 400-line cap applied to the
  collected batch, not the full pull request including regression tests.
  Access stops were not retried or bypassed.
- DB50 (pipelay): refused; McDermott robots policy returned HTTP 403.
- DB30 (pipelay): refused; collection stopped for McDermott after HTTP 403.
- Seven Borealis (pipelay): refused; Subsea7 robots policy returned HTTP 403.
- Bokalift 2 (hlv): refused; Boskalis fleet page triggered the helper's access-challenge detector.
- Bokalift 1 (hlv): refused; collection stopped for Boskalis after the challenge.
- Svanen (hlv): batch cap; fifth row omitted under the 400-line limit.
- DB50 (hlv): refused; McDermott robots policy returned HTTP 403.

## Offline validation

With the repository's Python environment and existing jsonschema dependency:

```sh
PYTHONPATH=src uv run python -m digitalmodel.data_systems.vessel_specs assets/data
PYTHONPATH=src uv run python -m pytest tests/data_systems/test_*vessel_specs*.py
```

The validator checks schemas, finite positive numbers, case-insensitive unique
names, valid HTTPS URLs and UTC retrieval dates, ordered depth bounds, capacity
basis and exact per-field links to successfully retrieved manifest sources.
JSON duplicate keys and non-finite constants are rejected during parsing.
Offline checks cannot prove source authenticity or factual transcription;
the source readback above remains necessary.
