# Floating hosts

Public particulars of named floating hosts for parametric riser, mooring and
installation studies (#7304): length overall, beam, depth, operating draft and
displacement for 9 hosts (3 FPSO, 1 FDPSO, 1 FSRU, 3 drillships, 1
semi-submersible).

- `data.json`: rows. Each value equals the cited entry of the row's
  `vessel_record` in `data/vessels/processed/particulars.csv`. `null` means not
  established; each row's `gaps` lists its null fields.
- `schema.json`: row and citation schema.
- `sources.yml`: one entry per source with URL, access date and the fields it
  supports, as recorded in `data/vessels/raw/floating__particulars.json`.

Loader and case generator: `digitalmodel.marine_ops.floating_hosts`
(`load_hosts`, `expand_cases`). Tests: `tests/marine_ops/test_floating_hosts_7304.py`.

The 26 Dec 2026 re-read in `reread.json` pins each dimension to a Wikipedia
revision and article location or a CSV commit, line and column. Values must
match exactly in metres or tonnes. For displacement in long tons the loader
multiplies by 1.0160469088 t/LT and rounds to the nearest whole tonne.

Findings of the re-read:

- Terra Nova FPSO: the 27.94 m first held as `depth_m` is the infobox `height`
  (91 ft 8 in); the article gives no depth. The vessel record now holds it as
  `height_m`, and `depth_m` is null: the moulded depth is not established.
  The loader refuses a held value whose re-read status is `other quantity`.
- Thunder Horse PDQ: the infobox beam of 112 m is now held as `beam_m`. The
  vessel record had it under `beam_width_m`, a key the vessel loader does not
  read, so the beam was blank in `particulars.csv`. With the beam held, the
  vessel table also gains the estimate kxx = 0.35 × beam = 39.2 m, marked
  `estimated:` as for the other rows.
- FPSO Noble Seillean: the displacement is in the body text; the infobox field
  is blank.
- The SeaRose FPSO infobox (revision 1383170018) gives 187,100 long tons.
  The conversion gives 190,102.38 t, which rounds to the published 190,102 t.

## Drillship dimensions and case limits

Use the [fleet CSV, revision 446315d, line 1200](https://github.com/vamseeachanta/worldenergydata/blob/446315df1a70ffdcdcfc6afc3ecee1e5900dcc24/packages/worldenergydata-vessel_fleet/src/worldenergydata/vessel_fleet/_data/curated/drilling_rigs.csv#L1200)
for the example hull. Its `LOA_M` is 187.45 m and `BEAM_M` is 39.01 m.
The bounding rectangle has area 187.45 × (39 + 0.01) = 7,310.55 + 1.8745
= 7,312.4245 m². This gives no waterplane area or displacement.

The PRD12000 class link is **assumed** because `RIG_DESIGN` is blank.
Operating draft is **not established**. The CSV has no `DRAFT_M` value and
the [former draft source](https://github.com/vamseeachanta/worldenergydata/blob/main/data/modules/offshore_assets/curated/drilling_rigs.csv.md)
no longer supplies public data. The [public source review](https://github.com/vamseeachanta/digitalmodel/issues/7304#issuecomment-8096397666)
cites the Offshore article (1 Nov 2006, moonpool description) for the
design. Its "PRD12,000 characteristics" table image gives the 2006 design
concept's length perpendiculars 145.0 m, breadth 29.0 m, depth 13.3 m and
design draught 8.25 m. These do not match this rig's LOA 187.45 m and beam
39.01 m, so none is held, and the concept draught does not stand in for
operating draft. Nor does the article's water depth rating.

`expand_cases` requires a known positive operating draft and water depth
strictly greater than draft. It rejects both this drillship and Terra Nova
until a public draft is available. For example, the SeaRose infobox draught
is 18.043 m. An assumed water depth of 18.043 m gives zero difference and
is rejected. At an assumed 20 m, the difference is 1.957 m. This check
establishes only the geometric input condition. Operational clearance is
not evaluated.

Fairlead and hang-off positions, hull-library meshes, RAO sets, spar hosts
and TLP hosts remain not established.
