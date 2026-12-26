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

- `reread.json`: the re-read of 26 Dec 2026. For each Wikipedia row it gives
  the article revision, and for each held value the infobox or body-text
  locator, the value and unit as printed and a status. The loader refuses a
  held value without a locator or one that differs from the printed value,
  converted to SI (1 LT = 1.0160469088 t), by more than 1e-5 relative.

Findings of the re-read:

- Terra Nova FPSO: the held `depth_m` 27.94 m is the infobox `height`
  (91 ft 8 in); the article gives no depth. Its status is `other quantity`:
  the moulded depth is not established.
- Thunder Horse PDQ: the infobox gives a beam of 112 m, which the vessel record
  does not hold; it is listed under `in_source_not_held`.
- FPSO Noble Seillean: the displacement is in the body text; the infobox field
  is blank.
- SeaRose FPSO: the displacement is printed as 187,100 long tons (190,102 t).
  The revision id is not recorded because the MediaWiki API refused the request.

Not established: fairlead and hang-off positions, hull-library meshes and RAO
sets for every row; spar and TLP hosts. The GustoMSC PRD12000 class row was not
re-read.
