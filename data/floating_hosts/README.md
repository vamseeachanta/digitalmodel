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
- `reread.json`: the re-read of 26 Dec 2026. For each Wikipedia row it gives
  the article revision, and for each held value the infobox or body-text
  locator, the value and unit as printed and a status. The loader refuses a
  held value without a locator or one that differs from the printed value,
  converted to SI (1 LT = 1.0160469088 t), by more than 1e-5 relative.

`load_hosts` in `digitalmodel.marine_ops.floating_hosts` includes Terra Nova
FPSO and the PRD12000 class with unknown operating drafts. For each selected
host, `expand_cases` requires a known draft and water depths strictly greater
than that draft. Including either host at any depth raises `ValueError` for
the whole matrix. See `tests/marine_ops/test_floating_hosts_7304.py`.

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
- SeaRose FPSO: the displacement is printed as 187,100 long tons (190,102 t).
  The revision id is not recorded because the MediaWiki API refused the request.

Not established: fairlead and hang-off positions, hull-library meshes and RAO
sets for every row; spar and TLP hosts. The GustoMSC PRD12000 class row was not
re-read.
