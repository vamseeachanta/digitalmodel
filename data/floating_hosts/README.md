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

Not established: fairlead and hang-off positions, hull-library meshes and RAO
sets for every row; spar and TLP hosts. The values were not re-read from the
sources in this slice.
