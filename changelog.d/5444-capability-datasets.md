- scripts/hf (#5444): `data/hf_publish/` holds the atlas-explorer and corrosion
  datasets rebuilt from main, with commit, date, standard and edition in each data
  card. `python -m scripts.hf.republish_capability_datasets check` fails when the
  folder differs from main; `upload` checks first and is run by the owner. A
  nightly workflow compares the published revision with the folder.
