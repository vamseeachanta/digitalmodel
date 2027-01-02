- Each atlas folder holds its own `provenance.json`, and
  `historical_provenance.load_index()` assembles the index, so pull requests that
  build different atlases no longer edit one shared list.
  `atlases/historical-provenance.json` keeps an empty header.
  `scripts/maintenance/split_atlas_provenance.py` moves rows a branch still adds
  there, and `merge_shared_lists.py` does the same during a merge.
