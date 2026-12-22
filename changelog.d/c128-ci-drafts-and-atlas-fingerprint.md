- ci: draft pull requests run the same checks as ready ones (PR fast gate, Quality
  Gates, content store tests, docs and atlas drift); no deploy or publish job listens
  for pull requests.
- parametric.refresh: the atlas staleness fingerprint hashes Python sources as code
  (scheme `ast-v2`, docstrings removed), so docstring, comment and formatting edits no
  longer make an atlas stale. Legacy records stay readable through
  `atlases/fingerprint-equivalence.json`. `refresh --apply` removes atlases a branch
  built and later superseded (never a folder on main) and re-records a branch entry
  after a code-neutral edit. No atlas value changes.
