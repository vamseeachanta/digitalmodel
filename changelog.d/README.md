# Changelog fragments

Do not edit `CHANGELOG.md` in a pull request. Add one file here instead:
`changelog.d/<issue>-<short-name>.md` (the branch name when there is no issue), for example `changelog.d/5139-jacket-member-allowables.md`.
Each pull request writes its own file, so two open pull requests never conflict over the changelog.

A fragment holds the entry exactly as it will read under `## [Unreleased]`: one or more Markdown list items, no headings.

```markdown
- naval_architecture.hull_girder_strength (#5060): `wave_bending_moment` raises
  ValueError naming the input for non-finite or non-positive values.
```

`python scripts/changelog_fragments.py check` validates the fragments; every pull request runs the same check (`tests/scripts/test_changelog_fragments.py`).
At release, `python scripts/changelog_fragments.py fold --version X.Y.Z` moves the fragments, sorted by file name, and the entries under `[Unreleased]` into a new `## [X.Y.Z] - date` section and deletes the fragment files.
Without `--version` it folds them into `[Unreleased]`.
