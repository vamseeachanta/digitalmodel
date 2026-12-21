- changelog: a pull request adds `changelog.d/<issue>-<short-name>.md` instead of
  editing `CHANGELOG.md`, so merges no longer put the other open pull requests in
  conflict. `scripts/changelog_fragments.py fold` moves the fragments into
  `CHANGELOG.md` at release; `check` validates them on every pull request.
