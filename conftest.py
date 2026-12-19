"""Repository-root pytest configuration: root-anchored collection exclusions.

``collect_ignore`` entries resolve relative to the directory holding the
conftest that declares them.  Declared here, at the repository root, they are
root-anchored *by construction* -- ``scripts`` below means this repository's
top-level ``scripts/``, and nothing else, at any depth, ever.

That property is why these two exclusions live here rather than in
``pytest.ini``.  ``norecursedirs`` cannot express it.  Its matcher compares a
separator-free entry against a directory *basename at any depth*, so the bare
entry ``scripts`` pruned ``tests/scripts/`` alongside the top-level
``scripts/`` and silently removed 177 tests from every recursive run -- the
defect this file exists to fix (#1977).  No portable ``norecursedirs`` pattern
anchors to the repository root; 32 candidates were checked.  The most tempting
of them, ``./scripts``, is the most dangerous: because it contains a separator
pytest switches to full-path matching and prefixes ``*/``, yielding
``*/./scripts``, which never matches a normalised path.  It reads as
"anchored" and is silently equivalent to deleting the entry.

Every directory below holds files matching ``python_files`` that are not part
of this repository's test suite.  Collecting the top-level ``scripts/`` used to
yield 75 items and 8 collection errors and to write into the working tree; the
rename in #1983 reduced that to 0 items, and this exclusion keeps recursive
runs away from it regardless.  The exclusion is load-bearing for any invocation
naming a path above ``tests/``.

``.codex`` and ``.gemini`` are added by #1983.  They are
agent session folders.  Nothing in them is tracked since the ``skills`` links
to another repository were removed in December 2026, but a local checkout can
still hold links or session copies whose tests belong elsewhere and declare
markers that this repository's ``--strict-markers`` does not know.  Plain
``find`` does not traverse a symlink; use ``find -L`` to see such files.

``examples`` is deliberately NOT excluded: it contains real tests that must
remain reachable by explicit and recursive collection. Its CI dispatch policy
is recorded in ``NO_DOMAIN_PATHS`` in ``scripts/ci/detect_touched_domains.py``
(issue #1992, option 2). These demonstrations are explicitly non-gating until
the external intake resources and stale golden results are repaired; this is
separate from collection visibility. See
``docs/development/example-test-policy.md`` for the measured baseline and the
conditions for adding a gating domain.

Keep this file declarative.  A root conftest is imported by every pytest
invocation in the repository, so anything executable here is executed
everywhere.

``scripts/ci/detect_touched_domains.py`` lists this file in
``FULL_MATRIX_PATHS``: it is a collection-control surface, so editing it must
dispatch the full CI matrix exactly as editing ``pytest.ini`` does.
"""

collect_ignore = ["scripts", "docs", ".codex", ".gemini"]
