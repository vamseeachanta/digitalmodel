# Automatic test file selection

Part of #2083. The enrollment backlog stays open while the exact file exceptions remain.

The guard compares discoverable test files with automatic workflow commands and checks that each enabled domain command covers its declared test roots. It rejects unlisted files, stale exceptions and domain command omissions. The exception list is `scripts/ci/orphan_exceptions.toml`; each unselected file requires an issue and a reason. A deliberate domain exclusion is valid only while another automatic command selects the files.

## Run the check

From a clean checkout with the repository dependencies available, set `AUDIT_OUTPUT` to an external output directory and run:

```sh
python scripts/ci/orphan_tests.py list --output-dir "$AUDIT_OUTPUT"
```

The command exits nonzero for selection violations or unresolved inputs. It writes every finding in `list.json` under `selection_violations` and prints each finding on its own line. Add an unselected path to an automatic domain command, or add an exact exception with an issue and a reason. Remove exceptions once CI selects their files. Correct domain commands when their declared roots are omitted.

The inventory also checks the Git revision and checkout cleanliness to bind later collection and execution measurements to unchanged inputs. To check selection while editing, run the live repository test:

```sh
python -m pytest tests/scripts/test_orphan_tests.py -q --tb=short
```

## Review workflow changes

`OPAQUE_STEPS` in `scripts/ci/orphan_tests.py` records digests for workflow steps, conditions and triggers that the selector reader cannot resolve directly. An edit to one of those inputs fails the guard until its digest is reviewed and updated. Domain commands in `.claude/quality-gates.yaml` are read directly; keep their operands and declared roots consistent.

Inspect the changed workflow input for indirect test commands and selection effects before accepting a reported digest. Extend the selector reader and its tests if the input needs parsing. Update only the reviewed workflow entry in `OPAQUE_STEPS`, then rerun the focused tests and the live repository test. Reconcile this list with the current base branch before merging; concurrent workflow changes can invalidate earlier digests.

## Limits

The guard checks file selection. It does not detect cases filtered by `-m` or `-k`, tests skipped at run time, or whether a change to a file triggers its domain. A file selected only by a nightly workflow still counts as selected. The listed enrollment backlog remains outside automatic CI until its commands are extended.
