# Citations in calculation output: version 1

A calculation that uses a constant or formula from a standard returns a citation next to the number. The citation
points to a page of the knowledge base that records the source, and the code checks the page at calculation time.

This is the version that the code emits and checks today. Version 2 is opt-in and described in
`docs/standards/calc-output-citation.md`.

Code: `src/digitalmodel/citations/` (`schema.py`, `resolver.py`, `registry.py`). Tests: `tests/citations/`.

## Citation

| Field | Required | Content |
| --- | --- | --- |
| `code_id` | yes | document key, equal to `code_id` in the page front matter |
| `publisher` | yes | equal to `publisher` in the page front matter |
| `revision` | yes | equal to `revision` in the page front matter |
| `section` | yes | clause, table or figure, for the reader; the code does not check it |
| `wiki_path` | yes | `wikis/<domain>/...`, relative, forward slashes, no `..` |
| `note` | no | free text |
| `source_sibling` | no | `generic` (the default) or the short name of a client knowledge base |
| `source_project` | no | project short name when the source belongs to one project |

`CitedValue` joins a value, its citation and its unit. A field that breaks these rules raises
`CitationValidationError` when the object is made.

## Rules

1. Emit a citation for every constant or formula taken from a standard. Array sizes, conventions and values derived in
   the code need none. Do not cite twice when the caller already does.
2. Add a getter to `registry.py` that returns a `CitedValue` after `validate_citation`.
3. Resolution fails closed. A missing page, or front matter that differs, raises `CitationResolutionError` with the
   `code_id`. Correct the citation; do not disable the check.
4. Citations go to a sidecar and leave the numeric result as it was, for example
   `{"results": ..., "safety_factor": ..., "citations": [...]}`.
5. Cite the most specific page that holds the clause.
6. Read the clause in the edition that you cite. A resolved citation proves that the page exists, not that the number
   is in the clause.

## Where the knowledge base is found

`resolver.py` looks in this order: explicit override, `LLM_WIKI_PATH`, the private file
`~/.config/digitalmodel/paths.json`, `DIGITALMODEL_REPO_ROOT` (deprecated), the parent directories, the user data
directory. An override or variable that is set but wrong raises an error.

Without a knowledge base, `validate_citation` raises. A caller may choose to continue: the mooring check below returns
no citation and gives one `RuntimeWarning`.

## Example

`MooringLineDesign.check_mbl_with_safety_factor` in `src/digitalmodel/orcaflex/mooring_design.py` returns the factor
with its citation. The dynamic-analysis factors are 1.67 (intact) and 1.25 (one line broken), from the ABS Guide for
Position Mooring Systems, April 2022, Section 3/7.7, Table 3. DNV-OS-E301 instead applies partial factors to
pretension and environmental tension, so do not attribute these two values to it.
Tests: `tests/orcaflex/test_mooring_design_citations.py`.
