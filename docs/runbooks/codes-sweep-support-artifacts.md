# Support artifacts in metadata-only codes sweeps

In each [sweep wave](https://github.com/vamseeachanta/workspace-hub/issues/2260),
keep one inventory row per file, including duplicates and rejects. Reuse
metadata and family identifiers under the [provenance contract](https://github.com/vamseeachanta/workspace-hub/issues/2207).
Leave standalone standards in the normal wave workflow. A DRM or extraction
failure alone never makes a standard a support artifact.

## Handling matrix

Choose one action by the file's role. **Merge** links the row to a known parent
in the wave family map. **Defer** keeps a reviewable item and records when to
revisit it. **Reject** ends review of a confirmed non-document without deleting
the file. **Inventory-only** retains useful context without scheduling review.
None of these actions creates a standalone stub.

The last two columns count individual files in the completed
[Wave 1](https://github.com/vamseeachanta/workspace-hub/issues/2261) and
[Wave 2](https://github.com/vamseeachanta/workspace-hub/issues/2262) inventories.
When comparing older waves, read the **action** field. Map `merge_into_parent`
to `merge` and `supporting` to `inventory-only`. A file in the `supporting`
family can still have action `defer`.

| Category | Default | Decision rule and examples | Wave 1 | Wave 2 |
|---|---|---|---:|---:|
| `parent-fragment` | merge | A page extract, part or notice belongs to one identified document and edition. | 65 | 12 |
| `series-issue` | merge | The publisher and series match a known in-scope parent, as for the seven classification news issues. | 0 | 7 |
| `duplicate-screenshot` | defer | A JPG screenshot duplicates a PDF. Record the PDF ID when known and retain the image row separately. | 4 | 0 |
| `catalog` | defer | A publisher's print or web catalog lists titles for discovery. | 0 | 3 |
| `reference-list` | defer | A bibliography or reference list points to other documents. | 0 | 1 |
| `administrative-note` | defer | A reference code or access note concerns administration. Omit its contents. | 1 | 1 |
| `adjacent-newsletter` | defer | A newsletter comes from another organization and falls outside the target series. | 0 | 1 |
| `working-material` | inventory-only | A derived spreadsheet, annotated working copy or similar aid has a known supporting role. | 3 | 0 |
| `shortcut` | reject | A Windows shortcut (`.lnk`) only points elsewhere. Do not follow it. | 0 | 2 |
| `cache` | reject | A system cache such as `Thumbs.db` contains generated thumbnails. | 1 | 3 |
| `temporary` | reject | A confirmed temporary file or Office lock file (`~$…`) is a by-product of editing. | 1 | 0 |
| `unresolved` | defer | The role, parent, edition or duplicate relationship is uncertain. Record what evidence would resolve it. | 0 | 0 |

Check for shortcuts, caches and locks first. A shortcut can have a name ending
in `.pdf.lnk`. A filename or folder alone cannot establish a parent. Defer an
unmatched screenshot as `unresolved` until metadata identifies the PDF. Flag
uncertain cross-wave matches for reconciliation.

## Wave report

Cite this policy in the wave report. Use stable inventory IDs to join the
inventory, family map and validation report. Give each support row a
category, action and short metadata-based reason. Include a `merge_target` for
merges and a `review_when` condition for deferrals. Explain any departure from
the default with the evidence and the original action. Keep private names,
paths, access details and source text out of public examples.

This example uses synthetic IDs for one wave with a known family `P1`.

```yaml
policy: https://github.com/vamseeachanta/digitalmodel/blob/main/docs/runbooks/codes-sweep-support-artifacts.md
wave: example
files:
  - id: F1
    category: parent-fragment
    action: merge
    merge_target: P1
    notes: Notice matches the parent identifier and edition.
  - id: F2
    category: duplicate-screenshot
    action: defer
    related_id: F1
    notes: JPG duplicates the PDF notice.
    review_when: The PDF match is disputed or the PDF becomes unavailable.
  - id: F3
    category: temporary
    action: reject
    notes: Office lock file for the working copy.
  - id: F4
    category: working-material
    action: inventory-only
    notes: Annotated working copy.
counts: {merge: 1, defer: 1, reject: 1, inventory-only: 1}
```

## Recommended validation checks

1. Check each file ID occurs once. Compare decisions for the same category
   across organizations and waves. Flag missing reasons, unexplained overrides,
   deferred items without a review condition and rejects without evidence of
   a non-document.
2. Resolve every merge to one parent of the correct edition or series. Only
   merges have a `merge_target`. A duplicate reference never counts as a merge.
   Check that no support row has its own stub.
3. Recount rows by organization, category and action, including zeros. Compare
   the inventory header, family map and validation report against those counts.
   Reconcile total files as standalone file rows plus the four support actions.
   Count generated stubs separately, since a series can have a synthetic parent.
4. Keep DRM and extraction blocks in force. Preserve `status: blocked-metadata-only`,
   `confidence: low` and `source_quality: title-and-metadata-only` on any related
   metadata stubs. Verify that no source text was extracted or promoted, no
   clause claims were added and the production wiki and canonical document
   index stayed unchanged.

**Why recount by action?** Wave 1 has 11 standalone rows and 75 support rows
for 86 files. Wave 2 has 66 standalone rows and 30 support rows for 96 files.
The Wave 2 inventory records 19 merges, including all seven issues of one
series. The family map summary reports 67 stubs and 18 merges. The inventory
header also lists five deferrals and eight rejects, while the file rows and
validation report show six and five. Flag such discrepancies before sign-off
even when the grand total balances. The matrix uses the original file rows.
