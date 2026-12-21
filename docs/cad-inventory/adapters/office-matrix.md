# Office documents accompanying CAD files

Reuse the format readers behind `extract_office.py` for text and spreadsheet
extraction. Keep corpus selection and storage in the originating project.
Add source locations before flattening text so a reviewer can trace a value
back to a cell, page or attachment. No desktop Office session is required.

The review for [#1014](https://github.com/vamseeachanta/digitalmodel/issues/1014)
covers the five formats handled by the extractor. The last column proposes
outputs under an opaque document ID. Extraction accuracy on the inventory
is not established.

| Format | Reader and reusable output | Where OCR is needed | Proposed structured output |
|---|---|---|---|
| DOCX | [python-docx](https://python-docx.readthedocs.io/en/latest/api/document.html) reads paragraphs and tables. Use `iter_inner_content()` to preserve their order. | Images containing text | `blocks.jsonl` with block index, type, text and table cell coordinates |
| XLSX | [openpyxl](https://openpyxl.readthedocs.io/en/stable/api/openpyxl.reader.excel.html) reads each sheet twice for cached values and formulas. | Embedded scans only | `sheets/<id>/values.csv` and, for formula sheets, `formulas.csv` with matching cell positions |
| MSG | [extract-msg](https://pypi.org/project/extract-msg/) reads headers, body and attachments. Dispatch each supported attachment by format. | Scanned attachments or inline images | `message.json` with header fields, body and child document IDs in attachment order |
| PDF | [PyMuPDF](https://pymupdf.readthedocs.io/en/latest/ocr/index.html) extracts page text. Retain page numbers even for empty pages. | Image-only pages and image regions missing from the text layer | `pages.jsonl` with page, region, text and extraction method |
| PPTX | Retain slide boundaries from the slide reader. [python-pptx](https://python-pptx.readthedocs.io/en/latest/user/text.html) can expose individual text frames. | Screenshots and raster labels | `slides.jsonl` with slide number, shape ID and text |

Table 1. Headless extraction choices for the [inventory](../README.md).

## Checks before reuse

- Record source digest, reader version and output paths in `manifest.json`.
  Keep the manifest and extracted content with the source. Record unsupported
  attachments explicitly. Duplicate filenames must produce distinct child IDs.
- Preserve a formula even when its cached result is missing. Mark that result
  `not established`. A cached result may be stale.
- Test with a synthetic mixed PDF containing a text page, a scan and a blank
  page. Expect each page once, distinguish blank from unreadable, and flag
  OCR-derived values for comparison with the image before calculation.
