"""Extract formula evidence and referenced inputs; never save a source workbook.

Run from the repository root:
    python tests/geotechnical/spreadsheet_inputs_sc09/extract_cached_values.py

openpyxl is an extraction/test dependency only. Whole-column lookup inputs are
stored through the sheet's used row bound; omitted later rows are empty.
"""

from __future__ import annotations

import argparse
import json
from pathlib import Path

from openpyxl import load_workbook
from openpyxl.formula import Tokenizer
from openpyxl.utils.cell import range_boundaries


REPOSITORY = Path(__file__).resolve().parents[3]
SOURCES = (
    "tests/fixtures/geotechnical/slope/xslope_simple1.xlsx",
    "tests/fixtures/geotechnical/slope/xslope_clay_blanket.xlsx",
    "src/digitalmodel/data/crosby/26_shackles_bolt_type_anchor_g2130.xlsx",
)


def extract_workbook(path: Path, repository: Path = REPOSITORY) -> dict:
    """Read formulas and caches separately, including referenced blank inputs.

    Formula literals remain in formula text. Constants include every referenced
    cell within the used bounds, plus visible unit labels. Unsupported named or
    external references fail rather than silently omitting input evidence.
    """
    source = path.resolve().relative_to(repository.resolve()).as_posix()
    formulas_book = load_workbook(path, data_only=False, keep_links=True)
    cached_book = load_workbook(path, data_only=True, keep_links=True)
    try:
        constants: dict[str, dict] = {s.title: {} for s in formulas_book}
        sheets = []
        formulas = []
        for sheet in formulas_book:
            cells = [c for row in sheet for c in row if c.data_type == "f"]
            sheets.append({
                "sheet": sheet.title,
                "formula_count": len(cells),
                "cached_count": sum(
                    cached_book[sheet.title][c.coordinate].value is not None
                    for c in cells
                ),
            })
            for cell in cells:
                references = []
                for token in Tokenizer(cell.value).items:
                    if token.type != "OPERAND" or token.subtype != "RANGE":
                        continue
                    target = sheet
                    address = token.value
                    if "!" in address:
                        title, address = address.rsplit("!", 1)
                        target = formulas_book[title.strip("'")]
                    references.append({"sheet": target.title, "range": address})
                    min_col, min_row, max_col, max_row = range_boundaries(address)
                    for row in target.iter_rows(
                        min_col=min_col, max_col=max_col,
                        min_row=min_row or 1, max_row=max_row or target.max_row,
                    ):
                        for dependency in row:
                            if dependency.data_type != "f":
                                constants[target.title][dependency.coordinate] = dependency.value
                formulas.append({
                    "sheet": sheet.title,
                    "cell": cell.coordinate,
                    "formula": cell.value,
                    "cached_value": cached_book[sheet.title][cell.coordinate].value,
                    "references": references,
                })
        if "main" in constants:
            constants["main"]["D8"] = formulas_book["main"]["D8"].value
        else:
            constants["Sheet1"]["A1"] = formulas_book["Sheet1"]["A1"].value
        return {
            "source": source,
            "sheets": sheets,
            "defined_names": {k: v.attr_text for k, v in formulas_book.defined_names.items()},
            "external_links_count": len(formulas_book._external_links),
            "vba_present": formulas_book.vba_archive is not None,
            "constants": constants,
            "formulas": formulas,
        }
    finally:
        formulas_book.close()
        cached_book.close()


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument(
        "--output-dir", type=Path, default=Path(__file__).parent / "fixtures",
    )
    args = parser.parse_args()
    args.output_dir.resolve().relative_to(REPOSITORY)
    args.output_dir.mkdir(parents=True, exist_ok=True)
    for source in SOURCES:
        evidence = extract_workbook(REPOSITORY / source)
        destination = args.output_dir / (Path(source).stem + ".json")
        destination.write_text(
            json.dumps(evidence, ensure_ascii=False, indent=2) + "\n", encoding="utf-8",
        )
        print(f"{destination.relative_to(REPOSITORY)}: {len(evidence['formulas'])} formulas")


if __name__ == "__main__":
    main()
