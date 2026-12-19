# ABOUTME: Compares Orcina's OrcaFlex examples pages with our recorded index
# ABOUTME: Downloads named examples only on request, and never into this repo

"""
OrcaFlex Examples Updater

Reads the category pages of the Orcina examples site and reports which examples
are new, re-issued or withdrawn since the index in this repository was written.
By default nothing is downloaded.

Usage:
    python scripts/update_orcaflex_examples.py                      # check the site
    python scripts/update_orcaflex_examples.py --categories c k     # check two pages
    python scripts/update_orcaflex_examples.py --write-index        # record the site
    python scripts/update_orcaflex_examples.py --download K05 L06 \\
        --output-dir <folder outside this repository>

Terms (read 2026-12-18): Orcina publishes no licence for the example files. Its
help states "Copyright Orcina Ltd. All rights reserved", and its robots.txt asks
automated clients not to fetch the example zip files. So a download has to name
its examples, is made by a person for their own use, and is refused inside this
public repository. Keep the files in private storage. See
docs/domains/orcaflex/examples/catalog/orcina_examples_catalogue.md.

Workflow for YAML conversion (the conversion needs an OrcaFlex licence):
    1. python scripts/update_orcaflex_examples.py --download K05 --output-dir DIR
    2. python scripts/convert_orcaflex_to_yml.py --help
"""

import argparse
import json
import logging
import re
import sys
import time
import zipfile
from dataclasses import asdict, dataclass
from pathlib import Path
from typing import Optional
from urllib.parse import unquote

import requests
from bs4 import BeautifulSoup, Comment

logging.basicConfig(
    level=logging.INFO,
    format="%(asctime)s - %(levelname)s - %(message)s",
    datefmt="%Y-%m-%d %H:%M:%S",
)
logger = logging.getLogger(__name__)

ORCINA_EXAMPLES_URL = "https://www.orcina.com/resources/examples/"
REPO_ROOT = Path(__file__).resolve().parents[1]
DEFAULT_INDEX = (
    REPO_ROOT / "docs/domains/orcaflex/examples/metadata/orcina_site_index.json"
)
REQUEST_DELAY_S = 1.0

# Example categories on the Orcina site: page key -> name
CATEGORIES = {
    "a": "Production risers",
    "b": "Drilling risers",
    "c": "Moorings",
    "d": "Riser installation",
    "e": "Pipelay and recovery",
    "f": "Payload handling",
    "g": "Deployment",
    "h": "Offloading systems",
    "i": "Towed systems",
    "j": "Defence",
    "k": "Renewables",
    "l": "Diffraction",
    "m": "Pipelines",
    "z": "Miscellaneous",
}

# Native OrcaFlex and OrcaWave files, removed on request after conversion
BINARY_EXTENSIONS = {".dat", ".sim", ".owr", ".owd", ".wrk", ".gdf", ".dll", ".bts"}

CODE_PATTERN = re.compile(r"^([A-Z]\d{2})\s+(.+)$")
DATE_PATTERN = re.compile(r"^\d{4}-\d{2}-\d{2}(?= \d{2}:\d{2}:\d{2}$)")
SIZE_PATTERN = re.compile(r"\((\d+(?:\.\d+)?)\s*([KMG])b\)", re.IGNORECASE)
MB_PER_UNIT = {"K": 0.001, "M": 1.0, "G": 1000.0}


class SiteFormatError(RuntimeError):
    """The page was fetched but does not look like an examples page."""


@dataclass(frozen=True)
class Example:
    """One example as published on the site."""

    code: str
    title: str
    category: str
    updated: Optional[str]
    zip_url: str
    zip_mb: Optional[float]
    pdf_url: Optional[str]


def _size_mb(text: str) -> Optional[float]:
    match = SIZE_PATTERN.search(text)
    if match is None:
        return None
    return round(float(match.group(1)) * MB_PER_UNIT[match.group(2).upper()], 3)


def parse_category_page(html: str, key: str) -> list[Example]:
    """Read every example from one category page.

    Raises SiteFormatError when the page holds no examples or one cannot be
    read, so a changed site layout is never reported as "nothing new".
    """
    soup = BeautifulSoup(html, "html.parser")
    examples = []
    for panel in soup.select("div.row.examples"):
        heading = panel.find("h3")
        title_match = CODE_PATTERN.match(heading.get_text(strip=True)) if heading else None
        if title_match is None:
            raise SiteFormatError(f"category {key}: an example panel has no coded title")
        code, title = title_match.groups()

        zip_url = pdf_url = zip_mb = None
        for link in panel.find_all("a", href=True):
            href = link["href"]
            if href.lower().endswith(".zip") and zip_url is None:
                zip_url, zip_mb = href, _size_mb(link.get_text())
            elif href.lower().endswith(".pdf") and pdf_url is None:
                pdf_url = href
        if zip_url is None:
            raise SiteFormatError(f"{code}: no zip link found")

        # The page carries the time of the last change in an HTML comment.
        updated = None
        for comment in panel.find_all(string=lambda node: isinstance(node, Comment)):
            date = DATE_PATTERN.match(comment.strip())
            if date:
                updated = date.group(0)
                break
        examples.append(
            Example(code, title, CATEGORIES[key], updated, zip_url, zip_mb, pdf_url)
        )
    if not examples:
        raise SiteFormatError(f"category {key}: no examples found")
    return examples


def fetch_examples(session: requests.Session, keys: list[str]) -> dict[str, Example]:
    """Fetch and read the given category pages. Any failure is raised."""
    found: dict[str, Example] = {}
    for position, key in enumerate(keys):
        if position:
            time.sleep(REQUEST_DELAY_S)
        response = session.get(ORCINA_EXAMPLES_URL, params={"key": key}, timeout=30)
        response.raise_for_status()
        examples = parse_category_page(response.text, key)
        logger.info("%s %s: %d examples", key.upper(), CATEGORIES[key], len(examples))
        found.update({example.code: example for example in examples})
    return found


def load_index(path: Path) -> dict[str, Example]:
    """Read the recorded index; an absent file is an empty index."""
    if not path.exists():
        return {}
    data = json.loads(path.read_text(encoding="utf-8"))
    return {row["code"]: Example(**row) for row in data["examples"]}


def write_index(path: Path, examples: dict[str, Example]) -> None:
    """Record the site as one row per example, in code order."""
    rows = [asdict(examples[code]) for code in sorted(examples)]
    data = {"source": ORCINA_EXAMPLES_URL, "examples": rows}
    path.parent.mkdir(parents=True, exist_ok=True)
    with open(path, "w", encoding="utf-8", newline="\n") as f:
        json.dump(data, f, indent=2, ensure_ascii=False)
        f.write("\n")


def compare(
    recorded: dict[str, Example], site: dict[str, Example], keys: list[str]
) -> dict[str, list[str]]:
    """Codes that are new, changed or withdrawn within the categories read."""
    names = {CATEGORIES[key] for key in keys}
    known = {code: row for code, row in recorded.items() if row.category in names}
    return {
        "new": sorted(set(site) - set(known)),
        "changed": sorted(c for c in set(site) & set(known) if site[c] != known[c]),
        "withdrawn": sorted(set(known) - set(site)),
    }


def check_output_dir(output_dir: Path) -> Path:
    """Refuse a download folder inside this public repository."""
    resolved = output_dir.resolve()
    if resolved == REPO_ROOT or REPO_ROOT in resolved.parents:
        raise ValueError(
            f"{output_dir} is inside this public repository. Orcina's example files "
            "carry no licence to redistribute them; choose a private folder."
        )
    return resolved


def download_example(
    session: requests.Session, example: Example, output_dir: Path, keep_zip: bool = True
) -> Path:
    """Download and unpack one example into <output_dir>/<code>/<updated>/.

    The date folder keeps a re-issued example beside the earlier copy.
    """
    target = output_dir / example.code / (example.updated or "undated")
    target.mkdir(parents=True, exist_ok=True)
    zip_path = target / unquote(example.zip_url.rsplit("/", 1)[-1])
    with session.get(example.zip_url, stream=True, timeout=120) as response:
        response.raise_for_status()
        with open(zip_path, "wb") as f:
            for chunk in response.iter_content(chunk_size=1 << 16):
                f.write(chunk)
    with zipfile.ZipFile(zip_path) as archive:
        archive.extractall(target / "files")
    if not keep_zip:
        zip_path.unlink()
    return target


def remove_binaries(folder: Path) -> int:
    """Delete native OrcaFlex and OrcaWave files; return how many were deleted."""
    doomed = [
        path
        for path in folder.rglob("*")
        if path.is_file() and path.suffix.lower() in BINARY_EXTENSIONS
    ]
    for path in doomed:
        path.unlink()
    return len(doomed)


def build_parser() -> argparse.ArgumentParser:
    parser = argparse.ArgumentParser(
        description="Check the Orcina examples site for new or re-issued examples",
        epilog="Categories: " + ", ".join(f"{k} {v}" for k, v in CATEGORIES.items()),
    )
    parser.add_argument(
        "--categories", nargs="+", choices=list(CATEGORIES), metavar="KEY",
        help="category pages to read (default: all)",
    )
    parser.add_argument(
        "--index", type=Path, default=DEFAULT_INDEX, help="recorded index file"
    )
    parser.add_argument(
        "--write-index", action="store_true",
        help="record the site in the index (all categories only)",
    )
    parser.add_argument(
        "--download", nargs="+", metavar="CODE", default=[],
        help="examples to download, for example K05 L06 (needs --output-dir)",
    )
    parser.add_argument(
        "--output-dir", type=Path, help="private download folder, outside this repository"
    )
    parser.add_argument(
        "--delete-zips", action="store_true", help="delete each zip after unpacking"
    )
    parser.add_argument(
        "--delete-binaries", action="store_true",
        help="delete native files after unpacking, keeping scripts, text and PDFs",
    )
    return parser


def main(argv: Optional[list[str]] = None) -> int:
    """Return 0 when the index matches the site, 3 when it does not, 1 on failure."""
    parser = build_parser()
    args = parser.parse_args(argv)
    keys = args.categories or list(CATEGORIES)
    if args.write_index and args.categories:
        parser.error("--write-index records the whole site; leave out --categories")
    if args.download and args.output_dir is None:
        parser.error("--download needs --output-dir")

    session = requests.Session()
    session.headers.update({"User-Agent": "OrcaFlexExamplesUpdater/2.0"})
    try:
        output_dir = check_output_dir(args.output_dir) if args.download else None
        recorded = load_index(args.index)
        site = fetch_examples(session, keys)
        changes = compare(recorded, site, keys)
        for kind, codes in changes.items():
            for code in codes:
                row = site.get(code) or recorded[code]
                print(f"{kind:9} {code} {row.title} (site date {row.updated})")
        print(
            f"{len(site)} examples on the site; "
            + ", ".join(f"{len(codes)} {kind}" for kind, codes in changes.items())
        )

        codes = [code.upper() for code in args.download]
        unknown = [code for code in codes if code not in site]
        if unknown:
            raise ValueError(f"not on the pages read: {', '.join(unknown)}")
        for code in codes:
            time.sleep(REQUEST_DELAY_S)
            folder = download_example(
                session, site[code], output_dir, keep_zip=not args.delete_zips
            )
            if args.delete_binaries:
                remove_binaries(folder / "files")
            print(f"downloaded {code} to {folder}")

        if args.write_index:
            write_index(args.index, site)
            print(f"index written: {args.index}")
            return 0
    except (requests.RequestException, SiteFormatError, ValueError, OSError,
            zipfile.BadZipFile) as error:
        logger.error("%s", error)
        return 1
    return 3 if any(changes.values()) else 0


if __name__ == "__main__":
    sys.exit(main())
