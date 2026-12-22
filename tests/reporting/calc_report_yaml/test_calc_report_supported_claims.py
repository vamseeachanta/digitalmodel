"""Tests for supported role claims and illustrative calc-report notices."""

import subprocess
from datetime import date
from html import escape as html_escape
from pathlib import Path

import pytest
import yaml


ILLUSTRATIVE_LINE = (
    "Illustrative example: values are typed inputs for demonstration, "
    "not a project calculation."
)


def _base_data():
    return {
        "metadata": {
            "title": "Synthetic Check",
            "doc_id": "SYN-001",
            "revision": 1,
            "date": "2026-01-01",
            "status": "draft",
        },
        "inputs": [
            {"name": "Load", "symbol": "P", "value": 100, "unit": "kN"},
        ],
        "methodology": {
            "description": "Synthetic method.",
            "standard": "Synthetic criterion",
            "equations": [
                {
                    "id": 1,
                    "name": "Unity",
                    "latex": "UC = P/R",
                    "description": "Synthetic ratio.",
                },
            ],
        },
        "outputs": [
            {"name": "Unity", "symbol": "UC", "value": 0.5, "unit": "-"},
        ],
        "references": ["Synthetic reference"],
    }


def _render_both(data):
    from generate_calc_report import load_and_validate, render_html, render_markdown

    checked = load_and_validate(data)
    markdown = render_markdown(checked)
    return markdown, render_html(checked, markdown)


def _generate_both(input_path, output_dir):
    from generate_calc_report import generate_report

    html_path = output_dir / "out.html"
    md_path = output_dir / "out.md"
    generate_report(str(input_path), output_path=str(html_path))
    generate_report(str(input_path), fmt="md", output_path=str(md_path))
    return md_path.read_text(encoding="utf-8"), html_path.read_text(encoding="utf-8")


def _write_input(tmp_path, data):
    path = tmp_path / "input.yaml"
    path.write_text(yaml.safe_dump(data, sort_keys=False), encoding="utf-8")
    return path


def _git_repo(tmp_path):
    repo = tmp_path / "repo"
    repo.mkdir()
    subprocess.run(["git", "init"], cwd=repo, check=True, capture_output=True)
    return repo


def test_plain_string_reviewer_is_omitted_and_warns_once(capsys):
    data = _base_data()
    data["metadata"]["reviewer"] = "Reviewer"

    markdown, html = _render_both(data)

    assert "Reviewer" not in markdown
    assert "<strong>Reviewer</strong>" not in html
    warning = capsys.readouterr().err
    assert "metadata.reviewer" in warning
    assert "Reviewer" not in warning


@pytest.mark.parametrize("role_key", ["reviewer", "approver"])
def test_role_word_mapping_with_date_is_omitted(role_key):
    data = _base_data()
    data["metadata"][role_key] = {"name": "Independent Reviewer", "date": "2026-02-01"}

    markdown, html = _render_both(data)

    assert "Independent Reviewer" not in markdown
    assert "Independent Reviewer" not in html
    assert role_key.title() not in markdown
    assert f"<strong>{role_key.title()}</strong>" not in html


@pytest.mark.parametrize("role_key", ["reviewer", "approver"])
def test_person_role_mapping_with_date_is_printed(role_key):
    data = _base_data()
    data["metadata"][role_key] = {"name": "A. Example", "date": "2026-02-01"}

    markdown, html = _render_both(data)

    label = role_key.title()
    assert f"{label}: A. Example (2026-02-01)" in markdown
    assert f"<strong>{label}</strong>A. Example (2026-02-01)" in html


@pytest.mark.parametrize(
    "role_value",
    [
        {"name": "A. Example"},
        {"name": "A. Example", "date": "not-a-date"},
    ],
)
def test_role_mapping_without_iso_date_is_omitted(role_value):
    data = _base_data()
    data["metadata"]["reviewer"] = role_value

    markdown, html = _render_both(data)

    assert "Reviewer" not in markdown
    assert "<strong>Reviewer</strong>" not in html


def test_checker_requires_person_name_and_verification_date():
    data = _base_data()
    data["verification"] = {
        "checker": "A. Example",
        "date": "2026-02-01",
        "method": "Synthetic independent check",
        "status": "verified",
    }

    markdown, html = _render_both(data)

    assert "Checker:** A. Example (2026-02-01)" in markdown
    assert "A. Example" in html
    assert "Synthetic independent check" in html
    assert "verified" in html


def test_program_checker_is_omitted_but_verification_card_stays(capsys):
    data = _base_data()
    data["verification"] = {
        "checker": "solver v2.21",
        "date": "2026-02-01",
        "method": "Synthetic comparison",
        "status": "verified",
    }

    markdown, html = _render_both(data)

    assert "Checker" not in markdown
    assert "<strong>Checker:</strong>" not in html
    assert "Synthetic comparison" in markdown
    assert "Synthetic comparison" in html
    assert "**Status:** verified" not in markdown
    assert "<strong>Status:</strong> verified" not in html
    warning = capsys.readouterr().err
    assert "verification.status" in warning


def test_verification_without_checker_builds(capsys):
    data = _base_data()
    data["verification"] = {
        "date": "2026-02-01",
        "method": "Synthetic comparison",
        "status": "verified",
    }

    markdown, html = _render_both(data)

    assert "Checker" not in markdown
    assert "<strong>Checker:</strong>" not in html
    assert "**Status:** verified" not in markdown
    assert "<strong>Status:</strong> verified" not in html
    assert "Synthetic comparison" in html
    warning = capsys.readouterr().err
    assert "verification.status" in warning


@pytest.mark.parametrize(
    "verification",
    [
        {
            "checker": "solver v2.21",
            "date": "2026-02-01",
            "method": "Synthetic comparison",
            "findings": "Synthetic findings.",
            "status": "PASS",
        },
        {
            "date": "2026-02-01",
            "method": "Synthetic comparison",
            "findings": "Synthetic findings.",
            "status": "free text review status",
        },
    ],
)
def test_verification_status_without_printed_checker_is_omitted(verification, capsys):
    data = _base_data()
    data["verification"] = verification

    markdown, html = _render_both(data)

    assert "**Checker:**" not in markdown
    assert "<strong>Checker:</strong>" not in html
    assert "Synthetic comparison" in markdown
    assert "Synthetic comparison" in html
    assert "Synthetic findings." in markdown
    assert "Synthetic findings." in html
    assert f"**Status:** {verification['status']}" not in markdown
    assert f"<strong>Status:</strong> {html_escape(verification['status'])}" not in html
    warning = capsys.readouterr().err
    assert warning.count("verification.status") == 1
    assert verification["status"] not in warning


def test_verification_status_with_printed_checker_is_printed(capsys):
    data = _base_data()
    data["verification"] = {
        "checker": "C. Example",
        "date": "2026-02-01",
        "method": "Synthetic comparison",
        "findings": "Synthetic findings.",
        "status": "free text review status",
    }

    markdown, html = _render_both(data)

    assert "**Checker:** C. Example (2026-02-01)" in markdown
    assert "<strong>Checker:</strong> C. Example (2026-02-01)" in html
    assert "**Status:** free text review status" in markdown
    assert "<strong>Status:</strong> free text review status" in html
    assert capsys.readouterr().err == ""


@pytest.mark.parametrize(
    "author",
    [
        "Generator (automated)",
        "GPT model",
        "repo/name",
        "Example Engineering",
        "XLSX Auto-Extraction (WRK-1247)",
        "xlsx-poc-v2 pipeline",
        "Test Author",
        "Reviewer 1",
        "Independent Checker",
        "QA Reviewer",
        "TBC",
        "To be confirmed",
        "ChatGPT",
        "gpt4",
        "Python",
        "Excel",
        "calc_module.py",
        "noreply@<vendor>.com",
        "QA Dept",
        "",
        "   ",
        r"Example\Name",
        "Example Team",
    ],
)
def test_non_person_author_is_omitted(author):
    data = _base_data()
    data["metadata"]["author"] = author

    markdown, html = _render_both(data)

    assert "Author" not in markdown
    assert "<strong>Author</strong>" not in html
    if author.strip():
        assert author not in markdown
        assert author not in html


@pytest.mark.parametrize(
    "author",
    [
        "A. Example",
        "Example-Synthetic",
        "O'Example",
        "Example",
        "例子",
        "Пример",
        "مثال",
        "Claude Example",
        "Example Na",
        "Na Example",
        "Example Na-sample",
        "Ai Example",
        "Ai Sample",
        "Example Ai",
    ],
)
def test_person_author_is_printed(author):
    with_author = _base_data()
    with_author["metadata"]["author"] = author
    markdown, html = _render_both(with_author)
    assert f"Author: {author}" in markdown
    assert f"<strong>Author</strong>{html_escape(author)}" in html


@pytest.mark.parametrize(
    "author, printable_without_refusing_element",
    [
        ("Example 2", "Example"),
        ("Spreadsheet", "Example"),
    ],
)
def test_non_person_author_isolated_guard_reasons(
    author, printable_without_refusing_element
):
    from calc_report_html import is_printable_person_name

    data = _base_data()
    data["metadata"]["author"] = author

    markdown, html = _render_both(data)

    assert "Author" not in markdown
    assert "<strong>Author</strong>" not in html
    assert not is_printable_person_name(author)
    assert is_printable_person_name(printable_without_refusing_element)


@pytest.mark.parametrize(
    "author",
    [
        "J.R. Example",
        "Example, A.B.",
        "A.Example",
        "Example P.Eng.",
        "Example, PE",
    ],
)
def test_initialed_person_author_is_printed(author):
    data = _base_data()
    data["metadata"]["author"] = author

    markdown, html = _render_both(data)

    assert f"Author: {author}" in markdown
    assert f"<strong>Author</strong>{html_escape(author)}" in html


@pytest.mark.parametrize(
    "author",
    [
        "Claude Opus",
        "Claude Sonnet",
        "Gemini Pro",
        "GitHub Copilot",
        "OpenAI Codex",
        "Microsoft Excel",
        "Claude-Code",
        "claude  code",
        "ChatGPT Plus",
        "Copilot Chat",
        "Codex CLI",
        "Excel Workbook",
        "LLM",
        "AI Assistant",
        "OpenAI",
        "Calc Engine",
        "Spreadsheet",
        "Automated",
        "Automated Example",
        "AI Solver",
    ],
)
def test_tool_phrase_author_is_omitted(author):
    data = _base_data()
    data["metadata"]["author"] = author

    markdown, html = _render_both(data)

    assert "Author" not in markdown
    assert "<strong>Author</strong>" not in html
    assert author not in markdown
    assert html_escape(author) not in html


@pytest.mark.parametrize("author", ["Claude Example", "Gemini Example"])
def test_tool_given_name_author_is_printed(author):
    data = _base_data()
    data["metadata"]["author"] = author

    markdown, html = _render_both(data)

    assert f"Author: {author}" in markdown
    assert f"<strong>Author</strong>{html_escape(author)}" in html


@pytest.mark.parametrize(
    "author",
    [
        "TBA",
        "na",
        "NA",
        "nA",
        "ai",
        "AI",
        "Ai",
        "To be assigned",
        "Not assigned",
        "Your Name",
    ],
)
def test_placeholder_author_is_omitted(author):
    data = _base_data()
    data["metadata"]["author"] = author

    markdown, html = _render_both(data)

    assert "Author" not in markdown
    assert "<strong>Author</strong>" not in html


def test_person_name_guard_documents_refusal_limit():
    from calc_report_html import is_printable_person_name

    expected = (
        "The guard is a refusal list and cannot prove that a name is a "
        "person's, so a string outside its lists is printed. Programs must "
        "not write role fields, which the tests of the two producers hold."
    )

    assert is_printable_person_name.__doc__ == expected


def test_missing_author_builds():

    without_author = _base_data()
    markdown, html = _render_both(without_author)
    assert "Author" not in markdown
    assert "<strong>Author</strong>" not in html


def test_illustrative_line_is_first_text_after_title():
    markdown, html = _render_both(_base_data())

    assert markdown.count(ILLUSTRATIVE_LINE) == 1
    lines = [line for line in markdown.splitlines() if line.strip()]
    assert lines[0] == "# Synthetic Check"
    assert lines[1] == ILLUSTRATIVE_LINE

    assert html.count(ILLUSTRATIVE_LINE) == 1
    title_index = html.index('<h1 class="report-title">Synthetic Check</h1>')
    line_index = html.index(ILLUSTRATIVE_LINE)
    chips_index = html.index('<div class="meta-chips">')
    assert title_index < line_index < chips_index


def test_computed_by_suppresses_line_without_reference_in_both_outputs(tmp_path):
    repo = _git_repo(tmp_path)
    module = repo / "calc_module.py"
    module.write_text("VALUE = 1\n", encoding="utf-8")
    subprocess.run(["git", "add", "calc_module.py"], cwd=repo, check=True)
    data = _base_data()
    data["metadata"]["computed_by"] = "calc_module.py"
    input_path = _write_input(repo, data)

    markdown, html = _generate_both(input_path, tmp_path)

    assert ILLUSTRATIVE_LINE not in markdown
    assert ILLUSTRATIVE_LINE not in html
    assert "Computed by" not in markdown
    assert "Computed by" not in html
    assert "calc_module.py" not in markdown
    assert "calc_module.py" not in html


@pytest.mark.parametrize(
    "computed_by, setup",
    [
        ("", None),
        ("missing.py", None),
        ("calc_module.py", "untracked"),
        ("ignored.py", "ignored"),
        ("input.yaml", "input"),
        (".git/HEAD", None),
        ("README.md", "tracked_md"),
    ],
)
def test_invalid_computed_by_raises_validation_error(tmp_path, computed_by, setup):
    repo = _git_repo(tmp_path)
    data = _base_data()
    data["metadata"]["computed_by"] = computed_by
    input_path = _write_input(repo, data)
    if setup == "untracked":
        (repo / computed_by).write_text("VALUE = 1\n", encoding="utf-8")
    elif setup == "ignored":
        (repo / ".gitignore").write_text("ignored.py\n", encoding="utf-8")
        (repo / computed_by).write_text("VALUE = 1\n", encoding="utf-8")
    elif setup == "tracked_md":
        (repo / computed_by).write_text("# Synthetic\n", encoding="utf-8")
        subprocess.run(["git", "add", computed_by], cwd=repo, check=True)

    from generate_calc_report import generate_report

    with pytest.raises(ValueError, match="metadata.computed_by"):
        generate_report(str(input_path), output_path=str(tmp_path / "out.html"))


def test_computed_by_outside_checkout_keeps_sentence_and_warns(tmp_path, capsys):
    data = _base_data()
    data["metadata"]["computed_by"] = "calc_module.py"
    input_path = _write_input(tmp_path, data)

    markdown, html = _generate_both(input_path, tmp_path)

    assert ILLUSTRATIVE_LINE in markdown
    assert ILLUSTRATIVE_LINE in html
    warning = capsys.readouterr().err
    assert "metadata.computed_by" in warning
    assert "calc_module.py" not in warning


def test_unquoted_yaml_dates_print_roles_and_verification(tmp_path):
    input_path = tmp_path / "input.yaml"
    input_path.write_text(
        """
metadata:
  title: Synthetic Check
  doc_id: SYN-001
  revision: 1
  date: '2026-01-01'
  status: approved
  independent_check: {method: Hand calculation, result: Ratio confirmed}
  reviewer:
    name: A. Example
    date: 2026-02-01
  approver:
    name: B. Example
    date: 2026-02-02
inputs:
  - name: Load
    symbol: P
    value: 100
    unit: kN
methodology:
  description: Synthetic method.
  standard: Synthetic criterion
  equations:
    - id: 1
      name: Unity
      latex: UC = P/R
      description: Synthetic ratio.
outputs:
  - name: Unity
    symbol: UC
    value: 0.5
    unit: '-'
verification:
  checker: C. Example
  date: 2026-02-03
  method: Synthetic comparison
  status: verified
references:
  - Synthetic reference
""",
        encoding="utf-8",
    )
    loaded = yaml.safe_load(input_path.read_text(encoding="utf-8"))
    assert isinstance(loaded["metadata"]["reviewer"]["date"], date)
    assert isinstance(loaded["metadata"]["approver"]["date"], date)
    assert isinstance(loaded["verification"]["date"], date)

    markdown, html = _generate_both(input_path, tmp_path)

    assert "Reviewer: A. Example (2026-02-01)" in markdown
    assert "Approver: B. Example (2026-02-02)" in markdown
    assert "**Checker:** C. Example (2026-02-03)" in markdown
    assert "**Status:** APPROVED" in markdown
    assert "\n**Status:** verified" in markdown
    assert "<strong>Reviewer</strong>A. Example (2026-02-01)" in html
    assert "<strong>Approver</strong>B. Example (2026-02-02)" in html
    assert "<strong>Checker:</strong> C. Example (2026-02-03)" in html
    assert '<span class="badge badge-approved">APPROVED</span>' in html
    assert "<strong>Status:</strong> verified" in html


def test_omitted_status_leaves_no_blank_chip_line():
    data = _base_data()
    data["metadata"]["status"] = "approved"
    data["metadata"]["independent_check"] = {
        "method": "Hand calculation", "result": "Ratio confirmed",
    }
    data["metadata"]["approver"] = {"name": "Approver", "date": "2026-02-01"}

    _, html = _render_both(data)

    chips_block = html.split('<div class="meta-chips">', 1)[1].split("</div>", 1)[0]
    assert not any(line and not line.strip() for line in chips_block.splitlines())


def test_datetime_yaml_values_omit_roles_and_statuses(tmp_path, capsys):
    input_path = tmp_path / "input.yaml"
    input_path.write_text(
        """
metadata:
  title: Synthetic Check
  doc_id: SYN-001
  revision: 1
  date: '2026-01-01'
  status: approved
  independent_check: {method: Hand calculation, result: Ratio confirmed}
  reviewer:
    name: A. Example
    date: 2026-02-01 01:02:03
  approver:
    name: B. Example
    date: 2026-02-02 01:02:03
inputs:
  - name: Load
    symbol: P
    value: 100
    unit: kN
methodology:
  description: Synthetic method.
  standard: Synthetic criterion
  equations:
    - id: 1
      name: Unity
      latex: UC = P/R
      description: Synthetic ratio.
outputs:
  - name: Unity
    symbol: UC
    value: 0.5
    unit: '-'
verification:
  checker: C. Example
  date: 2026-02-03 01:02:03
  method: Synthetic comparison
  status: verified
""",
        encoding="utf-8",
    )

    markdown, html = _generate_both(input_path, tmp_path)

    assert "Reviewer:" not in markdown
    assert "Approver:" not in markdown
    assert "**Status:** APPROVED" not in markdown
    assert "**Checker:**" not in markdown
    assert "\n**Status:** verified" not in markdown
    assert "Synthetic comparison" in markdown
    assert "<strong>Reviewer</strong>" not in html
    assert "<strong>Approver</strong>" not in html
    assert "<strong>Status</strong><span" not in html
    assert "<strong>Checker:</strong>" not in html
    assert "<strong>Status:</strong> verified" not in html
    assert "Synthetic comparison" in html
    warning = capsys.readouterr().err
    assert warning.count("metadata.status") == 2
    assert warning.count("verification.status") == 2


def test_removed_wording_search_over_generated_pages():
    cases = []
    for field, value in [
        ("reviewer", "Independent Reviewer"),
        ("author", "Generator (automated)"),
        ("author", "repo/name"),
        ("author", "Example Engineering"),
    ]:
        data = _base_data()
        data["metadata"][field] = value
        cases.append(data)

    checker_case = _base_data()
    checker_case["verification"] = {
        "checker": "solver v2.21",
        "date": "2026-02-01",
        "method": "Synthetic comparison",
        "status": "verified",
    }
    cases.append(checker_case)

    rendered = "\n".join(
        "\n".join(_render_both(data))
        for data in cases
    )
    lowered = rendered.lower()
    assert "independent reviewer" not in lowered
    assert "reviewer" not in lowered
    assert "checker" not in lowered
    assert "approver" not in lowered
    assert "(automated)" not in lowered
    assert "author" not in lowered


def test_signoff_identifies_assistance_and_each_input_source(tmp_path):
    data = _base_data()
    data["metadata"].update(
        status="approved",
        approver={"name": "B. Example", "date": "2026-02-02"},
        ai_assistance="Tool X drafted inputs <P> & R",
        independent_check={"method": "Hand calculation", "result": "100 / 200 = 0.5"},
    )
    data["inputs"][0]["source"] = "https://example.org/loads"
    data["inputs"].append(
        {"name": "Resistance", "symbol": "R", "value": 200, "unit": "kN"}
    )

    markdown, html = _generate_both(_write_input(tmp_path, data), tmp_path)
    for title in (markdown.split("## Inputs")[0], html.split('<div class="content">')[0]):
        assert "B. Example" in title and "APPROVED" in title
        assert "AI assistance" in title and "Tool X drafted inputs &lt;P&gt; &amp; R" in title
        assert "Sources" in title and "Resistance — not established" in title
        assert "Independent check" in title and "Hand calculation — 100 / 200 = 0.5" in title
    assert "Load — <https://example.org/loads>" in markdown
    assert '<a href="https://example.org/loads">Load</a>' in html


@pytest.mark.parametrize("source", [None, " ", "Local study", "javascript:alert(1)", "http://127.0.0.1"])
def test_legacy_draft_signoff_is_explicit(source):
    data = _base_data()
    data["inputs"][0]["source"] = source
    markdown, html = _render_both(data)
    for label, value in [
        ("AI assistance", "not stated"),
        ("Sources", "Load — not established"),
        ("Independent check", "not established"),
    ]:
        assert f"**{label}:** {value}" in markdown
        assert f"<strong>{label}</strong>{value}" in html


@pytest.mark.parametrize("fmt", ["html", "md"])
@pytest.mark.parametrize("check", [
    None, {}, " ", {"method": "Hand calculation"}, {"result": "Pass"},
    {"method": " ", "result": "Pass"}, {"method": "Second code", "result": "\t"},
    {"method": "Hand calculation", "result": "not established"},
])
def test_approval_requires_independent_method_and_result(tmp_path, fmt, check):
    from generate_calc_report import generate_report

    data = _base_data()
    data["metadata"].update(status="approved", approver={"name": "B. Example", "date": "2026-02-02"})
    if check is not None:
        data["metadata"]["independent_check"] = check
    target = tmp_path / f"report.{fmt}"
    with pytest.raises(ValueError, match="Independent check"):
        generate_report(_write_input(tmp_path, data), fmt=fmt, output_path=target)
    assert not target.exists()


def test_direct_rendering_cannot_bypass_approval_check():
    from generate_calc_report import load_and_validate, render_html, render_markdown

    data = load_and_validate(_base_data())
    data["verification"] = {
        "status": "Approved", "method": "Review", "checker": "C. Example", "date": "2026-02-03",
    }
    with pytest.raises(ValueError, match="Independent check"):
        render_markdown(data)
    with pytest.raises(ValueError, match="Independent check"):
        render_html(data, "")
