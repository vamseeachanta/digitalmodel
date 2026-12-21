"""Every script that writes HTML is classified in the generated-page registry.

The docs build on main refuses an unclassified generator, but that job does not run on
pull requests. #5116 and #5159 each added a report builder without an entry, passed
every check and broke the docs build after the merge. This runs on every pull request;
the page regeneration itself stays in tests/capabilities/test_generated_html_freshness.py.
"""

from scripts import check_generated_html as checker


def test_every_html_generator_is_registered() -> None:
    assert checker.validate_registry(checker.REPO) == []
