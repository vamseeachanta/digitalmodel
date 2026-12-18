"""Offline checks for the public marketing list in #1801."""

import re
from pathlib import Path
from urllib.parse import unquote

import yaml


ROOT = Path(__file__).resolve().parents[2]
LIST = ROOT / "docs/marketing/hydrodynamics-linkedin-experts.yaml"


def test_expert_coverage_and_marketing_fields():
    experts = yaml.safe_load(LIST.read_text(encoding="utf-8"))
    assert isinstance(experts, list)
    handles = {expert["handle"].casefold(): expert["name"] for expert in experts}
    assert len(handles) == len(experts) >= 11
    assert handles["mattmosafer"] == "Mehdi Mosafer"

    for expert in experts:
        assert set(expert) == {
            "handle", "name", "role", "expertise", "active_posts",
            "engagement_status", "outreach_priority",
        }
        assert expert["name"].strip() and expert["role"].strip()
        tags = expert["expertise"]
        assert isinstance(tags, list) and tags
        assert all(isinstance(tag, str) and tag.strip() for tag in tags)
        assert expert["engagement_status"] == "noted"
        assert expert["outreach_priority"] in {"low", "medium", "high"}


def test_public_posts_match_their_authors():
    seen = set()
    for expert in yaml.safe_load(LIST.read_text(encoding="utf-8")):
        posts = expert["active_posts"]
        assert isinstance(posts, list) and posts
        for url in posts:
            match = re.fullmatch(
                r"https://www\.linkedin\.com/posts/([^_/]+)_"
                r"[\w%-]+-activity-(\d+)-[\w-]+",
                url,
            )
            assert match, url
            assert unquote(match[1]) == expert["handle"]
            assert match[2] not in seen, url
            seen.add(match[2])
