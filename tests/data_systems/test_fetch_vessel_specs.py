# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Offline retrieval contracts; no transport reaches a real site."""

import json
import re
import runpy
from copy import deepcopy
from pathlib import Path
from tempfile import TemporaryDirectory
from urllib.parse import urlsplit

import pytest

ROOT = Path(__file__).resolve().parents[2]
MANIFEST = ROOT / "assets/data/vessel_specs_provenance.json"


@pytest.fixture(name="tmp_path")
def cleaned_output(tmp_path):
    """Remove each test's output while using pytest's external temporary root."""
    with TemporaryDirectory(dir=tmp_path) as directory:
        yield Path(directory)


@pytest.fixture
def fetcher():
    script = ROOT / "scripts/fetch_vessel_specs.py"
    assert script.exists(), "Reproducible retrieval helper is required"
    return runpy.run_path(str(script))["retrieve"]


@pytest.fixture
def template():
    roles = ["access_policy", "fleet_page", "fleet_page", "access_policy"]
    roles += ["fleet_page"] * 3 + ["specification"] * 4
    sources = []
    for index, role in enumerate(roles):
        site = "example.org" if index < 3 else "example.net"
        suffix = "robots.txt" if role == "access_policy" else str(index)
        url = f"https://{site}/{suffix}"
        sources.append(
            {
                "source_url": url,
                "resolved_url": url,
                "retrieved_utc": "2026-10-11T12:00:00Z",
                "sha256": "a" * 64,
                "size_bytes": 42,
                "status": "pending",
                "role": role,
                "source_vintage": "Synthetic fixture",
                "licence_terms": "Synthetic fixture; no real vessel facts.",
            }
        )
    return {
        "retrieval_policy": json.loads(MANIFEST.read_text())["retrieval_policy"],
        "refused_sites": [],
        "sources": sources,
    }


@pytest.fixture
def committed():
    result = json.loads(MANIFEST.read_text())
    result.pop("assembly", None)
    sites = {}
    for index, source in enumerate(result["sources"]):
        host = urlsplit(source["source_url"]).netloc
        site = sites.setdefault(host, f"site{len(sites)}.example.org")
        suffix = "robots.txt" if source["role"] == "access_policy" else str(index)
        source["source_url"] = f"https://{site}/{suffix}"
    return result


def shape(value):
    if isinstance(value, dict):
        return {key: shape(item) for key, item in value.items()}
    if isinstance(value, list):
        return [shape(item) for item in value]
    return None


def transport(url, user_agent, timeout):
    assert user_agent == "PublicVesselSpecResearch/1.1"
    assert re.fullmatch(r"^[A-Za-z0-9._-]+/[0-9]+(\.[0-9]+)*$", user_agent)
    assert timeout == 30
    body = b"User-agent: *\nAllow: /\n" if url.endswith("robots.txt") else b"facts"
    return 200, url, body


def test_emitted_manifest_contract(fetcher, committed, tmp_path):
    output = tmp_path / "raw"
    result = fetcher(committed, output, ROOT, transport=transport, pause=lambda _: None)
    assert shape(result) == shape(committed)
    saved = json.loads((output / MANIFEST.name).read_text())
    assert saved == result
    assert len(list(output.glob("*.document"))) == len(committed["sources"])
    assert result["refused_sites"] == []
    assert all(source["status"] == "retrieved" for source in result["sources"])


def test_third_site_refusal_leaves_other_sites(fetcher, template, tmp_path):
    third = deepcopy(template["sources"][:2])
    for source in third:
        source["source_url"] = source["source_url"].replace(
            "example.org", "third.example.org"
        )
    template["sources"].extend(third)
    calls = []

    def refused(url, user_agent, timeout):
        calls.append(url)
        if url == "https://third.example.org/1":
            return 403, url, b"refused"
        return transport(url, user_agent, timeout)

    result = fetcher(template, tmp_path, ROOT, transport=refused, pause=lambda _: None)
    assert result["refused_sites"] == [
        {"site": "third.example.org", "reason": "HTTP refusal or redirect: 403"}
    ]
    assert sum(s["status"] == "retrieved" for s in result["sources"]) == 11
    assert result["sources"][-2:] == third
    assert len(calls) == 13


@pytest.mark.parametrize("status", [401, 403, 429])
def test_refusal_stops_only_affected_site(fetcher, template, tmp_path, status):
    calls = []

    def refused(url, user_agent, timeout):
        calls.append(url)
        if url == "https://example.org/1":
            return status, url, b"refused"
        return transport(url, user_agent, timeout)

    result = fetcher(template, tmp_path, ROOT, transport=refused, pause=lambda _: None)
    assert "https://example.org/2" not in calls
    assert calls.count("https://example.org/1") == 1
    assert "https://example.net/4" in calls
    assert len(result["refused_sites"]) == 1
    assert "hand-assembled" in result["assembly"]
    assert result["sources"][1] == template["sources"][1]
    assert result["sources"][0] == template["sources"][0]


def test_robots_disallow_stops_site(fetcher, template, tmp_path):
    calls = []

    def disallowed(url, user_agent, timeout):
        calls.append(url)
        return 200, url, b"User-agent: *\nDisallow: /\n"

    result = fetcher(
        template, tmp_path, ROOT, transport=disallowed, pause=lambda _: None
    )
    assert calls == ["https://example.org/robots.txt", "https://example.net/robots.txt"]
    assert len(result["refused_sites"]) == 2


def test_checkout_output_is_refused(fetcher, template, tmp_path):
    with pytest.raises(ValueError, match="outside"):
        fetcher(template, ROOT, ROOT, transport=transport)
    checkout = tmp_path / "checkout"
    checkout.mkdir()
    alias = tmp_path / "alias"
    alias.symlink_to(checkout, target_is_directory=True)
    with pytest.raises(ValueError, match="outside"):
        fetcher(template, alias / "raw", checkout, transport=transport)


def test_existing_output_is_not_overwritten(fetcher, template, tmp_path):
    existing = tmp_path / "preserved"
    existing.write_bytes(b"original")
    with pytest.raises(ValueError, match="empty"):
        fetcher(template, tmp_path, ROOT, transport=transport)
    assert existing.read_bytes() == b"original"


def test_challenge_is_not_retried(fetcher, template, tmp_path):
    calls = []

    def challenged(url, user_agent, timeout):
        calls.append(url)
        return 200, url, b"<html>Verify you are human</html>"

    result = fetcher(
        template, tmp_path, ROOT, transport=challenged, pause=lambda _: None
    )
    assert len(calls) == 2
    assert len(result["refused_sites"]) == 2


def test_single_transient_retry_obeys_site_pause(fetcher, template, tmp_path):
    calls = []
    pauses = []

    def transient(url, user_agent, timeout):
        calls.append(url)
        if len(calls) == 1:
            raise TimeoutError
        return transport(url, user_agent, timeout)

    result = fetcher(template, tmp_path, ROOT, transport=transient, pause=pauses.append)
    assert len(calls) == 12
    assert pauses == [3] * 10
    assert not result["refused_sites"]


def robots_transport(policies, calls=None):
    """Serve per-site robots text; content pages return synthetic facts."""

    def served(url, user_agent, timeout):
        if calls is not None:
            calls.append(url)
        if url.endswith("robots.txt"):
            return 200, url, policies[urlsplit(url).netloc].encode()
        return transport(url, user_agent, timeout)

    return served


ALLOW = "User-agent: *\nAllow: /\n"


@pytest.mark.parametrize(
    "robots,expected",
    [
        ("User-agent: *\nCrawl-delay: 10\nAllow: /\n", 10),
        ("User-agent: *\nCrawl-delay: 30\nAllow: /\n", 30),
        ("User-agent: *\nCrawl-delay: 1\nAllow: /\n", 3),
        ("User-agent: *\nCrawl-delay: 4.2\nAllow: /\n", 5),
        ("User-agent: *\nCrawl-delay: 10.0\nAllow: /\n", 10),
        (
            "User-agent: PublicVesselSpecResearch\nCrawl-delay: 20\nAllow: /\n\n"
            "User-agent: *\nCrawl-delay: 5\nAllow: /\n",
            20,
        ),
        ("User-agent: OtherBot\nCrawl-delay: 60\n\n" + ALLOW, 3),
        ("\ufeffUser-agent: *\nCrawl-delay: 30\n", 30),
        ("User-agent: *\nCrawl-delay: 4.0000000000000001\n", 5),
        (
            "User-agent: PublicVesselSpecResearch\nAllow: /\n\n"
            "User-agent: PublicVesselSpecResearch\nCrawl-delay: 30\n",
            30,
        ),
        (
            "User-agent: *\nCrawl-delay: 60\n\n"
            "User-agent: PublicVesselSpecResearch\nCrawl-delay: 10\n"
            "User-agent: OtherBot\nUser-agent: PublicVesselSpecResearch\n"
            "Crawl-delay: 30\n",
            30,
        ),
        (ALLOW + "\nUser-agent: *\nCrawl-delay: 30\n", 30),
        (
            "User-agent: PublicVesselSpecResearch\nAllow: /\n\n"
            + ALLOW
            + "Crawl-delay: 30\n",
            3,
        ),
    ],
    ids=[
        "ten",
        "thirty",
        "below-minimum",
        "fractional-rounds-up",
        "decimal-integer",
        "agent-specific",
        "other-agent",
        "byte-order-mark",
        "fraction-beyond-float-precision",
        "repeated-specific-group",
        "longest-applicable-delay",
        "repeated-wildcard",
        "specific-group-without-delay",
    ],
)
def test_advertised_crawl_delay_sets_site_pause(
    fetcher, template, tmp_path, robots, expected
):
    pauses = []
    policies = {"example.org": robots, "example.net": ALLOW}
    result = fetcher(
        template,
        tmp_path,
        ROOT,
        transport=robots_transport(policies),
        pause=pauses.append,
    )
    assert not result["refused_sites"]
    # example.org: two content pages follow its robots; example.net: seven.
    assert pauses == [expected] * 2 + [3] * 7


def test_large_delay_elapses_before_next_request(fetcher, template, tmp_path):
    delay = 10_000_000_000
    elapsed = 0
    request_times = []
    template["sources"] = template["sources"][:2]
    site = urlsplit(template["sources"][0]["source_url"]).netloc
    served = robots_transport({site: f"User-agent: *\nCrawl-delay: {delay}\n"})

    def pause(seconds):
        nonlocal elapsed
        if seconds > (2**63 - 1) // 1_000_000_000:
            raise OverflowError("sleep interval exceeds signed nanosecond range")
        assert seconds > 0
        elapsed += seconds
        assert elapsed <= delay

    def timed_transport(url, user_agent, timeout):
        request_times.append(elapsed)
        return served(url, user_agent, timeout)

    result = fetcher(template, tmp_path, ROOT, transport=timed_transport, pause=pause)
    assert request_times == [0, delay]
    assert not result["refused_sites"]
    assert json.loads((tmp_path / MANIFEST.name).read_text(encoding="utf-8")) == result


def test_crawl_delay_applies_to_retry(fetcher, template, tmp_path):
    calls = []
    pauses = []
    served = robots_transport(
        {"example.org": "User-agent: *\nCrawl-delay: 10\n", "example.net": ALLOW},
        calls,
    )

    def transient(url, user_agent, timeout):
        if url == "https://example.org/1" and calls.count(url) == 0:
            calls.append(url)
            raise TimeoutError
        return served(url, user_agent, timeout)

    result = fetcher(template, tmp_path, ROOT, transport=transient, pause=pauses.append)
    assert not result["refused_sites"]
    assert calls.count("https://example.org/1") == 2
    assert pauses[:3] == [10, 10, 10]
    assert pauses[3:] == [3] * 7


@pytest.mark.parametrize("value", ["ten", "-5", "nan", "inf", "4_.2"])
def test_unreadable_crawl_delay_stops_site(fetcher, template, tmp_path, value):
    calls = []
    policies = {
        "example.org": f"User-agent: *\nCrawl-delay: {value}\nAllow: /\n",
        "example.net": ALLOW,
    }
    result = fetcher(
        template,
        tmp_path,
        ROOT,
        transport=robots_transport(policies, calls),
        pause=lambda _: None,
    )
    assert result["refused_sites"] == [
        {"site": "example.org", "reason": "Robots crawl delay unreadable"}
    ]
    assert "https://example.org/1" not in calls
    assert "https://example.net/4" in calls
    assert result["sources"][:3] == template["sources"][:3]
