"""Sign-off rules shared by the standalone YAML generator and report engine."""

from collections.abc import Iterable, Mapping
from dataclasses import dataclass
from html import escape
from ipaddress import ip_address
from urllib.parse import urlsplit

MISSING = "not established"


def _line(value: object) -> str:
    return " ".join(value.split()) if isinstance(value, str) else ""


def _public_url(value: object) -> str | None:
    """Accept public HTTP(S) locators without fetching them."""
    if not isinstance(value, str):
        return None
    url = value.strip()
    if any(not c.isprintable() or c.isspace() or c in '<>"\\|' for c in url):
        return None
    try:
        parts = urlsplit(url)
        host = parts.hostname
        if parts.scheme not in ("http", "https") or not host or parts.username is not None:
            return None
        if parts.port == 0:
            return None
    except ValueError:
        return None
    try:
        public = ip_address(host).is_global
    except ValueError:
        labels = host.rstrip(".").split(".")
        public = (
            len(labels) > 1
            and all(label.replace("-", "").isalnum() for label in labels)
            and not labels[-1].isdigit()
            and labels[-1] not in {"local", "internal", "localhost"}
        )
    return url if public else None


def _markdown(text: str) -> str:
    return escape(text, quote=False).replace("|", "&#124;").replace("[", r"\[")


@dataclass(frozen=True)
class SignOff:
    assistance: str
    sources: list[tuple[str, str | None]]
    check: str

    def markdown_rows(self) -> list[tuple[str, str]]:
        sources = " · ".join(
            f"{_markdown(name)} — <{url}>" if url else f"{_markdown(name)} — {MISSING}"
            for name, url in self.sources
        )
        return [
            ("AI assistance", _markdown(self.assistance)),
            ("Sources", sources or MISSING),
            ("Independent check", _markdown(self.check)),
        ]


def sign_off(
    metadata: Mapping, inputs: Iterable[tuple[str, object]], *, approved: bool = False
) -> SignOff:
    """An approval requires explicit independent evidence, never an inferred pass."""
    assistance = metadata.get("ai_assistance")
    if assistance is not None and not isinstance(assistance, str):
        raise ValueError("AI assistance must describe the tool and its contribution as text")

    # Role initials in older reports identify a person, not an approval status.
    claims = [metadata.get("status"), metadata.get("approved_by")]
    claims.extend(
        row.get("approved") for row in metadata.get("revision_history", [])
        if str(row.get("rev")).strip() == str(metadata.get("revision")).strip()
    )
    approved = approved or any(_line(value).casefold() == "approved" for value in claims)
    check = metadata.get("independent_check")
    description = MISSING
    if check is not None or approved:
        method = _line(check.get("method")) if isinstance(check, Mapping) else ""
        result = _line(check.get("result")) if isinstance(check, Mapping) else ""
        missing = {"", MISSING, "none", "pending", "n/a", "tbd", "-", "—"}
        if method.casefold() in missing or result.casefold() in missing:
            raise ValueError("Independent check requires a method and result")
        description = f"{method} — {result}"
    return SignOff(
        _line(assistance) or "not stated",
        [(_line(name), _public_url(source)) for name, source in inputs],
        description,
    )
