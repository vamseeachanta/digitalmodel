"""Host map and publication remote, read from a local file outside the repository."""

import os
from pathlib import Path

import yaml

VARIABLE = "SOLVER_QUEUE_HOSTS"


def settings() -> dict:
    """The local settings. Their layout is config/solver-queue/hosts.example.yaml."""
    path = os.environ.get(VARIABLE)
    if not path:
        raise ValueError(f"set {VARIABLE} to the local copy of hosts.example.yaml")
    data = yaml.safe_load(Path(path).read_bytes())
    if not isinstance(data, dict) or not isinstance(data.get("hosts"), dict):
        raise ValueError(f"{path}: expected a 'hosts' mapping")
    return data


def hosts() -> dict:
    return settings()["hosts"]


def publication_remote() -> str:
    """Name of the Git remote for --sync, refused unless it is marked private."""
    publication = settings().get("publication") or {}
    remote = publication.get("remote")
    if not isinstance(remote, str) or not remote or remote.startswith("-"):
        raise ValueError("--sync needs publication.remote in the local settings")
    if publication.get("private") is not True:
        raise ValueError(f"refusing to publish job inputs to {remote!r}: not marked private")
    return remote
