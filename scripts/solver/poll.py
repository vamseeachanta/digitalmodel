"""Run one scheduled queue poll. Network publication is opt-in."""

import argparse
import logging
import os
import tempfile
from contextlib import contextmanager
from pathlib import Path

from .queue_git import refresh, transition
from .validate_manifest import ROOT, validate_manifest
from .worker import process


class QueueBusy(Exception):
    """Another poll of this checkout holds the lock."""


@contextmanager
def poll_lock(queue):
    # Kernel locks expire even if a scheduled process is killed.
    with (queue / ".poll.lock").open("a+b") as lock:
        try:
            if os.name == "nt":
                import msvcrt

                lock.seek(0)
                msvcrt.locking(lock.fileno(), msvcrt.LK_NBLCK, 1)
            else:
                import fcntl

                fcntl.flock(lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
        except (BlockingIOError, PermissionError) as error:
            raise QueueBusy from error
        yield


def quarantine(source, error):
    quarantine_dir = source.parent.parent / "quarantine"
    quarantine_dir.mkdir(exist_ok=True)
    dest = Path(tempfile.mkdtemp(dir=quarantine_dir))
    source.rename(dest / source.name)
    logging.error("quarantined %r in %s: %s", source.name, dest, error)


def ingest(root, inbox, sync):
    """Stage every valid bundle. Return how many were left behind by a file error."""
    logging.info("scanning %s", inbox)
    skipped = 0
    if not inbox.is_dir():
        logging.warning("inbox unavailable: %s", inbox)
        return skipped
    for source in sorted(inbox.iterdir()):
        if source.name == ".gitkeep" or source.name.startswith(".stage-"):
            continue
        try:
            try:
                validate_manifest(source / "job.yaml")
                for state in ("pending", "running", "completed", "failed"):
                    if (root / "queue" / state / source.name).exists():
                        raise ValueError(f"job ID already in {state}, use a new ID")
            except ValueError as exc:
                quarantine(source, exc)
                continue
            transition(root, source, "pending", sync)
        except OSError as error:
            if isinstance(error, FileNotFoundError) and not source.exists():
                logging.info("%r collected by another poller", source.name)
                continue
            # One unreadable bundle must not block the bundles after it.
            logging.error("left %r in the inbox for the next poll: %s", source.name, error)
            skipped += 1
    return skipped


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("task", choices=("ingest", "process"))
    parser.add_argument("--shared-inbox", type=Path)
    parser.add_argument(
        "--sync",
        action="store_true",
        help="sync and publish transitions to the private solver-queue remote",
    )
    args = parser.parse_args()
    queue = ROOT / "queue"
    logs = queue / "logs"
    logs.mkdir(parents=True, exist_ok=True)
    logging.basicConfig(
        level=logging.INFO,
        format="%(asctime)s %(levelname)s %(message)s",
        handlers=[logging.StreamHandler(), logging.FileHandler(logs / "poll.log")],
    )
    try:
        with poll_lock(queue):
            logging.info("starting %s sync=%s", args.task, args.sync)
            if args.sync:
                refresh(ROOT)
            problems = 0
            if args.task == "ingest":
                problems += ingest(ROOT, queue / "inbox", args.sync)
                if args.shared_inbox:
                    problems += ingest(ROOT, args.shared_inbox.resolve(), args.sync)
            else:
                problems += process(ROOT, args.sync)
            logging.info("finished %s", args.task)
            return 1 if problems else 0
    except QueueBusy:
        logging.info("another poll is running")
        return 0
    except Exception:
        logging.exception("poll failed")
        return 1


if __name__ == "__main__":
    raise SystemExit(main())
