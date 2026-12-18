"""Run one scheduled queue poll. Network publication is opt-in."""

import argparse
import logging
import os
import tempfile
from contextlib import ExitStack, contextmanager
from pathlib import Path

from .queue_git import refresh, transition
from .validate_manifest import ROOT, validate_manifest
from .worker import process


@contextmanager
def poll_lock(queue):
    # Kernel locks expire even if a scheduled process is killed.
    with (queue / ".poll.lock").open("a+b") as lock:
        if os.name == "nt":
            import msvcrt

            msvcrt.locking(lock.fileno(), msvcrt.LK_NBLCK, 1)
        else:
            import fcntl

            fcntl.flock(lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
        yield


def quarantine(source, error):
    quarantine_dir = source.parent.parent / "quarantine"
    quarantine_dir.mkdir(exist_ok=True)
    dest = Path(tempfile.mkdtemp(dir=quarantine_dir))
    source.rename(dest / source.name)
    logging.error("quarantined %r in %s: %s", source.name, dest, error)


def ingest(root, inbox, sync):
    logging.info("scanning %s", inbox)
    if not inbox.is_dir():
        logging.warning("inbox unavailable: %s", inbox)
        return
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
        except OSError as exc:
            logging.error("skipping %r after filesystem error: %s", source.name, exc)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("task", choices=("ingest", "process"))
    parser.add_argument("--shared-inbox", type=Path)
    parser.add_argument(
        "--sync",
        action="store_true",
        help="sync and publish transitions to the configured private remote",
    )
    args = parser.parse_args()
    queue = ROOT / "queue"
    logs = queue / "logs"
    logs.mkdir(exist_ok=True)
    logging.basicConfig(
        level=logging.INFO,
        format="%(asctime)s %(levelname)s %(message)s",
        handlers=[logging.StreamHandler(), logging.FileHandler(logs / "poll.log")],
    )
    try:
        with ExitStack() as stack:
            try:
                stack.enter_context(poll_lock(queue))
            except (BlockingIOError, PermissionError):
                logging.info("another poll is running")
                return 0
            logging.info("starting %s sync=%s", args.task, args.sync)
            if args.sync:
                refresh(ROOT)
            if args.task == "ingest":
                ingest(ROOT, queue / "inbox", args.sync)
                if args.shared_inbox:
                    ingest(ROOT, args.shared_inbox.resolve(), args.sync)
            else:
                process(ROOT, args.sync)
            logging.info("finished %s", args.task)
    except Exception:
        logging.exception("poll failed")
        return 1


if __name__ == "__main__":
    raise SystemExit(main())
