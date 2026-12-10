"""Global call ceilings: calls per minute, concurrent calls, queue and time."""

from __future__ import annotations

import asyncio
import time
from collections import deque
from collections.abc import Callable
from concurrent.futures import ThreadPoolExecutor
from typing import Any

from digitalmodel.deckhand_server.settings import Limits


class LimitReached(Exception):
    """A ceiling refused the call. ``status`` is the word written to the log."""

    def __init__(self, status: str, message: str) -> None:
        super().__init__(message)
        self.status = status


class RateWindow:
    """At most ``limit`` events in any 60 seconds."""

    def __init__(self, limit: int, clock: Callable[[], float] = time.monotonic) -> None:
        self._limit = limit
        self._clock = clock
        self._events: deque[float] = deque()

    def allow(self) -> bool:
        """Count one event, or return False without counting it."""
        now = self._clock()
        while self._events and now - self._events[0] >= 60.0:
            self._events.popleft()
        if len(self._events) >= self._limit:
            return False
        self._events.append(now)
        return True


class CallGate:
    """Runs calculations in a few worker threads, with a short queue.

    A Python thread cannot be stopped from outside. A call that passes its time
    limit is answered at once, but keeps its slot until the thread really ends,
    so slow calls can never add up to more than ``max_concurrent_calls``.
    """

    def __init__(
        self, limits: Limits, clock: Callable[[], float] = time.monotonic
    ) -> None:
        self._limits = limits
        self._rate = RateWindow(limits.calls_per_minute, clock)
        self._slots = asyncio.Semaphore(limits.max_concurrent_calls)
        self._waiting = 0
        self._pool = ThreadPoolExecutor(
            limits.max_concurrent_calls, thread_name_prefix="deckhand"
        )

    def count_call(self) -> None:
        """Count a call, valid or not, against the calls-per-minute ceiling."""
        if not self._rate.allow():
            raise LimitReached(
                "rate_limited",
                "Deckhand is at its calls-per-minute limit, which all users share. "
                "Try again in a minute.",
            )

    async def run(self, function: Callable[..., Any], *args: Any) -> Any:
        """Run ``function`` in a worker thread within the ceilings."""
        await self._take_slot()
        try:
            future = asyncio.get_running_loop().run_in_executor(
                self._pool, function, *args
            )
        except BaseException:
            self._slots.release()
            raise
        future.add_done_callback(self._release_slot)
        done, _ = await asyncio.wait({future}, timeout=self._limits.call_timeout_s)
        if not done:
            raise LimitReached("timeout", "The calculation passed its time limit.")
        return future.result()

    async def _take_slot(self) -> None:
        busy = LimitReached("busy", "Deckhand is busy. Try again in a few seconds.")
        if self._slots.locked():
            if self._waiting >= self._limits.max_queued_calls:
                raise busy
            self._waiting += 1
            try:
                await asyncio.wait_for(self._slots.acquire(), self._limits.queue_wait_s)
            except TimeoutError:
                raise busy from None
            finally:
                self._waiting -= 1
        else:
            await self._slots.acquire()

    def _release_slot(self, future: asyncio.Future) -> None:
        self._slots.release()
        if not future.cancelled():
            future.exception()  # mark as seen: nobody awaits an abandoned call
