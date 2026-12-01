"""In-memory store for the NORMA API: POST /api/external -> token, GET /api/session/TOKEN."""

from __future__ import annotations

import secrets
import threading
import time

from norma.config import Config

MAX_BYTES = 50 * 1024 * 1024
MAX_SESSIONS = 500
MAX_TOTAL_BYTES = 1024 * 1024 * 1024  # all payloads together
TTL_HOURS = 24.0

_store: dict[str, tuple[float, bytes, str]] = {}  # token -> (created, payload, client)
_lock = threading.Lock()


class Refused(Exception):
    """put() could not store the payload: reason is "client" (this address holds
    its share already) or "full" (the payload alone exceeds the byte budget)."""

    def __init__(self, reason: str) -> None:
        super().__init__(reason)
        self.reason = reason


def configure(cfg: Config) -> None:
    global TTL_HOURS, MAX_BYTES, MAX_SESSIONS, MAX_TOTAL_BYTES
    TTL_HOURS = float(cfg["api"]["ttlHours"])
    MAX_BYTES = int(float(cfg["api"]["maxMB"]) * 1024 * 1024)
    MAX_SESSIONS = int(cfg["api"]["maxSessions"])
    MAX_TOTAL_BYTES = int(float(cfg["api"]["maxTotalMB"]) * 1024 * 1024)


def per_client() -> int:
    """Links one address may hold at once: 5% of the store, at least 5."""
    return max(5, MAX_SESSIONS // 20)


def put(data: bytes, client: str = "-") -> str:
    """Store a payload and return its token, or raise Refused.

    One address holds at most per_client() links, so a single client can't fill
    the store. When the store is full (count or bytes), the oldest links of the
    address holding the most are dropped first, so a flood mostly evicts itself
    and the API keeps answering, while occasional users' links stay."""
    if len(data) > MAX_TOTAL_BYTES:
        raise Refused("full")
    token = secrets.token_urlsafe(18)
    now = time.time()
    with _lock:
        _expire(now)
        mine = sum(1 for _, _, c in _store.values() if c == client)
        if mine >= per_client():
            raise Refused("client")
        held = sum(len(d) for _, d, _ in _store.values())
        while _store and (len(_store) >= MAX_SESSIONS or held + len(data) > MAX_TOTAL_BYTES):
            counts: dict[str, int] = {}
            for _, _, c in _store.values():
                counts[c] = counts.get(c, 0) + 1
            # on a tie the requesting address gives up its own oldest link first
            heaviest = max(counts, key=lambda c: (counts[c], c == client))
            oldest = min(
                (k for k, (_, _, c) in _store.items() if c == heaviest), key=lambda k: _store[k][0]
            )
            held -= len(_store[oldest][1])
            del _store[oldest]
        _store[token] = (now, data, client)
    return token


def get(token: str) -> bytes | None:
    with _lock:
        _expire(time.time())
        item = _store.get(token)
    return item[1] if item else None


def count() -> int:
    with _lock:
        return len(_store)


def _expire(now: float) -> None:
    limit = TTL_HOURS * 3600
    for k in [k for k, (t, _, _) in _store.items() if now - t > limit]:
        del _store[k]
