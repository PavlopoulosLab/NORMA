import copy
import time

import pytest

from norma import API_VERSION, APP_VERSION, api, config


def test_health(norma):
    status, h, obj = norma.json("/api/health")
    assert status == 200
    assert obj["status"] == "ok" and obj["api"] == API_VERSION and obj["version"] == APP_VERSION
    assert obj["stored"] == 0 and obj["relays"] == config.CONFIG["relays"]
    assert h["Access-Control-Allow-Origin"] == "*"


def test_external_round_trip(norma):
    payload = {
        "name": "Demo",
        "edges": [{"source": "A", "target": "B"}],
        "groups": {"G1": ["A", "B"]},
    }
    status, _, obj = norma.json("/api/external", method="POST", body=payload)
    assert status == 200
    assert obj["url"] == norma.base + "/norma.html?session=" + obj["token"]
    assert obj["expiresInHours"] == api.TTL_HOURS
    status, h, back = norma.json("/api/session/" + obj["token"])
    assert status == 200 and back == payload and h["Cache-Control"] == "no-store"
    assert norma.json("/api/health")[2]["stored"] == 1


def test_external_url_uses_public_url_or_proxy_headers(norma):
    config.CONFIG["server"]["trustProxy"] = True
    _, _, obj = norma.json(
        "/api/external",
        method="POST",
        body={"edges": []},
        headers={
            "X-Forwarded-Host": "norma.org",
            "X-Forwarded-Proto": "https",
            "X-Forwarded-Prefix": "/app/",
        },
    )
    assert obj["url"].startswith("https://norma.org/app/norma.html?session=")
    config.CONFIG["server"]["publicUrl"] = "https://fixed.org/"
    _, _, obj = norma.json("/api/external", method="POST", body={"edges": []})
    assert obj["url"].startswith("https://fixed.org/norma.html?session=")


def test_external_rejects_bad_payloads(norma):
    assert (
        norma.json("/api/external", method="POST", body=b"", headers={"Content-Length": "0"})[0]
        == 400
    )
    assert (
        norma.json(
            "/api/external",
            method="POST",
            body=b"{not json",
            headers={"Content-Type": "application/json"},
        )[0]
        == 400
    )
    assert norma.json("/api/external", method="POST", body=[1, 2])[0] == 400
    assert norma.json("/api/external", method="POST", body={"foo": 1})[0] == 400


def test_external_size_limit(norma, monkeypatch):
    monkeypatch.setattr(api, "MAX_BYTES", 100)
    status, _, obj = norma.json("/api/external", method="POST", body={"edges": ["x" * 200]})
    assert status == 413


def test_session_unknown_and_bad_token(norma):
    assert norma.json("/api/session/" + "a" * 20)[0] == 404
    assert norma.json("/api/session/short")[0] == 404
    assert norma.json("/api/nothing")[0] == 404


def test_expiry_and_session_cap(monkeypatch):
    monkeypatch.setattr(api, "_store", {})
    monkeypatch.setattr(api, "MAX_SESSIONS", 2)
    t1 = api.put(b"1", "a")
    t2 = api.put(b"2", "b")
    # a full store drops the oldest link of the address holding the most
    t3 = api.put(b"3", "b")
    assert api.get(t1) == b"1" and api.get(t2) is None and api.get(t3) == b"3"
    monkeypatch.setattr(api, "TTL_HOURS", 0.0)
    time.sleep(0.01)
    assert api.get(t3) is None
    assert api.put(b"4", "c")  # expired entries make room


def test_store_byte_budget(monkeypatch):
    monkeypatch.setattr(api, "_store", {})
    monkeypatch.setattr(api, "MAX_TOTAL_BYTES", 10)
    t1 = api.put(b"12345", "a")
    with pytest.raises(api.Refused):
        api.put(b"x" * 11, "b")  # larger than the whole budget
    # over budget: the heaviest holder's oldest link makes room
    t2 = api.put(b"123456", "b")
    assert api.get(t1) is None and api.get(t2) == b"123456"


def test_one_address_cannot_fill_or_lock_the_store(monkeypatch):
    monkeypatch.setattr(api, "_store", {})
    monkeypatch.setattr(api, "MAX_SESSIONS", 100)  # 5 links per address
    others = [api.put(b"o", f"user{i}") for i in range(3)]
    for _ in range(api.per_client()):
        api.put(b'{"edges":[]}', "flood")
    with pytest.raises(api.Refused) as exc:
        api.put(b'{"edges":[]}', "flood")
    assert exc.value.reason == "client"
    # everybody else still gets links, and nobody's links were dropped
    assert api.put(b"new", "user9")
    assert all(api.get(t) == b"o" for t in others)
    # many flooding addresses fill the store; new users still get in, at the
    # flooders' expense, and the occasional users' links stay
    for i in range(30):
        for _ in range(api.per_client()):
            api.put(b"f", f"bot{i}")
    assert api.put(b"late", "user10")
    assert all(api.get(t) == b"o" for t in others)


def test_one_address_gets_429_and_keeps_its_links(norma, monkeypatch):
    monkeypatch.setattr(api, "MAX_SESSIONS", 20)  # 5 links per address
    first = norma.json("/api/external", method="POST", body={"edges": []})[2]["token"]
    for _ in range(api.per_client() - 1):
        assert norma.json("/api/external", method="POST", body={"edges": []})[0] == 200
    status, _, obj = norma.json("/api/external", method="POST", body={"edges": []})
    assert status == 429 and "try again later" in obj["message"]
    assert norma.json("/api/session/" + first)[0] == 200


def test_payload_over_the_whole_budget_answers_503(norma, monkeypatch):
    monkeypatch.setattr(api, "MAX_TOTAL_BYTES", 5)
    status, _, obj = norma.json("/api/external", method="POST", body={"edges": []})
    assert status == 503 and "Try again later" in obj["message"]


def test_configure_reads_total_budget(monkeypatch):
    for name in ("TTL_HOURS", "MAX_BYTES", "MAX_SESSIONS", "MAX_TOTAL_BYTES"):
        monkeypatch.setattr(api, name, getattr(api, name))
    cfg = copy.deepcopy(config.DEFAULTS)
    assert cfg["api"]["maxTotalMB"] == 1024
    cfg["api"]["maxTotalMB"] = 2
    api.configure(cfg)
    assert api.MAX_TOTAL_BYTES == 2 * 1024 * 1024


def test_api_disabled(norma):
    config.CONFIG["api"]["enabled"] = False
    assert norma.json("/api/health")[0] == 404
    assert norma.json("/api/external", method="POST", body={"edges": []})[0] == 404
