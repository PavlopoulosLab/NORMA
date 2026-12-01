import copy
import time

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
    t1 = api.put(b"1")
    t2 = api.put(b"2")
    # a full store refuses new payloads instead of evicting other users' links
    assert api.put(b"3") is None
    assert api.get(t1) == b"1" and api.get(t2) == b"2"
    monkeypatch.setattr(api, "TTL_HOURS", 0.0)
    time.sleep(0.01)
    assert api.get(t2) is None
    assert api.put(b"4") is not None  # expired entries make room


def test_store_byte_budget(monkeypatch):
    monkeypatch.setattr(api, "_store", {})
    monkeypatch.setattr(api, "MAX_TOTAL_BYTES", 10)
    t1 = api.put(b"12345")
    assert t1 and api.put(b"123456") is None  # 11 bytes in all would pass the budget
    assert api.put(b"12345") and api.get(t1) == b"12345"


def test_full_store_answers_503_and_keeps_links(norma, monkeypatch):
    monkeypatch.setattr(api, "MAX_SESSIONS", 1)
    first = norma.json("/api/external", method="POST", body={"edges": []})[2]["token"]
    status, _, obj = norma.json("/api/external", method="POST", body={"edges": []})
    assert status == 503 and "Try again later" in obj["message"]
    assert norma.json("/api/session/" + first)[0] == 200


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
