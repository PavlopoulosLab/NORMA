import socket
import urllib.parse

from norma import config, relays


def test_string_ping(norma):
    status, _, obj = norma.json("/string-api/ping")
    assert (
        status == 200 and obj["norma_proxy"] is True and obj["upstream"] == relays.DEFAULT_UPSTREAM
    )


def test_string_relay_get_becomes_upstream_post(norma, upstream):
    status, h, obj = norma.json(
        "/string-api/json/network?identifiers=TP53&species=9606&upstream=" + upstream
    )
    assert status == 200 and h["Cache-Control"] == "no-store"
    assert obj["method"] == "POST" and obj["path"] == "/api/json/network"
    assert "identifiers=TP53" in obj["body"] and "caller_identity=NORMA3" in obj["body"]
    assert obj["user_agent"] == relays.USER_AGENT


def test_string_relay_post_merges_query_into_form(norma, upstream):
    status, _, obj = norma.json(
        "/string-api/tsv/get_string_ids?species=9606&upstream=" + upstream,
        method="POST",
        body=b"identifiers=A%0dB",
        headers={"Content-Type": "application/x-www-form-urlencoded"},
    )
    assert status == 200 and obj["path"] == "/api/tsv/get_string_ids"
    assert "identifiers=A%0DB" in obj["body"] and "species=9606" in obj["body"]


def test_string_relay_rejects_unknown_method_format_and_host(norma, upstream):
    assert norma.json("/string-api/json/delete_everything")[0] == 404
    assert norma.json("/string-api/csv/network")[0] == 404
    assert norma.json("/string-api/json/network/extra")[0] == 404
    status, _, obj = norma.json("/string-api/json/network?upstream=https://evil.org")
    assert status == 400 and "string-db.org" in obj["message"]
    assert norma.json("/string-api/json/network?upstream=http://string-db.org")[0] == 400
    assert norma.request("/string-api/json/network", method="HEAD")[0] == 405


def test_string_allowed_upstream_regex():
    ok = ("https://string-db.org", "https://version-12-0.string-db.org", "https://STRING-DB.org")
    bad = (
        "https://string-db.org.evil.com",
        "https://notstring-db.org",
        "http://string-db.org",
        "https://string-db.orgx",
    )
    assert all(relays.ALLOWED_UPSTREAM.match(u) for u in ok)
    assert not any(relays.ALLOWED_UPSTREAM.match(u) for u in bad)


def test_string_relay_body_limit(norma, upstream, monkeypatch):
    monkeypatch.setattr(relays, "MAX_BODY", 10)
    status, _, _ = norma.json(
        "/string-api/json/network?upstream=" + upstream,
        method="POST",
        body=b"identifiers=" + b"x" * 50,
    )
    assert status == 413


def test_relay_unreachable_upstream_502(norma, monkeypatch):
    monkeypatch.setattr(relays, "TEST_UPSTREAM", "http://127.0.0.1:1")
    status, _, body = norma.request("/string-api/json/network?upstream=http://127.0.0.1:1")
    assert status == 502 and b"could not be reached" in body


def test_string_relay_off(norma):
    config.CONFIG["relays"]["string"] = False
    assert norma.json("/string-api/json/network")[0] == 404
    assert norma.json("/string-api/json/network", method="POST", body=b"")[0] == 404


def test_arena_relay(norma, upstream):
    payload = {"name": "n", "layers": []}
    status, _, obj = norma.json(
        "/arena3d-api/external?upstream=" + upstream, method="POST", body=payload
    )
    assert status == 200 and obj["method"] == "POST" and obj["path"] == "/api/external"
    assert obj["content_type"] == "application/json" and '"layers"' in obj["body"]


def test_arena_relay_validation(norma, upstream, monkeypatch):
    assert (
        norma.json("/arena3d-api/external?upstream=https://evil.org", method="POST", body={})[0]
        == 400
    )
    status, _, _ = norma.request(
        "/arena3d-api/external?upstream=" + upstream,
        method="POST",
        body=b"nope",
        headers={"Content-Type": "application/json"},
    )
    assert status == 400
    monkeypatch.setattr(relays, "MAX_ARENA_BODY", 5)
    assert (
        norma.json("/arena3d-api/external?upstream=" + upstream, method="POST", body={"a": "long"})[
            0
        ]
        == 413
    )
    config.CONFIG["relays"]["arena3d"] = False
    assert norma.json("/arena3d-api/external", method="POST", body={})[0] == 404


def test_arena_allowed_regex():
    assert relays.ALLOWED_ARENA.match("https://arena3d.org")
    assert relays.ALLOWED_ARENA.match("https://beta.arena3d.org")
    assert not relays.ALLOWED_ARENA.match("https://arena3d.org.evil.com")


def test_flame_relay(norma, upstream):
    lists = {"Ribosome": ["RPL3", "RPS6"], "organism": 9606}
    status, _, obj = norma.json("/flame-api/legacy?upstream=" + upstream, method="POST", body=lists)
    assert status == 200 and obj["method"] == "POST" and obj["path"] == "/api/v1/legacy"
    assert obj["content_type"] == "application/json" and '"Ribosome"' in obj["body"]


def test_flame_relay_validation(norma, upstream, monkeypatch):
    assert (
        norma.json("/flame-api/legacy?upstream=https://evil.org", method="POST", body={"a": 1})[0]
        == 400
    )
    assert norma.json("/flame-api/legacy?upstream=" + upstream, method="POST", body=[])[0] == 400
    monkeypatch.setattr(relays, "MAX_FLAME_BODY", 5)
    assert (
        norma.json("/flame-api/legacy?upstream=" + upstream, method="POST", body={"a": "long"})[0]
        == 413
    )
    config.CONFIG["relays"]["flame"] = False
    assert norma.json("/flame-api/legacy", method="POST", body={"a": 1})[0] == 404


def test_flame_allowed_regex():
    assert relays.ALLOWED_FLAME.match("https://flame-enrich.org")
    assert relays.ALLOWED_FLAME.match("https://www.flame-enrich.org")
    assert not relays.ALLOWED_FLAME.match("https://flame-enrich.org.evil.com")
    assert not relays.ALLOWED_FLAME.match("http://flame-enrich.org")


def test_db_relay_get_and_post(norma, upstream):
    target = upstream + "/db/pathway?id=1"
    status, h, obj = norma.json(
        "/db-api/fetch?url=" + target.replace("&", "%26").replace("?", "%3F")
    )
    assert status == 200 and h["X-Norma-Relay"] == "1"
    assert obj["method"] == "GET" and obj["path"] == "/db/pathway?id=1"
    status, _, obj = norma.json(
        "/db-api/fetch?url=" + upstream + "/db/q", method="POST", body={"q": 1}
    )
    assert obj["method"] == "POST" and obj["body"] == '{"q": 1}'


def test_db_relay_allowlist(norma, monkeypatch):
    status, h, obj = norma.json("/db-api/fetch?url=https://evil.org/x")
    assert status == 400 and obj["norma_proxy"] is True and h["X-Norma-Relay"] == "1"
    for good in (
        "https://reactome.org/ContentService/data/x",
        "https://omnipathdb.org/interactions",
        "https://www.ndexbio.org/v2/network/x",
        "https://public.ndexbio.org/v3/x",
        "https://www.ebi.ac.uk/Tools/webservices/psicquic/x",
        "https://www.ebi.ac.uk/QuickGO/services/x",
        "https://api.geneontology.org/api/x",
    ):
        assert any(p.match(good) for p in relays.ALLOWED_DB), good
    assert not any(p.match("https://reactome.org.evil/ContentService/") for p in relays.ALLOWED_DB)
    monkeypatch.setattr(relays, "MAX_DB_BODY", 3)
    assert (
        norma.json("/db-api/fetch?url=https://omnipathdb.org/x", method="POST", body={"big": "x"})[
            0
        ]
        == 413
    )
    config.CONFIG["relays"]["databases"] = False
    assert norma.json("/db-api/fetch?url=https://omnipathdb.org/x")[0] == 404


def test_db_relay_passes_upstream_status(norma, upstream):
    status, _, body = norma.request("/db-api/fetch?url=" + upstream + "/db/fail")
    assert status == 503 and body == b"upstream says no"


def _raw_post(base, path, length_header, body):
    """POST with a hand-written Content-Length, then close our side (EOF)."""
    u = urllib.parse.urlsplit(base)
    with socket.create_connection((u.hostname, u.port), timeout=10) as s:
        head = f"POST {path} HTTP/1.1\r\nHost: x\r\nContent-Type: application/json\r\n"
        if length_header is not None:
            head += f"Content-Length: {length_header}\r\n"
        s.sendall(head.encode() + b"Connection: close\r\n\r\n" + body)
        s.shutdown(socket.SHUT_WR)
        data = b""
        try:
            while chunk := s.recv(65536):
                data += chunk
        except ConnectionResetError:
            pass  # the server may close without reading the refused body
    return int(data.split(b" ", 2)[1])


def test_relays_reject_negative_or_bad_content_length(norma, upstream, monkeypatch):
    # read(-1) would read the whole body, past every relay's limit
    for name in ("MAX_BODY", "MAX_ARENA_BODY", "MAX_FLAME_BODY", "MAX_DB_BODY"):
        monkeypatch.setattr(relays, name, 5)
    body = b'{"a": "' + b"x" * 1000 + b'"}'
    paths = (
        "/flame-api/legacy?upstream=" + upstream,
        "/arena3d-api/external?upstream=" + upstream,
        "/string-api/json/network?upstream=" + upstream,
        "/db-api/fetch?url=" + upstream + "/db/x",
    )
    for path in paths:
        assert _raw_post(norma.base, path, "-1", body) == 400, path
        assert _raw_post(norma.base, path, "abc", body) == 400, path
        assert _raw_post(norma.base, path, None, body) == 411, path
        # beyond Python's 4300-digit int() limit: refused, not a crashed handler
        assert _raw_post(norma.base, path, "9" * 5000, body) == 400, path


def test_ping_reports_each_relay(norma):
    # the ping answers while any relay is on, so the database, Arena3D and Flame
    # relays don't depend on the STRING switch
    config.CONFIG["relays"].update(string=False, databases=True, arena3d=True, flame=False)
    status, _, obj = norma.json("/string-api/ping")
    assert status == 200 and obj["norma_proxy"] is True
    assert obj["relays"] == {"string": False, "databases": True, "arena3d": True, "flame": False}
    assert norma.json("/string-api/json/network")[0] == 404
    config.CONFIG["relays"] = dict.fromkeys(config.CONFIG["relays"], False)
    assert norma.json("/string-api/ping")[0] == 404


def _q(url):
    return urllib.parse.quote(url, safe="")


def test_relays_follow_redirects_only_within_the_allowlist(norma, upstream):
    # a redirect inside the allowlist is followed
    status, _, obj = norma.json(
        "/db-api/fetch?url=" + _q(upstream + "/db/redirect?to=" + _q(upstream + "/db/next"))
    )
    assert status == 200 and obj["path"] == "/db/next"
    # one that leaves it (another path, or another host) is not
    other = upstream.replace("127.0.0.1", "localhost")
    for to in (upstream + "/internal", other + "/db/x"):
        status, _, body = norma.request(
            "/db-api/fetch?url=" + _q(upstream + "/db/redirect?to=" + _q(to))
        )
        assert status == 502 and b"not allowed" in body, to
    # the STRING, Arena3D and Flame relays: their allowlist is the upstream's origin
    status, _, obj = norma.json(
        "/string-api/json/network?upstream=" + upstream + "&redirect_to=" + _q(upstream + "/ok")
    )
    assert status == 200 and obj["path"] == "/ok" and obj["method"] == "GET"
    status, _, body = norma.request(
        "/string-api/json/network?upstream=" + upstream + "&redirect_to=" + _q(other + "/x")
    )
    assert status == 502 and b"not allowed" in body
    for path in ("/arena3d-api/external", "/flame-api/legacy"):
        status, _, body = norma.request(
            path + "?upstream=" + upstream,
            method="POST",
            body={"redirect_to": other + "/x"},
        )
        assert status == 502 and b"not allowed" in body, path


def test_db_relay_rejects_dot_segments(norma, upstream):
    for target in (
        upstream + "/db/../internal",
        upstream + "/db/%2e%2e/internal",
        upstream + "/db/%2E%2E%2Finternal",
        "https://reactome.org/ContentService/../x",
        "https://omnipathdb.org/./x",
        # Java servers strip ';params' and then resolve the dots
        "https://reactome.org/ContentService/..;/other-app/path",
        "https://reactome.org/ContentService/%2e%2e;x/other",
    ):
        status, _, obj = norma.json("/db-api/fetch?url=" + _q(target))
        assert status == 400 and obj["norma_proxy"] is True, target
