import http.client
import threading

from norma import config, handler, static


def test_root_redirects_to_norma_html_with_query(norma):
    status, headers, body = norma.request("/?example=trp")
    assert status == 200 and b"NORMA" in body
    status, _, body = norma.request("/index.html")
    assert status == 200 and b"NORMA" in body


def test_security_headers(norma):
    _, h, _ = norma.request("/norma.html")
    assert h["X-Content-Type-Options"] == "nosniff"
    assert h["Referrer-Policy"] == "strict-origin-when-cross-origin"
    assert "camera=()" in h["Permissions-Policy"]
    assert h["Cache-Control"] == "no-cache"
    assert "Strict-Transport-Security" not in h  # plain http


def test_hsts_behind_trusted_proxy(norma):
    config.CONFIG["server"]["trustProxy"] = True
    _, h, _ = norma.request("/norma.html", headers={"X-Forwarded-Proto": "https"})
    assert h["Strict-Transport-Security"] == "max-age=31536000"


def test_blocked_static_paths(norma):
    for p in ("/Dockerfile", "/deploy/norma.service", "/.secret", "/deploy/", "/assets/../.secret"):
        status, _, _ = norma.request(p)
        assert status == 404, p
        status, _, _ = norma.request(p, method="HEAD")
        assert status == 404, p
    status, _, _ = norma.request("/assets/logo.svg")
    assert status == 200


def test_blocked_static_paths_percent_encoded(norma):
    # the file server decodes the path, so the blocklist must too
    for p in ("/%2esecret", "/Dockerfil%65", "/%64eploy/norma.service", "/%64eploy/"):
        assert norma.request(p)[0] == 404, p
        assert norma.request(p, method="HEAD")[0] == 404, p
    assert static.blocked("/%2Egit/config")
    assert norma.request("/assets/logo%2esvg")[0] == 200


def test_static_blocked_helper():
    assert static.blocked("/docker-compose.yaml")
    assert static.blocked("/x/y/.git/config")
    assert static.blocked("/deploy/nginx.conf")
    assert static.blocked("/anything.service?x=1")
    assert not static.blocked("/vendor/cytoscape.min.js")
    assert not static.blocked("/norma.html?session=abc")


def test_client_config_js_and_json(norma):
    config.CONFIG["site"]["notice"] = "hello"
    status, h, body = norma.request("/norma-config.js")
    assert status == 200 and h["Content-Type"].startswith("text/javascript")
    assert (
        body.startswith(b"// generated")
        and b"window.NORMA_CONFIG = {" in body
        and b'"notice": "hello"' in body
    )
    status, h, obj = norma.json("/norma-config.json")
    assert h["Content-Type"].startswith("application/json")
    assert obj["site"]["notice"] == "hello" and "server" not in obj


def test_options(norma):
    status, h, _ = norma.request("/api/external", method="OPTIONS")
    assert status == 204 and h["Access-Control-Allow-Origin"] == "*"


def test_unknown_post_405(norma):
    status, _, obj = norma.json("/whatever", method="POST", body={})
    assert status == 405


def test_http_redirect_follows_host_without_public_url(monkeypatch):
    # without publicUrl the redirect must not point at https://localhost/
    monkeypatch.setattr(handler.RedirectHandler, "target", "")
    monkeypatch.setattr(handler.RedirectHandler, "https_port", 443)
    httpd = handler.ThreadingServer(("127.0.0.1", 0), handler.RedirectHandler)
    threading.Thread(
        target=httpd.serve_forever, kwargs={"poll_interval": 0.02}, daemon=True
    ).start()

    def get(host, path="/norma.html?session=abc"):
        conn = http.client.HTTPConnection("127.0.0.1", httpd.server_address[1], timeout=5)
        conn.putrequest("GET", path, skip_host=True)
        conn.putheader("Host", host)
        conn.endheaders()
        r = conn.getresponse()
        conn.close()
        return r.status, r.getheader("Location")

    try:
        assert get("norma.example.org") == (
            301,
            "https://norma.example.org/norma.html?session=abc",
        )
        assert get("norma.example.org:80", "/")[1] == "https://norma.example.org/"
        assert get("[::1]:80", "/")[1] == "https://[::1]/"
        monkeypatch.setattr(handler.RedirectHandler, "https_port", 8443)
        assert get("norma.example.org", "/")[1] == "https://norma.example.org:8443/"
        assert get("evil.org/x")[0] == 400
        assert get("a@b")[0] == 400
        monkeypatch.setattr(handler.RedirectHandler, "target", "https://fixed.org/")
        assert get("other.org", "/x")[1] == "https://fixed.org/x"
    finally:
        httpd.shutdown()
        httpd.server_close()
