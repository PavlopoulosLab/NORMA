"""HTTPS: a client that connects and never handshakes must not block other clients."""

import http.server
import shutil
import socket
import ssl
import subprocess
import threading
import time
import urllib.request

import pytest

from norma import handler


class _Ok(http.server.BaseHTTPRequestHandler):
    def do_GET(self):
        self.send_response(200)
        self.send_header("Content-Type", "text/plain")
        self.send_header("Content-Length", "2")
        self.end_headers()
        self.wfile.write(b"ok")

    def log_message(self, format, *args):
        pass


@pytest.fixture()
def tls_server(tmp_path):
    if not shutil.which("openssl"):
        pytest.skip("openssl is needed to make a test certificate")
    cert, key = tmp_path / "cert.pem", tmp_path / "key.pem"
    subprocess.run(
        ["openssl", "req", "-x509", "-newkey", "rsa:2048", "-nodes", "-days", "1",
         "-subj", "/CN=localhost", "-keyout", str(key), "-out", str(cert)],
        check=True, capture_output=True,
    )  # fmt: skip
    httpd = handler.ThreadingServer(("127.0.0.1", 0), _Ok)
    handler.enable_tls(httpd, str(cert), str(key))
    threading.Thread(target=httpd.serve_forever, daemon=True).start()
    yield httpd.server_address[1]
    httpd.shutdown()
    httpd.server_close()


def _get(port: int, timeout: float = 5) -> bytes:
    ctx = ssl.create_default_context()
    ctx.check_hostname = False
    ctx.verify_mode = ssl.CERT_NONE
    with urllib.request.urlopen(f"https://127.0.0.1:{port}/", context=ctx, timeout=timeout) as r:
        return r.read()


def test_https_serves(tls_server):
    assert _get(tls_server) == b"ok"


def test_silent_client_does_not_block_others(tls_server):
    silent = socket.create_connection(("127.0.0.1", tls_server))  # connects, never handshakes
    try:
        time.sleep(0.2)
        start = time.monotonic()
        assert _get(tls_server, timeout=5) == b"ok"
        assert time.monotonic() - start < 3
    finally:
        silent.close()


def test_handshake_times_out(tls_server, monkeypatch):
    monkeypatch.setattr(handler.ThreadingServer, "tls_handshake_timeout", 0.3)
    silent = socket.create_connection(("127.0.0.1", tls_server))
    try:
        silent.settimeout(3)
        # the server gives up on the handshake and closes the connection
        assert silent.recv(1) == b""
    finally:
        silent.close()
