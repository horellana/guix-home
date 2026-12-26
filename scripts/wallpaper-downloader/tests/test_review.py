"""Servidor de revision: HTTP real en 127.0.0.1 sobre SQLite y directorios temporales."""

import http.client
import json
import os
import queue
import re
import socket
import sqlite3
import struct
import subprocess
import sys
import threading
from pathlib import Path

import pytest

PACKAGE_ROOT = Path(__file__).resolve().parent.parent
JSON = {"Content-Type": "application/json"}


def call(port, method, path, body=None, headers=None, host=None):
    """Peticion cruda: la ruta y las cabeceras llegan tal cual. Devuelve (estado, tipo, cuerpo)."""
    connection = http.client.HTTPConnection("127.0.0.1", port, timeout=5)
    try:
        connection.putrequest(method, path, skip_host=host is not None)
        if host is not None:
            connection.putheader("Host", host)
        for name, value in (headers or {}).items():
            connection.putheader(name, value)
        if body is not None:
            connection.putheader("Content-Length", str(len(body)))
        connection.endheaders(body)
        response = connection.getresponse()
        return response.status, response.getheader("Content-Type", ""), response.read()
    finally:
        connection.close()


def vote(port, image_id, liked, **kwargs):
    body = json.dumps({"id": image_id, "liked": liked}).encode()
    kwargs.setdefault("headers", JSON)
    return call(port, "POST", "/api/vote", body, **kwargs)


def undo(port, **kwargs):
    kwargs.setdefault("headers", JSON)
    return call(port, "POST", "/api/undo", b"{}", **kwargs)


def counts_of(body):
    # la spec no fija si los contadores van sueltos o bajo "counts" en vote y undo
    data = json.loads(body)
    data = data.get("counts", data)
    return {key: data[key] for key in ("pending", "liked", "disliked")}


@pytest.fixture
def port(review_mod, open_store):
    server = review_mod.create_server(open_store(), 0)
    thread = threading.Thread(target=server.serve_forever, args=(0.01,), daemon=True)
    thread.start()
    yield server.server_address[1]
    server.shutdown()
    server.server_close()
    thread.join(timeout=5)


def cli_args(db_path, dirs, *extra):
    return ["--inbox", str(dirs["inbox"]), "--approved", str(dirs["approved"]),
            "--rejected", str(dirs["rejected"]), "--db", str(db_path), *extra]


def run_main(review_mod, argv):
    """Ejecuta main en un hilo: si llegara a servir, la prueba falla en vez de colgarse."""
    result = []
    thread = threading.Thread(target=lambda: result.append(review_mod.main(argv)), daemon=True)
    thread.start()
    thread.join(timeout=5)
    assert not thread.is_alive(), "main no termino"
    assert result, "main lanzo una excepcion"
    return result[0]


def reported_errors(capsys, caplog):
    logged = [r.getMessage() for r in caplog.records if r.levelno >= 30]
    return capsys.readouterr().err + "\n".join(logged)


def test_review_command_reconciles_serves_the_page_and_applies_votes(
        open_store, db_path, dirs, put, tmp_path):
    put("inbox", "stuck.jpg")
    with open_store() as store:
        store.vote("stuck", True)
    # voto "me gusta" con la imagen aun en el inbox, como tras un corte
    (dirs["approved"] / "stuck.jpg").rename(dirs["inbox"] / "stuck.jpg")
    put("inbox", "fresh.jpg")
    put("approved", "old.png")

    env = dict(os.environ)
    env.pop("PYTHONUNBUFFERED", None)
    env["PYTHONPATH"] = os.pathsep.join(filter(None, [str(PACKAGE_ROOT), env.get("PYTHONPATH")]))
    errors = tmp_path / "stderr.log"
    lines = queue.Queue()

    with open(errors, "w") as stderr:
        process = subprocess.Popen(
            [sys.executable, "-m", "wallpaper_downloader.review",
             *cli_args(db_path, dirs, "--port", "0", "--no-browser")],
            cwd=tmp_path, env=env, stdout=subprocess.PIPE, stderr=stderr, text=True)

    def read_stdout():
        for line in process.stdout:
            lines.put(line)
        lines.put(None)

    reader = threading.Thread(target=read_stdout, daemon=True)
    reader.start()
    try:
        port = None
        while port is None:
            line = lines.get(timeout=5)
            assert line is not None, f"termino sin anunciar la URL: {errors.read_text()}"
            match = re.search(r"http://127\.0\.0\.1:(\d+)/", line)
            port = int(match.group(1)) if match else None

        assert (dirs["approved"] / "stuck.jpg").is_file()
        assert not (dirs["inbox"] / "stuck.jpg").exists()

        status, content_type, body = call(port, "GET", "/")
        assert status == 200
        assert content_type.startswith("text/html")
        assert b"<html" in body.lower()

        status, _, body = call(port, "GET", "/api/queue")
        assert status == 200
        assert json.loads(body) == {
            "images": [{"id": "fresh", "location": "inbox"},
                       {"id": "old", "location": "approved"}],
            "counts": {"pending": 2, "liked": 1, "disliked": 0},
        }

        assert vote(port, "fresh", True)[0] == 200
        assert (dirs["approved"] / "fresh.jpg").is_file()
    finally:
        process.terminate()
        try:
            process.wait(timeout=5)
        except subprocess.TimeoutExpired:
            process.kill()
            process.wait(timeout=5)
        reader.join(timeout=5)
        process.stdout.close()


def test_votes_and_undo_report_counts_and_move_the_file(put, dirs, port):
    put("inbox", "a.jpg")
    put("approved", "b.jpg")

    status, _, body = vote(port, "a", False)
    assert status == 200
    assert counts_of(body) == {"pending": 1, "liked": 0, "disliked": 1}
    assert (dirs["rejected"] / "a.jpg").is_file()

    status, _, body = undo(port)
    assert status == 200
    assert json.loads(body)["id"] == "a"
    assert counts_of(body) == {"pending": 2, "liked": 0, "disliked": 0}
    assert (dirs["inbox"] / "a.jpg").is_file()

    assert undo(port)[0] == 409


@pytest.mark.parametrize("role, name, content_type", [
    ("inbox", "a.jpg", "image/jpeg"),
    ("approved", "b.png", "image/png"),
])
def test_images_are_served_with_their_bytes_and_type(put, port, role, name, content_type):
    content = bytes(range(256)) * 64
    put(role, name, content)

    status, served_type, body = call(port, "GET", f"/images/{name.split('.')[0]}")

    assert status == 200
    assert served_type == content_type
    assert body == content


@pytest.mark.parametrize("path", [
    "/images/unknown",
    "/images/../secret.png",
    "/images/../secret",
    "/images/%2e%2e%2fsecret.png",
    "/images/..%2Fsecret.png",
    "/images/%2E%2E/secret.png",
])
def test_only_known_images_can_be_fetched(put, port, tmp_path, path):
    put("inbox", "a.jpg")
    (tmp_path / "secret.png").write_bytes(b"TOP-SECRET")

    status, _, body = call(port, "GET", path)

    assert status == 404
    assert b"TOP-SECRET" not in body


@pytest.mark.parametrize("body", [
    b"{not json",
    b'["a", true]',
    b'{"liked": true}',
    b'{"id": "a"}',
    b'{"id": 1, "liked": true}',
    b'{"id": "a", "liked": 1}',
    b'{"id": "a", "liked": "true"}',
])
def test_malformed_vote_is_rejected_and_not_stored(put, dirs, port, query_db, body):
    put("inbox", "a.jpg")

    assert call(port, "POST", "/api/vote", body, headers=JSON)[0] == 400

    assert query_db("SELECT COUNT(*) FROM votes") == [(0,)]
    assert (dirs["inbox"] / "a.jpg").is_file()


def test_vote_for_an_unknown_image_is_not_found(put, port, query_db):
    put("inbox", "a.jpg")

    assert vote(port, "nope", True)[0] == 404
    assert query_db("SELECT COUNT(*) FROM votes") == [(0,)]


@pytest.mark.parametrize("name, offset", [
    ("evil.example", 0),
    ("evil.example", None),
    ("127.0.0.1", 1),
    ("localhost", 1),
])
def test_requests_for_another_host_are_forbidden(put, dirs, port, query_db, name, offset):
    put("inbox", "a.jpg")
    host = name if offset is None else f"{name}:{port + offset}"

    assert call(port, "GET", "/api/queue", host=host)[0] == 403
    assert call(port, "GET", "/images/a", host=host)[0] == 403
    assert vote(port, "a", True, host=host)[0] == 403

    assert query_db("SELECT COUNT(*) FROM votes") == [(0,)]
    assert (dirs["inbox"] / "a.jpg").is_file()


@pytest.mark.parametrize("name", ["127.0.0.1", "localhost"])
def test_requests_for_the_local_host_names_are_accepted(put, port, name):
    put("inbox", "a.jpg")
    host = f"{name}:{port}"

    assert call(port, "GET", "/api/queue", host=host)[0] == 200
    assert call(port, "GET", "/images/a", host=host)[0] == 200
    assert vote(port, "a", True, host=host)[0] == 200


@pytest.mark.parametrize("headers", [
    {"Content-Type": "text/plain"},
    {},
    {**JSON, "Origin": "http://evil.example"},
    {**JSON, "Origin": "null"},
], ids=["text-plain", "no-content-type", "foreign-origin", "null-origin"])
@pytest.mark.parametrize("action", ["vote", "undo"])
def test_cross_site_posts_are_forbidden_and_change_nothing(
        put, dirs, port, query_db, action, headers):
    put("inbox", "a.jpg")
    put("inbox", "b.jpg")
    assert vote(port, "a", True)[0] == 200

    if action == "vote":
        status = vote(port, "b", True, headers=headers)[0]
    else:
        status = undo(port, headers=headers)[0]

    assert status == 403
    assert query_db("SELECT image_id, liked FROM votes") == [("a", 1)]
    assert (dirs["approved"] / "a.jpg").is_file()
    assert (dirs["inbox"] / "b.jpg").is_file()


@pytest.mark.parametrize("content_type, origin_host", [
    ("application/json", "127.0.0.1"),
    ("application/json", "localhost"),
    ("application/json", None),
    ("application/json; charset=utf-8", None),
], ids=["own-origin", "localhost-origin", "no-origin", "with-charset"])
def test_posts_from_our_own_page_are_accepted(put, port, content_type, origin_host):
    put("inbox", "a.jpg")
    headers = {"Content-Type": content_type}
    host = None
    if origin_host:
        host = f"{origin_host}:{port}"
        headers["Origin"] = f"http://{host}"

    assert vote(port, "a", True, headers=headers, host=host)[0] == 200
    assert undo(port, headers=headers, host=host)[0] == 200


@pytest.mark.parametrize("length, expected", [
    (str(10**12), 413),
    (None, 400),
    ("abc", 400),
], ids=["huge", "missing", "not-a-number"])
def test_bad_body_length_is_answered_without_waiting_for_a_body(
        put, port, query_db, length, expected):
    put("inbox", "a.jpg")
    headers = dict(JSON)
    if length is not None:
        headers["Content-Length"] = length

    # no se envia cuerpo: si el servidor lo esperase, saltaria el timeout del cliente
    assert call(port, "POST", "/api/vote", headers=headers)[0] == expected
    assert query_db("SELECT COUNT(*) FROM votes") == [(0,)]


def test_an_idle_connection_does_not_block_other_clients(port):
    idle = socket.create_connection(("127.0.0.1", port), timeout=5)
    try:
        assert call(port, "GET", "/api/queue")[0] == 200
    finally:
        idle.close()


def test_server_listens_only_on_loopback(review_mod, open_store):
    server = review_mod.create_server(open_store(), 0)
    try:
        assert server.server_address[0] == "127.0.0.1"
    finally:
        server.server_close()


def test_busy_port_is_reported_without_opening_the_browser(
        review_mod, db_path, dirs, monkeypatch, capsys, caplog):
    import webbrowser

    opened = []
    for name in ("open", "open_new", "open_new_tab"):
        monkeypatch.setattr(webbrowser, name, lambda *a, **k: opened.append(a) or True)

    with socket.socket() as busy:
        busy.bind(("127.0.0.1", 0))
        busy.listen()
        port = busy.getsockname()[1]

        code = run_main(review_mod, cli_args(db_path, dirs, "--port", str(port)))

    assert code == 1
    assert str(port) in reported_errors(capsys, caplog)
    assert opened == []


def test_busy_port_leaves_the_files_where_they_are(
        review_mod, open_store, db_path, dirs, put):
    put("inbox", "x.jpg")
    with open_store() as store:
        store.vote("x", True)
    # voto y ubicacion discrepan: solo un arranque que llegue a servir debe corregirlo
    (dirs["approved"] / "x.jpg").rename(dirs["inbox"] / "x.jpg")

    with socket.socket() as busy:
        busy.bind(("127.0.0.1", 0))
        busy.listen()
        port = busy.getsockname()[1]

        code = run_main(review_mod, cli_args(db_path, dirs, "--port", str(port), "--no-browser"))

    assert code == 1
    assert (dirs["inbox"] / "x.jpg").is_file()
    assert not (dirs["approved"] / "x.jpg").exists()


def test_client_dropping_an_image_download_is_not_reported_as_a_crash(
        review_mod, open_store, put, capsys):
    # mucho mayor que los buferes del socket: el envio sigue a medias cuando el cliente corta
    put("inbox", "big.jpg", bytes(32 * 1024 * 1024))
    server = review_mod.create_server(open_store(), 0)
    server.daemon_threads = False  # para que server_close espere a los hilos de cada peticion
    port = server.server_address[1]
    serving = threading.Thread(target=server.serve_forever, args=(0.01,), daemon=True)
    serving.start()
    try:
        client = socket.socket()
        try:
            client.setsockopt(socket.SOL_SOCKET, socket.SO_RCVBUF, 4096)
            client.settimeout(5)
            client.connect(("127.0.0.1", port))
            client.sendall(f"GET /images/big HTTP/1.1\r\nHost: 127.0.0.1:{port}\r\n\r\n".encode())
            assert client.recv(12).endswith(b"200")
            # linger 0: al cerrar se envia un RST y la escritura del servidor falla
            client.setsockopt(socket.SOL_SOCKET, socket.SO_LINGER, struct.pack("ii", 1, 0))
        finally:
            client.close()

        assert call(port, "GET", "/api/queue")[0] == 200
    finally:
        server.shutdown()
        closing = threading.Thread(target=server.server_close, daemon=True)
        closing.start()
        closing.join(timeout=5)
        serving.join(timeout=5)

    assert not closing.is_alive(), "el hilo de la descarga cortada no termino"
    errors = capsys.readouterr().err
    assert "Traceback" not in errors
    assert "Exception occurred" not in errors


def test_vote_that_would_overwrite_a_file_is_a_conflict(put, dirs, port):
    put("inbox", "x.jpg", b"new")
    put("approved", "x.jpg", b"other")

    status, content_type, body = vote(port, "x", True)

    assert status == 409
    assert content_type.startswith("application/json")
    assert json.loads(body)
    assert (dirs["inbox"] / "x.jpg").read_bytes() == b"new"
    assert (dirs["approved"] / "x.jpg").read_bytes() == b"other"


def test_review_command_refuses_a_database_from_a_newer_version(
        review_mod, db_path, dirs, capsys, caplog):
    db_path.parent.mkdir(parents=True)
    connection = sqlite3.connect(db_path)
    connection.execute("PRAGMA user_version = 2")
    connection.close()

    code = run_main(review_mod, cli_args(db_path, dirs, "--port", "0", "--no-browser"))

    assert code == 1
    assert reported_errors(capsys, caplog).strip()
