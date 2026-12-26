import ast
import json
import logging
import os
import sqlite3
import threading
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
from pathlib import Path
from urllib.parse import parse_qs, urlparse

import pytest
import requests

from wallpaper_downloader.main import get_extension


@pytest.fixture(autouse=True)
def waits(monkeypatch):
    """Sustituye la espera: ninguna prueba duerme y cada espera pedida queda apuntada."""
    from wallpaper_downloader import main

    recorded = []
    monkeypatch.setattr(main, "pause", recorded.append, raising=False)
    return recorded


def test_extension_comes_from_the_mimetype():
    assert get_extension("image/jpeg") == ".jpeg"
    assert get_extension("image/png") == ".png"


def test_search_url_filters_by_the_chosen_category():
    from wallpaper_downloader.main import build_search_url

    assert "categories=100&" in build_search_url("GENERAL")
    assert "categories=010&" in build_search_url("ANIME")


def test_search_url_adds_query_and_color_only_when_given():
    from urllib.parse import urlparse, parse_qs
    from wallpaper_downloader.main import build_search_url

    plain = parse_qs(urlparse(build_search_url("GENERAL")).query)
    assert "q" not in plain and "colors" not in plain

    filtered = parse_qs(urlparse(build_search_url("GENERAL", "space", "000000")).query)
    assert filtered["q"] == ["space"]
    assert filtered["colors"] == ["000000"]


def test_search_makes_one_request_per_query_and_color_without_duplicates(monkeypatch):
    import logging
    from wallpaper_downloader import main

    urls = []

    class FakeResponse:
        status_code = 200

        def raise_for_status(self):
            pass

        def json(self):
            return {"data": [{"id": "abc123", "path": "http://x/abc123.png", "file_type": "image/png"}]}

    monkeypatch.setattr(main.requests, "get",
                        lambda url, timeout: urls.append(url) or FakeResponse())

    result = main.search_wallpapers(logging.getLogger(), "GENERAL",
                                    ["nature", "space"], ["000000", "424153"])

    assert len(urls) == 4
    assert [w["file_name"] for w in result] == ["abc123.png"]


def test_search_url_defaults_to_newest_first_without_top_range():
    from urllib.parse import urlparse, parse_qs
    from wallpaper_downloader.main import build_search_url

    params = parse_qs(urlparse(build_search_url("GENERAL")).query)
    assert params["sorting"] == ["date_added"]
    assert "topRange" not in params and "page" not in params


def test_search_url_toplist_carries_range_and_page():
    from urllib.parse import urlparse, parse_qs
    from wallpaper_downloader.main import build_search_url

    params = parse_qs(urlparse(
        build_search_url("GENERAL", sorting="toplist", top_range="1y", page=2)).query)
    assert params["sorting"] == ["toplist"]
    assert params["topRange"] == ["1y"]
    assert params["page"] == ["2"]


def test_search_requests_every_page_of_every_query_and_color(monkeypatch):
    import logging
    from urllib.parse import urlparse, parse_qs
    from wallpaper_downloader import main

    urls = []

    class FakeResponse:
        status_code = 200

        def raise_for_status(self):
            pass

        def json(self):
            n = len(urls)
            return {"data": [{"id": f"id{n}", "path": "http://x/a.png", "file_type": "image/png"}]}

    monkeypatch.setattr(main.requests, "get",
                        lambda url, timeout: urls.append(url) or FakeResponse())

    result = main.search_wallpapers(logging.getLogger(), "GENERAL", ["a", "b"], ["000000"],
                                    sorting="toplist", top_range="1y", pages=3)

    assert len(urls) == 6
    pages = sorted(parse_qs(urlparse(u).query).get("page", ["1"])[0] for u in urls)
    assert pages == ["1", "1", "2", "2", "3", "3"]
    assert len(result) == 6


def test_download_skips_files_that_already_exist(tmp_path, monkeypatch):
    import logging
    from wallpaper_downloader import main

    target = tmp_path / "abc.png"
    target.write_bytes(b"old")
    monkeypatch.setattr(main.requests, "get",
                        lambda *a, **k: (_ for _ in ()).throw(AssertionError("no debe descargar")))

    main.download_wallpaper("http://x/abc.png", str(target), logging.getLogger())

    assert target.read_bytes() == b"old"


# --- main(argv) contra un servidor local que imita a Wallhaven ---


class FakeWallhaven:
    """Busqueda e imagenes servidas por HTTP real; cuenta las peticiones por ruta."""

    def __init__(self):
        self.results = []          # filas que devuelve cualquier busqueda sin respuesta propia
        self.by_query = {}         # q -> (estado, cuerpo)
        self.images = {}           # ruta -> (estado, cuerpo, longitud declarada)
        self.requests = []         # rutas pedidas, sin la query
        self.searches = []         # (q, pagina) de cada busqueda
        self.meta = {}             # q -> valor de "meta"; sin entrada, la respuesta no lo lleva

        fake = self

        class Handler(BaseHTTPRequestHandler):
            timeout = 5

            def do_GET(self):
                url = urlparse(self.path)
                fake.requests.append(url.path)
                if url.path == "/api/v1/search":
                    params = parse_qs(url.query)
                    query = params.get("q", [None])[0]
                    fake.searches.append((query, int(params.get("page", ["1"])[0])))
                    payload = {"data": fake.results}
                    if query in fake.meta:
                        payload["meta"] = fake.meta[query]
                    default = (200, json.dumps(payload).encode())
                    status, body = fake.by_query.get(query, default)
                    length = len(body)
                else:
                    status, body, length = fake.images.get(url.path, (404, b"not found", 9))
                self.send_response(status)
                self.send_header("Content-Length", str(length))
                self.end_headers()
                self.wfile.write(body)

            def log_message(self, *args):
                pass  # si no, las rutas pedidas acabarian en el stderr que se comprueba

        self.server = ThreadingHTTPServer(("127.0.0.1", 0), Handler)
        self.url = f"http://127.0.0.1:{self.server.server_address[1]}"

    def add(self, image_id, file_type="image/png", content=None):
        """Publica una imagen y devuelve su fila de busqueda."""
        path = f"/img/{len(self.images)}/{image_id.rsplit('/', 1)[-1]}"
        content = f"pixels of {image_id}".encode() if content is None else content
        self.images[path] = (200, content, len(content))
        row = {"id": image_id, "path": self.url + path, "file_type": file_type}
        self.results.append(row)
        return row

    def path_of(self, row):
        return row["path"].removeprefix(self.url)

    def image_requests(self):
        return [path for path in self.requests if path.startswith("/img/")]


@pytest.fixture
def wallhaven(monkeypatch):
    from wallpaper_downloader import main

    fake = FakeWallhaven()
    thread = threading.Thread(target=fake.server.serve_forever, args=(0.01,), daemon=True)
    thread.start()
    monkeypatch.setattr(main, "BASE_URL", fake.url + "/api/v1/search")
    yield fake
    fake.server.shutdown()
    fake.server.server_close()
    thread.join(timeout=5)


def run_downloader(output, *extra):
    from wallpaper_downloader import main

    return main.main(["-o", str(output), "-c", "GENERAL", *map(str, extra)])


def reported_errors(capsys, caplog):
    # lo que acabaria en stderr: lo escrito directamente y los avisos de logging
    # (pytest intercepta estos ultimos antes de que lleguen a stderr)
    logged = [r.getMessage() for r in caplog.records if r.levelno >= logging.WARNING]
    return capsys.readouterr().err + "\n".join(logged)


def files_under(root):
    return sorted(p for p in root.rglob("*") if p.is_file())


def test_images_already_on_disk_are_not_downloaded_again(wallhaven, tmp_path, db_path, dirs, put):
    put("inbox", "old1.jpg")
    put("approved", "old2.png")
    assert not dirs["rejected"].exists()
    # old1 llega ahora como png: solo el id visto puede evitar la descarga
    wallhaven.add("old1")
    wallhaven.add("old2")
    new = wallhaven.add("new1")

    code = run_downloader(dirs["inbox"], "--db", db_path,
                          "--known-dir", dirs["approved"], "--known-dir", dirs["rejected"])

    assert code == 0
    assert wallhaven.image_requests() == [wallhaven.path_of(new)]
    assert (dirs["inbox"] / "new1.png").read_bytes() == b"pixels of new1"


def test_rejected_and_deleted_image_is_never_downloaded_again(
        wallhaven, db_path, dirs, open_store):
    wallhaven.add("abc123")
    assert run_downloader(dirs["inbox"], "--db", db_path, "--known-dir", dirs["approved"],
                          "--known-dir", dirs["rejected"]) == 0
    with open_store() as store:
        store.vote("abc123", False)
    (dirs["rejected"] / "abc123.png").unlink()
    wallhaven.requests.clear()

    assert run_downloader(dirs["inbox"], "--db", db_path) == 0

    assert wallhaven.image_requests() == []
    assert list(dirs["inbox"].iterdir()) == []


@pytest.mark.parametrize("failure", ["not_found", "truncated"])
def test_one_failing_image_is_reported_and_retried_on_the_next_run(
        wallhaven, db_path, dirs, capsys, caplog, failure):
    bad = wallhaven.add("bad111")
    wallhaven.add("good22")
    bad_path = wallhaven.path_of(bad)
    healthy = wallhaven.images[bad_path]
    if failure == "not_found":
        wallhaven.images[bad_path] = (404, b"not found", 9)
    else:
        wallhaven.images[bad_path] = (200, b"pix", 1000)

    code = run_downloader(dirs["inbox"], "--db", db_path)

    assert code == 1
    assert [p.name for p in dirs["inbox"].iterdir()] == ["good22.png"]
    assert "bad111" in reported_errors(capsys, caplog)

    wallhaven.images[bad_path] = healthy
    wallhaven.requests.clear()

    assert run_downloader(dirs["inbox"], "--db", db_path) == 0
    assert wallhaven.image_requests() == [bad_path]
    assert (dirs["inbox"] / "bad111.png").read_bytes() == b"pixels of bad111"


@pytest.mark.parametrize("status, body", [(500, b"server error"), (200, b"<html>not json</html>")])
def test_one_failing_search_does_not_stop_the_others(
        wallhaven, db_path, dirs, capsys, caplog, status, body):
    wallhaven.add("abc123")
    wallhaven.by_query["broken"] = (status, body)

    code = run_downloader(dirs["inbox"], "--db", db_path, "-q", "broken", "-q", "fine")

    assert code == 1
    assert (dirs["inbox"] / "abc123.png").read_bytes() == b"pixels of abc123"
    assert reported_errors(capsys, caplog).strip()


def test_failed_local_write_leaves_nothing_behind_and_is_retried(
        wallhaven, db_path, dirs, monkeypatch):
    wallhaven.add("abc123")

    def fail(*args, **kwargs):
        raise OSError("disco lleno")

    with monkeypatch.context() as patch:
        patch.setattr(os, "replace", fail)
        code = run_downloader(dirs["inbox"], "--db", db_path)

    assert code == 1
    assert list(dirs["inbox"].iterdir()) == []
    assert run_downloader(dirs["inbox"], "--db", db_path) == 0
    assert (dirs["inbox"] / "abc123.png").read_bytes() == b"pixels of abc123"


@pytest.mark.parametrize("suffix", ["", "/"])
def test_without_database_downloads_into_the_output_directory(
        wallhaven, tmp_path, capsys, suffix):
    row = wallhaven.add("abc123")
    output = tmp_path / "missing" / "out"

    code = run_downloader(f"{output}{suffix}")

    assert code == 0
    assert files_under(tmp_path) == [output / "abc123.png"]
    assert files_under(Path(os.environ["HOME"])) == []
    lines = capsys.readouterr().out.splitlines()
    assert len(lines) == 1
    line = ast.literal_eval(lines[0])
    assert set(line) == {"action", "url", "output_path"}
    assert line["action"] == "DOWNLOAD_WALLPAPER"
    assert line["url"] == row["path"]
    assert Path(line["output_path"]) == output / "abc123.png"


def test_database_from_a_newer_version_stops_before_any_request(
        wallhaven, db_path, dirs, capsys, caplog):
    wallhaven.add("abc123")
    db_path.parent.mkdir(parents=True)
    connection = sqlite3.connect(db_path)
    connection.execute("PRAGMA user_version = 2")
    connection.close()

    code = run_downloader(dirs["inbox"], "--db", db_path)

    assert code == 1
    assert reported_errors(capsys, caplog).strip()
    assert wallhaven.requests == []


@pytest.mark.parametrize("image_id, file_type", [
    ("../escape", "image/png"),
    ("sneaky", "image/png/../../../escape"),
])
def test_hostile_search_result_writes_nothing_outside_the_output_directory(
        wallhaven, tmp_path, image_id, file_type):
    output = tmp_path / "a" / "b" / "out"
    output.mkdir(parents=True)
    wallhaven.add(image_id, file_type)
    wallhaven.add("good22")

    code = run_downloader(output)

    assert code == 1
    assert files_under(tmp_path) == [output / "good22.png"]


# --- reintentos, ritmo de busqueda, fin de la paginacion y --limit ---

SEARCH_PAUSE = 1.5


def backoffs(waits):
    """Las esperas de reintento: todas menos la pausa fija entre busquedas."""
    return [seconds for seconds in waits if seconds != SEARCH_PAUSE]


def stderr_lines(capsys):
    return [ast.literal_eval(line) for line in capsys.readouterr().err.splitlines()]


def http_response(status, headers=None):
    response = requests.Response()
    response.status_code = status
    response.headers.update(headers or {})
    response._content = b""
    response._content_consumed = True  # sin conexion detras: close() no debe tocar nada
    return response


def script_get(monkeypatch, target, outcomes):
    """Las primeras peticiones de ese tipo reciben lo guionizado; las demas van al servidor.

    Devuelve las URL pedidas de ese tipo.
    """
    from wallpaper_downloader import main

    marker = {"search": "/api/v1/search", "image": "/img/"}[target]
    real_get = main.requests.get
    pending = list(outcomes)
    calls = []

    def get(url, timeout):
        if marker in url:
            calls.append(url)
            if pending:
                outcome = pending.pop(0)
                if isinstance(outcome, Exception):
                    raise outcome
                outcome.url = url
                return outcome
        return real_get(url, timeout=timeout)

    monkeypatch.setattr(main.requests, "get", get)
    return calls


@pytest.mark.parametrize("failure", ["connection_error", "timeout", 429, 500, 503])
@pytest.mark.parametrize("target", ["search", "image"])
def test_transient_failure_is_retried_until_the_image_is_saved(
        wallhaven, db_path, dirs, monkeypatch, capsys, caplog, target, failure):
    wallhaven.add("abc123")
    if failure == "connection_error":
        outcome = requests.ConnectionError("conexion rechazada")
    elif failure == "timeout":
        outcome = requests.Timeout("sin respuesta")
    else:
        outcome = http_response(failure)
    calls = script_get(monkeypatch, target, [outcome])

    code = run_downloader(dirs["inbox"], "--db", db_path)

    assert code == 0
    assert (dirs["inbox"] / "abc123.png").read_bytes() == b"pixels of abc123"
    assert len(calls) == 2
    assert reported_errors(capsys, caplog) == ""


def test_search_that_keeps_failing_is_given_up_after_four_attempts(
        wallhaven, db_path, dirs, capsys, waits):
    wallhaven.add("abc123")
    wallhaven.by_query["broken"] = (503, b"unavailable")

    code = run_downloader(dirs["inbox"], "--db", db_path, "-q", "broken", "-q", "fine")

    assert code == 1
    assert [query for query, _ in wallhaven.searches].count("broken") == 4
    assert len(backoffs(waits)) == 3
    assert (dirs["inbox"] / "abc123.png").read_bytes() == b"pixels of abc123"
    [report] = stderr_lines(capsys)
    assert set(report) == {"action", "url", "error"}
    assert report["action"] == "SEARCH_FAILED"
    assert "q=broken" in report["url"]


def test_image_that_keeps_failing_is_given_up_after_four_attempts(
        wallhaven, db_path, dirs, capsys, waits):
    bad = wallhaven.add("bad111")
    wallhaven.add("good22")
    wallhaven.images[wallhaven.path_of(bad)] = (503, b"unavailable", 11)

    code = run_downloader(dirs["inbox"], "--db", db_path)

    assert code == 1
    assert wallhaven.image_requests().count(wallhaven.path_of(bad)) == 4
    assert len(waits) == 3
    assert [p.name for p in dirs["inbox"].iterdir()] == ["good22.png"]
    [report] = stderr_lines(capsys)
    assert set(report) == {"action", "url", "error"}
    assert report["action"] == "DOWNLOAD_FAILED"
    assert report["url"] == bad["path"]


@pytest.mark.parametrize("status", [403, 404])
@pytest.mark.parametrize("target", ["search", "image"])
def test_client_error_is_not_retried(
        wallhaven, db_path, dirs, capsys, caplog, waits, target, status):
    row = wallhaven.add("abc123")
    if target == "search":
        wallhaven.by_query["only"] = (status, b"no")
    else:
        wallhaven.images[wallhaven.path_of(row)] = (status, b"no", 2)

    code = run_downloader(dirs["inbox"], "--db", db_path, "-q", "only")

    assert code == 1
    if target == "search":
        assert wallhaven.requests == ["/api/v1/search"]
    else:
        assert wallhaven.image_requests() == [wallhaven.path_of(row)]
    assert waits == []
    assert reported_errors(capsys, caplog).strip()


def test_waits_between_retries_grow_exponentially_and_are_not_synchronized(
        wallhaven, db_path, dirs, waits):
    for number in range(5):
        row = wallhaven.add(f"bad{number}")
        wallhaven.images[wallhaven.path_of(row)] = (503, b"unavailable", 11)

    code = run_downloader(dirs["inbox"], "--db", db_path)

    assert code == 1
    assert len(waits) == 15
    per_image = [waits[start:start + 3] for start in range(0, 15, 3)]
    for first, second, third in per_image:
        assert 1 <= first <= 2
        assert 2 <= second <= 4
        assert 4 <= third <= 8
    assert len({first for first, _, _ in per_image}) > 1


@pytest.mark.parametrize("retry_after, shortest, longest", [
    ("7", 7, 7),
    ("3600", 60, 60),
    ("nan", 1, 2),
    ("-5", 1, 2),
    ("Wed, 21 Oct 2026 07:28:00 GMT", 1, 2),
])
@pytest.mark.parametrize("target", ["search", "image"])
def test_retry_after_sets_the_wait_only_when_numeric_and_at_most_a_minute(
        wallhaven, db_path, dirs, monkeypatch, waits, target, retry_after, shortest, longest):
    wallhaven.add("abc123")
    script_get(monkeypatch, target, [http_response(429, {"Retry-After": retry_after})])

    code = run_downloader(dirs["inbox"], "--db", db_path)

    assert code == 0
    assert (dirs["inbox"] / "abc123.png").exists()
    [wait] = waits
    assert shortest <= wait <= longest


def test_searches_are_spaced_out_and_image_downloads_are_not(
        wallhaven, db_path, dirs, waits):
    wallhaven.add("abc123")
    wallhaven.add("def456")

    code = run_downloader(dirs["inbox"], "--db", db_path, "-q", "a", "-q", "b", "--pages", 2)

    assert code == 0
    assert len(wallhaven.searches) == 4
    assert len(wallhaven.image_requests()) == 2
    assert waits == [SEARCH_PAUSE] * 3


def test_each_query_stops_paging_after_its_own_last_page(wallhaven, db_path, dirs):
    wallhaven.add("abc123")
    wallhaven.meta["short"] = {"last_page": 2}
    wallhaven.meta["long"] = {"last_page": 3}

    code = run_downloader(dirs["inbox"], "--db", db_path,
                          "-q", "short", "-q", "long", "--pages", 5)

    assert code == 0
    assert sorted(wallhaven.searches) == [
        ("long", 1), ("long", 2), ("long", 3), ("short", 1), ("short", 2)]


@pytest.mark.parametrize("meta", [None, {}, "x"])
def test_unusable_paging_metadata_does_not_cut_the_search_short(
        wallhaven, db_path, dirs, meta):
    wallhaven.add("abc123")
    wallhaven.meta["q1"] = meta

    code = run_downloader(dirs["inbox"], "--db", db_path, "-q", "q1", "--pages", 3)

    assert code == 0
    assert sorted(wallhaven.searches) == [("q1", 1), ("q1", 2), ("q1", 3)]
    assert (dirs["inbox"] / "abc123.png").exists()


def test_limit_skips_seen_images_and_leaves_the_rest_for_the_next_run(
        wallhaven, db_path, dirs, put):
    put("approved", "old1.png")
    put("approved", "old2.png")
    wallhaven.add("old1")
    wallhaven.add("old2")
    new = [wallhaven.path_of(wallhaven.add(f"new{number}")) for number in (1, 2, 3)]
    arguments = ["--db", db_path, "--known-dir", dirs["approved"], "--limit", 2]

    assert run_downloader(dirs["inbox"], *arguments) == 0
    assert wallhaven.image_requests() == new[:2]
    assert sorted(p.name for p in dirs["inbox"].iterdir()) == ["new1.png", "new2.png"]

    wallhaven.requests.clear()

    assert run_downloader(dirs["inbox"], *arguments) == 0
    assert wallhaven.image_requests() == new[2:]
    assert (dirs["inbox"] / "new3.png").read_bytes() == b"pixels of new3"


def test_failed_downloads_do_not_count_towards_the_limit(wallhaven, db_path, dirs):
    bad = wallhaven.add("bad111")
    wallhaven.images[wallhaven.path_of(bad)] = (404, b"not found", 9)
    for image_id in ("good1", "good2", "good3"):
        wallhaven.add(image_id)

    code = run_downloader(dirs["inbox"], "--db", db_path, "--limit", 2)

    assert code == 1
    assert sorted(p.name for p in dirs["inbox"].iterdir()) == ["good1.png", "good2.png"]


def test_files_already_on_disk_do_not_count_towards_the_limit(wallhaven, dirs, put):
    put("inbox", "have1.png")
    wallhaven.add("have1")
    new = wallhaven.add("new1")
    wallhaven.add("new2")

    code = run_downloader(dirs["inbox"], "--limit", 1)

    assert code == 0
    assert wallhaven.image_requests() == [wallhaven.path_of(new)]
    assert sorted(p.name for p in dirs["inbox"].iterdir()) == ["have1.png", "new1.png"]


@pytest.mark.parametrize("limit", ["0", "-1"])
def test_limit_that_is_not_positive_is_refused_before_any_request(
        wallhaven, db_path, dirs, capsys, limit):
    wallhaven.add("abc123")

    code = run_downloader(dirs["inbox"], "--db", db_path, "--limit", limit)

    assert code == 1
    assert stderr_lines(capsys) == [{"action": "INVALID_COMMAND_LINE_ARG", "arg": "--limit"}]
    assert wallhaven.requests == []


# --- --theme


def test_theme_is_recorded_only_for_the_images_downloaded_in_this_run(
        wallhaven, db_path, dirs, put, open_store):
    put("inbox", "old1.png")
    put("approved", "old2.png")
    wallhaven.add("old1")
    wallhaven.add("old2")
    bad = wallhaven.add("bad111")
    wallhaven.images[wallhaven.path_of(bad)] = (404, b"not found", 9)
    wallhaven.add("new1")

    code = run_downloader(dirs["inbox"], "--db", db_path, "--known-dir", dirs["approved"],
                          "--theme", "sci-fi-2")

    assert code == 1
    store = open_store()
    assert store.themes() == {"new1": "sci-fi-2"}
    assert {"old1", "old2", "new1"} <= store.seen_ids()


def test_theme_without_a_database_is_ignored(wallhaven, tmp_path, capsys):
    wallhaven.add("abc123")
    output = tmp_path / "out"

    code = run_downloader(output, "--theme", "anime")

    assert code == 0
    assert files_under(tmp_path) == [output / "abc123.png"]
    assert files_under(Path(os.environ["HOME"])) == []
    assert capsys.readouterr().err == ""


@pytest.mark.parametrize("theme", [
    "", "Anime", "two words", "sci_fi", "../anime", "anime\n", "a\u00f1o"])
def test_an_invalid_theme_is_refused_before_any_request(
        wallhaven, db_path, dirs, capsys, theme):
    wallhaven.add("abc123")

    code = run_downloader(dirs["inbox"], "--db", db_path, "--theme", theme)

    assert code == 1
    assert stderr_lines(capsys) == [{"action": "INVALID_COMMAND_LINE_ARG", "arg": "--theme"}]
    assert wallhaven.requests == []


def test_a_run_cut_short_after_saving_an_image_has_already_recorded_its_theme(
        wallhaven, db_path, dirs, monkeypatch):
    from wallpaper_downloader import store as store_mod

    wallhaven.add("new111")
    register = store_mod.Store.add_seen

    def fail_once_saved(self, ids, theme=None):
        ids = list(ids)
        if "new111" in ids:
            raise sqlite3.OperationalError("cortado")
        register(self, ids, theme)

    monkeypatch.setattr(store_mod.Store, "add_seen", fail_once_saved)

    assert run_downloader(dirs["inbox"], "--db", db_path, "--theme", "anime") == 1

    assert [p.stem for p in dirs["inbox"].iterdir()] == ["new111"]
    with store_mod.Store(db_path) as store:
        assert store.themes() == {"new111": "anime"}
