"""Fixtures compartidas: aislamiento del entorno real, directorios y base de datos temporales."""

import contextlib
import importlib
import sqlite3

import pytest


@pytest.fixture(autouse=True)
def isolated_environment(tmp_path_factory, monkeypatch):
    # nada de tocar el HOME real, salir por un proxy ni abrir un navegador de verdad
    monkeypatch.setenv("HOME", str(tmp_path_factory.mktemp("home")))
    for name in ("http_proxy", "https_proxy", "HTTP_PROXY", "HTTPS_PROXY", "all_proxy",
                 "ALL_PROXY"):
        monkeypatch.delenv(name, raising=False)
    monkeypatch.setenv("NO_PROXY", "127.0.0.1,localhost")
    monkeypatch.setenv("BROWSER", "true")


# los modulos nuevos se importan desde fixtures: si faltan, solo fallan las pruebas que los usan
@pytest.fixture
def store_mod():
    return importlib.import_module("wallpaper_downloader.store")


@pytest.fixture
def review_mod():
    return importlib.import_module("wallpaper_downloader.review")


@pytest.fixture
def dirs(tmp_path):
    # no se crean: cada prueba crea solo los que necesita
    return {role: tmp_path / role for role in ("inbox", "approved", "rejected")}


@pytest.fixture
def db_path(tmp_path):
    return tmp_path / "data" / "wallpapers" / "wallpapers.db"


@pytest.fixture
def put(dirs):
    def _put(role, name, content=None):
        dirs[role].mkdir(parents=True, exist_ok=True)
        path = dirs[role] / name
        path.write_bytes(name.encode() if content is None else content)
        return path

    return _put


@pytest.fixture
def query_db(db_path):
    """Lee la base con una conexion aparte, como lo haria otro proceso."""
    def _query(sql):
        connection = sqlite3.connect(db_path, timeout=5)
        try:
            return connection.execute(sql).fetchall()
        finally:
            connection.close()

    return _query


@pytest.fixture
def open_store(store_mod, db_path, dirs):
    opened = []

    def _open():
        store = store_mod.Store(db_path, dirs)
        opened.append(store)
        return store

    yield _open
    for store in opened:
        with contextlib.suppress(sqlite3.ProgrammingError):  # ya cerrado en la prueba
            store.close()
