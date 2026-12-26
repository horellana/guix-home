import argparse
import hashlib
import itertools
import logging
import os
import re
import sqlite3
import sys
from urllib.parse import urlencode

import requests

from wallpaper_downloader.store import Store, StoreVersionError, list_images

BASE_URL = "https://wallhaven.cc/api/v1/search"

CONTENT_FILTER = {
    "GENERAL": "100",
    "ANIME": "010",
    "PEOPLE": "001",
    "GENERAL+ANIME": "110",
    "ALL": "111"
}

# lo que llega de la API acaba en una ruta: solo se admite lo conocido
ID_PATTERN = re.compile(r"[A-Za-z0-9]+")
FILE_TYPES = {"image/jpeg", "image/png"}


def report_error(action, **fields):
    print({"action": action, **fields}, file=sys.stderr)


def get_extension(mimetype):
    return "." + mimetype.split("/")[1]


def get_wallpaper_hashes(root_path):
    dirs = os.scandir(root_path)
    dirs = (entry for entry in dirs if entry.is_file())

    result = set()

    for file in dirs:
        with open(file) as fh:
            content = fh.readall()
            hashed = hashlib.md5(content)
            result.add(hashed)

    return result


def build_search_url(category, query=None, color=None,
                     sorting="date_added", top_range=None, page=1):
    params = {"categories": CONTENT_FILTER[category],
              "purity": "100",
              "atleast": "3840x2160",
              "ratios": "16x9",
              "sorting": sorting}
    if query:
        params["q"] = query
    if color:
        params["colors"] = color
    if sorting == "toplist" and top_range:
        params["topRange"] = top_range
    if page > 1:
        params["page"] = page
    return BASE_URL + "?" + urlencode(params)


def parse_row(row):
    image_id, url, file_type = row["id"], row["path"], row["file_type"]
    if not (ID_PATTERN.fullmatch(image_id) and isinstance(url, str) and file_type in FILE_TYPES):
        raise ValueError(f"resultado no valido: {row!r}")
    return {"id": image_id, "url": url, "file_name": image_id + get_extension(file_type)}


def search_wallpapers(logger, category, queries, colors,
                      sorting="date_added", top_range=None, pages=1, failures=None):
    # la API solo acepta un color y una consulta por peticion: una peticion por combinacion y pagina
    found = {}
    failures = [] if failures is None else failures

    def fail(url, error):
        report_error("SEARCH_FAILED", url=url, error=str(error))
        failures.append(url)

    for query, color, page in itertools.product(queries or [None], colors or [None],
                                                range(1, pages + 1)):
        url = build_search_url(category, query, color, sorting, top_range, page)
        try:
            response = requests.get(url, timeout=30)
            response.raise_for_status()
            rows = list(response.json()["data"])
        except (requests.RequestException, ValueError, KeyError, TypeError) as error:
            fail(url, error)
            continue
        for row in rows:
            try:
                wallpaper = parse_row(row)
            except (ValueError, KeyError, TypeError) as error:
                fail(url, error)
            else:
                found[wallpaper["id"]] = wallpaper

    return list(found.values())


def write_atomically(output_path, content):
    """Deja el fichero completo y en disco, o nada."""
    directory, name = os.path.split(output_path)
    directory = directory or "."
    temporary = os.path.join(directory, f".{name}.{os.getpid()}.part")
    try:
        with open(temporary, "wb") as file_handle:
            file_handle.write(content)
            file_handle.flush()
            os.fsync(file_handle.fileno())
        os.replace(temporary, output_path)
    finally:
        if os.path.exists(temporary):
            os.remove(temporary)
    descriptor = os.open(directory, os.O_RDONLY)
    try:
        os.fsync(descriptor)
    finally:
        os.close(descriptor)


def download_wallpaper(url, output_path, logger):
    # con toplist los resultados casi no cambian entre ejecuciones: no volver a bajar lo que ya esta
    if os.path.exists(output_path):
        return

    response = requests.get(url, timeout=60)
    response.raise_for_status()
    write_atomically(output_path, response.content)

    print({ "action": "DOWNLOAD_WALLPAPER", "url": url, "output_path": output_path})


def download_all(args, store, logger):
    """Baja los resultados no vistos. Devuelve False si algo fallo."""
    failures = []
    wallpapers = search_wallpapers(logger, args.category, args.query, args.color,
                                   args.sorting, args.top_range, args.pages, failures)
    seen = store.seen_ids() if store else set()

    for wallpaper in wallpapers:
        if wallpaper["id"] in seen:
            continue
        output_path = os.path.join(args.output_path, wallpaper["file_name"])
        try:
            download_wallpaper(wallpaper["url"], output_path, logger)
            if store:
                store.add_seen([wallpaper["id"]])
        except (requests.RequestException, OSError, sqlite3.Error) as error:
            report_error("DOWNLOAD_FAILED", url=wallpaper["url"], error=str(error))
            failures.append(wallpaper["url"])

    return not failures


def run(args, logger):
    os.makedirs(args.output_path, exist_ok=True)
    if not args.db:
        return download_all(args, None, logger)

    with Store(args.db) as store:
        for directory in [args.output_path, *args.known_dir]:
            store.add_seen(list_images(directory))
        return download_all(args, store, logger)


def main(argv=None):
    logger = logging.getLogger('spam_application')
    logger.setLevel(logging.DEBUG)

    parser = argparse.ArgumentParser()

    parser.add_argument("-o", "--output-path")
    parser.add_argument("-c", "--category", choices=sorted(CONTENT_FILTER))
    parser.add_argument("-q", "--query", action="append", default=[])
    parser.add_argument("--color", action="append", default=[])
    parser.add_argument("--sorting", default="date_added",
                        choices=["date_added", "relevance", "random", "views",
                                 "favorites", "toplist", "hot"])
    parser.add_argument("--top-range", choices=["1d", "3d", "1w", "1M", "3M", "6M", "1y"])
    parser.add_argument("--pages", type=int, default=1)
    parser.add_argument("--db")
    parser.add_argument("--known-dir", action="append", default=[])
    args = parser.parse_args(argv)

    if not args.output_path:
        print({ "action": "MISSING_COMMAND_LINE_ARG", "arg": "--output-path"}, file=sys.stderr)
        return 1

    if not args.category:
        print({ "action": "MISSING_COMMAND_LINE_ARG", "arg": "--category"}, file=sys.stderr)
        return 1

    if args.pages < 1:
        print({ "action": "INVALID_COMMAND_LINE_ARG", "arg": "--pages"}, file=sys.stderr)
        return 1

    try:
        return 0 if run(args, logger) else 1
    except (StoreVersionError, sqlite3.Error, OSError) as error:
        report_error("RUN_FAILED", error=str(error))
        return 1


if __name__ == "__main__":
    sys.exit(main())
