"""Pagina local para votar imagenes; solo escucha en 127.0.0.1."""

import argparse
import json
import re
import sqlite3
import sys
import threading
import webbrowser
from http import HTTPStatus
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
from importlib import resources
from urllib.parse import unquote, urlsplit

from wallpaper_downloader.store import (
    ROLES,
    MoveConflictError,
    Store,
    StoreVersionError,
    UnknownImageError,
)

HOST = "127.0.0.1"
MAX_BODY = 4096
CONTENT_TYPES = {".jpg": "image/jpeg", ".jpeg": "image/jpeg", ".png": "image/png"}
CONTENT_SECURITY_POLICY = ("default-src 'none'; img-src 'self'; style-src 'unsafe-inline'; "
                           "script-src 'unsafe-inline'; connect-src 'self'; frame-ancestors 'none'")


class RequestError(Exception):
    def __init__(self, status, message):
        super().__init__(message)
        self.status = status


class ReviewServer(ThreadingHTTPServer):
    def __init__(self, store, port):
        self.store = store
        self.lock = threading.Lock()  # serializa todo el acceso al almacen
        self.page = resources.files("wallpaper_downloader").joinpath(
            "static/index.html").read_bytes()
        super().__init__((HOST, port), ReviewHandler)


class ReviewHandler(BaseHTTPRequestHandler):
    timeout = 30

    def do_GET(self):
        self._handle(self._get)

    def do_POST(self):
        self._handle(self._post)

    def log_request(self, code="-", size="-"):
        pass  # solo interesan los errores

    def _handle(self, action):
        try:
            action(urlsplit(self.path).path)
        except RequestError as error:
            self._send_error(error.status, error)
        except UnknownImageError:
            self._send_error(HTTPStatus.NOT_FOUND, "imagen desconocida")
        except MoveConflictError as error:
            self._send_error(HTTPStatus.CONFLICT, error)
        except ConnectionError:
            self.close_connection = True  # el navegador corto la conexion: no hay a quien responder
        except (OSError, sqlite3.Error) as error:
            self.log_error("%s", error)
            self._send_error(HTTPStatus.INTERNAL_SERVER_ERROR, error)

    def _get(self, path):
        self._check_host()
        if path == "/":
            self._send(HTTPStatus.OK, "text/html; charset=utf-8", self.server.page)
        elif path == "/api/queue":
            self._send_queue()
        elif path.startswith("/images/"):
            self._send_image(unquote(path.removeprefix("/images/")))
        else:
            raise RequestError(HTTPStatus.NOT_FOUND, "no existe")

    def _post(self, path):
        # el cuerpo se lee antes de rechazar nada: cerrar con datos sin leer corta la respuesta
        body = self._read_body()
        self._check_host()
        self._check_same_origin()
        if path == "/api/vote":
            self._vote(body)
        elif path == "/api/undo":
            self._undo()
        else:
            raise RequestError(HTTPStatus.NOT_FOUND, "no existe")

    def _own_hosts(self):
        port = self.server.server_address[1]
        return {f"{HOST}:{port}", f"localhost:{port}"}

    def _check_host(self):
        # contra DNS rebinding
        if self.headers.get("Host") not in self._own_hosts():
            raise RequestError(HTTPStatus.FORBIDDEN, "Host no permitido")

    def _check_same_origin(self):
        # contra CSRF: otra web no puede mandar JSON sin preflight
        origin = self.headers.get("Origin")
        if origin is not None and origin not in {f"http://{host}" for host in self._own_hosts()}:
            raise RequestError(HTTPStatus.FORBIDDEN, "Origin no permitido")
        if self.headers.get_content_type() != "application/json":
            raise RequestError(HTTPStatus.FORBIDDEN, "Content-Type no permitido")

    def _read_body(self):
        """El cuerpo, o None si no se declara su longitud."""
        length = self.headers.get("Content-Length")
        if length is None:
            return None
        if not re.fullmatch(r"[0-9]+", length):
            raise RequestError(HTTPStatus.BAD_REQUEST, "Content-Length no valido")
        if len(length) > len(str(MAX_BODY)) or int(length) > MAX_BODY:
            raise RequestError(HTTPStatus.REQUEST_ENTITY_TOO_LARGE, "cuerpo demasiado grande")
        return self.rfile.read(int(length))

    def _vote(self, body):
        try:
            data = json.loads(body or b"")
        except (ValueError, RecursionError):
            data = None
        if not (isinstance(data, dict) and isinstance(data.get("id"), str)
                and isinstance(data.get("liked"), bool)):
            raise RequestError(HTTPStatus.BAD_REQUEST, "voto mal formado")
        with self.server.lock:
            self.server.store.vote(data["id"], data["liked"])
            counts = self.server.store.counts()
        self._send_json(HTTPStatus.OK, {"counts": counts})

    def _undo(self):
        with self.server.lock:
            image_id = self.server.store.undo()
            counts = self.server.store.counts()
        if image_id is None:
            raise RequestError(HTTPStatus.CONFLICT, "nada que deshacer")
        self._send_json(HTTPStatus.OK, {"id": image_id, "counts": counts})

    def _send_queue(self):
        with self.server.lock:
            images = self.server.store.queue()
            counts = self.server.store.counts()
        self._send_json(HTTPStatus.OK, {
            "images": [{"id": image.id, "location": image.location} for image in images],
            "counts": counts,
        })

    def _send_image(self, image_id):
        # el id solo se busca entre las imagenes conocidas; nunca forma parte de una ruta
        with self.server.lock:
            image = self.server.store.find(image_id)
            content = image.path.read_bytes() if image else None
        if image is None:
            raise UnknownImageError(image_id)
        # cacheable para que sirva la precarga de la pagina
        self._send(HTTPStatus.OK, CONTENT_TYPES[image.path.suffix.lower()], content,
                   cache="private, max-age=3600")

    def _send_error(self, status, message):
        self._send_json(status, {"error": str(message)})

    def _send_json(self, status, data):
        self._send(status, "application/json", json.dumps(data).encode())

    def _send(self, status, content_type, body, cache="no-store"):
        self.send_response(status)
        self.send_header("Content-Type", content_type)
        self.send_header("Content-Length", str(len(body)))
        self.send_header("Cache-Control", cache)
        self.send_header("X-Content-Type-Options", "nosniff")
        self.send_header("Cross-Origin-Resource-Policy", "same-origin")
        self.send_header("Content-Security-Policy", CONTENT_SECURITY_POLICY)
        self.end_headers()
        self.wfile.write(body)


def create_server(store, port):
    return ReviewServer(store, port)


def parse_args(argv):
    parser = argparse.ArgumentParser(description="Revisa y vota los wallpapers descargados")
    for role in ROLES:
        parser.add_argument(f"--{role}", required=True)
    parser.add_argument("--db", required=True)
    parser.add_argument("--port", type=int, choices=range(65536), default=8765,
                        metavar="PORT")
    parser.add_argument("--no-browser", action="store_true")
    return parser.parse_args(argv)


def serve(server, open_browser):
    url = f"http://{HOST}:{server.server_address[1]}/"
    print(f"Revisor de wallpapers en {url} (Ctrl+C para salir)", flush=True)
    if open_browser:
        threading.Thread(target=webbrowser.open, args=(url,), daemon=True).start()
    try:
        server.serve_forever()
    except KeyboardInterrupt:
        pass
    finally:
        server.server_close()


def main(argv=None):
    args = parse_args(argv)
    try:
        store = Store(args.db, {role: getattr(args, role) for role in ROLES})
    except (StoreVersionError, sqlite3.Error, OSError) as error:
        print(f"No se pudo abrir la base de datos {args.db}: {error}", file=sys.stderr)
        return 1

    try:
        server = create_server(store, args.port)
    except OSError as error:
        print(f"No se pudo escuchar en el puerto {args.port}: {error}", file=sys.stderr)
        store.close()
        return 1

    # con el puerto ya reservado no hay otro revisor moviendo ficheros a la vez
    try:
        store.reconcile()
    except (sqlite3.Error, OSError) as error:
        print(f"No se pudieron recolocar las imagenes votadas: {error}", file=sys.stderr)
        server.server_close()
        store.close()
        return 1

    serve(server, not args.no_browser)
    with server.lock:
        store.close()
    return 0


if __name__ == "__main__":
    sys.exit(main())
