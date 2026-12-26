"""Almacen de imagenes vistas y votos. El sistema de ficheros dice donde esta cada imagen."""

import contextlib
import fcntl
import filecmp
import logging
import os
import shutil
import sqlite3
from dataclasses import dataclass
from pathlib import Path

SCHEMA_VERSION = 1
ROLES = ("inbox", "approved", "rejected")
EXTENSIONS = {".jpg", ".jpeg", ".png"}
BUSY_TIMEOUT = 10  # segundos: cron y revisor pueden escribir a la vez

SCHEMA = (
    "CREATE TABLE seen (image_id TEXT PRIMARY KEY)",
    """CREATE TABLE votes (
        seq INTEGER PRIMARY KEY AUTOINCREMENT,
        image_id TEXT NOT NULL,
        liked INTEGER NOT NULL CHECK (liked IN (0, 1)),
        previous_dir TEXT NOT NULL CHECK (previous_dir IN ('inbox', 'approved', 'rejected')),
        voted_at TEXT NOT NULL DEFAULT CURRENT_TIMESTAMP
    )""",
)

# tabla anadida despues sin subir la version: el codigo anterior la ignora y sigue funcionando
THEMES_TABLE = """CREATE TABLE IF NOT EXISTS themes (
    image_id TEXT PRIMARY KEY,
    theme TEXT NOT NULL
)"""

# voto efectivo: el ultimo de cada imagen
EFFECTIVE_VOTES = """SELECT image_id, liked FROM votes
    WHERE seq IN (SELECT MAX(seq) FROM votes GROUP BY image_id)"""


class StoreVersionError(Exception):
    """La base de datos es de una version mas nueva que este programa."""


class UnknownImageError(Exception):
    """No hay ninguna imagen con ese id."""


class MoveConflictError(Exception):
    """En el destino ya hay un fichero distinto con el mismo nombre."""


@dataclass(frozen=True)
class Image:
    id: str
    location: str  # "inbox" | "approved" | "rejected"
    path: Path


def list_images(directory):
    """{id: ruta} de las imagenes visibles de un directorio, que puede no existir."""
    try:
        with os.scandir(directory) as entries:
            paths = [Path(entry.path) for entry in entries
                     if not entry.name.startswith(".") and entry.is_file()]
    except (FileNotFoundError, NotADirectoryError):
        return {}
    return {path.stem: path for path in paths if path.suffix.lower() in EXTENSIONS}


def role_for(liked):
    return "approved" if liked else "rejected"


def check_conflict(source, target):
    if target.exists() and not filecmp.cmp(source, target, shallow=False):
        raise MoveConflictError(f"ya existe un fichero distinto en {target}")


def move(source, directory):
    """Mueve sin sobrescribir; si el destino es identico basta con quitar el origen."""
    directory.mkdir(parents=True, exist_ok=True)
    if source.parent.samefile(directory):
        return
    target = directory / source.name
    check_conflict(source, target)
    if target.exists():
        source.unlink()
    else:
        shutil.move(source, target)


class Store:
    def __init__(self, db_path, dirs=None):
        db_path = Path(db_path)
        db_path.parent.mkdir(parents=True, exist_ok=True)
        self.lock_path = f"{db_path}.lock"
        self.dirs = {role: Path(path) for role, path in (dirs or {}).items()}
        # el servidor usa la conexion desde varios hilos, de uno en uno
        self.connection = sqlite3.connect(db_path, timeout=BUSY_TIMEOUT, isolation_level=None,
                                          check_same_thread=False)
        try:
            self._create_schema()
        except BaseException:
            self.connection.close()
            raise

    def __enter__(self):
        return self

    def __exit__(self, *exc_info):
        self.close()

    def close(self):
        self.connection.close()

    @contextlib.contextmanager
    def _locked(self):
        """Cerrojo para mover ficheros, entre procesos y entre instancias. No se anida."""
        # un descriptor por adquisicion: flock no excluye a quien comparte el descriptor
        with open(self.lock_path, "a") as handle:
            fcntl.flock(handle, fcntl.LOCK_EX)
            yield  # al cerrar se suelta

    @contextlib.contextmanager
    def _transaction(self):
        self.connection.execute("BEGIN IMMEDIATE")
        try:
            yield
            self.connection.execute("COMMIT")
        except BaseException:
            self.connection.rollback()
            raise

    def _create_schema(self):
        with self._transaction():
            version = self.connection.execute("PRAGMA user_version").fetchone()[0]
            if version > SCHEMA_VERSION:
                raise StoreVersionError(
                    f"la base de datos es de la version {version}; se admite {SCHEMA_VERSION}")
            if version == 0:
                for statement in SCHEMA:
                    self.connection.execute(statement)
                self.connection.execute(f"PRAGMA user_version = {SCHEMA_VERSION}")
            self.connection.execute(THEMES_TABLE)

    def add_seen(self, ids, theme=None):
        ids = list(ids)
        with self._transaction():
            self.connection.executemany("INSERT OR IGNORE INTO seen VALUES (?)",
                                        [(image_id,) for image_id in ids])
            if theme is not None:
                # se queda el primer tema con el que se encontro
                self.connection.executemany("INSERT OR IGNORE INTO themes VALUES (?, ?)",
                                            [(image_id, theme) for image_id in ids])

    def set_theme(self, image_id, theme):
        """Anota el tema; si ya tenia uno, se queda el primero."""
        self.connection.execute("INSERT OR IGNORE INTO themes VALUES (?, ?)", (image_id, theme))

    def themes(self):
        """{id: tema} de las imagenes que lo tienen anotado."""
        return dict(self.connection.execute("SELECT image_id, theme FROM themes"))

    def seen_ids(self):
        return {row[0] for row in self.connection.execute("SELECT image_id FROM seen")}

    def find(self, image_id):
        for role in ROLES:
            path = list_images(self.dirs[role]).get(image_id)
            if path:
                return Image(image_id, role, path)
        return None

    def _effective_votes(self):
        return dict(self.connection.execute(EFFECTIVE_VOTES))

    def queue(self):
        """Imagenes sin votar: primero las del inbox y despues las aprobadas."""
        skip = set(self._effective_votes())
        result = []
        for role in ("inbox", "approved"):
            images = list_images(self.dirs[role])
            result += [Image(image_id, role, images[image_id])
                       for image_id in sorted(images.keys() - skip)]
            skip |= images.keys()
        return result

    def votes(self):
        """{id: gusta} segun el voto efectivo."""
        return {image_id: bool(liked) for image_id, liked in self._effective_votes().items()}

    def candidates(self):
        """Imagenes del inbox sin votar."""
        return [image for image in self.queue() if image.location == "inbox"]

    def approve(self, image_id):
        """Pasa a aprobadas, sin registrar voto, una imagen que siga en el inbox y sin votar."""
        with self._locked():
            image = self.find(image_id)
            if image is None or image.location != "inbox" or image_id in self._effective_votes():
                return False
            move(image.path, self.dirs["approved"])
            return True

    def counts(self):
        votes = list(self._effective_votes().values())
        return {"pending": len(self.queue()), "liked": votes.count(1), "disliked": votes.count(0)}

    def vote(self, image_id, liked):
        with self._locked():
            self._vote(image_id, liked)

    def _vote(self, image_id, liked):
        image = self.find(image_id)
        if image is None:
            raise UnknownImageError(image_id)
        role = role_for(liked)
        if image.location != role:
            check_conflict(image.path, self.dirs[role] / image.path.name)
        # primero el voto: si el movimiento falla, reconcile() lo termina
        with self._transaction():
            # lo votado cuenta como visto aunque el descargador no lo haya registrado
            self.connection.execute("INSERT OR IGNORE INTO seen VALUES (?)", (image_id,))
            self.connection.execute(
                "INSERT INTO votes (image_id, liked, previous_dir) VALUES (?, ?, ?)",
                (image_id, int(liked), image.location))
        if image.location != role:
            move(image.path, self.dirs[role])

    def undo(self):
        with self._locked():
            return self._undo()

    def _undo(self):
        row = self.connection.execute(
            "SELECT seq, image_id, previous_dir FROM votes ORDER BY seq DESC LIMIT 1").fetchone()
        if row is None:
            return None
        seq, image_id, previous_dir = row
        image = self.find(image_id)
        # primero el movimiento: si falla, el voto sigue y se puede reintentar
        if image and image.location != previous_dir:
            move(image.path, self.dirs[previous_dir])
        self.connection.execute("DELETE FROM votes WHERE seq = ?", (seq,))
        return image_id

    def reconcile(self):
        """Mueve las imagenes que no estan donde dice su voto y devuelve sus ids."""
        with self._locked():
            return self._reconcile()

    def _reconcile(self):
        moved = []
        for image_id, liked in self._effective_votes().items():
            image = self.find(image_id)
            role = role_for(liked)
            if image is None or image.location == role:
                continue
            try:
                move(image.path, self.dirs[role])
            except (MoveConflictError, OSError) as error:
                logging.warning("no se pudo mover %s: %s", image.path, error)
            else:
                moved.append(image_id)
        return moved
