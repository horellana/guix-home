"""wallpaper-dislike: vota "no me gusta" el fondo que se ve en la pantalla con el foco."""

import argparse
import json
import os
import sqlite3
import subprocess
import sys
from pathlib import Path

from wallpaper_downloader.store import (
    ROLES,
    MoveConflictError,
    Store,
    StoreVersionError,
    UnknownImageError,
)

SWAYMSG_TIMEOUT = 5  # segundos


class DislikeError(Exception):
    """No se sabe que fondo hay puesto, o no es uno de los nuestros."""


def parse_swaybg(argv):
    """{salida: imagen}; un solo swaybg puede pintar varias salidas, una detras de otra."""
    images = {}
    output = None
    for option, value in zip(argv, argv[1:], strict=False):
        if option in ("-o", "--output"):
            output = value
        elif option in ("-i", "--image") and output is not None:
            images[output] = value
    return images


def swaybg_commands():
    """Linea de comandos de cada swaybg en marcha del usuario."""
    commands = []
    for process in Path("/proc").glob("[0-9]*"):
        try:
            if process.stat().st_uid != os.getuid():
                continue
            argv = (process / "cmdline").read_bytes().decode(errors="surrogateescape")
        except OSError:
            continue  # ha terminado mientras tanto
        argv = argv.rstrip("\0").split("\0")
        if os.path.basename(argv[0]) == "swaybg":
            commands.append(argv)
    return commands


def focused_output(swaymsg):
    result = subprocess.run([swaymsg, "-t", "get_outputs", "-r"], capture_output=True,
                            check=True, timeout=SWAYMSG_TIMEOUT)
    for output in json.loads(result.stdout):
        if output.get("focused"):
            return output["name"]
    return None


def current_wallpaper(swaymsg):
    output = focused_output(swaymsg)
    if output is None:
        raise DislikeError("ninguna pantalla tiene el foco")
    images = {}
    for argv in swaybg_commands():
        images.update(parse_swaybg(argv))
    path = images.get(output) or images.get("*")
    if path is None:
        raise DislikeError(f"no se encuentra el fondo de {output}")
    return Path(path)


def dislike(store, path):
    if path.parent.resolve() not in {directory.resolve() for directory in store.dirs.values()}:
        raise DislikeError(f"{path} no es un wallpaper gestionado")
    # repetir el atajo antes de que cambie el fondo no debe duplicar el voto
    if store.votes().get(path.stem) is not False:
        store.vote(path.stem, False)
    return path.stem


def parse_args(argv):
    parser = argparse.ArgumentParser(description="Vota 'no me gusta' el fondo actual")
    for role in ROLES:
        parser.add_argument(f"--{role}", required=True)
    parser.add_argument("--db", required=True)
    parser.add_argument("--swaymsg", default="swaymsg")
    return parser.parse_args(argv)


def main(argv=None):
    args = parse_args(argv)
    try:
        path = current_wallpaper(args.swaymsg)
        with Store(args.db, {role: getattr(args, role) for role in ROLES}) as store:
            image_id = dislike(store, path)
    except UnknownImageError as error:
        print({"action": "ERROR", "error": f"imagen desconocida: {error}"}, file=sys.stderr)
        return 1
    except (DislikeError, MoveConflictError, StoreVersionError, sqlite3.Error, OSError,
            subprocess.SubprocessError, ValueError, KeyError) as error:
        print({"action": "ERROR", "error": str(error)}, file=sys.stderr)
        return 1
    print({"action": "DISLIKE", "id": image_id})
    return 0


if __name__ == "__main__":
    sys.exit(main())
