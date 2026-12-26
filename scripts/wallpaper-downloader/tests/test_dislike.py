"""wallpaper-dislike: voto negativo sobre el wallpaper que se ve en la salida con foco."""

import ast
import importlib
import json
import sys

import pytest


@pytest.fixture
def dislike_mod():
    return importlib.import_module("wallpaper_downloader.dislike")


@pytest.fixture
def fake_swaymsg(tmp_path):
    """swaymsg de mentira: solo responde a `-t get_outputs -r`."""
    def _make(outputs, status=0):
        script = tmp_path / "swaymsg"
        script.write_text(
            f"#!{sys.executable}\n"
            "import sys\n"
            "if sys.argv[1:] != ['-t', 'get_outputs', '-r']:\n"
            "    sys.exit(2)\n"
            f"print({json.dumps(outputs)!r})\n"
            f"sys.exit({status})\n")
        script.chmod(0o755)
        return str(script)

    return _make


@pytest.fixture
def screen(dislike_mod, monkeypatch):
    """Fija lo que pinta swaybg y que salida tiene el foco, sin tocar el sway real."""
    def _screen(images, focused="eDP-1"):
        commands = [["swaybg", "-o", output, "-i", str(path), "-m", "fill"]
                    for output, path in images.items()]
        monkeypatch.setattr(dislike_mod, "swaybg_commands", lambda: commands)
        monkeypatch.setattr(dislike_mod, "focused_output", lambda *args, **kwargs: focused)

    return _screen


@pytest.fixture
def argv(dirs, db_path):
    return ["--inbox", str(dirs["inbox"]), "--approved", str(dirs["approved"]),
            "--rejected", str(dirs["rejected"]), "--db", str(db_path)]


@pytest.fixture
def liked(open_store, put):
    """Imagenes ya aprobadas con un voto positivo."""
    def _liked(*ids):
        for image_id in ids:
            put("inbox", f"{image_id}.jpg", image_id.encode())
        store = open_store()
        for image_id in ids:
            store.vote(image_id, True)
        return store

    return _liked


def files(dirs):
    return {role: sorted(p.name for p in d.iterdir()) if d.is_dir() else []
            for role, d in dirs.items()}


def vote_log(query_db):
    return query_db("SELECT image_id, liked FROM votes ORDER BY seq")


def dict_line(text):
    return ast.literal_eval(text.strip().splitlines()[-1])


def assert_disliked(capsys, image_id):
    assert dict_line(capsys.readouterr().out) == {"action": "DISLIKE", "id": image_id}


def assert_error(capsys):
    error = dict_line(capsys.readouterr().err)
    assert error["action"] == "ERROR"
    assert isinstance(error["error"], str) and error["error"]


# --- lectura de la linea de ordenes de swaybg


def test_the_image_of_a_single_output_is_read_from_the_swaybg_command(dislike_mod):
    command = ["swaybg", "-o", "eDP-1", "-i", "/w/a b.png", "-m", "fill"]

    assert dislike_mod.parse_swaybg(command) == {"eDP-1": "/w/a b.png"}


def test_each_output_of_one_swaybg_process_keeps_its_own_image(dislike_mod):
    command = ["swaybg", "-o", "DP-2", "-i", "/a.png", "-m", "fill", "-c", "#000000",
               "--output", "eDP-1", "--image", "/b.jpg", "--mode", "fill"]

    assert dislike_mod.parse_swaybg(command) == {"DP-2": "/a.png", "eDP-1": "/b.jpg"}


def test_an_output_painted_without_an_image_is_omitted(dislike_mod):
    command = ["swaybg", "-o", "DP-2", "-c", "#000000", "-o", "eDP-1", "-i", "/b.jpg",
               "-o", "HDMI-A-1", "-m", "solid_color"]

    assert dislike_mod.parse_swaybg(command) == {"eDP-1": "/b.jpg"}


def test_the_wildcard_is_read_as_an_output_name(dislike_mod):
    command = ["swaybg", "-o", "*", "-i", "/a.png", "-m", "fill"]

    assert dislike_mod.parse_swaybg(command) == {"*": "/a.png"}


# --- salida con foco


@pytest.mark.parametrize("outputs, expected", [
    ([{"name": "DP-2"}, {"name": "eDP-1", "focused": True}], "eDP-1"),
    ([{"name": "DP-2", "focused": True}, {"name": "eDP-1", "focused": False}], "DP-2"),
    ([{"name": "DP-2"}, {"name": "eDP-1", "focused": False}], None),
])
def test_the_focused_output_is_the_one_sway_marks_as_focused(
        dislike_mod, fake_swaymsg, outputs, expected):
    assert dislike_mod.focused_output(fake_swaymsg(outputs)) == expected


@pytest.mark.parametrize("failure", ["non-zero exit", "missing binary"])
def test_a_broken_swaymsg_is_an_error_that_changes_nothing(
        dislike_mod, monkeypatch, fake_swaymsg, argv, dirs, tmp_path, liked, query_db, capsys,
        failure):
    liked("x")
    command = ["swaybg", "-o", "eDP-1", "-i", str(dirs["approved"] / "x.jpg")]
    monkeypatch.setattr(dislike_mod, "swaybg_commands", lambda: [command])
    if failure == "non-zero exit":
        # la salida es valida: solo el codigo de salida delata el fallo
        swaymsg = fake_swaymsg([{"name": "eDP-1", "focused": True}], status=1)
    else:
        swaymsg = str(tmp_path / "no-such-swaymsg")

    assert dislike_mod.main([*argv, "--swaymsg", swaymsg]) == 1

    assert_error(capsys)
    assert vote_log(query_db) == [("x", 1)]
    assert files(dirs) == {"inbox": [], "approved": ["x.jpg"], "rejected": []}


# --- orden completa


def test_disliking_a_liked_wallpaper_rejects_it_and_repeating_adds_no_vote(
        dislike_mod, screen, argv, dirs, liked, query_db, capsys):
    store = liked("x")
    screen({"eDP-1": dirs["approved"] / "x.jpg"})

    assert dislike_mod.main(argv) == 0
    assert_disliked(capsys, "x")
    assert (dirs["rejected"] / "x.jpg").read_bytes() == b"x"
    assert files(dirs) == {"inbox": [], "approved": [], "rejected": ["x.jpg"]}
    assert store.votes() == {"x": False}

    # swaybg sigue mostrando la ruta antigua hasta que rote el wallpaper
    assert dislike_mod.main(argv) == 0
    assert_disliked(capsys, "x")
    assert vote_log(query_db) == [("x", 1), ("x", 0)]
    assert files(dirs) == {"inbox": [], "approved": [], "rejected": ["x.jpg"]}


@pytest.mark.parametrize("focused, voted, kept", [("DP-2", "a", "b"), ("eDP-1", "b", "a")])
def test_only_the_wallpaper_of_the_focused_output_is_disliked(
        dislike_mod, screen, argv, dirs, liked, capsys, focused, voted, kept):
    store = liked("a", "b")
    screen({"DP-2": dirs["approved"] / "a.jpg", "eDP-1": dirs["approved"] / "b.jpg"},
           focused=focused)

    assert dislike_mod.main(argv) == 0

    assert_disliked(capsys, voted)
    assert store.votes() == {voted: False, kept: True}
    assert files(dirs) == {
        "inbox": [], "approved": [f"{kept}.jpg"], "rejected": [f"{voted}.jpg"]}


def test_the_wildcard_wallpaper_is_used_when_the_focused_output_has_none_of_its_own(
        dislike_mod, screen, argv, dirs, liked, capsys):
    store = liked("x")
    screen({"*": dirs["approved"] / "x.jpg"}, focused="eDP-1")

    assert dislike_mod.main(argv) == 0

    assert_disliked(capsys, "x")
    assert store.votes() == {"x": False}
    assert files(dirs) == {"inbox": [], "approved": [], "rejected": ["x.jpg"]}


@pytest.mark.parametrize("shown", ["outside the directories", "nothing on the focused output"])
def test_without_a_known_wallpaper_on_screen_nothing_is_changed(
        dislike_mod, screen, argv, dirs, tmp_path, liked, query_db, capsys, shown):
    liked("x")
    if shown == "outside the directories":
        # mismo nombre que una imagen conocida: no basta con comparar el id
        outside = tmp_path / "elsewhere" / "x.jpg"
        outside.parent.mkdir()
        outside.write_bytes(b"other")
        screen({"eDP-1": outside})
    else:
        screen({"DP-2": dirs["approved"] / "x.jpg"}, focused="eDP-1")

    assert dislike_mod.main(argv) == 1

    assert_error(capsys)
    assert vote_log(query_db) == [("x", 1)]
    assert files(dirs) == {"inbox": [], "approved": ["x.jpg"], "rejected": []}
