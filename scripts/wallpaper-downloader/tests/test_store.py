"""Almacen de vistos y votos: SQLite y sistema de ficheros reales en tmp_path."""

import sqlite3
import threading

import pytest


def all_contents(dirs):
    return sorted(p.read_bytes() for d in dirs.values() if d.is_dir() for p in d.iterdir())


def test_image_listing_keeps_only_visible_image_files(store_mod, tmp_path):
    for name in ("a.jpg", "b.jpeg", "c.PNG", ".hidden.jpg", "notes.txt", "d.gif"):
        (tmp_path / name).write_bytes(b"x")
    (tmp_path / "sub").mkdir()
    (tmp_path / "sub" / "e.jpg").write_bytes(b"x")
    (tmp_path / "folder.jpg").mkdir()

    assert store_mod.list_images(tmp_path) == {
        "a": tmp_path / "a.jpg",
        "b": tmp_path / "b.jpeg",
        "c": tmp_path / "c.PNG",
    }


def test_image_listing_of_a_missing_directory_is_empty(store_mod, tmp_path):
    assert store_mod.list_images(tmp_path / "nope") == {}


def test_new_database_is_versioned_and_keeps_data_after_reopening(
        open_store, db_path, put, query_db):
    assert not db_path.parent.exists()
    put("inbox", "x.jpg")
    with open_store() as store:
        store.add_seen(["x", "y"])
        store.vote("x", True)

    assert query_db("PRAGMA user_version") == [(1,)]
    reopened = open_store()
    assert {"x", "y"} <= reopened.seen_ids()
    assert reopened.counts()["liked"] == 1


def test_database_from_a_newer_version_is_refused_untouched(
        store_mod, db_path, dirs, query_db):
    db_path.parent.mkdir(parents=True)
    connection = sqlite3.connect(db_path)
    connection.execute("CREATE TABLE marker (value TEXT)")
    connection.execute("INSERT INTO marker VALUES ('keep')")
    connection.execute("PRAGMA user_version = 2")
    connection.commit()
    connection.close()

    with pytest.raises(store_mod.StoreVersionError):
        store_mod.Store(db_path, dirs)

    assert query_db("PRAGMA user_version") == [(2,)]
    assert query_db("SELECT value FROM marker") == [("keep",)]
    assert query_db("SELECT name FROM sqlite_master WHERE type = 'table'") == [("marker",)]


def test_seen_ids_are_never_duplicated_nor_forgotten(open_store, put):
    path = put("inbox", "a.jpg")
    store = open_store()
    store.add_seen(["a", "b"])
    store.add_seen(["b", "c"])
    path.unlink()

    assert store.seen_ids() == {"a", "b", "c"}
    assert open_store().seen_ids() == {"a", "b", "c"}


def test_voted_image_counts_as_seen_even_if_never_registered(open_store, dirs, put):
    # p. ej. una imagen aprobada antes de que el descargador la registrase
    put("approved", "x.jpg")
    store = open_store()

    store.vote("x", False)
    assert "x" in store.seen_ids()

    store.undo()
    (dirs["approved"] / "x.jpg").unlink()
    assert "x" in store.seen_ids()


@pytest.mark.parametrize("start, liked, end", [
    ("inbox", True, "approved"),
    ("inbox", False, "rejected"),
    ("approved", True, "approved"),
    ("approved", False, "rejected"),
])
def test_vote_moves_the_image_where_the_verdict_says(open_store, dirs, put, start, liked, end):
    put(start, "x.jpg", b"pixels")
    store = open_store()
    assert store.counts() == {"pending": 1, "liked": 0, "disliked": 0}

    store.vote("x", liked)

    assert (dirs[end] / "x.jpg").read_bytes() == b"pixels"
    assert all_contents(dirs) == [b"pixels"]
    assert store.find("x").location == end
    assert store.find("x").path == dirs[end] / "x.jpg"
    assert store.queue() == []
    assert store.counts() == {"pending": 0, "liked": int(liked), "disliked": int(not liked)}


def test_latest_vote_wins_and_every_vote_stays_in_the_log(open_store, dirs, put, query_db):
    put("inbox", "x.jpg")
    store = open_store()

    store.vote("x", True)
    store.vote("x", False)

    assert (dirs["rejected"] / "x.jpg").is_file()
    assert not (dirs["approved"] / "x.jpg").exists()
    assert store.counts() == {"pending": 0, "liked": 0, "disliked": 1}
    rows = query_db("SELECT seq, image_id, liked, previous_dir, voted_at FROM votes ORDER BY seq")
    assert [row[1:4] for row in rows] == [("x", 1, "inbox"), ("x", 0, "approved")]
    assert rows[0][0] < rows[1][0]
    assert all(row[4] is not None for row in rows)


def test_queue_offers_unvoted_images_from_inbox_before_approved(open_store, dirs, put):
    # los nombres estan elegidos para que un orden alfabetico global falle
    for role, name in (("approved", "a1.png"), ("approved", "a2.jpg"), ("inbox", "z1.jpg"),
                       ("inbox", "z2.jpeg"), ("inbox", "v1.jpg"), ("rejected", "r1.jpg")):
        put(role, name)
    store = open_store()
    store.vote("v1", True)

    queue = store.queue()

    assert [image.location for image in queue] == ["inbox", "inbox", "approved", "approved"]
    assert {image.id for image in queue[:2]} == {"z1", "z2"}
    assert {image.id for image in queue[2:]} == {"a1", "a2"}
    assert {image.path for image in queue} == {
        dirs["inbox"] / "z1.jpg", dirs["inbox"] / "z2.jpeg",
        dirs["approved"] / "a1.png", dirs["approved"] / "a2.jpg"}
    assert store.counts()["pending"] == 4


def test_voting_an_unknown_image_stores_nothing(store_mod, open_store, put, query_db):
    put("inbox", "x.jpg")
    store = open_store()

    with pytest.raises(store_mod.UnknownImageError):
        store.vote("nope", True)

    assert query_db("SELECT COUNT(*) FROM votes") == [(0,)]
    assert store.counts() == {"pending": 1, "liked": 0, "disliked": 0}


def test_undo_walks_back_the_votes_one_by_one(open_store, dirs, put, query_db):
    put("inbox", "A.jpg", b"A")
    put("inbox", "B.jpg", b"B")
    store = open_store()
    store.vote("A", True)
    store.vote("B", False)
    store.vote("A", False)

    assert store.undo() == "A"
    assert (dirs["approved"] / "A.jpg").read_bytes() == b"A"
    assert store.undo() == "B"
    assert (dirs["inbox"] / "B.jpg").read_bytes() == b"B"
    assert store.undo() == "A"
    assert (dirs["inbox"] / "A.jpg").read_bytes() == b"A"
    assert store.undo() is None

    assert all_contents(dirs) == [b"A", b"B"]
    assert query_db("SELECT COUNT(*) FROM votes") == [(0,)]
    assert {image.id for image in store.queue()} == {"A", "B"}
    assert store.counts() == {"pending": 2, "liked": 0, "disliked": 0}


def test_vote_survives_a_failed_move_and_reconcile_finishes_it(open_store, dirs, put):
    path = put("inbox", "x.jpg", b"pixels")
    dirs["approved"].write_bytes(b"blocker")
    store = open_store()

    with pytest.raises(OSError):
        store.vote("x", True)
    assert path.read_bytes() == b"pixels"

    store.close()
    dirs["approved"].unlink()
    reopened = open_store()

    assert reopened.reconcile() == ["x"]
    assert (dirs["approved"] / "x.jpg").read_bytes() == b"pixels"
    assert not path.exists()


def test_undo_keeps_the_vote_when_the_image_cannot_be_moved_back(
        open_store, dirs, put, query_db):
    put("inbox", "x.jpg", b"pixels")
    store = open_store()
    store.vote("x", True)
    dirs["inbox"].rmdir()
    dirs["inbox"].write_bytes(b"blocker")

    with pytest.raises(OSError):
        store.undo()
    assert query_db("SELECT COUNT(*) FROM votes") == [(1,)]
    assert (dirs["approved"] / "x.jpg").read_bytes() == b"pixels"

    dirs["inbox"].unlink()

    assert store.undo() == "x"
    assert (dirs["inbox"] / "x.jpg").read_bytes() == b"pixels"
    assert query_db("SELECT COUNT(*) FROM votes") == [(0,)]


def test_reconcile_puts_voted_images_back_in_place_and_only_those(open_store, dirs, put):
    put("inbox", "liked.jpg")
    put("approved", "disliked.jpg")
    put("inbox", "gone.jpg")
    store = open_store()
    store.vote("liked", True)
    store.vote("disliked", False)
    store.vote("gone", True)
    dirs["inbox"].mkdir(exist_ok=True)
    (dirs["approved"] / "liked.jpg").rename(dirs["inbox"] / "liked.jpg")
    (dirs["rejected"] / "disliked.jpg").rename(dirs["approved"] / "disliked.jpg")
    (dirs["approved"] / "gone.jpg").unlink()
    put("inbox", "new1.jpg")
    put("approved", "new2.jpg")
    put("rejected", "new3.jpg")

    assert sorted(store.reconcile()) == ["disliked", "liked"]

    assert sorted(p.name for p in dirs["inbox"].iterdir()) == ["new1.jpg"]
    assert sorted(p.name for p in dirs["approved"].iterdir()) == ["liked.jpg", "new2.jpg"]
    assert sorted(p.name for p in dirs["rejected"].iterdir()) == ["disliked.jpg", "new3.jpg"]
    assert store.reconcile() == []


def test_vote_never_overwrites_a_different_file(store_mod, open_store, dirs, put, query_db):
    put("inbox", "x.jpg", b"new")
    put("approved", "x.jpg", b"other")
    store = open_store()

    with pytest.raises(store_mod.MoveConflictError):
        store.vote("x", True)

    assert (dirs["inbox"] / "x.jpg").read_bytes() == b"new"
    assert (dirs["approved"] / "x.jpg").read_bytes() == b"other"
    assert query_db("SELECT COUNT(*) FROM votes") == [(0,)]


def test_reconcile_skips_a_conflicting_image_and_fixes_the_rest(open_store, dirs, put):
    put("inbox", "aaa.jpg", b"mine")
    put("inbox", "zzz.jpg", b"good")
    store = open_store()
    store.vote("aaa", True)
    store.vote("zzz", True)
    (dirs["approved"] / "aaa.jpg").rename(dirs["inbox"] / "aaa.jpg")
    (dirs["approved"] / "zzz.jpg").rename(dirs["inbox"] / "zzz.jpg")
    put("approved", "aaa.jpg", b"other")

    assert store.reconcile() == ["zzz"]

    assert (dirs["approved"] / "zzz.jpg").read_bytes() == b"good"
    assert all_contents(dirs) == [b"good", b"mine", b"other"]


def test_undo_of_a_deleted_image_drops_the_vote_and_does_not_get_stuck(
        open_store, dirs, put, query_db):
    put("inbox", "first.jpg")
    put("inbox", "x.jpg")
    store = open_store()
    store.vote("first", False)
    store.vote("x", True)
    (dirs["approved"] / "x.jpg").unlink()

    assert store.undo() == "x"
    assert store.undo() == "first"
    assert (dirs["inbox"] / "first.jpg").is_file()
    assert query_db("SELECT COUNT(*) FROM votes") == [(0,)]


def test_downloader_and_reviewer_can_write_the_database_at_once(
        store_mod, open_store, db_path, dirs, put, query_db):
    put("inbox", "x.jpg")
    open_store().close()  # el esquema ya existe
    barrier = threading.Barrier(2, timeout=5)
    errors = []

    def download():
        with store_mod.Store(db_path) as store:
            barrier.wait()
            for i in range(50):
                store.add_seen([f"s{i}"])

    def review():
        with store_mod.Store(db_path, dirs) as store:
            barrier.wait()
            for i in range(25):
                store.vote("x", i % 2 == 0)
                store.undo()
            store.vote("x", True)

    def guarded(work):
        try:
            work()
        except BaseException as error:  # se comprueba en el hilo principal
            errors.append(error)

    threads = [threading.Thread(target=guarded, args=(work,), daemon=True)
               for work in (download, review)]
    for thread in threads:
        thread.start()
    for thread in threads:
        thread.join(timeout=5)

    assert not any(thread.is_alive() for thread in threads)
    assert errors == []
    assert {f"s{i}" for i in range(50)} <= open_store().seen_ids()
    assert query_db("SELECT image_id, liked FROM votes") == [("x", 1)]
    assert (dirs["approved"] / "x.jpg").is_file()
