"""wallpaper-classify: entrena con los votos y solo aprueba; SQLite y ficheros reales."""

import ast
import importlib
import sqlite3
import threading

import numpy as np
import pytest
from PIL import Image
from test_embedding import write_tiny_model

SUMMARY_KEYS = {"action", "votes", "auc", "threshold", "approved", "waiting"}


@pytest.fixture
def classify_mod():
    return importlib.import_module("wallpaper_downloader.classify")


@pytest.fixture
def embedding_mod():
    return importlib.import_module("wallpaper_downloader.embedding")


# --- datos sinteticos y embedder falso


def normalised(vector):
    return (vector / np.linalg.norm(vector)).astype(np.float32)


def samples(rng, count, shift):
    """Vectores de ruido; shift desplaza las 8 primeras dimensiones (positivo: gusta)."""
    data = rng.normal(size=(count, 768))
    data[:, :8] += shift
    return [normalised(row) for row in data]


def ideal(sign=1):
    """Vector sin ruido, inequivocamente de los que gustan (o no, con sign=-1)."""
    vector = np.zeros(768)
    vector[:8] = sign
    return normalised(vector)


class FakeEmbedder:
    key = "fake"

    def __init__(self, vectors, on_embed=None):
        self.vectors = vectors
        self.on_embed = on_embed
        self.calls = []

    def embed(self, path):
        image_id = path.stem
        self.calls.append(image_id)
        if self.on_embed:
            self.on_embed(image_id)
        result = self.vectors[image_id]
        if isinstance(result, BaseException):
            raise result
        return result


class World:
    """Votos y candidatas de una prueba, con el vector de cada imagen."""

    def __init__(self, store, put):
        self.store = store
        self.put = put
        self.vectors = {}

    def vote(self, liked_count, disliked_count, shift=4, seed=0):
        rng = np.random.default_rng(seed)
        for prefix, count, moved, liked in (("liked", liked_count, shift, True),
                                            ("disliked", disliked_count, 0, False)):
            for i, vector in enumerate(samples(rng, count, moved)):
                image_id = f"{prefix}{i:02}"
                self.add(image_id, vector)
                self.store.vote(image_id, liked)

    def add(self, image_id, vector):
        self.put("inbox", f"{image_id}.jpg")
        self.vectors[image_id] = vector


@pytest.fixture
def world(open_store, put):
    return World(open_store(), put)


@pytest.fixture
def cache_path(tmp_path):
    return tmp_path / "cache" / "embeddings"


def bounded(func):
    """Ejecuta en un hilo demonio: un interbloqueo hace fallar la prueba en vez de colgarla."""
    result, errors = [], []

    def run():
        try:
            result.append(func())
        except BaseException as error:  # se relanza en el hilo principal
            errors.append(error)

    thread = threading.Thread(target=run, daemon=True)
    thread.start()
    thread.join(timeout=5)
    assert not thread.is_alive(), "no termino: posible interbloqueo"
    if errors:
        raise errors[0]
    return result[0]


@pytest.fixture
def run(classify_mod, embedding_mod, world, cache_path):
    def _run(embedder=None, **options):
        embedder = embedder or FakeEmbedder(world.vectors)
        cache = embedding_mod.EmbeddingCache(cache_path, embedder.key)
        return bounded(lambda: classify_mod.classify(world.store, embedder, cache, **options))

    return _run


def names(dirs, role):
    directory = dirs[role]
    return {p.stem for p in directory.iterdir()} if directory.is_dir() else set()


def lines_of(text):
    return [ast.literal_eval(line) for line in text.splitlines() if line.strip()]


def of_action(lines, action):
    return [line for line in lines if line["action"] == action]


def summary_of(lines):
    [summary] = of_action(lines, "SUMMARY")
    assert set(summary) == SUMMARY_KEYS
    return summary


# --- umbral y decisiones


def approved_share(run, world, dirs, keep):
    world.vote(40, 40, shift=2, seed=2)
    held_out = [f"new{i:02}" for i in range(40)]
    for image_id, vector in zip(held_out, samples(np.random.default_rng(100), 40, 2),
                                strict=True):
        world.add(image_id, vector)

    assert run(keep=keep) is True

    return len(names(dirs, "approved") & set(held_out)) / len(held_out)


def test_about_half_of_unseen_likeable_images_get_through_by_default(run, world, dirs):
    # un umbral calculado sobre los propios datos de entrenamiento dejaria pasar casi ninguna
    assert 0.3 <= approved_share(run, world, dirs, keep=0.5) <= 0.75


def test_a_low_keep_is_demanding(run, world, dirs):
    assert approved_share(run, world, dirs, keep=0.1) < 0.4


def test_a_high_keep_is_permissive(run, world, dirs):
    assert approved_share(run, world, dirs, keep=0.9) > 0.6


def test_disliked_looking_images_wait_in_the_inbox_and_are_never_rejected(
        run, world, dirs, query_db, capsys):
    world.vote(40, 40, shift=2)
    candidates = [f"new{i}" for i in range(6)]
    for image_id in candidates:
        world.add(image_id, ideal(-1))
    rejected = names(dirs, "rejected")
    votes = query_db("SELECT * FROM votes")

    assert run() is True

    assert names(dirs, "inbox") == set(candidates)
    assert names(dirs, "rejected") == rejected
    assert query_db("SELECT * FROM votes") == votes
    summary = summary_of(lines_of(capsys.readouterr().out))
    assert (summary["approved"], summary["waiting"]) == (0, 6)


@pytest.mark.parametrize("liked, disliked, trains", [
    (19, 20, False),
    (20, 19, False),
    (25, 0, False),
    (0, 0, False),
    (20, 20, True),
])
def test_nothing_is_approved_without_twenty_votes_of_each_kind(
        run, world, dirs, capsys, liked, disliked, trains):
    world.vote(liked, disliked)
    world.add("new", ideal())

    assert run() is True

    lines = lines_of(capsys.readouterr().out)
    summary = summary_of(lines)
    assert summary["votes"] == liked + disliked
    assert ("new" in names(dirs, "approved")) is trains
    assert ("new" in names(dirs, "inbox")) is not trains
    if trains:
        assert [line["id"] for line in of_action(lines, "APPROVE")] == ["new"]
        assert of_action(lines, "NOT_TRAINED") == []
        assert isinstance(summary["auc"], float)
        assert isinstance(summary["threshold"], float)
    else:
        [blocked] = of_action(lines, "NOT_TRAINED")
        assert set(blocked) == {"action", "reason"} and blocked["reason"]
        assert of_action(lines, "APPROVE") == []
        assert (summary["auc"], summary["threshold"]) == (None, None)
        assert (summary["approved"], summary["waiting"]) == (0, 1)


def test_votes_without_a_learnable_taste_approve_nothing(run, world, dirs, capsys):
    world.vote(40, 40, shift=0)  # ruido: el AUC sobre los datos de entrenamiento seria 1
    world.add("new", ideal())
    for i, vector in enumerate(samples(np.random.default_rng(7), 5, 0)):
        world.add(f"noise{i}", vector)

    assert run() is True

    lines = lines_of(capsys.readouterr().out)
    summary = summary_of(lines)
    assert len(of_action(lines, "NOT_TRAINED")) == 1
    assert of_action(lines, "APPROVE") == []
    assert 0 <= summary["auc"] < 0.65
    assert summary["threshold"] is None
    assert (summary["approved"], summary["waiting"]) == (0, 6)
    assert len(names(dirs, "inbox")) == 6


@pytest.mark.parametrize("cached", [True, False])
def test_a_deleted_voted_image_still_trains_only_if_its_vector_is_cached(
        run, world, dirs, embedding_mod, cache_path, cached):
    world.vote(20, 20)
    (dirs["approved"] / "liked00.jpg").unlink()
    if cached:
        cache = embedding_mod.EmbeddingCache(cache_path, FakeEmbedder.key)
        cache.put("liked00", world.vectors["liked00"])
        cache.save()
    world.add("new", ideal())

    assert run() is True

    assert ("new" in names(dirs, "approved")) is cached


def test_only_images_not_seen_before_are_embedded(run, world):
    world.vote(20, 20)
    world.add("waiting", ideal(-1))
    first = FakeEmbedder(world.vectors)
    run(first)
    assert sorted(first.calls) == sorted(world.vectors)

    world.add("new", ideal(-1))
    second = FakeEmbedder(world.vectors)
    run(second)

    assert second.calls == ["new"]


def test_undecodable_images_are_reported_and_skipped(
        run, world, dirs, embedding_mod, cache_path, capsys):
    world.vote(21, 20)
    for image_id in ("broken-new", "new1", "new2"):
        world.add(image_id, ideal())
    for image_id in ("broken-new", "liked00"):
        world.vectors[image_id] = embedding_mod.ImageError("no se puede decodificar")

    assert run() is True

    errors = capsys.readouterr().err
    assert "broken-new" in errors and "liked00" in errors
    assert {"new1", "new2"} <= names(dirs, "approved")
    assert names(dirs, "inbox") == {"broken-new"}
    cache = embedding_mod.EmbeddingCache(cache_path, FakeEmbedder.key)
    assert cache.get("broken-new") is None
    assert cache.get("liked00") is None
    assert cache.get("new1") is not None


def test_one_failed_move_is_reported_and_does_not_stop_the_others(run, world, dirs, put, capsys):
    world.vote(20, 20)
    for image_id in ("aaa-clash", "new1", "new2"):
        world.add(image_id, ideal())
    other = put("approved", "aaa-clash.jpg", b"otra imagen distinta")

    assert run() is False

    output = capsys.readouterr()
    lines = lines_of(output.out)
    assert "aaa-clash" in output.err
    assert sorted(line["id"] for line in of_action(lines, "APPROVE")) == ["new1", "new2"]
    assert summary_of(lines)["approved"] == 2
    assert names(dirs, "inbox") == {"aaa-clash"}
    assert {"new1", "new2"} <= names(dirs, "approved")
    assert other.read_bytes() == b"otra imagen distinta"


def test_a_vote_cast_during_classification_prevails(run, world, dirs, open_store, capsys):
    world.vote(20, 20)
    world.add("other", ideal())
    world.add("target", ideal())
    reviewer = open_store()

    def vote_down(image_id):
        if image_id == "target":
            reviewer.vote("target", False)

    assert run(FakeEmbedder(world.vectors, on_embed=vote_down)) is True

    assert "target" in names(dirs, "rejected")
    assert "other" in names(dirs, "approved")
    lines = lines_of(capsys.readouterr().out)
    assert [line["id"] for line in of_action(lines, "APPROVE")] == ["other"]


def test_a_dry_run_reports_the_same_approvals_without_moving_anything(run, world, dirs, capsys):
    world.vote(20, 20)
    for image_id, vector in (("new1", ideal()), ("new2", ideal()), ("no", ideal(-1))):
        world.add(image_id, vector)

    assert run(dry_run=True) is True
    dry = of_action(lines_of(capsys.readouterr().out), "APPROVE")
    assert names(dirs, "inbox") == {"new1", "new2", "no"}

    assert run() is True
    real = of_action(lines_of(capsys.readouterr().out), "APPROVE")

    assert sorted(line["id"] for line in dry) == ["new1", "new2"]
    assert sorted(line["id"] for line in real) == ["new1", "new2"]
    assert names(dirs, "inbox") == {"no"}


def test_vectors_computed_before_a_model_failure_are_kept(
        run, world, embedding_mod, cache_path):
    world.vote(20, 20)

    def fail_on_fifth(image_id):
        if len(embedder.calls) == 5:
            raise embedding_mod.ModelError("el modelo fallo")

    embedder = FakeEmbedder(world.vectors, on_embed=fail_on_fifth)

    with pytest.raises(embedding_mod.ModelError):
        run(embedder)

    cache = embedding_mod.EmbeddingCache(cache_path, FakeEmbedder.key)
    assert len(embedder.calls) == 5
    for image_id in embedder.calls[:4]:
        np.testing.assert_array_equal(cache.get(image_id), world.vectors[image_id])
    assert cache.get(embedder.calls[4]) is None


# --- linea de ordenes, con el modelo ONNX minimo de verdad


def cli_args(db_path, dirs, model, cache_path, *extra):
    return ["--inbox", str(dirs["inbox"]), "--approved", str(dirs["approved"]),
            "--rejected", str(dirs["rejected"]), "--db", str(db_path),
            "--model", str(model), "--cache", str(cache_path), *extra]


def picture(path, low, high, seed):
    """PNG pequeno de bloques grises con brillo entre low y high."""
    blocks = np.random.default_rng(seed).integers(low, high + 1, (16, 16), dtype=np.uint8)
    Image.fromarray(blocks).resize((64, 64), Image.Resampling.NEAREST).save(path)


def bright(path, seed):
    picture(path, 170, 255, seed)


def dark(path, seed):
    picture(path, 0, 85, seed)


@pytest.fixture
def gallery(open_store, dirs):
    """Gustan las claras y no las oscuras: 20 votos de cada y, si se pide, dos candidatas."""
    def _gallery(candidates=True):
        dirs["inbox"].mkdir(parents=True, exist_ok=True)
        store = open_store()
        for i in range(20):
            for prefix, make, liked in (("liked", bright, True), ("disliked", dark, False)):
                make(dirs["inbox"] / f"{prefix}{i:02}.png", seed=2 * i + liked)
                store.vote(f"{prefix}{i:02}", liked)
        if candidates:
            picture(dirs["inbox"] / "new-bright.png", 255, 255, seed=0)
            picture(dirs["inbox"] / "new-dark.png", 0, 0, seed=0)
        store.close()

    return _gallery


def files(dirs):
    return {(role, p.name) for role, d in dirs.items() if d.is_dir() for p in d.iterdir()}


def test_command_approves_what_resembles_the_liked_images(
        classify_mod, gallery, db_path, dirs, tmp_path, cache_path, capsys):
    gallery()
    model = write_tiny_model(tmp_path / "tiny.onnx")

    code = bounded(lambda: classify_mod.main(
        cli_args(db_path, dirs, model, cache_path, "--keep", "0.9")))

    assert code == 0
    assert names(dirs, "inbox") == {"new-dark"}
    assert "new-bright" in names(dirs, "approved")
    lines = lines_of(capsys.readouterr().out)
    [approval] = of_action(lines, "APPROVE")
    summary = summary_of(lines)
    assert set(approval) == {"action", "id", "score"}
    assert approval["id"] == "new-bright"
    assert approval["score"] >= summary["threshold"]
    assert (summary["votes"], summary["approved"], summary["waiting"]) == (40, 1, 1)
    assert summary["auc"] >= 0.65


def test_command_dry_run_moves_nothing(
        classify_mod, gallery, db_path, dirs, tmp_path, cache_path, capsys):
    gallery()
    model = write_tiny_model(tmp_path / "tiny.onnx")
    before = files(dirs)

    code = bounded(lambda: classify_mod.main(
        cli_args(db_path, dirs, model, cache_path, "--keep", "0.9", "--dry-run")))

    assert code == 0
    assert files(dirs) == before
    lines = lines_of(capsys.readouterr().out)
    assert [line["id"] for line in of_action(lines, "APPROVE")] == ["new-bright"]


@pytest.mark.parametrize("problem", ["newer database", "missing model", "garbage model"])
def test_command_fails_on_operational_errors_and_moves_nothing(
        classify_mod, gallery, db_path, dirs, tmp_path, cache_path, capsys, problem):
    gallery()
    model = tmp_path / "model.onnx"
    if problem == "newer database":
        write_tiny_model(model)
        connection = sqlite3.connect(db_path)
        connection.execute("PRAGMA user_version = 2")
        connection.commit()
        connection.close()
    elif problem == "garbage model":
        model.write_bytes(b"esto no es un modelo")
    before = files(dirs)

    code = bounded(lambda: classify_mod.main(cli_args(db_path, dirs, model, cache_path)))

    assert code == 1
    assert capsys.readouterr().err.strip()
    assert files(dirs) == before


def test_command_without_candidates_does_not_load_the_model(
        classify_mod, open_store, put, db_path, dirs, tmp_path, cache_path, capsys):
    for name in ("a", "b", "c"):
        put("inbox", f"{name}.jpg")
    with open_store() as store:
        store.vote("a", True)
        store.vote("b", True)
        store.vote("b", False)  # cuatro votos, tres efectivos
        store.vote("c", False)

    code = bounded(lambda: classify_mod.main(
        cli_args(db_path, dirs, tmp_path / "no-model.onnx", cache_path)))

    assert code == 0
    assert lines_of(capsys.readouterr().out) == [
        {"action": "SUMMARY", "votes": 3, "auc": None, "threshold": None,
         "approved": 0, "waiting": 0}]


@pytest.mark.parametrize("value", ["0", "1", "-0.1", "nan", "abc"])
def test_command_rejects_a_keep_outside_zero_to_one(
        classify_mod, db_path, dirs, tmp_path, cache_path, value):
    argv = cli_args(db_path, dirs, tmp_path / "model.onnx", cache_path, f"--keep={value}")

    with pytest.raises(SystemExit) as caught:
        bounded(lambda: classify_mod.main(argv))

    assert caught.value.code == 2
