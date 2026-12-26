"""wallpaper-classify: entrena con los votos y solo aprueba; SQLite y ficheros reales."""

import ast
import importlib
import sqlite3
import threading

import numpy as np
import pytest
from PIL import Image
from test_embedding import write_tiny_model

SUMMARY_KEYS = {"action", "theme", "votes", "auc", "threshold", "approved", "waiting"}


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

    def vote(self, liked_count, disliked_count, shift=4, seed=0, theme=None):
        rng = np.random.default_rng(seed)
        for prefix, count, moved, liked in (("liked", liked_count, shift, True),
                                            ("disliked", disliked_count, 0, False)):
            for i, vector in enumerate(samples(rng, count, moved)):
                image_id = f"{theme}-{prefix}{i:02}" if theme else f"{prefix}{i:02}"
                self.add(image_id, vector, theme)
                self.store.vote(image_id, liked)

    def add(self, image_id, vector, theme=None):
        self.put("inbox", f"{image_id}.jpg")
        self.vectors[image_id] = vector
        if theme:
            self.store.add_seen([image_id], theme=theme)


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
        assert set(blocked) == {"action", "theme", "reason"} and blocked["reason"]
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
    world.add("new", ideal(-1))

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
    """Gustan las claras y no las oscuras: 20 votos de cada y, si se pide, dos candidatas.

    Con themes, cada tema recibe las mismas imagenes con su nombre como prefijo del id.
    """
    def _gallery(candidates=True, themes=(None,)):
        dirs["inbox"].mkdir(parents=True, exist_ok=True)
        store = open_store()
        for theme in themes:
            start = f"{theme}-" if theme else ""
            added = []
            for i in range(20):
                for prefix, make, liked in (("liked", bright, True), ("disliked", dark, False)):
                    image_id = f"{start}{prefix}{i:02}"
                    make(dirs["inbox"] / f"{image_id}.png", seed=2 * i + liked)
                    store.vote(image_id, liked)
                    added.append(image_id)
            if candidates:
                picture(dirs["inbox"] / f"{start}new-bright.png", 255, 255, seed=0)
                picture(dirs["inbox"] / f"{start}new-dark.png", 0, 0, seed=0)
                added += [f"{start}new-bright", f"{start}new-dark"]
            if theme:
                store.add_seen(added, theme=theme)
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
    assert set(approval) == {"action", "theme", "id", "score"}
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
        {"action": "SUMMARY", "theme": None, "votes": 3, "auc": None, "threshold": None,
         "approved": 0, "waiting": 0}]


@pytest.mark.parametrize("value", ["0", "1", "-0.1", "nan", "abc"])
def test_command_rejects_a_keep_outside_zero_to_one(
        classify_mod, db_path, dirs, tmp_path, cache_path, value):
    argv = cli_args(db_path, dirs, tmp_path / "model.onnx", cache_path, f"--keep={value}")

    with pytest.raises(SystemExit) as caught:
        bounded(lambda: classify_mod.main(argv))

    assert caught.value.code == 2


# --- un modelo y un umbral por tema


def summaries_of(lines):
    """Los SUMMARY por tema, en el orden en que se emitieron."""
    summaries = of_action(lines, "SUMMARY")
    assert all(set(summary) == SUMMARY_KEYS for summary in summaries)
    by_theme = {summary["theme"]: summary for summary in summaries}
    assert len(by_theme) == len(summaries)
    return by_theme


def counts(summary):
    return summary["votes"], summary["approved"], summary["waiting"]


def test_each_theme_is_judged_by_its_own_votes_even_with_opposite_tastes(
        run, world, dirs, capsys):
    # sin tema registrado ("general") gustan los vectores positivos; en anime, justo los contrarios
    world.vote(30, 30, seed=1)
    rng = np.random.default_rng(2)
    for prefix, shift, liked in (("liked", 0, True), ("disliked", 4, False)):
        for i, vector in enumerate(samples(rng, 25, shift)):
            image_id = f"anime-{prefix}{i:02}"
            world.add(image_id, vector, "anime")
            world.store.vote(image_id, liked)
    for theme, start in ((None, "general"), ("anime", "anime")):
        world.add(f"{start}-plus", ideal(), theme)
        world.add(f"{start}-minus", ideal(-1), theme)

    assert run() is True

    assert names(dirs, "inbox") == {"general-minus", "anime-plus"}
    assert {"general-plus", "anime-minus"} <= names(dirs, "approved")
    lines = lines_of(capsys.readouterr().out)
    assert of_action(lines, "NOT_TRAINED") == []
    assert sorted((line["theme"], line["id"]) for line in of_action(lines, "APPROVE")) == [
        ("anime", "anime-minus"), ("general", "general-plus")]
    summaries = summaries_of(lines)
    assert list(summaries) == ["anime", "general"]
    assert counts(summaries["anime"]) == (50, 1, 1)
    assert counts(summaries["general"]) == (60, 1, 1)
    assert all(summary["auc"] >= 0.65 for summary in summaries.values())


def test_a_theme_with_its_own_keep_does_not_change_how_strict_the_others_are(
        run, world, dirs, capsys):
    # los dos temas tienen exactamente los mismos datos: solo los distingue keep
    held_out = {theme: [f"{theme}-new{i:02}" for i in range(40)]
                for theme in ("anime", "space")}
    for theme, ids in held_out.items():
        world.vote(40, 40, shift=2, seed=2, theme=theme)
        for image_id, vector in zip(ids, samples(np.random.default_rng(100), 40, 2),
                                    strict=True):
            world.add(image_id, vector, theme)

    assert run(keep=0.1, keep_by_theme={"anime": 0.9}) is True

    approved = names(dirs, "approved")
    share = {theme: len(approved & set(ids)) / len(ids) for theme, ids in held_out.items()}
    assert share["anime"] > 0.6
    assert share["space"] < 0.4
    summaries = summaries_of(lines_of(capsys.readouterr().out))
    assert summaries["anime"]["threshold"] < summaries["space"]["threshold"]


@pytest.mark.parametrize("problem", ["too few votes", "no learnable taste"])
def test_a_theme_that_cannot_be_trained_does_not_block_the_others(
        run, world, dirs, capsys, problem):
    # el tema inservible va primero en orden alfabetico
    if problem == "too few votes":
        world.vote(19, 25, theme="anime")
        votes = 44
    else:
        world.vote(40, 40, shift=0, theme="anime")
        votes = 80
    world.vote(20, 20, theme="space")
    world.add("anime-new", ideal(), "anime")
    world.add("space-new", ideal(), "space")

    assert run() is True

    assert names(dirs, "inbox") == {"anime-new"}
    assert "space-new" in names(dirs, "approved")
    lines = lines_of(capsys.readouterr().out)
    [blocked] = of_action(lines, "NOT_TRAINED")
    assert blocked["theme"] == "anime" and blocked["reason"]
    assert [(line["theme"], line["id"]) for line in of_action(lines, "APPROVE")] == [
        ("space", "space-new")]
    summaries = summaries_of(lines)
    assert counts(summaries["anime"]) == (votes, 0, 1)
    assert summaries["anime"]["threshold"] is None
    assert counts(summaries["space"]) == (40, 1, 0)


def test_a_failed_move_in_one_theme_does_not_stop_the_next_theme(run, world, dirs, put, capsys):
    for theme in ("anime", "space"):
        world.vote(20, 20, theme=theme)
        world.add(f"{theme}-new", ideal(), theme)
    put("approved", "anime-new.jpg", b"otra imagen distinta")

    assert run() is False

    output = capsys.readouterr()
    assert "anime-new" in output.err
    assert names(dirs, "inbox") == {"anime-new"}
    assert "space-new" in names(dirs, "approved")
    summaries = summaries_of(lines_of(output.out))
    assert counts(summaries["anime"])[1] == 0
    assert counts(summaries["space"]) == (40, 1, 0)


def test_themes_without_candidates_are_neither_embedded_nor_reported(run, world, capsys):
    world.vote(20, 20, theme="anime")
    world.vote(20, 20, theme="space")
    world.add("space-new", ideal(-1), "space")
    embedder = FakeEmbedder(world.vectors)

    assert run(embedder) is True

    assert sorted(embedder.calls) == sorted(
        image_id for image_id in world.vectors if image_id.startswith("space-"))
    assert list(summaries_of(lines_of(capsys.readouterr().out))) == ["space"]


def test_without_candidates_in_any_theme_one_summary_counts_every_vote(
        classify_mod, gallery, db_path, dirs, tmp_path, cache_path, capsys):
    gallery(candidates=False, themes=("anime", None))

    code = bounded(lambda: classify_mod.main(
        cli_args(db_path, dirs, tmp_path / "no-model.onnx", cache_path)))

    assert code == 0
    assert lines_of(capsys.readouterr().out) == [
        {"action": "SUMMARY", "theme": None, "votes": 80, "auc": None, "threshold": None,
         "approved": 0, "waiting": 0}]


def test_command_keep_for_overrides_keep_only_for_the_named_themes(
        classify_mod, gallery, db_path, dirs, tmp_path, cache_path, capsys):
    gallery(themes=("anime", "nature", "space"))  # mismos datos en los tres
    model = write_tiny_model(tmp_path / "tiny.onnx")

    code = bounded(lambda: classify_mod.main(cli_args(
        db_path, dirs, model, cache_path, "--keep", "0.5", "--keep-for", "anime=0.9",
        "--keep-for", "space=0.1", "--dry-run")))

    assert code == 0
    summaries = summaries_of(lines_of(capsys.readouterr().out))
    threshold = {theme: summary["threshold"] for theme, summary in summaries.items()}
    assert threshold["anime"] < threshold["nature"] < threshold["space"]


@pytest.mark.parametrize("value", [
    "anime", "anime=", "anime=0", "anime=1", "anime=-0.1", "anime=nan", "anime=abc"])
def test_command_rejects_a_bad_keep_for(
        classify_mod, db_path, dirs, tmp_path, cache_path, capsys, value):
    argv = cli_args(db_path, dirs, tmp_path / "model.onnx", cache_path, f"--keep-for={value}")

    with pytest.raises(SystemExit) as caught:
        bounded(lambda: classify_mod.main(argv))

    assert caught.value.code == 2
    assert "unrecognized arguments" not in capsys.readouterr().err
