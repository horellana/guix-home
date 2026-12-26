"""wallpaper-classify: aprueba las imagenes del inbox parecidas a las votadas como buenas.

Nunca rechaza nada: lo que no aprueba se queda en el inbox para votarlo.
"""

import argparse
import sqlite3
import sys
from collections import defaultdict

import numpy as np
from sklearn.linear_model import LogisticRegression
from sklearn.metrics import roc_auc_score
from sklearn.model_selection import StratifiedKFold, cross_val_predict
from sklearn.pipeline import make_pipeline
from sklearn.preprocessing import StandardScaler

from wallpaper_downloader.embedding import Embedder, EmbeddingCache, ImageError, ModelError
from wallpaper_downloader.store import ROLES, MoveConflictError, Store, StoreVersionError

MIN_VOTES = 20  # de cada clase
MIN_AUC = 0.65
FOLDS = 5
DEFAULT_THEME = "general"  # el de las imagenes sin tema anotado


class NotTrainedError(Exception):
    """Los votos no bastan para decidir: no se aprueba nada."""

    def __init__(self, reason, auc=None):
        super().__init__(reason)
        self.auc = auc


def report(action, **fields):
    print({"action": action, **fields})


def report_error(action, **fields):
    print({"action": action, **fields}, file=sys.stderr)


def report_summary(theme, votes, waiting, auc=None, threshold=None, approved=0):
    report("SUMMARY", theme=theme, votes=votes, auc=auc, threshold=threshold,
           approved=approved, waiting=waiting)


def embed_image(store, embedder, image_id):
    """El vector, o None si la imagen ya no esta o no se puede decodificar."""
    image = store.find(image_id)
    if image is None:
        return None
    try:
        return embedder.embed(image.path)
    except ImageError as error:
        report_error("DECODE_ERROR", id=image_id, error=str(error))
        return None


def gather_vectors(store, embedder, cache, image_ids):
    """{id: vector} de las imagenes que lo tienen, calculando solo los que falten."""
    vectors = {}
    try:
        for image_id in image_ids:
            vector = cache.get(image_id)
            if vector is None:
                vector = embed_image(store, embedder, image_id)
                if vector is None:
                    continue
                cache.put(image_id, vector)
            vectors[image_id] = vector
    finally:
        cache.save()  # lo ya calculado se conserva aunque el modelo falle despues
    return vectors


def build_model():
    return make_pipeline(StandardScaler(),
                         LogisticRegression(C=0.003, class_weight="balanced", max_iter=3000))


def train(features, liked, keep):
    """(modelo, auc, umbral); el umbral deja pasar la fraccion `keep` de las que gustan."""
    positives = int(liked.sum())
    negatives = len(liked) - positives
    if min(positives, negatives) < MIN_VOTES:
        raise NotTrainedError(f"hacen falta {MIN_VOTES} votos de cada clase; "
                              f"hay {positives} buenas y {negatives} malas")
    # puntuaciones fuera de muestra: sobre los datos de entrenamiento saldrian infladas
    folds = StratifiedKFold(FOLDS, shuffle=True, random_state=0)
    scores = cross_val_predict(build_model(), features, liked, cv=folds,
                               method="predict_proba")[:, 1]
    auc = float(roc_auc_score(liked, scores))
    if auc < MIN_AUC:
        raise NotTrainedError(f"el AUC {auc:.2f} no llega a {MIN_AUC}", auc)
    threshold = float(np.quantile(scores[liked], 1 - keep))
    return build_model().fit(features, liked), auc, threshold


def score_candidates(model, vectors, candidates):
    """[(id, puntuacion)] de las candidatas que tienen vector."""
    ids = [image.id for image in candidates if image.id in vectors]
    if not ids:
        return []
    scores = model.predict_proba(np.stack([vectors[image_id] for image_id in ids]))[:, 1]
    return list(zip(ids, scores.tolist(), strict=True))


def approve_all(store, theme, decisions, dry_run):
    """Aprueba cada (id, puntuacion) y devuelve (aprobadas, fallos al mover)."""
    approved = failed = 0
    for image_id, score in decisions:
        try:
            if not dry_run and not store.approve(image_id):
                continue  # la han votado o movido mientras tanto
        except (MoveConflictError, OSError) as error:
            report_error("MOVE_ERROR", id=image_id, error=str(error))
            failed += 1
            continue
        report("APPROVE", theme=theme, id=image_id, score=score)
        approved += 1
    return approved, failed


def classify_theme(store, theme, votes, candidates, vectors, keep, dry_run):
    """Entrena y decide solo con las imagenes del tema. False si fallo algun movimiento."""
    voted = [image_id for image_id in sorted(votes) if image_id in vectors]
    try:
        model, auc, threshold = train(
            np.array([vectors[image_id] for image_id in voted]),
            np.array([votes[image_id] for image_id in voted], dtype=bool), keep)
    except NotTrainedError as error:
        report("NOT_TRAINED", theme=theme, reason=str(error))
        report_summary(theme, len(votes), count_waiting(store, candidates), auc=error.auc)
        return True

    decisions = [(image_id, score)
                 for image_id, score in score_candidates(model, vectors, candidates)
                 if score >= threshold]
    approved, failed = approve_all(store, theme, decisions, dry_run)
    # en un simulacro las aprobadas siguen en el inbox
    waiting = count_waiting(store, candidates) - (approved if dry_run else 0)
    report_summary(theme, len(votes), waiting, auc, threshold, approved)
    return not failed


def count_waiting(store, candidates):
    """Cuantas de estas candidatas siguen en el inbox sin votar."""
    return len({image.id for image in candidates} & {image.id for image in store.candidates()})


def classify(store, embedder, cache, keep=0.5, dry_run=False, keep_by_theme=None):
    """Un modelo por tema: el gusto cambia mucho de uno a otro. False si fallo un movimiento."""
    waiting = store.candidates()
    # despues de las candidatas: el tema se anota antes de que llegue cada fichero
    themes = store.themes()
    votes, candidates = defaultdict(dict), defaultdict(list)
    for image_id, liked in store.votes().items():
        votes[themes.get(image_id, DEFAULT_THEME)][image_id] = liked
    for image in waiting:
        candidates[themes.get(image.id, DEFAULT_THEME)].append(image)

    image_ids = [image_id for theme in sorted(candidates)
                 for image_id in [*sorted(votes[theme]), *(i.id for i in candidates[theme])]]
    vectors = gather_vectors(store, embedder, cache, image_ids)
    succeeded = True
    for theme in sorted(candidates):
        succeeded &= classify_theme(store, theme, votes[theme], candidates[theme], vectors,
                                    (keep_by_theme or {}).get(theme, keep), dry_run)
    return succeeded


def fraction(text):
    value = float(text)
    if not 0 < value < 1:
        raise argparse.ArgumentTypeError("debe estar entre 0 y 1, sin incluirlos")
    return value


def theme_fraction(text):
    theme, separator, value = text.partition("=")
    if not theme or not separator:
        raise argparse.ArgumentTypeError("debe ser TEMA=FRACCION")
    return theme, fraction(value)


def parse_args(argv):
    parser = argparse.ArgumentParser(
        description="Aprueba los wallpapers parecidos a los que has votado como buenos")
    for role in ROLES:
        parser.add_argument(f"--{role}", required=True)
    parser.add_argument("--db", required=True)
    parser.add_argument("--model", required=True, metavar="ONNX_PATH")
    parser.add_argument("--cache", required=True, metavar="PATH")
    parser.add_argument("--keep", type=fraction, default=0.5,
                        help="fraccion de las que gustan que pasa el umbral")
    parser.add_argument("--keep-for", action="append", default=[], type=theme_fraction,
                        metavar="THEME=KEEP", help="otra fraccion para un tema")
    parser.add_argument("--dry-run", action="store_true", help="no mueve nada")
    return parser.parse_args(argv)


def run(args, store):
    # sin candidatas no se lee el modelo, ni siquiera para la clave de la cache
    if not store.candidates():
        report_summary(None, len(store.votes()), waiting=0)
        return True
    embedder = Embedder(args.model)
    cache = EmbeddingCache(args.cache, embedder.key)
    return classify(store, embedder, cache, args.keep, args.dry_run, dict(args.keep_for))


def main(argv=None):
    args = parse_args(argv)
    try:
        with Store(args.db, {role: getattr(args, role) for role in ROLES}) as store:
            succeeded = run(args, store)
    except (StoreVersionError, ModelError, sqlite3.Error, OSError) as error:
        report_error("ERROR", error=str(error))
        return 1
    return 0 if succeeded else 1


if __name__ == "__main__":
    sys.exit(main())
