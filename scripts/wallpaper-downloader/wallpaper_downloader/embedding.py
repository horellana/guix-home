"""Vector de cada imagen con un modelo ONNX (torre de vision de SigLIP) y su cache en disco."""

import functools
import hashlib
import os
import tempfile
from pathlib import Path

import numpy as np
import onnxruntime
from PIL import Image

# subirla invalida las caches: cambiar siempre que cambie preprocess()
PREPROCESS_VERSION = 1
DRAFT_SIZE = (800, 450)  # decodifica el JPEG reducido: mucho mas rapido en 4K
INPUT_SIZE = (224, 224)
DIMENSIONS = 768
OUTPUT = "pooler_output"
THREADS = 1  # corre en segundo plano: importa no acaparar la CPU, no la prisa


class ImageError(Exception):
    """Esta imagen no se puede leer o decodificar: se salta."""


class ModelError(Exception):
    """El modelo falta, no es valido o falla: no se puede seguir."""


def preprocess(path):
    """Tensor (1, 3, 224, 224) con la imagen entera reescalada y valores entre -1 y 1."""
    try:
        with Image.open(path) as image:
            image.draft("RGB", DRAFT_SIZE)
            resized = image.convert("RGB").resize(INPUT_SIZE, Image.Resampling.BILINEAR)
    except (OSError, ValueError, SyntaxError, Image.DecompressionBombError) as error:
        raise ImageError(f"{path}: {error}") from error
    pixels = (np.asarray(resized, np.float32) / 255 - 0.5) / 0.5
    return pixels.transpose(2, 0, 1)[np.newaxis]


class Embedder:
    def __init__(self, model_path):
        self.model_path = Path(model_path)

    @functools.cached_property
    def key(self):
        """Identifica el contenido del modelo y el preprocesado; las fechas no sirven."""
        try:
            with open(self.model_path, "rb") as file:
                digest = hashlib.file_digest(file, "sha256").hexdigest()  # lee por trozos
        except OSError as error:
            raise ModelError(f"no se pudo leer el modelo: {error}") from error
        return f"{digest}-p{PREPROCESS_VERSION}"

    @functools.cached_property
    def _session(self):
        options = onnxruntime.SessionOptions()
        options.intra_op_num_threads = THREADS
        return onnxruntime.InferenceSession(str(self.model_path), options,
                                            providers=["CPUExecutionProvider"])

    def embed(self, path):
        """Vector float32 de norma 1."""
        pixels = preprocess(path)
        # onnxruntime no tiene una excepcion base propia
        try:
            session = self._session
            [output] = session.run([OUTPUT], {session.get_inputs()[0].name: pixels})
            vector = output.reshape(DIMENSIONS).astype(np.float32)
        except Exception as error:
            raise ModelError(f"fallo el modelo {self.model_path}: {error}") from error
        return vector / np.linalg.norm(vector)


class EmbeddingCache:
    """id -> vector. Es desechable: si no se puede aprovechar se empieza de cero."""

    def __init__(self, path, key):
        self.path = Path(path)
        self.key = key
        self.vectors = self._load()

    def _load(self):
        # cualquier fallo vale lo mismo que no tener cache; sin pickle no se ejecuta nada
        try:
            with np.load(self.path, allow_pickle=False) as data:
                if str(data["key"]) != self.key:
                    return {}
                return dict(zip(data["ids"].tolist(), data["vectors"], strict=True))
        except Exception:
            return {}

    def get(self, image_id):
        return self.vectors.get(image_id)

    def put(self, image_id, vector):
        self.vectors[image_id] = vector

    def save(self):
        """Reemplaza el fichero de una vez: nunca queda a medias."""
        self.path.parent.mkdir(parents=True, exist_ok=True)
        descriptor, temporary = tempfile.mkstemp(dir=self.path.parent, prefix=".embeddings-")
        try:
            # con un fichero abierto savez no anade .npz al nombre
            with os.fdopen(descriptor, "wb") as file:
                np.savez(file, key=np.array(self.key), ids=np.array(list(self.vectors), str),
                         vectors=np.array(list(self.vectors.values()), np.float32))
            os.replace(temporary, self.path)
        finally:
            Path(temporary).unlink(missing_ok=True)
