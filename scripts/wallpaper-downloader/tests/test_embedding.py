"""Vectores de imagen: preprocesado, modelo ONNX minimo real y cache en disco."""

import contextlib
import importlib
import os
import pickle

import numpy as np
import pytest
from PIL import Image


@pytest.fixture
def embedding_mod():
    return importlib.import_module("wallpaper_downloader.embedding")


# --- modelo ONNX minimo, codificado a mano (sin la dependencia `onnx`)


def _varint(number):
    out = b""
    while number > 127:
        out += bytes([number & 127 | 128])
        number >>= 7
    return out + bytes([number])


def _field(key, value):
    if isinstance(value, int):
        return _varint(key << 3) + _varint(value)
    value = value.encode() if isinstance(value, str) else value
    return _varint(key << 3 | 2) + _varint(len(value)) + value


def _ints(name, values):
    body = _field(1, name) + b"".join(_field(8, v) for v in values) + _field(20, 7)
    return _field(5, body)


def _tensor_info(name, shape):
    dims = b"".join(_field(1, _field(1, d)) for d in shape)
    return _field(1, name) + _field(2, _field(1, _field(1, 1) + _field(2, dims)))


def _node(source, target, operator, attributes=b""):
    return _field(1, _field(1, source) + _field(2, target) + _field(4, operator) + attributes)


def tiny_model_bytes():
    """pooler_output = media de cada bloque de 14x14 (768 valores).

    La primera salida, last_hidden_state, es un senuelo con el signo cambiado.
    """
    graph = (
        _node("pixel_values", "pooled", "AveragePool",
              _ints("kernel_shape", [14, 14]) + _ints("strides", [14, 14]))
        + _node("pooled", "pooler_output", "Flatten")
        + _node("pooled", "last_hidden_state", "Neg")
        + _field(2, "tiny")
        + _field(11, _tensor_info("pixel_values", [1, 3, 224, 224]))
        + _field(12, _tensor_info("last_hidden_state", [1, 3, 16, 16]))
        + _field(12, _tensor_info("pooler_output", [1, 768]))
    )
    return _field(1, 8) + _field(7, graph) + _field(8, _field(2, 13))


def write_tiny_model(path):
    path.write_bytes(tiny_model_bytes())
    return path


def block_means(pixels):
    """Lo que calcula el modelo minimo, ya normalizado."""
    vector = pixels.reshape(3, 16, 14, 16, 14).mean((2, 4)).ravel()
    return vector / np.linalg.norm(vector)


def save_noise(path, size=(64, 48), seed=0):
    pixels = np.random.default_rng(seed).integers(0, 256, (size[1], size[0], 3), dtype=np.uint8)
    Image.fromarray(pixels).save(path)
    return path


def scaled(value):
    return (value / 255 - 0.5) / 0.5


# --- preprocesado y modelo


@pytest.mark.parametrize("mode, colour, rgb", [
    ("RGB", (200, 100, 30), (200, 100, 30)),
    ("RGBA", (200, 100, 30, 255), (200, 100, 30)),
    ("L", 60, (60, 60, 60)),
])
def test_images_become_a_scaled_rgb_tensor(embedding_mod, tmp_path, mode, colour, rgb):
    path = tmp_path / "solid.png"
    Image.new(mode, (300, 100), colour).save(path)

    pixels = embedding_mod.preprocess(path)

    assert pixels.shape == (1, 3, 224, 224)
    assert pixels.dtype == np.float32
    for channel, value in enumerate(rgb):
        np.testing.assert_allclose(pixels[0, channel], scaled(value), atol=1e-6)


def test_the_whole_image_is_resized_without_cropping_its_sides(embedding_mod, tmp_path):
    path = tmp_path / "bands.png"
    image = Image.new("RGB", (400, 100), (0, 255, 0))
    image.paste((255, 0, 0), (0, 0, 100, 100))
    image.paste((0, 0, 255), (300, 0, 400, 100))
    image.save(path)

    pixels = embedding_mod.preprocess(path)[0]

    # tras el reescalado: rojo hasta la columna 56, verde hasta la 168 y azul despues
    for columns, rgb in ((slice(0, 50), (255, 0, 0)), (slice(62, 162), (0, 255, 0)),
                         (slice(174, 224), (0, 0, 255))):
        for channel, value in enumerate(rgb):
            np.testing.assert_allclose(pixels[channel][:, columns], scaled(value), atol=1e-6)


def test_vector_is_the_normalised_pooler_output_of_the_model(embedding_mod, tmp_path):
    model = write_tiny_model(tmp_path / "tiny.onnx")
    path = save_noise(tmp_path / "noise.png", size=(300, 200))

    vector = embedding_mod.Embedder(model).embed(path)

    assert vector.shape == (768,)
    assert vector.dtype == np.float32
    assert np.linalg.norm(vector) == pytest.approx(1, abs=1e-5)
    np.testing.assert_allclose(vector, block_means(embedding_mod.preprocess(path)), atol=1e-5)


@pytest.mark.parametrize("damage", ["text", "truncated jpeg", "missing", "decompression bomb"])
def test_an_image_that_cannot_be_decoded_is_an_image_error(
        embedding_mod, tmp_path, monkeypatch, damage):
    path = tmp_path / "bad.jpg"
    if damage == "text":
        path.write_bytes(b"esto no es una imagen")
    elif damage == "truncated jpeg":
        save_noise(path, size=(256, 256))
        data = path.read_bytes()
        path.write_bytes(data[:len(data) // 2])
    elif damage == "decompression bomb":
        path = save_noise(tmp_path / "big.png")
        monkeypatch.setattr(Image, "MAX_IMAGE_PIXELS", 100)
    embedder = embedding_mod.Embedder(write_tiny_model(tmp_path / "tiny.onnx"))

    with pytest.raises(embedding_mod.ImageError):
        embedding_mod.preprocess(path)
    with pytest.raises(embedding_mod.ImageError):
        embedder.embed(path)


@pytest.mark.parametrize("content", [None, b"esto no es un modelo"], ids=["missing", "garbage"])
def test_an_unusable_model_is_a_model_error_not_an_image_error(embedding_mod, tmp_path, content):
    model = tmp_path / "model.onnx"
    if content is not None:
        model.write_bytes(content)
    path = save_noise(tmp_path / "fine.png")
    embedder = embedding_mod.Embedder(model)  # construir no toca el modelo

    with pytest.raises(embedding_mod.ModelError) as caught:
        embedder.embed(path)

    assert not isinstance(caught.value, embedding_mod.ImageError)


def test_key_identifies_the_model_content(embedding_mod, tmp_path):
    model = tmp_path / "model.onnx"

    def write(content):
        model.write_bytes(content)
        os.utime(model, ns=(1, 1))  # en el store las fechas son constantes

    write(b"a" * 1000)
    first = embedding_mod.Embedder(model).key
    again = embedding_mod.Embedder(model).key
    write(b"a" * 999 + b"b")
    changed = embedding_mod.Embedder(model).key

    assert isinstance(first, str)
    assert first == again
    assert first != changed


# --- cache


def unit_vector(seed):
    vector = np.random.default_rng(seed).normal(size=768)
    return (vector / np.linalg.norm(vector)).astype(np.float32)


def saved_cache(embedding_mod, path, key="k1"):
    cache = embedding_mod.EmbeddingCache(path, key)
    cache.put("a", unit_vector(1))
    cache.save()
    return cache


def test_cached_vectors_survive_reopening(embedding_mod, tmp_path):
    path = tmp_path / "cache" / "wallpapers" / "embeddings"  # sin .npz y sin directorio

    saved_cache(embedding_mod, path)
    vector = embedding_mod.EmbeddingCache(path, "k1").get("a")

    assert path.is_file()
    assert vector.dtype == np.float32
    np.testing.assert_array_equal(vector, unit_vector(1))
    assert embedding_mod.EmbeddingCache(path, "k1").get("unknown") is None


def test_a_cache_made_with_another_key_is_discarded(embedding_mod, tmp_path):
    path = tmp_path / "embeddings"
    saved_cache(embedding_mod, path, "k1")

    cache = embedding_mod.EmbeddingCache(path, "k2")
    assert cache.get("a") is None
    cache.put("a", unit_vector(2))
    cache.save()

    np.testing.assert_array_equal(
        embedding_mod.EmbeddingCache(path, "k2").get("a"), unit_vector(2))


class Payload:
    """Al deserializarse con pickle crea el fichero marcador."""

    def __init__(self, marker):
        self.marker = marker

    def __reduce__(self):
        return open, (str(self.marker), "w")


@pytest.mark.parametrize("damage", ["empty", "garbage", "cut in half", "pickle"])
def test_a_damaged_cache_starts_empty_and_is_rebuilt(embedding_mod, tmp_path, damage):
    path = tmp_path / "embeddings"
    marker = tmp_path / "executed"
    if damage == "cut in half":
        saved_cache(embedding_mod, path)
        data = path.read_bytes()
        path.write_bytes(data[:len(data) // 2])
    else:
        path.write_bytes({"empty": b"", "garbage": b"basura" * 100,
                          "pickle": pickle.dumps(Payload(marker))}[damage])

    cache = embedding_mod.EmbeddingCache(path, "k1")

    assert cache.get("a") is None
    assert not marker.exists()
    cache.put("b", unit_vector(2))
    cache.save()
    np.testing.assert_array_equal(
        embedding_mod.EmbeddingCache(path, "k1").get("b"), unit_vector(2))


def test_a_failed_save_keeps_the_previous_cache_and_no_leftovers(
        embedding_mod, tmp_path, monkeypatch):
    directory = tmp_path / "cache"
    path = directory / "embeddings"
    cache = saved_cache(embedding_mod, path)
    cache.put("b", unit_vector(2))
    attempts = []

    def failing_replace(*args, **kwargs):
        attempts.append(args)
        raise OSError("disco lleno")

    monkeypatch.setattr(embedding_mod.os, "replace", failing_replace)
    with contextlib.suppress(OSError):  # propagar o no el error queda libre
        cache.save()
    monkeypatch.undo()

    assert attempts
    assert [p.name for p in directory.iterdir()] == ["embeddings"]
    reopened = embedding_mod.EmbeddingCache(path, "k1")
    np.testing.assert_array_equal(reopened.get("a"), unit_vector(1))
    assert reopened.get("b") is None
