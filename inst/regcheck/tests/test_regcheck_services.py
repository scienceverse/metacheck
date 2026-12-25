from __future__ import annotations

import ast
import importlib
import importlib.util
import os
import sys
import tempfile
import types
import unittest
from pathlib import Path
from unittest import mock

REGCHECK_ROOT = Path(__file__).resolve().parents[1]
SERVICES_DIR = REGCHECK_ROOT / "backend" / "services"


def _load_service(name: str):
    mod_name = f"_regcheck_test_{name}"
    if mod_name in sys.modules:
        return sys.modules[mod_name]
    spec = importlib.util.spec_from_file_location(mod_name, SERVICES_DIR / f"{name}.py")
    assert spec is not None and spec.loader is not None
    mod = importlib.util.module_from_spec(spec)
    sys.modules[mod_name] = mod
    spec.loader.exec_module(mod)
    return mod


def _ensure_stub_module(name: str, attrs: dict | None = None) -> None:
    if name in sys.modules:
        return
    try:
        importlib.import_module(name)
        return
    except ModuleNotFoundError:
        pass
    parts = name.split(".")
    for idx in range(1, len(parts) + 1):
        mod_name = ".".join(parts[:idx])
        if mod_name not in sys.modules:
            mod = types.ModuleType(mod_name)
            sys.modules[mod_name] = mod
            if idx > 1:
                setattr(sys.modules[".".join(parts[: idx - 1])], parts[idx - 1], mod)
    mod = sys.modules[name]
    for k, v in (attrs or {}).items():
        setattr(mod, k, v)


class _FakeArray:
    """Minimal 2D float array stub used only when numpy is not installed."""

    def __init__(self, rows):
        if isinstance(rows, _FakeArray):
            self._rows = [list(r) for r in rows._rows]
        elif isinstance(rows, list) and rows and isinstance(rows[0], (list, tuple)):
            self._rows = [list(r) for r in rows]
        elif isinstance(rows, list):
            self._rows = [list(rows)] if rows else []
        else:
            self._rows = [[float(rows)]]
        self.ndim = 2
        n_rows = len(self._rows)
        n_cols = len(self._rows[0]) if n_rows else 0
        self.shape = (n_rows, n_cols)
        self.size = n_rows * n_cols

    def astype(self, _dtype=None, copy=False):
        return self

    def __getitem__(self, key):
        if isinstance(key, slice):
            return _FakeArray(self._rows[key])
        return self._rows[key]

    def __setitem__(self, _key, _val):
        pass

    def __eq__(self, _other):
        return False


def _install_optional_stubs() -> None:
    _ensure_stub_module("docx", {"Document": object})
    _ensure_stub_module("fitz", {"open": object})
    _ensure_stub_module("fpdf", {"FPDF": object})

    fake_linalg = types.SimpleNamespace(
        norm=lambda arr, axis=None: _FakeArray([[1.0] for _ in range(arr.shape[0])])
    )
    _ensure_stub_module(
        "numpy",
        {
            "ndarray": _FakeArray,
            "float32": float,
            "AxisError": ValueError,
            "asarray": lambda x, dtype=None: _FakeArray(x),
            "atleast_2d": lambda x: _FakeArray(x),
            "empty": lambda shape, dtype=None: _FakeArray([]),
            "zeros": lambda shape, dtype=None: _FakeArray([[0.0]]),
            "linalg": fake_linalg,
        },
    )
    _ensure_stub_module("sklearn")
    _ensure_stub_module("sklearn.feature_extraction")
    _ensure_stub_module("sklearn.feature_extraction.text", {"TfidfVectorizer": object})
    _ensure_stub_module("sklearn.metrics")
    _ensure_stub_module("sklearn.metrics.pairwise", {"cosine_similarity": object})


class TestRegCheckDocuments(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        _install_optional_stubs()
        cls.documents = _load_service("documents")

    def test_read_file_as_pdf_returns_txt_path_directly(self) -> None:
        with tempfile.TemporaryDirectory() as tmpdir:
            txt_path = os.path.join(tmpdir, "paper.txt")
            # Includes non-Latin-1 em-dash and curly quotes that broke fpdf2.
            with open(txt_path, "w", encoding="utf-8") as handle:
                handle.write("Results — “significant” effect (p = .012).\n")

            with mock.patch.object(
                self.documents,
                "convert_txt_to_pdf",
                side_effect=AssertionError("convert_txt_to_pdf must not be called for .txt"),
            ):
                got = self.documents.read_file_as_pdf(txt_path, ".txt")
                got_upper = self.documents.read_file_as_pdf(txt_path, ".TXT")

            self.assertEqual(got, txt_path)
            self.assertEqual(got_upper, txt_path)


class TestRegCheckEmbeddingsGating(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        _install_optional_stubs()
        cls.embeddings = _load_service("embeddings")

    def test_use_openai_embeddings_blocks_ollama_even_with_key(self) -> None:
        with mock.patch.dict(os.environ, {"OPENAI_API_KEY": "sk-secret"}, clear=False):
            self.assertFalse(self.embeddings._use_openai_embeddings("ollama"))
            self.assertFalse(self.embeddings._use_openai_embeddings("OLLAMA"))
            self.assertTrue(self.embeddings._use_openai_embeddings("openai"))
            self.assertTrue(self.embeddings._use_openai_embeddings(None))

    def test_build_corpus_ollama_uses_ollama_embeddings_not_openai(self) -> None:
        env = {
            "OPENAI_API_KEY": "sk-secret",
            "OLLAMA_EMBEDDING_MODEL": "nomic-embed-text-v2-moe",
        }
        fake_emb = self.embeddings.np.asarray([[0.5, 0.5]])
        with mock.patch.dict(os.environ, env, clear=False), \
             mock.patch.object(
                 self.embeddings,
                 "openai_embed_text",
                 side_effect=AssertionError("OpenAI embeddings must not run for ollama"),
             ), \
             mock.patch.object(
                 self.embeddings,
                 "ollama_embed_text",
                 return_value=(["segment one"], fake_emb),
             ) as mock_ollama:
            corpus = self.embeddings.build_corpus("segment one", client_choice="ollama")
            mock_ollama.assert_called_once()
            self.assertEqual(mock_ollama.call_args.kwargs["model"], "nomic-embed-text-v2-moe")
            self.assertEqual(corpus.segments, ["segment one"])

    def test_build_corpus_ollama_without_embed_model_falls_back_to_tfidf_not_openai(self) -> None:
        env = {"OPENAI_API_KEY": "sk-secret", "OLLAMA_EMBEDDING_MODEL": ""}
        fake_emb = self.embeddings.np.asarray([[1.0]])
        with mock.patch.dict(os.environ, env, clear=False), \
             mock.patch.object(
                 self.embeddings,
                 "openai_embed_text",
                 side_effect=AssertionError("OpenAI embeddings must not run for ollama"),
             ), \
             mock.patch.object(
                 self.embeddings,
                 "tfidf_embed_text",
                 return_value=(["segment one"], fake_emb, "vec"),
             ) as mock_tfidf:
            corpus = self.embeddings.build_corpus("segment one", client_choice="ollama")
            mock_tfidf.assert_called_once()
            self.assertEqual(corpus.vectorizer, "vec")

    def test_build_corpus_openai_uses_openai_embeddings(self) -> None:
        env = {"OPENAI_API_KEY": "sk-secret", "OLLAMA_EMBEDDING_MODEL": "nomic-embed-text-v2-moe"}
        fake_emb = self.embeddings.np.asarray([[0.2, 0.8]])
        with mock.patch.dict(os.environ, env, clear=False), \
             mock.patch.object(
                 self.embeddings,
                 "openai_embed_text",
                 return_value=(["segment one"], fake_emb),
             ) as mock_openai, \
             mock.patch.object(
                 self.embeddings,
                 "ollama_embed_text",
                 side_effect=AssertionError("Ollama embeddings should not run for openai"),
             ):
            corpus = self.embeddings.build_corpus("segment one", client_choice="openai")
            mock_openai.assert_called_once()
            self.assertEqual(corpus.segments, ["segment one"])

    def test_comparisons_gates_all_embedding_paths_on_client_choice(self) -> None:
        comp_path = REGCHECK_ROOT / "backend" / "services" / "comparisons.py"
        tree = ast.parse(comp_path.read_text(encoding="utf-8"))

        # Every build_corpus() call must pass client_choice=...
        build_calls = [
            node for node in ast.walk(tree)
            if isinstance(node, ast.Call)
            and isinstance(node.func, ast.Name)
            and node.func.id == "build_corpus"
        ]
        self.assertGreaterEqual(len(build_calls), 2)
        for call in build_calls:
            kw_names = {kw.arg for kw in call.keywords}
            self.assertIn("client_choice", kw_names)

        # comparisons.py must use _use_openai_embeddings(client_choice) rather than
        # bare _openai_key_available() checks.
        raw_openai_calls = [
            node for node in ast.walk(tree)
            if isinstance(node, ast.Call)
            and isinstance(node.func, ast.Name)
            and node.func.id == "_openai_key_available"
        ]
        self.assertEqual(raw_openai_calls, [])

        gated_calls = [
            node for node in ast.walk(tree)
            if isinstance(node, ast.Call)
            and isinstance(node.func, ast.Name)
            and node.func.id == "_use_openai_embeddings"
        ]
        self.assertGreaterEqual(len(gated_calls), 1)


if __name__ == "__main__":
    unittest.main()
