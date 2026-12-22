"""The case-test runner documented in src/scripts/README.md."""

import importlib
import os
import subprocess
import sys
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]


def python(code, cwd):
    """Run code in a fresh interpreter, as the documented commands do."""
    env = {**os.environ, "MPLBACKEND": "Agg", "PYTHONPATH": str(ROOT)}
    return subprocess.run(
        [sys.executable, "-c", code], cwd=cwd, env=env, capture_output=True, text=True
    )


@pytest.fixture
def runner(tmp_path, monkeypatch):
    monkeypatch.chdir(tmp_path)  # the module opens its log file in the working directory
    return importlib.import_module("src.scripts.test_all_cases")


def test_runner_leaves_the_top_level_scripts_package_importable(tmp_path):
    result = python("import src.scripts.run_all_tests, scripts.check_links", tmp_path)
    assert result.returncode == 0, result.stderr


def test_runner_loads_without_the_optional_regression_packages(tmp_path):
    result = python(
        "import sys; sys.modules['pandas'] = None\n"
        "import src.scripts.test_all_cases as runner\n"
        "assert runner.run_linear_tests is None\n"
        "assert 'pandas' in runner._LINEAR_UNAVAILABLE",
        tmp_path,
    )
    assert result.returncode == 0, result.stderr


def test_command_runs_one_case_for_the_installed_model_types(tmp_path):
    result = subprocess.run(
        [sys.executable, "-m", "src.scripts.test_all_cases",
         "--case", "vocative", "--output-dir", str(tmp_path)],
        cwd=tmp_path,
        env={**os.environ, "MPLBACKEND": "Agg", "PYTHONPATH": str(ROOT)},
        capture_output=True, text=True,
    )
    assert result.returncode == 0, result.stderr[-4000:]
    (output,) = tmp_path.glob("all_cases_*")
    assert (output / "index.png").is_file()
    for model_type in ("pomdp", "neural_network"):
        assert any((output / model_type / "voc").iterdir())
        assert not (output / model_type / "nom").exists()


def test_failed_case_is_reported_after_the_other_model_types_run(runner, tmp_path, monkeypatch):
    ran = []

    def failing(output_dir, specific_case):
        raise RuntimeError("POMDP case tests failed: DATIVE")

    monkeypatch.setattr(runner, "run_pomdp_tests", failing)
    monkeypatch.setattr(runner, "run_nn_tests", lambda *args: ran.append(args) or {})
    monkeypatch.setattr(runner, "run_linear_tests", None)
    with pytest.raises(RuntimeError, match="DATIVE"):
        runner.run_all_tests(str(tmp_path / "out"))
    assert len(ran) == 1


@pytest.mark.parametrize("module", ["test_active_inference_pomdp", "test_neural_network"])
def test_model_runner_raises_when_a_case_fails(module, tmp_path, monkeypatch):
    cases = importlib.import_module(f"tests.core.{module}")
    monkeypatch.setattr(cases, "OUTPUT_DIR", str(tmp_path))

    def broken(*args):
        raise ValueError("broken case")

    monkeypatch.setattr(cases, "test_dative_case", broken)
    with pytest.raises(RuntimeError, match="DATIVE"):
        cases.run_all_case_tests(str(tmp_path), "dative")


def test_category_placeholders_import():
    module = importlib.import_module("beyond_cerebrum.src.formalisms.categories")
    assert len(module.Functor.__parameters__) == 4
