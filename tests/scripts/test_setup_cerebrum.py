"""Exercise the setup CLI without using the host environment or installing packages."""

import os
from pathlib import Path
import shutil
import subprocess
import sys

import pytest


@pytest.fixture
def project(tmp_path):
    scripts = tmp_path / "scripts"
    scripts.mkdir()
    source = Path(__file__).resolve().parents[2] / "scripts" / "setup_cerebrum.py"
    shutil.copyfile(source, scripts / source.name)
    for filename in (
        "src/__init__.py", "src/models/__init__.py", "src/core/__init__.py",
        "src/utils/__init__.py", "pyproject.toml", "pytest.ini",
    ):
        path = tmp_path / filename
        path.parent.mkdir(parents=True, exist_ok=True)
        path.touch()
    # Only the base imports are visible when Python runs with -E -S below.
    for module in ("numpy", "scipy", "matplotlib", "imageio", "networkx", "sklearn"):
        (scripts / f"{module}.py").touch()
    # Child interpreters launched with -m pre_commit must never touch real hooks.
    (tmp_path / "pre_commit.py").write_text("raise SystemExit(1)\n")
    return tmp_path


def _run(project, *flags):
    return subprocess.run(
        [sys.executable, "-E", "-S", "scripts/setup_cerebrum.py", *flags],
        cwd=project, env={**os.environ, "PATH": str(project), "PYTHONPATH": str(project)},
        capture_output=True,
        text=True, timeout=10,
    )


def test_base_setup_does_not_require_lexicon_extras(project):
    result = _run(project)
    assert result.returncode == 0, result.stdout + result.stderr
    assert "pandas" not in result.stdout
    assert "seaborn" not in result.stdout


def test_available_base_dependencies_skip_unnecessary_install(project):
    result = _run(project, "--install-deps")
    assert result.returncode == 0, result.stdout + result.stderr
    assert "Installing dependencies" not in result.stdout


@pytest.mark.skipif(os.name != "posix", reason="An empty PATH isolates the installer on POSIX")
def test_missing_installer_reports_failure(project):
    (project / "scripts" / "imageio.py").unlink()
    result = _run(project, "--install-deps")
    assert result.returncode == 1
    assert "Failed to install dependencies" in result.stdout
    assert "Traceback" not in result.stderr


@pytest.mark.parametrize("module", ["imageio", "networkx", "sklearn"])
def test_setup_detects_missing_base_import(project, module):
    (project / "scripts" / f"{module}.py").unlink()
    result = _run(project)
    assert result.returncode == 1
    assert f"{module} is missing" in result.stdout


@pytest.mark.skipif(os.name != "posix", reason="Uses a local POSIX command fixture for uv")
@pytest.mark.parametrize("repaired", [False, True])
def test_successful_installer_exit_requires_a_second_import_check(project, repaired):
    (project / "scripts" / "imageio.py").unlink()
    # PATH contains only this offline command. Both variants exit successfully.
    command = project / "uv"
    command.write_text("#!/bin/sh\n" + (": > scripts/imageio.py\n" if repaired else "exit 0\n"))
    command.chmod(0o700)
    result = _run(project, "--install-deps", "--dev")
    assert result.returncode == (0 if repaired else 1), result.stdout + result.stderr
    assert result.stdout.count("imageio is missing") == (1 if repaired else 2)
    assert ("imageio is installed" in result.stdout) == repaired
    assert ("setup completed successfully" in result.stdout) == repaired


@pytest.mark.skipif(os.name != "posix", reason="Uses a local POSIX command fixture for uv")
@pytest.mark.parametrize("flags", [("--install-deps", "--dev"), ("--all",)])
def test_dev_install_is_attempted_even_when_base_imports_succeed(project, flags):
    command = project / "uv"
    command.write_text(
        "#!/bin/sh\n"
        'echo "$*" >> commands.txt\n'
        'if [ "$*" = "pip install -e .[dev]" ]; then exit 1; fi\n'
    )
    command.chmod(0o700)
    result = _run(project, *flags)
    assert result.returncode == 1, result.stdout + result.stderr
    assert (project / "commands.txt").read_text().splitlines() == ["pip install -e .[dev]"]
    assert "Failed to install dependencies" in result.stdout
    assert "setup completed successfully" not in result.stdout


def test_requested_precommit_failure_fails_setup(project):
    result = _run(project, "--setup-precommit")
    assert result.returncode == 1, result.stdout + result.stderr
    assert "Pre-commit setup failed" in result.stdout
    assert "setup completed successfully" not in result.stdout
