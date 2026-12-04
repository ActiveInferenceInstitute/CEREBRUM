"""Regression coverage for the project-local Mermaid tool contract."""

import sys
from pathlib import Path

from src.utils.markdown import mermaid_renderer


def test_missing_renderer_reports_project_install(monkeypatch, tmp_path, capsys):
    monkeypatch.delenv("CEREBRUM_MMDC", raising=False)
    monkeypatch.setattr(mermaid_renderer, "MERMAID_CLI", tmp_path / "missing")
    output = tmp_path / "diagram.png"

    assert not mermaid_renderer.render_mermaid_with_mmdc("flowchart LR\nA --> B", output)
    assert "npm ci --ignore-scripts" in capsys.readouterr().err
    assert not output.exists()


def test_configured_renderer_requires_absolute_executable(monkeypatch):
    monkeypatch.setenv("CEREBRUM_MMDC", "local-mmdc")
    assert not mermaid_renderer.check_node_dependencies()

    monkeypatch.setenv("CEREBRUM_MMDC", sys.executable)
    assert mermaid_renderer.resolve_mermaid_cli() == Path(sys.executable)
