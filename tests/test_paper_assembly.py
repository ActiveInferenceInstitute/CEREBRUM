"""Exercise the manuscript CLI with real inputs and unavailable render tools."""

from contextlib import chdir
import json
import os
from pathlib import Path
import re
import shutil
import subprocess
import sys

import pytest


SCRIPT = Path(__file__).resolve().parents[1] / "paper" / "assemble_paper.py"


@pytest.mark.parametrize("failure", ["assembly", "conversion", "figure"])
def test_manuscript_failure_exits_nonzero(tmp_path, failure):
    if failure != "assembly":
        components = tmp_path / "docs" / "manuscript" / "components" / "main_text"
        components.mkdir(parents=True)
        (components / "1_title.md").write_text("# Test manuscript\n", encoding="utf-8")
    if failure == "figure":
        figures = tmp_path / "docs" / "manuscript" / "components" / "figures"
        figures.mkdir(parents=True)
        (figures / "Figure_987654321.md").write_text(
            "```mermaid\ngraph TD\nA --> B\n```\n", encoding="utf-8"
        )

    # No machine-installed Pandoc/Mermaid can turn these failure cases into successes.
    result = subprocess.run(
        [sys.executable, str(SCRIPT)],
        cwd=tmp_path,
        env={**os.environ, "PATH": ""},
        capture_output=True,
        text=True,
        check=False,
    )

    assert result.returncode == 1, result.stderr
    assert "Paper Assembly Process Finished" in result.stderr
    if failure == "assembly":
        assert "Markdown assembly failed. Skipping HTML and PDF conversion." in result.stderr
        assert "Converting to HTML" not in result.stderr
    else:
        assert "Markdown assembly successful." in result.stderr
        assert "HTML conversion failed." in result.stderr
        assert "PDF conversion failed." in result.stderr
    if failure == "figure":
        assert "Some Mermaid figures failed to render" in result.stderr


def configured_chapters():
    manuscript = SCRIPT.parents[1] / "docs" / "manuscript"
    config = json.loads((manuscript / "config.yaml").read_text(encoding="utf-8"))
    return "\n\n".join(
        (manuscript / unit["directory"] / chapter).read_text(encoding="utf-8")
        for unit in config["units"]
        for chapter in unit["chapters"]
    )


def test_equations_have_unique_labels_and_valid_references():
    source = configured_chapters()
    labels = re.findall(r"\$\$ \{#(eq:[a-z0-9-]+)\}", source)
    references = set(re.findall(r"@(eq:[a-z0-9-]+)", source))
    assert labels and len(labels) == len(set(labels))
    assert source.count("$$") == 2 * len(labels)
    assert references and references <= set(labels)
    assert r"\tag{" not in source


@pytest.mark.skipif(
    not (shutil.which("pandoc") and shutil.which("pandoc-crossref")),
    reason="requires the publication toolchain",
)
def test_legacy_html_numbers_and_links_the_whole_work(tmp_path):
    # Build from current sources, without overwriting any historical exports.
    shutil.copytree(SCRIPT.parents[1] / "docs" / "manuscript", tmp_path / "docs" / "manuscript")
    with chdir(tmp_path):
        from paper import assemble_paper

        source = Path(assemble_paper.assemble_markdown())
        destination = source.with_suffix(".html")
        assert assemble_paper.convert_to_html(source, destination)
        markdown = source.read_text(encoding="utf-8")
        html = destination.read_text(encoding="utf-8")

    labels = re.findall(r"\$\$ \{#(eq:[a-z0-9-]+)\}", markdown)
    references = re.findall(r"@(eq:[a-z0-9-]+)", markdown)
    assert labels == re.findall(r"\$\$ \{#(eq:[a-z0-9-]+)\}", configured_chapters())
    assert labels and re.findall(r'id="(eq:[^"]+)"', html) == labels
    links = re.findall(r'href="#(eq:[^"]+)">(\d+)</a>', html)
    assert links == [(label, str(labels.index(label) + 1)) for label in references]
    assert html.count('<math display="block"') == len(labels)
    assert "{#eq:" not in html and "@eq:" not in html
    assert 'name="author" content="Daniel Ari Friedman"' in html
    assert "Active Inference Institute" in html and 'src="cover.png"' in html
