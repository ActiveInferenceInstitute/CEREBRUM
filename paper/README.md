# CEREBRUM legacy paper build

The canonical authoring sources and template PDF build live in [docs/manuscript](../docs/manuscript/README.md). This guide describes the historical assembler, which reads the same manuscript components and preserves the existing output paths.

Build in a disposable checkout. The assembler replaces files in `paper/output/`,
including tracked historical exports. Keep those exports out of source-only changes.
The [manuscript guide](../docs/manuscript/README.md) describes the canonical PDF
and the equation conventions shared by both builds.

## Directory Structure

```
paper/
├── assemble_paper.py          # Main assembly script
├── README.md                  # This file (guidelines)
├── ../docs/manuscript/components/  # Source shared with the template renderer
│   ├── main_text/             # Primary paper sections (numbered)
│   │   ├── 1_title_page.md
│   │   ├── 2_abstract.md
│   │   └── ...                # e.g., 3_introduction.md, etc.
│   ├── figures/               # Figure definitions (Mermaid + caption)
│   │   ├── Figure_1.md
│   │   ├── Figure_2.md
│   │   └── ...
│   ├── supplemental_sections/ # Supplementary material
│   │   ├── Supplement_1_*.md
│   │   ├── Supplement_2_*.md
│   │   └── ...
├── templates/                 # Templates for new components
│       ├── Figure_template.md
│       ├── Section_template.md
│       ├── Supplement_template.md
│       ├── mathml.lua          # HTML math typography
│       ├── reader.html         # HTML reading and focus styles
│       └── metadata_header.tex # Historical example, unused by the assembler
└── output/                    # Generated files
    ├── assembled_paper.md     # Combined markdown (processed)
    ├── assembled_paper.html   # HTML version (with ToC)
    ├── assembled_paper.pdf    # PDF version (with ToC, via XeLaTeX)
    ├── cover.png              # Same cover as the canonical PDF
    ├── Figure_1.png           # Rendered figures
    └── ...                    # e.g., Figure_2.png, etc.
```

## Building the Paper

The paper is built using the `paper/assemble_paper.py` script. Run this command from the root directory of the CEREBRUM repository:

```bash
python3 paper/assemble_paper.py
```

The script performs the following steps:

1.  **Render Mermaid Figures**: Finds `Figure_*.md` files in `docs/manuscript/components/figures/`, extracts the Mermaid code within ` ```mermaid ... ``` ` blocks, and renders them to `Figure_*.png` images in the `paper/output/` directory using the Mermaid CLI (`mmdc`).
2.  **Assemble Markdown**:
    *   Finds and sorts main text components (`[number]_*.md`) from `docs/manuscript/components/main_text/`.
    *   Finds and sorts supplemental components (`Supplement_[number]_*.md`) from `docs/manuscript/components/supplemental_sections/`.
    *   Extracts figure captions from the `Figure_*.md` definition files.
    *   Maps figure references (like `{#fig:figX}`) to their sequential appearance order in the combined document.
    *   Processes the content of each component file:
        *   Replaces simple references like `@fig:figX` with `Figure Y` (where Y is the sequential number).
        *   Replaces Pandoc-style figure tags like `![Alt text](../../../../paper/output/Figure_X.png){#fig:figY}` with `![Figure Y. Caption text.](Figure_X.png)`, using the sequential number (Y) and the caption extracted from `Figure_X.md`.
    *   Combines the processed main text and supplemental sections (adding page breaks between supplements) into `paper/output/assembled_paper.md`.
3.  **Convert to HTML**: Uses Pandoc to convert `assembled_paper.md` to `paper/output/assembled_paper.html`, adding a table of contents (`--toc`).
4.  **Convert to PDF**: Uses Pandoc with the XeLaTeX engine (`--pdf-engine=xelatex`) to convert `assembled_paper.md` to `paper/output/assembled_paper.pdf`, also adding a table of contents (`--toc`).

All output files are placed in the `paper/output/` directory.

The command exits nonzero if figure rendering, Markdown assembly, HTML conversion,
or PDF conversion fails. It still attempts the remaining independent steps so their
diagnostics are available; a failed Markdown assembly skips both conversions.

### Prerequisites

To build the paper, you need:

- Python 3 (with standard libraries like `os`, `glob`, `re`, `logging`)
- Node.js with Mermaid CLI (`@mermaid-js/mermaid-cli` `12.x`, pinned in the repository-root `package.json`; run `npm install` there and put `node_modules/.bin` on `PATH` so `mmdc` resolves, or install the package globally)
- Pandoc and a compatible `pandoc-crossref` on `PATH`. The HTML build uses `--math-method=mathml`. The tested pair is Pandoc 3.14 and pandoc-crossref 0.3.26.
- XeLaTeX (a LaTeX distribution like TeX Live or MiKTeX is required for PDF generation)

### Building the Paper (Command Summary)

```bash
# Ensure you are in the CEREBRUM repository root
python3 paper/assemble_paper.py
```

Keep the HTML, cover and figure PNGs together when moving the result. The script logs progress to the console. Check the `paper/output/` directory for the final `assembled_paper.html` and `assembled_paper.pdf` files.

## Component Naming Conventions

### Main Text Files

Name main text files with numeric prefixes to enforce ordering:
- `1_title_page.md`
- `2_abstract.md`
- `3_introduction.md`
- etc.

### Figure Files

Name figure files consistently:
- `Figure_1.md` (containing Mermaid code)
- `Figure_2.md`
- etc.

### Supplemental Sections

Name supplemental sections with clear numeric prefixes:
- `Supplement_1_Mathematical_Formalization.md`
- `Supplement_2_Novel_Linguistic_Cases.md`
- etc.

## Figure Management

### Figure Definition (in `components/figures/`)

Each figure should be defined in its own Markdown file within `docs/manuscript/components/figures/`. The file should contain:
1.  A Mermaid diagram definition enclosed in ```mermaid ... ```.
2.  Optionally, a paragraph following the Mermaid block which will be used as the figure caption. The script will attempt to extract this paragraph.

Example (`Figure_1.md`):
```md
```mermaid
flowchart TB
    subgraph "CEREBRUM Framework"
        direction LR
        A[Perception] --> B(Generative Model);
        B --> C{Action};
        C --> A;
    end
```

This diagram illustrates the core components of the CEREBRUM framework, showing the cyclical relationship between perception, the generative model, and action selection.
```
*(Note: The paragraph above will be extracted as the caption for Figure 1)*

### Figure References (in main text and supplements)

When writing your text components (`main_text/` or `supplemental_sections/`), reference figures using **pandoc-crossref syntax initially**:

1.  **In-text reference**: Use `@fig:figX` (e.g., `As shown in @fig:fig1...`).
2.  **Figure placement tag**: Use `![Optional alt text.](../../../../paper/output/Figure_X.png){#fig:figX}`.
    *   Replace `X` with the *number from the figure filename* (e.g., `Figure_1.png`).
    *   Replace `Y` with a *unique identifier number* for the reference (e.g., `#fig:fig1`). This number establishes the *intended* order but will be replaced by the script.
    *   The alt text (`Optional alt text.`) is **not** used for the final caption. The caption is taken from the `Figure_X.md` file.

**How the Assembly Script Processes References:**

During the build process (`assemble_paper.py`):
1.  The script renders `Figure_X.md` to `output/Figure_X.png`.
2.  It determines the *sequential order* of all figure placement tags (`{#fig:...}`) throughout the document. Let's call the sequence number `S`.
3.  It extracts the caption text from the corresponding `docs/manuscript/components/figures/Figure_X.md` file.
4.  It replaces the in-text reference `@fig:figY` with `Figure S`.
5.  It replaces the figure placement tag `![...](../../../../paper/output/Figure_X.png){#fig:figY}` with the final Pandoc image syntax: `![Figure S. Caption text.](Figure_X.png)`.

**Key points:**
- Use the correct `Figure_X.png` filename in the placement tag.
- Use a relative link from the source component to the committed PNGs in `paper/output/`. The assembler rewrites the link to a bare filename in the assembled output.
- Use unique `#fig:figY` labels.
- The script handles the final numbering (`Figure S`) and caption insertion based on the `Figure_X.md` file and appearance order.
- Do **not** include "Figure X:" prefixes in the caption paragraph within `Figure_X.md`.

### Figure Placement

Place the figure placement tag `![...](../../../../paper/output/Figure_X.png){#fig:figY}` in your markdown file where you want the figure to appear, typically after its first mention in the text via `@fig:figY`.

## Sections and Headers

- Use ATX-style headers (`#`, `##`, `###`, etc.)
- Main section titles use `##` (level 2)
- Subsections use `###` (level 3)
- Avoid skipping levels
- Title page uses a single `#` (level 1) for the document title

## Tables

Format tables using standard Markdown table syntax:

```md
**Table 1: Example Table Title**
| Column 1 | Column 2 | Column 3 |
|----------|----------|----------|
| Data 1   | Data 2   | Data 3   |
| Data 4   | Data 5   | Data 6   |
```

## Equations and Math

Inline math uses single dollar signs. Give each display a stable ID as in
the [equation guide](../docs/manuscript/README.md). Both formats process the
whole work through `pandoc-crossref` before `citeproc`, so the same ID resolves
across supplements. Do not type the number into the formula or the prose.

## Cross-References

- Figures: `@fig:figX` (e.g., `@fig:fig1`)
- Equations: Use `@eq:case-vfe-decomposition` to link to the first variational identity.
- Sections: No automatic numbering; reference by name

## Checking the rendered publication

The assembler uses the existing `1_title_page.md` position for a new title
block from [the shared configuration](../docs/manuscript/config.yaml).
The archived title text stays in the source tree. Author and affiliation
are separate. The cover precedes the contents and does not consume a figure
number. Each body figure keeps the caption assembled from its source.

The HTML reader uses native MathML. The [writer filter](templates/mathml.lua)
translates the legacy upright font switch to its equivalent modern spelling
inside math for Pandoc's MathML writer. It leaves the Markdown and PDF
equations untouched. A Pandoc warning fails conversion, including a math
fallback or unresolved citation.

Run `uv run python -m pytest tests/test_paper_assembly.py` with both Pandoc
tools installed to verify IDs, links, MathML coverage and chapter order.
Without the publication tools, the source checks still run and the HTML
integration test reports a skip. In both PDFs and HTML, follow the reference
to contextual selection from §1.8 to Supplement 11. Check its printed number,
the example and the absence of literal reference markers.

## Content Guidelines

- Maintain consistent terminology throughout
- Use descriptive figure captions that stand alone
- Ensure all figures are referenced in the text before they appear
- Avoid placeholder text
- Include proper citations where applicable
- Maintain section balance and flow

## Available Cases

When referring to cases in the text, use the standard abbreviations:

- **[NOM]** - Nominative
- **[ACC]** - Accusative
- **[DAT]** - Dative
- **[GEN]** - Genitive
- **[INS]** - Instrumental
- **[LOC]** - Locative
- **[ABL]** - Ablative
- **[VOC]** - Vocative

## Using Templates for New Components

Templates are provided for creating new components with consistent formatting:

1. **Figure Template** (`paper/templates/Figure_template.md`):
   - Copy this template when creating a new figure
   - Update the figure number and title
   - Replace the placeholder Mermaid code with your diagram

2. **Section Template** (`paper/templates/Section_template.md`):
   - Use this template when adding a new main text section
   - Provides structure for sections, subsections, figures, tables, and equations
   - Save with appropriate numeric prefix in `components/main_text/`

3. **Supplement Template** (`paper/templates/Supplement_template.md`):
   - Template for creating new supplemental sections
   - Includes standard sections and formatting for supplements
   - Save with appropriate naming (e.g., `Supplement_X_Descriptive_Title.md`) in `components/supplemental_sections/`

4. **LaTeX Header** (`paper/templates/metadata_header.tex`):
   - Historical example of LaTeX metadata. The current assembler takes metadata from the manuscript configuration.

## Schema Extension

When adding new components:

1. For new main text sections:
   - Copy the Section template from `paper/templates/`
   - Add to `docs/manuscript/components/main_text/` with appropriate numeric prefix
   - Ensure headers use correct levels (starting with `##`)

2. For new figures:
   - Copy the Figure template from `paper/templates/`
   - Add figure definition to `docs/manuscript/components/figures/`
   - Reference properly in main text

3. For new supplements:
   - Copy the Supplement template from `paper/templates/`
   - Add to `docs/manuscript/components/supplemental_sections/`
   - Use consistent naming convention 