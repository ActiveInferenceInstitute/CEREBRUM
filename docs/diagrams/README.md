# Diagrams

This directory contains Mermaid diagram source files and related assets for CEREBRUM documentation.

## Contents

- **Mermaid Sources**: `.mermaid` files for project architecture, data flow, workflows, etc.
- **`generated/`**: Rendered diagram copies (`.mermaid`) produced by `scripts/render_diagrams.py`
- **`templates/`**: Reusable diagram templates.
- **`style-guide.md`**: Diagram styling conventions.
- **[`improvement_plan.md`](improvement_plan.md)**: Roadmap for diagram enhancements.

## Usage

Install Node.js 24 and a sandboxed Chrome or Chromium browser. From the repository
root, install the exact dependency set and point Puppeteer at the installed browser.
Use the browser path on your system.

```bash
npm ci --ignore-scripts
export PUPPETEER_EXECUTABLE_PATH=/usr/bin/chromium
```

Both diagram and paper rendering use `node_modules/.bin/mmdc` from this checkout.
Set `CEREBRUM_MMDC` to an absolute executable path to use an explicitly provisioned
Mermaid CLI. A missing executable produces setup instructions during rendering.
The shared renderer uses Mermaid’s strict security level. The architecture and
data-flow diagrams retain their rendered labels under this setting. Some inline
HTML breaks in the data-flow source disappear in the static image. Use Mermaid’s
native label syntax for new line breaks and verify them in the exported image.
For a standalone render, run the following command from the repository root.

```bash
./node_modules/.bin/mmdc -i diagram.mmd -o diagram.png -b transparent --size 2400 -c config.json -s 2.5
```

`paper/assemble_paper.py` renders paper figures with `--size 1200` instead.
mermaid-cli 12 removed `-w/--width` and `-H/--height`: `--size` bounds the
longest rendered side in CSS px, while `-s` is Puppeteer's scale factor, so
`--size 2400 -s 2.5` yields a PNG up to 6000 px on its longest side.

`config.yaml` holds Mermaid theme variables and styling conventions, not CLI
options; each renderer passes its own JSON config via `-c`.
