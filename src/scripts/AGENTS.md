# Scripts Context

## Purpose

Executable scripts for running tests and examples as thin orchestrators.

## Key Scripts

| Script | Purpose |
| ------ | ------- |
| `run_all_tests.py` | Case tests for every model type |
| `run_all_examples.py` | Example orchestrator |
| `run_tests.py` | Configurable test runner (module/coverage) |
| `test_all_cases.py` | Implementation of the case-test runner (`--case`, `--output-dir`) |

## Usage

```python
# From Python
from src.scripts import run_tests, run_examples

run_tests()
run_examples()
```

```bash
# From command line (repository root)
python -m src.scripts.run_all_tests
python -m src.scripts.run_all_examples
```

`run_tests()` and `run_all_tests` run the case tests, not the pytest suite; use
`./run.sh test` for that. They raise or exit nonzero when a case fails. The
linear regression cases are left out, with a warning, unless pandas and seaborn
are installed.

## Thin Orchestrator Pattern

Scripts follow the "thin orchestrator" philosophy:

- Minimal logic in the script itself
- Delegate to module functions from `src/`
- Handle configuration and CLI parsing
- Log results and orchestrate execution flow
