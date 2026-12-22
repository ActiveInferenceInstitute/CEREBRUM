# Scripts Module

This directory contains runnable scripts for CEREBRUM testing and examples.

## Contents

- **`run_all_examples.py`**: Execute all example scripts
- **`run_all_tests.py`**: Run the eight case tests for every model type and save their figures
- **`run_tests.py`**: Configurable pytest runner
- **`test_all_cases.py`**: The code behind `run_all_tests.py`, with `--case` and `--output-dir` options

## Usage

```bash
# Run all case tests (writes to output/all_cases_<timestamp>/)
python -m src.scripts.run_all_tests

# Run all examples
python -m src.scripts.run_all_examples

# Run one case for every model type
python -m src.scripts.test_all_cases --case NOMINATIVE
```

Run these in the environment that `./run.sh setup` creates. The case tests
cover the POMDP, neural network and linear regression models. They exit with an
error if any case fails. The linear regression cases also need pandas and
seaborn (`uv pip install pandas seaborn`). Without those packages they are left
out and the last lines of the log say so.

For the complete pytest suite use `./run.sh test`.
