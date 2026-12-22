#!/usr/bin/env python3
"""
Comprehensive test runner for all CEREBRUM case tests across model types.

This script runs all case tests for all model types (POMDP, Neural Network,
and Linear Regression) and generates comparative visualizations.
"""

import argparse
import logging
import os
import sys
from datetime import datetime
from typing import Dict, Optional

import matplotlib.pyplot as plt

# The repository root, not src/: with src/ on the path, src/scripts hides the
# top-level scripts package that tests/conftest.py imports.
project_root = os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
if project_root not in sys.path:
    sys.path.insert(0, project_root)

from tests.core.test_active_inference_pomdp import run_all_case_tests as run_pomdp_tests
from tests.core.test_neural_network import run_all_case_tests as run_nn_tests

from src.core.model import Case
from src.visualization.case_comparison import CaseComparisonVisualizer

# The linear-regression cases need pandas and seaborn, which are not in the dev
# environment. Without them the other two model types still run.
try:
    from tests.models.test_linear_regression import run_all_case_tests as run_linear_tests
    _LINEAR_UNAVAILABLE = None
except ImportError as exc:
    run_linear_tests = None
    _LINEAR_UNAVAILABLE = str(exc)

# Configure logging
logging.basicConfig(
    level=logging.INFO,
    format='%(asctime)s - %(name)s - %(levelname)s - %(message)s',
    handlers=[
        logging.StreamHandler(),
        logging.FileHandler('cerebrum_tests.log')
    ]
)

logger = logging.getLogger(__name__)

def create_output_dir(base_dir: str = "output") -> str:
    """Create timestamped output directory."""
    timestamp = datetime.now().strftime("%Y%m%d_%H%M%S")
    output_dir = os.path.join(base_dir, f"all_cases_{timestamp}")
    os.makedirs(output_dir, exist_ok=True)
    return output_dir


def run_all_tests(output_dir: str, specific_case: Optional[str] = None) -> Dict[str, str]:
    """
    Run all case tests across all model types.
    
    Args:
        output_dir: Directory to save outputs
        specific_case: Only run tests for this case if specified
        
    Returns:
        Dictionary mapping test names to output directories

    Raises:
        RuntimeError: if any case fails, after every model type has run
    """
    # Create model-specific output directories
    pomdp_dir = os.path.join(output_dir, "pomdp")
    nn_dir = os.path.join(output_dir, "neural_network")
    linear_dir = os.path.join(output_dir, "linear_regression")
    comparison_dir = os.path.join(output_dir, "comparisons")
    
    for dir_path in [pomdp_dir, nn_dir, linear_dir, comparison_dir]:
        os.makedirs(dir_path, exist_ok=True)
    
    # Run every model type before reporting a failure
    backends = {
        "POMDP": (run_pomdp_tests, pomdp_dir),
        "neural network": (run_nn_tests, nn_dir),
    }
    if run_linear_tests is not None:
        backends["linear regression"] = (run_linear_tests, linear_dir)
    models = {}
    failures = []
    for name, (run_cases, model_dir) in backends.items():
        logger.info(f"Starting {name} case tests...")
        try:
            models[name] = run_cases(model_dir, specific_case)
        except Exception as exc:
            logger.exception(f"{name} case tests failed")
            failures.append(str(exc))
    
    # Create comparison visualizations
    logger.info("Generating cross-model comparisons...")
    comparison_paths = CaseComparisonVisualizer.create_all_case_comparisons(
        output_dir=comparison_dir,
        pomdp_models=models.get("POMDP"),
        nn_models=models.get("neural network"),
        linear_models=models.get("linear regression")
    )
    
    # Generate main index visualization
    logger.info("Creating main index visualization...")
    create_index_visualization(
        output_dir=output_dir,
        pomdp_dir=pomdp_dir,
        nn_dir=nn_dir,
        linear_dir=linear_dir,
        comparison_dir=comparison_dir
    )
    
    # Report results
    logger.info(f"Output available at: {output_dir}")
    if failures:
        raise RuntimeError("Case tests failed. " + " ".join(failures))
    logger.info(f"Case tests passed: {', '.join(backends)}.")
    if _LINEAR_UNAVAILABLE:
        logger.warning(f"Linear regression case tests were not run. {_LINEAR_UNAVAILABLE}")
    
    return {
        "pomdp": pomdp_dir,
        "neural_network": nn_dir,
        "linear_regression": linear_dir,
        "comparisons": comparison_dir
    }


def _has_output(dir_path: str, case: Case) -> bool:
    """Whether a model type's directory holds output for a case."""
    if os.path.exists(os.path.join(dir_path, f"{case.value.lower()}_model_comparison.png")):
        return True
    return any(
        os.path.isdir(case_dir) and os.listdir(case_dir)
        for case_dir in (
            os.path.join(dir_path, case.value.lower()),
            os.path.join(dir_path, case.name.lower()),
        )
    )


def create_index_visualization(
    output_dir: str,
    pomdp_dir: str,
    nn_dir: str,
    linear_dir: str,
    comparison_dir: str
) -> str:
    """Create an index visualization showing test results across all models."""
    index_path = os.path.join(output_dir, "index.png")
    
    fig, axs = plt.subplots(2, 2, figsize=(16, 12))
    axs = axs.flatten()
    
    # Title for each subplot
    titles = [
        "POMDP Models",
        "Neural Network Models", 
        "Linear Regression Models",
        "Cross-Model Comparisons"
    ]
    
    dirs = [pomdp_dir, nn_dir, linear_dir, comparison_dir]
    
    for i, (title, dir_path) in enumerate(zip(titles, dirs)):
        ax = axs[i]
        ax.set_title(title, fontsize=14)
        
        # Count cases with output. POMDP and neural-network cases write to
        # short directory names ("nom"), linear regression to long ones
        # ("nominative"), and the comparisons to one file per case.
        implemented_cases = [case.value for case in Case if _has_output(dir_path, case)]
        case_count = len(implemented_cases)
        
        # Create a pie chart showing completed cases
        ax.pie(
            [case_count, len(Case) - case_count],
            labels=[f"{case_count} Cases Implemented", f"{len(Case) - case_count} Cases Pending"],
            autopct='%1.1f%%',
            colors=['green', 'lightgray'],
            startangle=90
        )
        
        # Add case names
        if implemented_cases:
            ax.text(
                0, -1.2,
                f"Implemented: {', '.join(implemented_cases)}",
                ha='center',
                fontsize=10
            )
    
    # Add main title
    fig.suptitle("CEREBRUM Case Implementation Status", fontsize=18)
    
    # Add timestamp
    timestamp = datetime.now().strftime("%Y-%m-%d %H:%M:%S")
    fig.text(0.5, 0.01, f"Generated: {timestamp}", ha='center', fontsize=10)
    
    plt.tight_layout(rect=[0, 0.03, 1, 0.95])
    fig.savefig(index_path, dpi=300)
    plt.close(fig)
    
    return index_path


def main():
    """Main function to parse arguments and run tests."""
    parser = argparse.ArgumentParser(description="Run all CEREBRUM case tests.")
    parser.add_argument("--output-dir", type=str, default="output",
                       help="Base directory for test outputs")
    parser.add_argument("--case", type=str.upper, default=None,
                       choices=[case.name for case in Case],
                       help="Run tests only for a specific case (e.g., NOMINATIVE)")
    
    args = parser.parse_args()
    
    # Create output directory
    output_dir = create_output_dir(args.output_dir)
    
    # Run all tests
    run_all_tests(output_dir, args.case)



if __name__ == "__main__":
    main()
