"""
Comprehensive Simulation Assessment for CEREBRUM Insect Models

This module provides detailed analysis and assessment of simulation effectiveness,
data quality, and system performance across all insect models and components.
"""

import glob
import json
import os
from collections import Counter, defaultdict
from collections.abc import Iterable, Mapping, Sequence
from datetime import datetime
from enum import Enum
from typing import Any, Dict, Optional

import numpy as np

from src.utils.path_utils import get_output_dir


def normalized_insect_events(events: Iterable[Mapping[str, Any]]) -> list[Mapping[str, Any]]:
    """Expose the same labels, step and action confidence for live and logged events."""
    normalized = []
    for event in events:
        updates = {}
        for field in ("case", "behavioral_state"):
            value = event.get(field)
            if isinstance(value, Enum):
                updates[field] = value.value

        # The logger wraps either a full simulation step or the individual action's
        # context. Keep explicit event fields (including zero) and caller data intact.
        context = event.get("context")
        if isinstance(context, Mapping):
            if "step" not in event and "step" in context:
                updates["step"] = context["step"]
            processed = event.get("processed_data", {})
            if isinstance(processed, Mapping) and "confidence" not in processed:
                for source in (context.get("processed_data"), context):
                    if isinstance(source, Mapping) and "confidence" in source:
                        updates["processed_data"] = {**processed, "confidence": source["confidence"]}
                        break
        normalized.append({**event, **updates} if updates else event)
    return normalized


def iter_insect_transitions(events: Iterable[Mapping[str, Any]], field: str = "case"):
    """Yield the previous value and event for each change within an identified insect."""
    previous = {}
    for event in events:
        insect_id = event.get("insect_id")
        current = event.get(field)
        if insect_id is None or current is None:
            continue
        if insect_id in previous and previous[insect_id] != current:
            yield previous[insect_id], event
        previous[insect_id] = current


def count_insect_transitions(
    events: Iterable[Mapping[str, Any]], field: str = "case"
) -> Counter:
    """Count the observed changes for a case or behavioral state in event order."""
    return Counter((old, event[field]) for old, event in iter_insect_transitions(events, field))


def summarize_cases(events: Sequence[Mapping[str, Any]]) -> dict[str, dict[str, int]]:
    """Keep case frequencies distinct from changes between successive observations."""
    events = normalized_insect_events(events)
    transitions = count_insect_transitions(events)
    return {
        "case_usage": dict(Counter(event.get("case", "unknown") for event in events)),
        "case_transitions": {f"{a}->{b}": n for (a, b), n in transitions.items()},
    }


def _json_safe_report(value: Any) -> Any:
    """Rewrite non-string mapping keys so a report with tuple transitions serializes."""
    if isinstance(value, Mapping):
        safe = {}
        for key, item in value.items():
            if isinstance(key, tuple):
                key = "->".join(str(part) for part in key)
            elif not isinstance(key, str):
                key = str(key)
            safe[key] = _json_safe_report(item)
        return safe
    if isinstance(value, (list, tuple)):
        return [_json_safe_report(item) for item in value]
    return value


class SimulationEffectivenessAnalyzer:
    """
    Comprehensive analyzer for simulation effectiveness and data quality.
    """
    
    def __init__(self, output_dir: Optional[str] = None):
        """
        Initialize the simulation analyzer.
        
        Args:
            output_dir: Directory containing simulation outputs
        """
        self.output_dir = output_dir or get_output_dir()
        # The organized examples keep their loggers under logs/. Older runs
        # place the same logger directories directly in the output folder.
        logs = os.path.join(self.output_dir, "logs")
        organized = os.path.isdir(os.path.join(logs, "insect_simulation_logs"))
        self.logs_dir = logs if organized else self.output_dir
        self.events_file = os.path.join(
            self.logs_dir, "insect_simulation_logs", "simulation_events.json"
        )
        self.assessment_results = {}
        
    def analyze_simulation_data_quality(self) -> Dict[str, Any]:
        """
        Analyze the quality and completeness of simulation data.
        
        Returns:
            Dictionary containing data quality metrics
        """
        quality_metrics = {
            "total_files": 0,
            "status": "unknown",
            "data_completeness": {},
            "data_consistency": {},
            "data_richness": {},
            "issues_found": []
        }
        
        # Check for required files and directories
        required_structure = {
            name: os.path.join(self.logs_dir, name)
            for name in ("insect_simulation_logs", "case_performance_logs", "behavioral_logs")
        }
        viz_dir = "visualizations" if self.logs_dir != self.output_dir else "insect_visualizations"
        required_structure["insect_visualizations"] = os.path.join(self.output_dir, viz_dir)

        for structure, path in required_structure.items():
            if os.path.exists(path):
                quality_metrics["data_completeness"][structure] = "present"
            else:
                quality_metrics["data_completeness"][structure] = "missing"
                quality_metrics["issues_found"].append(f"Missing directory: {structure}")
        
        quality_metrics["total_files"] = sum(
            len(files) for _root, _dirs, files in os.walk(self.output_dir)
        )

        # Analyze simulation events
        if os.path.exists(self.events_file):
            try:
                with open(self.events_file) as f:
                    events_data = [json.loads(line) for line in f]
                
                quality_metrics["data_richness"]["total_events"] = len(events_data)
                quality_metrics["data_richness"]["unique_insects"] = len(set(e.get("insect_id", "") for e in events_data))
                quality_metrics["data_richness"]["event_types"] = list(set(e.get("event_type", "") for e in events_data))
                
                # Check data consistency
                required_fields = ["timestamp", "event_type", "insect_id", "case", "behavioral_state"]
                missing_fields = []
                for event in events_data[:10]:  # Sample first 10 events
                    for field in required_fields:
                        if field not in event:
                            missing_fields.append(field)
                
                if missing_fields:
                    quality_metrics["data_consistency"]["missing_fields"] = list(set(missing_fields))
                    quality_metrics["issues_found"].append(f"Missing fields in events: {missing_fields}")
                else:
                    quality_metrics["data_consistency"]["missing_fields"] = []
                    
            except Exception as e:
                quality_metrics["issues_found"].append(f"Error reading events file: {e}")
        else:
            quality_metrics["issues_found"].append("Simulation events file not found")
        
        # Analyze case performance data (match any dated report file rather than a
        # hard-coded timestamp, which breaks reproducibility across runs)
        case_perf_dir = os.path.join(self.logs_dir, "case_performance_logs")
        case_files = sorted(glob.glob(os.path.join(case_perf_dir, "case_report_*.json")))
        if case_files:
            try:
                with open(case_files[-1]) as f:
                    case_data = json.load(f)
                
                quality_metrics["data_richness"]["case_effectiveness"] = len(case_data.get("case_effectiveness", {}))
                quality_metrics["data_richness"]["context_analysis"] = len(case_data.get("context_analysis", {}))
                
            except Exception as e:
                quality_metrics["issues_found"].append(f"Error reading case performance: {e}")
        
        quality_metrics["status"] = (
            "OK" if not quality_metrics["issues_found"] else "ISSUES_FOUND"
        )
        return quality_metrics
    
    @staticmethod
    def _consecutive_events_per_insect(events_data):
        """Pair each event with the next event logged for the same insect.

        The event log interleaves all insects in one file, so adjacent lines
        usually belong to different insects. A transition is only meaningful
        between two successive events of one ``insect_id``.
        """
        last_event = {}
        pairs = []
        for event in events_data:
            insect_id = event.get("insect_id", "unknown")
            if insect_id in last_event:
                pairs.append((last_event[insect_id], event))
            last_event[insect_id] = event
        return pairs

    def analyze_behavioral_patterns(self) -> Dict[str, Any]:
        """
        Analyze behavioral patterns and state transitions.
        
        Returns:
            Dictionary containing behavioral analysis
        """
        behavioral_analysis = {
            "state_transitions": {},
            "behavioral_diversity": {},
            "pattern_consistency": {},
            "issues": []
        }
        
        if not os.path.exists(self.events_file):
            behavioral_analysis["issues"].append("No simulation events found")
            return behavioral_analysis
        
        try:
            with open(self.events_file) as f:
                events_data = [json.loads(line) for line in f]
            
            # Analyze state transitions
            # Count every consecutive same-insect pair, including self-transitions,
            # so stationary interleaved insects do not look like state changes (#90).
            state_transitions = []
            for current_event, next_event in self._consecutive_events_per_insect(events_data):
                current_state = current_event.get("behavioral_state", "unknown")
                next_state = next_event.get("behavioral_state", "unknown")
                state_transitions.append((current_state, next_state))
            
            transition_counts = Counter(state_transitions)
            behavioral_analysis["state_transitions"] = dict(transition_counts.most_common(10))
            
            # Analyze behavioral diversity
            all_states = [e.get("behavioral_state", "unknown") for e in events_data]
            behavioral_analysis["behavioral_diversity"]["unique_states"] = len(set(all_states))
            behavioral_analysis["behavioral_diversity"]["state_distribution"] = dict(Counter(all_states))
            
            # Check for pattern consistency
            if len(set(all_states)) == 1:
                behavioral_analysis["issues"].append("All insects remain in same behavioral state")
                behavioral_analysis["pattern_consistency"]["warning"] = "Low behavioral diversity"
            else:
                behavioral_analysis["pattern_consistency"]["status"] = "Good behavioral diversity"
                
        except Exception as e:
            behavioral_analysis["issues"].append(f"Error analyzing behavioral patterns: {e}")
        
        return behavioral_analysis
    
    def analyze_case_effectiveness(self) -> Dict[str, Any]:
        """
        Analyze case-based reasoning effectiveness.
        
        Returns:
            Dictionary containing case effectiveness analysis
        """
        case_analysis = {
            "case_usage": {},
            "case_transitions": {},
            "effectiveness_metrics": {},
            "issues": []
        }
        
        if not os.path.exists(self.events_file):
            case_analysis["issues"].append("No simulation events found")
            return case_analysis
        
        try:
            with open(self.events_file) as f:
                events_data = [json.loads(line) for line in f]
            
            # Case transitions pair successive observations of the same insect.
            summary = summarize_cases(events_data)
            case_analysis["case_usage"]["total_cases"] = len(events_data)
            case_analysis["case_usage"]["unique_cases"] = len(summary["case_usage"])
            case_analysis["case_usage"]["case_distribution"] = summary["case_usage"]
            transitions = summary["case_transitions"]
            case_analysis["case_transitions"]["total_transitions"] = sum(transitions.values())
            case_analysis["case_transitions"]["transition_types"] = transitions
            
            # Check for case effectiveness issues
            if not transitions:
                case_analysis["issues"].append("No case transitions observed")
                case_analysis["effectiveness_metrics"]["warning"] = "Static case usage"
            else:
                case_analysis["effectiveness_metrics"]["status"] = "Dynamic case usage observed"
                
        except Exception as e:
            case_analysis["issues"].append(f"Error analyzing case effectiveness: {e}")
        
        return case_analysis
    
    def analyze_visualization_outputs(self) -> Dict[str, Any]:
        """
        Analyze visualization outputs and their quality.
        
        Returns:
            Dictionary containing visualization analysis
        """
        viz_analysis = {
            "visualization_count": 0,
            "visualization_types": {},
            "file_sizes": {},
            "issues": []
        }
        
        # Count visualization files
        png_files = []
        for root, _dirs, files in os.walk(self.output_dir):
            for file in files:
                if file.endswith('.png'):
                    png_files.append(os.path.join(root, file))
        
        viz_analysis["visualization_count"] = len(png_files)
        
        if png_files:
            # Analyze file sizes
            file_sizes = [os.path.getsize(f) for f in png_files]
            viz_analysis["file_sizes"]["total_size_mb"] = sum(file_sizes) / (1024 * 1024)
            viz_analysis["file_sizes"]["average_size_kb"] = np.mean(file_sizes) / 1024
            
            # Categorize visualization types
            viz_types = defaultdict(int)
            for file_path in png_files:
                filename = os.path.basename(file_path)
                if "dashboard" in filename:
                    viz_types["dashboard"] += 1
                elif "case" in filename:
                    viz_types["case_analysis"] += 1
                elif "behavior" in filename:
                    viz_types["behavioral"] += 1
                elif "neural" in filename:
                    viz_types["neural"] += 1
                else:
                    viz_types["other"] += 1
            
            viz_analysis["visualization_types"] = dict(viz_types)
        else:
            viz_analysis["issues"].append("No visualization files found")
        
        return viz_analysis
    
    def generate_comprehensive_report(self) -> Dict[str, Any]:
        """
        Generate a comprehensive simulation effectiveness report.
        
        Returns:
            Complete assessment report
        """
        assessment_timestamp = datetime.now().isoformat()
        report = {
            "assessment_timestamp": assessment_timestamp,
            "timestamp": assessment_timestamp,
            "output_directory": self.output_dir,
            "data_quality": self.analyze_simulation_data_quality(),
            "behavioral_analysis": self.analyze_behavioral_patterns(),
            "case_effectiveness": self.analyze_case_effectiveness(),
            "visualization_analysis": self.analyze_visualization_outputs(),
            "overall_assessment": {},
            "recommendations": []
        }
        
        # Overall assessment
        total_issues = (
            len(report["data_quality"]["issues_found"]) +
            len(report["behavioral_analysis"]["issues"]) +
            len(report["case_effectiveness"]["issues"]) +
            len(report["visualization_analysis"]["issues"])
        )
        
        if total_issues == 0:
            report["overall_assessment"]["status"] = "EXCELLENT"
            report["overall_assessment"]["score"] = 100
        elif total_issues <= 3:
            report["overall_assessment"]["status"] = "GOOD"
            report["overall_assessment"]["score"] = 85
        elif total_issues <= 6:
            report["overall_assessment"]["status"] = "FAIR"
            report["overall_assessment"]["score"] = 70
        else:
            report["overall_assessment"]["status"] = "NEEDS_IMPROVEMENT"
            report["overall_assessment"]["score"] = 50
        
        report["overall_assessment"]["total_issues"] = total_issues
        report["status"] = report["overall_assessment"]["status"]
        report["summary"] = {
            "status": report["overall_assessment"]["status"],
            "score": report["overall_assessment"]["score"],
            "total_issues": total_issues,
        }
        
        # Generate recommendations
        if report["data_quality"]["issues_found"]:
            report["recommendations"].append("Fix data quality issues in simulation logging")
        
        if report["behavioral_analysis"]["issues"]:
            report["recommendations"].append("Improve behavioral state transitions")
        
        if report["case_effectiveness"]["issues"]:
            report["recommendations"].append("Enhance case-based reasoning dynamics")
        
        if report["visualization_analysis"]["issues"]:
            report["recommendations"].append("Ensure all visualization components are generating outputs")
        
        if not report["recommendations"]:
            report["recommendations"].append("Simulation is running effectively - continue monitoring")
        
        return report
    
    def save_assessment_report(self, report: Dict[str, Any], filename: str = None):
        """
        Save the assessment report to file.
        
        Args:
            report: Assessment report to save
            filename: Optional filename for the report
        """
        if filename is None:
            timestamp = datetime.now().strftime("%Y%m%d_%H%M%S")
            filename = f"simulation_assessment_{timestamp}.json"
        
        report_path = os.path.join(self.output_dir, filename)
        os.makedirs(self.output_dir, exist_ok=True)
        with open(report_path, 'w', encoding="utf-8") as f:
            json.dump(_json_safe_report(report), f, indent=2, default=str)
        
        print(f"Assessment report saved to: {report_path}")
        return report_path


def run_comprehensive_assessment():
    """
    Run a comprehensive assessment of the current simulation outputs.
    
    Returns:
        Assessment report
    """
    analyzer = SimulationEffectivenessAnalyzer()
    report = analyzer.generate_comprehensive_report()
    
    # Print summary
    print("\n" + "="*60)
    print("CEREBRUM INSECT SIMULATION EFFECTIVENESS ASSESSMENT")
    print("="*60)
    print(f"Assessment Time: {report['assessment_timestamp']}")
    print(f"Output Directory: {report['output_directory']}")
    print(f"Overall Status: {report['overall_assessment']['status']}")
    print(f"Effectiveness Score: {report['overall_assessment']['score']}/100")
    print(f"Total Issues Found: {report['overall_assessment']['total_issues']}")
    
    print("\nKEY FINDINGS:")
    print("-" * 40)
    
    # Data Quality
    dq = report['data_quality']
    print(f"Data Quality: {len(dq['issues_found'])} issues")
    if dq['data_richness'].get('total_events'):
        print(f"  - Total Events: {dq['data_richness']['total_events']}")
    if dq['data_richness'].get('unique_insects'):
        print(f"  - Unique Insects: {dq['data_richness']['unique_insects']}")
    
    # Behavioral Analysis
    ba = report['behavioral_analysis']
    print(f"Behavioral Analysis: {len(ba['issues'])} issues")
    if ba['behavioral_diversity'].get('unique_states'):
        print(f"  - Unique States: {ba['behavioral_diversity']['unique_states']}")
    
    # Case Effectiveness
    ce = report['case_effectiveness']
    print(f"Case Effectiveness: {len(ce['issues'])} issues")
    if ce['case_usage'].get('unique_cases'):
        print(f"  - Unique Cases: {ce['case_usage']['unique_cases']}")
    
    # Visualizations
    va = report['visualization_analysis']
    print(f"Visualizations: {va['visualization_count']} files generated")
    if va['file_sizes'].get('total_size_mb'):
        print(f"  - Total Size: {va['file_sizes']['total_size_mb']:.2f} MB")
    
    print("\nRECOMMENDATIONS:")
    print("-" * 40)
    for i, rec in enumerate(report['recommendations'], 1):
        print(f"{i}. {rec}")
    
    print("\n" + "="*60)
    
    # Save report
    analyzer.save_assessment_report(report)
    
    return report


if __name__ == "__main__":
    run_comprehensive_assessment()
