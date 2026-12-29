"""Offline regression checks for the insect examples and their saved results."""

import json
from pathlib import Path

import matplotlib.pyplot as plt
import numpy as np
import pytest

from src.analysis.simulation_assessment import SimulationEffectivenessAnalyzer, summarize_cases
from src.core.model import Case
from src.examples.comprehensive_insect_simulation import _save_dashboard, _save_environment
from src.models.insect.base import BehavioralState, SensoryInput
from src.models.insect.species import AntModel, HoneybeeModel
from src.utils.output_organizer import SimulationOutputOrganizer
from src.visualization.insect import (
    BehaviorPatternVisualizer,
    ComprehensiveVisualizer,
    InsectCaseVisualizer,
    InsectSimulationLogger,
)
from src.visualization.insect.report_generator import ComprehensiveReportGenerator


@pytest.fixture
def organizer(tmp_path, monkeypatch):
    monkeypatch.setattr("src.utils.output_organizer.get_output_dir", lambda: str(tmp_path))
    return SimulationOutputOrganizer("insect_example")


def test_interleaved_insects_do_not_create_transitions(organizer):
    first, second = AntModel(), AntModel()
    assert second.transform_case(Case.DATIVE)
    second.update_behavioral_state(BehavioralState.FORAGING)
    logger = InsectSimulationLogger(output_dir=organizer.get_logs_path())
    analyzer = SimulationEffectivenessAnalyzer(organizer.get_simulation_path())
    cases = InsectCaseVisualizer()
    events = []

    def record_step():
        for name, insect in (("ant_1", first), ("ant_2", second)):
            event = {
                "insect_id": name,
                "case": insect.current_case.value,
                "behavioral_state": insect.behavioral_state.value,
                "processed_data": {"confidence": insect.select_action({}).confidence},
            }
            events.append(event)
            cases.track_case_usage(insect, {"confidence": event["processed_data"]["confidence"]})
            logger.log_event(insect, "simulation_step", event)

    record_step()
    record_step()
    assert summarize_cases(events) == {"case_usage": {"NOM": 2, "DAT": 2}, "case_transitions": {}}
    assert analyzer.analyze_behavioral_patterns()["state_transitions"] == {}
    stationary = analyzer.analyze_case_effectiveness()
    assert stationary["case_transitions"]["total_transitions"] == 0
    assert "No case transitions observed" in stationary["issues"]
    fig = cases.visualize_case_effectiveness(first, {})
    try:
        np.testing.assert_array_equal(fig.axes[3].images[0].get_array(), np.zeros((2, 2)))
    finally:
        plt.close(fig)

    for case in (Case.DATIVE, Case.NOMINATIVE, Case.DATIVE):
        assert first.transform_case(case)
        record_step()
    expected = {"NOM->DAT": 2, "DAT->NOM": 1}
    assert summarize_cases(events)["case_transitions"] == expected
    fig = cases.visualize_case_distribution()
    try:
        first_line, second_line = fig.axes[1].lines
        assert list(first_line.get_ydata()) == ["NOM", "NOM", "DAT", "NOM", "DAT"]
        assert list(second_line.get_ydata()) == ["DAT"] * 5
        assert [bar.get_height() for bar in fig.axes[3].patches] == [2, 1]
    finally:
        plt.close(fig)
    assessment = analyzer.generate_comprehensive_report()
    assert assessment["case_effectiveness"]["case_transitions"] == {
        "total_transitions": 3, "transition_types": expected,
    }
    assert assessment["data_quality"]["data_richness"]["unique_insects"] == 2
    analyzer.save_assessment_report(assessment)
    reports = ComprehensiveReportGenerator(organizer.get_simulation_path())
    path = Path(reports.generate_case_analysis_report({"events": events}))
    report = json.loads(path.read_text())
    assert report["case_transitions"] == expected
    assert report["case_distribution"] == {"NOM": 3, "DAT": 7}
    assert "**Case Transitions**: 3" in path.with_suffix(".md").read_text()


def test_environment_snapshot_preserves_all_positions_across_steps(organizer):
    names = ("Honeybee", "Ant", "Fruit_Fly")
    for step in range(2):
        positions = {name: [step, i, 0] for i, name in enumerate(names)}
        _save_environment(organizer, step, positions)
    directory = Path(organizer.get_data_path()) / "environment_states"
    assert len(list(directory.glob("*.json"))) == 2
    for step in range(2):
        record = json.loads((directory / f"environment_step_{step:03d}.json").read_text())
        assert record["step"] == step
        assert record["insect_positions"] == {name: [step, i, 0] for i, name in enumerate(names)}
        assert record["social_context"]["nearby_insects"] == 2


def test_step_25_dashboard_uses_measured_activity_without_changing_case(organizer):
    bee = HoneybeeModel()
    cases, behavior = InsectCaseVisualizer(), BehaviorPatternVisualizer()
    for step in range(26):
        if step == 21:
            assert bee.transform_case(Case.DATIVE)
        sensory = bee.process_sensory_input(SensoryInput(
            visual=np.arange(10), olfactory=np.arange(5),
            pheromonal=np.arange(3), mechanosensory=np.arange(4),
        ))
        action = bee.select_action({"step": step, "sensory_data": sensory})
        cases.track_case_usage(bee, {"step": step, "confidence": action.confidence})
        behavior.track_behavior(bee, {"step": step, "processed_data": {"confidence": action.confidence}})

    before = bee.get_case_history()
    activity = bee.get_neural_activity()
    existing = plt.get_fignums()
    fig, axes = plt.subplots(2, 3, figsize=(10, 6))
    try:
        ComprehensiveVisualizer.draw_insect_dashboard(axes, bee, cases, behavior)
        fig.canvas.draw()
        assert all(ax.figure is fig and ax.has_data() for ax in axes.flat)
        assert [bar.get_height() for bar in axes[0, 0].patches] == [21, 5]
        np.testing.assert_array_equal(axes[0, 1].lines[0].get_xdata(), np.arange(26))
        np.testing.assert_array_equal(axes[0, 2].lines[0].get_ydata(), activity["optic_lobe"])
        lines = {line.get_label(): line.get_ydata() for line in axes[1, 0].lines}
        assert lines.keys() == activity.keys()
        for name, values in activity.items():
            np.testing.assert_array_equal(lines[name], values)
        np.testing.assert_allclose([bar.get_height() for bar in axes[1, 1].patches], [0.8, 0.9])
    finally:
        plt.close(fig)

    output = Path(_save_dashboard(organizer, 25, "Honeybee", bee, cases, behavior))
    assert output.name == "honeybee_dashboard_step_025.png"
    assert output.read_bytes().startswith(b"\x89PNG")
    standalone = cases.visualize_case_effectiveness(bee, {"step": 25})
    try:
        assert standalone.axes[3].images[0].get_array().sum() == 1
    finally:
        plt.close(standalone)
    assert bee.get_case_history() == before
    assert bee.current_case is Case.DATIVE
    assert bee.performance_metrics["case_transformations"] == 1
    assert bee.performance_metrics["total_actions"] == 26
    assert plt.get_fignums() == existing
