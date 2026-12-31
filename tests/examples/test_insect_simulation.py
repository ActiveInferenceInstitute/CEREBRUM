"""Offline regression checks for the insect examples and their saved results."""

import json
from copy import deepcopy
from pathlib import Path

import matplotlib.pyplot as plt
import numpy as np
import pytest

from src.analysis.simulation_assessment import SimulationEffectivenessAnalyzer, summarize_cases
from src.core.model import Case
from src.examples.comprehensive_insect_simulation import _save_dashboard, _save_environment
from src.examples.insect_visualization_example import (
    _run_case_trial,
    _simulate_individual,
    create_sample_environment,
    run_insect_simulation,
)
from src.examples.simplified_insect_simulation import run_simplified_simulation
from src.models.insect.base import BehavioralState, SensoryInput
from src.models.insect.species import AntModel, FruitFlyModel, HoneybeeModel
from src.utils.output_organizer import SimulationOutputOrganizer
from src.visualization.insect import (
    BehavioralLogger,
    BehaviorPatternVisualizer,
    CaseEffectivenessVisualizer,
    CasePerformanceLogger,
    CaseTransitionVisualizer,
    ComprehensiveVisualizer,
    InsectCaseVisualizer,
    InsectSimulationLogger,
)
from src.visualization.insect.report_generator import ComprehensiveReportGenerator
from src.visualization.insect.simulation_logger import CaseEncoder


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
    # Same-insect pairs are self-transitions; no pair crosses between the two ants.
    assert analyzer.analyze_behavioral_patterns()["state_transitions"] == {
        ("idle", "idle"): 1,
        ("foraging", "foraging"): 1,
    }
    stationary = analyzer.analyze_case_effectiveness()
    assert stationary["case_transitions"]["total_transitions"] == 0
    assert "No case transitions observed" in stationary["issues"]
    fig = cases.visualize_case_effectiveness(first, {})
    try:
        assert [tick.get_text() for tick in fig.axes[0].get_xticklabels()] == ["NOM"]
        assert [bar.get_height() for bar in fig.axes[0].patches] == pytest.approx([0.8])
        assert "Insufficient data" in fig.axes[2].texts[0].get_text()
        np.testing.assert_array_equal(fig.axes[3].images[0].get_array(), np.zeros((1, 1)))
    finally:
        plt.close(fig)
    cohort = cases.visualize_case_distribution()
    try:
        assert "Cohort" in cohort.axes[0].get_title()
        assert [bar.get_height() for bar in cohort.axes[0].patches] == [2, 2]
        assert "Cohort" in cohort.axes[2].get_title()
        assert [bar.get_height() for bar in cohort.axes[2].patches] == pytest.approx([0.8, 0.9])
        np.testing.assert_array_equal(cohort.axes[3].images[0].get_array(), np.zeros((2, 2)))
    finally:
        plt.close(cohort)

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


def test_individual_case_comparison_requires_its_own_baseline():
    first, second = AntModel(), AntModel()
    cases = InsectCaseVisualizer()
    behaviors = BehaviorPatternVisualizer()

    def observe(insect, label, case, step):
        assert insect.transform_case(case)
        action = insect.select_action({"step": step})
        cases.track_case_usage(insect, {"insect_id": label, "confidence": action.confidence})
        behaviors.track_behavior(insect, {
            "insect_id": label, "step": step, "processed_data": {"confidence": action.confidence},
        })

    observe(first, "worker-1", Case.NOMINATIVE, 0)
    second.update_behavioral_state(BehavioralState.FORAGING)
    observe(second, "worker-2", Case.GENITIVE, 0)
    observe(first, "worker-1", Case.DATIVE, 1)
    # Even a reused display label cannot change the model that took the action.
    observe(second, "worker-1", Case.ACCUSATIVE, 1)
    assert first.transform_case(Case.GENITIVE)  # Only the other ant has a GEN observation.
    fig = cases.visualize_case_effectiveness(first, {"insect_id": "worker-1"})
    try:
        assert [tick.get_text() for tick in fig.axes[0].get_xticklabels()] == ["NOM", "DAT"]
        assert "Insufficient data" in fig.axes[2].texts[0].get_text()
        np.testing.assert_array_equal(fig.axes[3].images[0].get_array(), [[0, 1], [0, 0]])
    finally:
        plt.close(fig)

    # A valid comparison survives a display label omitted by the caller.
    assert first.transform_case(Case.NOMINATIVE)
    fig = cases.visualize_case_effectiveness(first, {})
    try:
        recommendation = fig.axes[2].texts[0].get_text()
        assert "Recommended: DAT" in recommendation
        assert "Potential Improvement: 0.10" in recommendation
    finally:
        plt.close(fig)

    fig, axes = plt.subplots(2, 3)
    try:
        ComprehensiveVisualizer.draw_insect_dashboard(axes, first, cases, behaviors)
        assert [tick.get_text() for tick in axes[0, 0].get_xticklabels()] == ["NOM", "DAT"]
        assert [bar.get_height() for bar in axes[0, 0].patches] == [1, 1]
        assert [bar.get_height() for bar in axes[1, 1].patches] == pytest.approx([0.8, 0.9])
        assert list(axes[0, 1].lines[0].get_ydata()) == ["idle", "idle"]
        assert [bar.get_height() for bar in axes[1, 2].patches] == pytest.approx([0.85])
    finally:
        plt.close(fig)


@pytest.fixture
def seeded_simulation():
    state = np.random.get_state()
    np.random.seed(42)
    try:
        yield
    finally:
        np.random.set_state(state)


def test_reports_group_live_and_serialized_observations_together(tmp_path, seeded_simulation):
    environment = create_sample_environment()
    first, second = AntModel(), AntModel()

    def change_after_first_action(event):
        if event["step"] == 0:
            assert first.transform_case(Case.LOCATIVE)

    moving = run_insect_simulation(first, environment, steps=3, on_step=change_after_first_action)
    stationary = run_insect_simulation(second, environment, steps=3)
    live = [event for pair in zip(moving, stationary, strict=True) for event in pair]
    saved = json.loads(json.dumps(live, cls=CaseEncoder))
    mixed = [live[0], saved[1], saved[2], live[3], live[4], saved[5]]
    expected = {"case_usage": {"NOM": 4, "LOC": 2}, "case_transitions": {"NOM->LOC": 1}}
    generator = ComprehensiveReportGenerator(str(tmp_path))

    def reports_for(events):
        assert summarize_cases(events) == expected
        paths = generator.generate_all_reports({"events": events})
        markdown = Path(paths["case_analysis"]).with_suffix(".md").read_text()
        assert "**NOM->LOC**: 1" in markdown
        assert "Case." not in markdown
        return {name: json.loads(Path(path).read_text()) for name, path in paths.items()}

    reports = reports_for(mixed)
    assert reports == reports_for(live) == reports_for(saved)
    cases = reports["case_analysis"]
    assert cases["case_distribution"] == expected["case_usage"]
    assert reports["comprehensive"]["case_summary"] == expected["case_usage"]
    assert cases["case_transitions"] == expected["case_transitions"]
    assert {case: data["usage_count"] for case, data in cases["case_effectiveness"].items()} == {
        "NOM": 4, "LOC": 2,
    }

    states = {"idle": 4, "navigating": 2}
    assert reports["comprehensive"]["behavioral_summary"] == states
    assert reports["behavioral"]["behavioral_states"] == states
    rates = reports["behavioral"]["behavior_success_rates"]
    assert {name: data["count"] for name, data in rates.items()} == states
    swarm = reports["swarm_analysis"]
    assert swarm["collective_behavior"]["unique_behavioral_states"] == 2
    assert swarm["swarm_coordination"]["step_0"]["behavioral_synchronization"] == 1.0
    assert live[0]["case"] is Case.NOMINATIVE
    assert live[4]["behavioral_state"] is BehavioralState.NAVIGATING


def _read_reports(tmp_path, data):
    paths = ComprehensiveReportGenerator(str(tmp_path)).generate_all_reports(data)
    return {name: json.loads(Path(path).read_text()) for name, path in paths.items()}


def test_individual_demo_records_each_live_step_once(tmp_path, seeded_simulation):
    environment = create_sample_environment()
    logs = InsectSimulationLogger(output_dir=str(tmp_path))
    cases = CasePerformanceLogger(output_dir=str(tmp_path))
    behaviors = BehavioralLogger(output_dir=str(tmp_path))
    steps = 16  # Cross the demo's first scheduled case change.
    histories = []
    observations = []
    for model in (HoneybeeModel, AntModel, FruitFlyModel):
        insect = model()
        viz, timeline = _simulate_individual(
            insect, environment, logs, cases, behaviors, steps=steps
        )
        histories.append(viz)
        events = [event for event in logs.events if event.insect_id == insect.id]
        assert len(events) == len(viz.case_history) == len(viz.behavioral_history) == steps
        assert len(viz.neural_activity_history) == len(timeline.behavior_history) == steps
        assert events[0].case is Case.NOMINATIVE
        assert events[-1].case is not events[0].case
        assert events[-1].performance["case_transformations"] == 1
        for step, (event, action, case, state, neural, behavior) in enumerate(zip(
            events, insect.action_history, viz.case_history, viz.behavioral_history,
            viz.neural_activity_history, timeline.behavior_history, strict=True,
        )):
            assert event.context["step"] == behavior["step"] == step
            assert case["timestamp"] == state["timestamp"] == neural["timestamp"] == action.timestamp
            assert case["case"] is event.case is behavior["case"] is action.case
            assert state["state"] is event.behavioral_state is behavior["behavioral_state"]
            assert behavior["action_type"] == event.event_type == action.action_type
            assert behavior["confidence"] == event.context["confidence"] == action.confidence
            observations.append({
                "step": step,
                "insect_id": insect.id,
                "case": action.case,
                "behavioral_state": event.behavioral_state,
                "processed_data": {"confidence": action.confidence},
            })
            assert case["performance"] == event.performance
            assert event.performance["total_actions"] == step + 1
            np.testing.assert_array_equal(state["position"], event.position)
            np.testing.assert_array_equal(behavior["position"], event.position)

        # Reprocess the first input independently to verify the first live neural sample.
        optic = deepcopy(insect.optic_lobe)
        visual = insect.sensory_history[0].visual
        optic.process_input(np.pad(visual, (0, optic.input_dim - visual.size)))
        first = viz.neural_activity_history[0]["activity"]["optic_lobe"]
        last = viz.neural_activity_history[-1]["activity"]["optic_lobe"]
        np.testing.assert_allclose(first, optic.get_activity())
        np.testing.assert_array_equal(last, insect.optic_lobe.get_activity())
        assert not np.array_equal(first, last)
        assert events[0].position != events[-1].position

    assert len({id(viz) for viz in histories}) == 3
    assert [len(viz.case_history) for viz in histories] == [steps] * 3
    assert len(logs.events) == 3 * steps
    assert sum(map(len, cases.case_metrics.values())) == 3 * steps
    assert sum(map(len, behaviors.behavior_contexts.values())) == 3 * steps
    with open(logs.export_data("json")) as stream:
        exported = json.load(stream)
    assert exported["summary"]["total_events"] == 3 * steps
    for record, event in zip(exported["events"], logs.events, strict=True):
        assert record["insect_id"] == event.insect_id
        assert record["case"] == event.case.value
        assert record["performance"]["total_actions"] == event.context["step"] + 1
        assert record["position"] == event.position

    # Replay the actual cohort export, including the logger's nested step and confidence.
    before = deepcopy(exported)
    reports = _read_reports(tmp_path / "logged", exported)
    assert exported == before
    assert reports == _read_reports(tmp_path / "live", {"events": observations})
    assert reports["performance"]["average_confidence"] == pytest.approx(
        np.mean([event["context"]["confidence"] for event in exported["events"]])
    )
    assert reports["swarm_analysis"]["swarm_coordination"]["step_0"]["total_insects_active"] == 3


def test_simplified_case_performance_matches_action_confidence(tmp_path, monkeypatch, seeded_simulation):
    monkeypatch.setattr("src.utils.output_organizer.get_output_dir", lambda: str(tmp_path))
    run = Path(run_simplified_simulation())
    raw = json.loads((run / "reports/raw_simulation/simulation_data.json").read_text())
    log = run / "logs/insect_simulation_logs/simulation_events.json"
    logged = [json.loads(line) for line in log.read_text().splitlines()]
    assert len(logged) == len(raw["events"]) > 0
    reports = _read_reports(tmp_path / "logged", {"events": logged})
    assert reports == _read_reports(tmp_path / "raw", raw)

    by_case = {}
    for event in raw["events"]:
        by_case.setdefault(event["case"], []).append(event["processed_data"]["confidence"])
    path = run / "reports/case_effectiveness/case_effectiveness_report.json"
    report = json.loads(path.read_text())
    effectiveness = report["case_effectiveness"]
    assert effectiveness.keys() == by_case.keys()
    for case, confidences in by_case.items():
        assert effectiveness[case]["total_usage"] == len(confidences)
        assert effectiveness[case]["avg_performance"] == pytest.approx(np.mean(confidences))
    assert report["context_analysis"]["step"]["avg_performance"] == pytest.approx(
        reports["performance"]["average_confidence"]
    )


def test_case_trials_do_not_sum_or_reuse_lifetime_action_counts(seeded_simulation):
    insect = HoneybeeModel()
    environment = create_sample_environment()
    cases = InsectCaseVisualizer()
    transitions = CaseTransitionVisualizer()
    effectiveness = CaseEffectivenessVisualizer()
    context = {"food_available": False, "threat_level": 0.8, "energy_level": 0.3}
    for case in (Case.NOMINATIVE, Case.DATIVE):
        count = _run_case_trial(
            insect, environment, case, context, cases, transitions, effectiveness
        )
        assert count == 20
        trial, = effectiveness.effectiveness_data[case]
        assert trial["performance"] == {"total_actions": 20}
        assert trial["context"] == context
        observations = list(cases.case_history)[-20:]
        assert len(observations) == 20
        for step, entry in enumerate(observations):
            assert entry["case"] is case
            assert entry["context"]["step"] == step
            assert all(entry["context"][key] == value for key, value in context.items())
            assert entry["context"]["confidence"] == insect.action_history[-20 + step].confidence

    assert insect.performance_metrics["total_actions"] == 40
    assert [action.case for action in insect.action_history] == (
        [Case.NOMINATIVE] * 20 + [Case.DATIVE] * 20
    )
    # A shorter repeat starts a fresh count and does not create a transition.
    count = _run_case_trial(
        insect, environment, Case.DATIVE, context, cases, transitions, effectiveness, steps=3
    )
    assert count == 3
    assert [entry["performance"]["total_actions"]
            for entry in effectiveness.effectiveness_data[Case.DATIVE]] == [20, 3]
    change, = transitions.transition_history
    assert (change["from_case"], change["to_case"]) == (Case.NOMINATIVE, Case.DATIVE)
    assert change["success"]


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
