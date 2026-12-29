"""
Tests for src/visualization/insect/insect_visualizer.py

Tests VisualizationConfig, InsectVisualizer, InsectSimulationVisualizer
with real matplotlib figures and insect model instances.
"""

import json
from copy import deepcopy

import pytest
import numpy as np
import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt

from src.visualization.insect.insect_visualizer import (
    CaseRelevanceVisualizer,
    VisualizationConfig,
    InsectVisualizer,
    InsectSimulationVisualizer,
)
from src.models.insect.base import InsectModel, BehavioralState, SensoryInput
from src.models.insect.species import HoneybeeModel
from src.visualization.insect.neural_visualizer import (
    BrainActivityVisualizer,
    NeuralStructureVisualizer,
)
from src.core.model import Case


@pytest.fixture
def config():
    return VisualizationConfig(figsize=(6, 4), dpi=50)


@pytest.fixture
def visualizer(config, tmp_path):
    return InsectVisualizer(config=config, output_dir=str(tmp_path))


@pytest.fixture
def insect():
    return InsectModel(species="TestAnt")


class TestVisualizationConfig:
    def test_defaults(self):
        cfg = VisualizationConfig()
        assert cfg.figsize == (12, 8)
        assert cfg.dpi == 100
        assert cfg.save_format == "png"
        assert cfg.animation_fps == 10

    def test_custom(self):
        cfg = VisualizationConfig(figsize=(8, 6), dpi=72, save_format="pdf")
        assert cfg.figsize == (8, 6)
        assert cfg.save_format == "pdf"

    def test_has_color_map(self):
        cfg = VisualizationConfig()
        assert BehavioralState.FORAGING in cfg.behavioral_colors


def test_brain_activity_plots_initialized_species_processors():
    bee = HoneybeeModel()
    bee.process_sensory_input(SensoryInput(visual=np.arange(10), olfactory=np.arange(20)))
    expected = bee.get_neural_activity()
    np.testing.assert_array_equal(expected["optic_lobe"], bee.optic_lobe.get_activity())
    # The visualization metadata holds processed outputs, which can differ
    # from the activity recorded inside a processor.
    bee.neural_structures["optic_lobe"]["activity"].fill(-1.0)
    fig = BrainActivityVisualizer(figsize=(8, 6), dpi=50).visualize_brain_activity(bee)
    try:
        panels = {ax.get_title(): ax for ax in fig.axes if ax.get_visible()}
        assert panels.keys() == expected.keys()
        for name, activity in expected.items():
            np.testing.assert_array_equal(panels[name].lines[0].get_ydata(), activity)
        assert "ventral_nerve_cord" not in vars(bee)
    finally:
        plt.close(fig)


class TestCaseRelevanceVisualizer:
    def test_fresh_bee_has_no_case_observations(self, config, tmp_path):
        bee = HoneybeeModel()
        visualizer = CaseRelevanceVisualizer(config, output_dir=str(tmp_path))
        fig = visualizer.visualize_case_relevance(bee, {})
        try:
            assert not fig.axes[0].patches
            assert any("No recorded confidence" in text.get_text() for text in fig.axes[0].texts)
        finally:
            plt.close(fig)
        assert bee.current_case is Case.NOMINATIVE
        assert bee.performance_metrics["case_transformations"] == 0
        assert bee.get_case_history() == []
        assert bee._case_stack == []
        assert bee.action_history == []

    @pytest.mark.parametrize("move_after_action", [False, True])
    def test_relevance_uses_case_at_action_selection(self, config, tmp_path, move_after_action):
        bee = HoneybeeModel()
        visualizer = CaseRelevanceVisualizer(config, output_dir=str(tmp_path))
        first = bee.select_action({})
        assert first.case is Case.NOMINATIVE
        first.confidence = 0.0  # A caller editing its result must not rewrite the observation.
        assert bee.transform_case(Case.DATIVE)
        bee.select_action({})
        bee.select_action({})
        if move_after_action:
            assert bee.transform_case(Case.GENITIVE)

        current = bee.current_case
        metrics = deepcopy(bee.performance_metrics)
        actions = deepcopy(bee.action_history)
        history = bee.get_case_history()
        stack = bee._case_stack.copy()
        context = {"food_available": True}
        assert visualizer.analyze_case_effectiveness(bee, context) == pytest.approx({
            Case.NOMINATIVE: 0.8, Case.DATIVE: 0.9,
        })
        fig = visualizer.visualize_case_relevance(bee, context)
        try:
            ax = fig.axes[0]
            assert [label.get_text() for label in ax.get_xticklabels()] == ["NOM", "DAT"]
            np.testing.assert_allclose([bar.get_height() for bar in ax.patches], [0.8, 0.9])
            if move_after_action:
                assert any("Insufficient data" in text.get_text() for text in fig.axes[1].texts)
        finally:
            plt.close(fig)
        assert bee.current_case is current
        assert bee.performance_metrics == metrics
        assert bee.get_case_history() == history
        assert bee._case_stack == stack
        assert bee.action_history == actions
        bee.revert()
        assert bee.current_case is stack[-1]


class TestInsectVisualizer:
    def test_init(self, visualizer):
        assert visualizer is not None
        assert visualizer.config is not None

    def test_update_history(self, visualizer, insect):
        visualizer.update_history(insect, timestamp=0.0)
        insect.transform_case(Case.ACCUSATIVE)
        visualizer.update_history(insect, timestamp=1.0)
        assert [entry["case"] for entry in visualizer.case_history] == [
            Case.NOMINATIVE, Case.ACCUSATIVE,
        ]

    def test_history_captures_real_activity_and_position(self, visualizer):
        insect = HoneybeeModel()
        insect.process_sensory_input(SensoryInput(visual=np.arange(10)))
        activity = insect.optic_lobe.get_activity()
        tracker = NeuralStructureVisualizer()
        tracker.track_activity(insect, {"step": 0})
        visualizer.update_history(insect, timestamp=0.0)
        insect.optic_lobe.current_activity.fill(-1.0)
        insect.position += np.ones(3)
        snapshots = [
            tracker.activity_history[0]["neural_activity"],
            visualizer.neural_activity_history[0]["activity"],
        ]
        for snapshot in snapshots:
            np.testing.assert_array_equal(snapshot["optic_lobe"], activity)
            assert "ventral_nerve_cord" not in snapshot
        np.testing.assert_array_equal(visualizer.behavioral_history[0]["position"], np.zeros(3))

    def test_visualize_case_transitions(self, visualizer, insect):
        for t, case in enumerate((Case.DATIVE, Case.NOMINATIVE, Case.DATIVE, Case.GENITIVE)):
            assert insect.transform_case(case)
            visualizer.update_history(insect, timestamp=float(t))
        fig = visualizer.visualize_case_transitions()
        try:
            ax = fig.axes[0]
            assert list(ax.lines[0].get_ydata()) == ["DAT", "NOM", "DAT", "GEN"]
            assert [tick.get_text() for tick in ax.get_yticklabels()] == ["DAT", "NOM", "GEN"]
        finally:
            plt.close(fig)

    def test_visualize_behavioral_patterns(self, visualizer, insect):
        states = (BehavioralState.NAVIGATING, BehavioralState.IDLE, BehavioralState.FORAGING)
        for t, state in enumerate(states):
            insect.update_behavioral_state(state)
            visualizer.update_history(insect, timestamp=float(t))
        fig = visualizer.visualize_behavioral_patterns()
        try:
            ax = fig.axes[0]
            assert list(ax.lines[0].get_ydata()) == [state.value for state in states]
            assert [tick.get_text() for tick in ax.get_yticklabels()] == [
                state.value for state in states
            ]
        finally:
            plt.close(fig)

    def test_visualize_neural_activity(self, visualizer, insect):
        for t in range(5):
            visualizer.update_history(insect, timestamp=float(t))
        fig = visualizer.visualize_neural_activity()
        assert fig is not None
        plt.close("all")

    def test_create_comprehensive_dashboard(self, visualizer, insect):
        for t in range(5):
            visualizer.update_history(insect, timestamp=float(t))
        fig = visualizer.create_comprehensive_dashboard(insect)
        assert fig is not None
        plt.close("all")

    @pytest.mark.parametrize("late_processor", [False, True])
    def test_dashboard_heatmap_aligns_processors_and_observations(self, visualizer, late_processor):
        bee = HoneybeeModel()
        snapshots = []
        for step in range(2):
            bee.process_sensory_input(SensoryInput(
                visual=np.arange(10) * step,
                olfactory=np.arange(5) * step,
                mechanosensory=None if late_processor and step == 0 else np.arange(4) * step,
            ))
            assert bee.transform_case((Case.NOMINATIVE, Case.DATIVE)[step])
            bee.select_action({})
            snapshots.append(bee.get_neural_activity())
            visualizer.update_history(bee, timestamp=float(step))

        assert len(snapshots[0]) == (4 if late_processor else 5)
        fig = visualizer.create_comprehensive_dashboard(bee)
        try:
            fig.canvas.draw()
            panels = {panel.get_title(): panel for panel in fig.axes}
            cases = panels["Action confidence by case"]
            np.testing.assert_allclose([bar.get_height() for bar in cases.patches], [0.8, 0.9])
            ax = panels["Neural Activity Heatmap"]
            data = ax.images[0].get_array()
            assert data.shape == (5, 2)
            names = [label.get_text() for label in ax.get_yticklabels()]
            assert names == sorted(snapshots[-1])
            np.testing.assert_array_equal(ax.get_yticks(), np.arange(5))
            np.testing.assert_array_equal(ax.get_xticks(), [0, 1])
            assert [label.get_text() for label in ax.get_xticklabels()] == ["0", "1"]
            assert ax.get_xlabel() == "Observation index"
            for row, name in enumerate(names):
                for column, snapshot in enumerate(snapshots):
                    if name in snapshot:
                        assert data[row, column] == pytest.approx(np.mean(snapshot[name]))
                    else:
                        assert np.ma.is_masked(data[row, column])
        finally:
            plt.close(fig)

    def test_save_visualization_data(self, visualizer, tmp_path):
        insect = HoneybeeModel()
        insect.select_action({})
        visualizer.update_history(insect, timestamp=1.0)
        assert insect.transform_case(Case.DATIVE)
        insect.update_behavioral_state(BehavioralState.FORAGING)
        insect.position[0] = 2.5
        insect.select_action({})
        visualizer.update_history(insect, timestamp=2.0)

        visualizer.save_visualization_data("test_data.json")
        path = tmp_path / "insect_visualizations" / "test_data.json"
        data = json.loads(path.read_text())
        assert data["case_statistics"] == {"NOM": 1, "DAT": 1}
        assert data["behavioral_statistics"] == {"idle": 1, "foraging": 1}
        assert data["behavioral_history"] == [
            {"state": "idle", "timestamp": 1.0, "position": [0.0, 0.0, 0.0]},
            {"state": "foraging", "timestamp": 2.0, "position": [2.5, 0.0, 0.0]},
        ]
        assert [record["case"] for record in data["case_history"]] == ["NOM", "DAT"]
        for index, (case, behavior) in enumerate(zip(
            data["case_history"], data["behavioral_history"], strict=True,
        )):
            assert case["timestamp"] == behavior["timestamp"]
            assert case["performance"]["current_case"] == case["case"]
            assert case["performance"]["current_behavioral_state"] == behavior["state"]
            assert case["performance"]["total_actions"] == index + 1
            assert case["performance"]["case_transformations"] == index

    def test_save_figure_to_file(self, visualizer, insect, tmp_path):
        for t in range(3):
            visualizer.update_history(insect, timestamp=float(t))
        save_path = str(tmp_path / "transitions.png")
        fig = visualizer.visualize_case_transitions(save_path=save_path)
        assert fig is not None
        plt.close("all")


class TestInsectSimulationVisualizer:
    def test_init(self, config, tmp_path):
        viz = InsectSimulationVisualizer(config=config, output_dir=str(tmp_path))
        assert viz is not None

    def test_visualize_simulation_state(self, config, tmp_path):
        viz = InsectSimulationVisualizer(config=config, output_dir=str(tmp_path))
        insect1 = InsectModel(species="Ant1")
        insect2 = InsectModel(species="Ant2")
        env = {
            "food_sources": [{"position": [1.0, 2.0], "amount": 10.0}],
            "pheromone_trails": [],
        }
        fig = viz.visualize_simulation_state([insect1, insect2], env, timestamp=0.0)
        assert fig is not None
        plt.close("all")
