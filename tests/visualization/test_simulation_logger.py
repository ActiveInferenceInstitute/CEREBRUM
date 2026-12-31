"""
Tests for src/visualization/insect/simulation_logger.py

Tests CaseEncoder, SimulationEvent, CasePerformanceRecord, InsectSimulationLogger,
CasePerformanceLogger, BehavioralLogger — all with real file I/O to tmp directories.
"""

import csv
import json
import os

import numpy as np
import pytest

from src.visualization.insect.simulation_logger import (
    CaseEncoder,
    SimulationEvent,
    CasePerformanceRecord,
    InsectSimulationLogger,
    CasePerformanceLogger,
    BehavioralLogger,
)
from src.analysis.simulation_assessment import SimulationEffectivenessAnalyzer
from src.core.model import Case
from src.models.insect.base import InsectModel, BehavioralState
from src.models.insect.species import AntModel


@pytest.fixture
def insect():
    return InsectModel(species="TestAnt")


@pytest.fixture
def sim_logger(tmp_path):
    return InsectSimulationLogger(output_dir=str(tmp_path), max_history=100)


@pytest.fixture
def case_logger(tmp_path):
    return CasePerformanceLogger(output_dir=str(tmp_path))


@pytest.fixture
def behavior_logger(tmp_path):
    return BehavioralLogger(output_dir=str(tmp_path))


# ─── CaseEncoder ─────────────────────────────────────────────────────

class TestCaseEncoder:
    def test_encodes_case_enum(self):
        result = json.dumps({"case": Case.NOMINATIVE}, cls=CaseEncoder)
        data = json.loads(result)
        assert data["case"] == "NOM"

    def test_encodes_behavioral_state(self):
        result = json.dumps({"state": BehavioralState.FORAGING}, cls=CaseEncoder)
        data = json.loads(result)
        assert isinstance(data["state"], str)

    def test_encodes_numpy_array(self):
        result = json.dumps({"arr": np.array([1, 2, 3])}, cls=CaseEncoder)
        data = json.loads(result)
        assert data["arr"] == [1, 2, 3]

    def test_encodes_numpy_scalar(self):
        result = json.dumps({"val": np.float64(3.14)}, cls=CaseEncoder)
        data = json.loads(result)
        assert abs(data["val"] - 3.14) < 0.001


# ─── SimulationEvent / CasePerformanceRecord ─────────────────────────

class TestDataclasses:
    def test_simulation_event(self):
        event = SimulationEvent(
            timestamp=1.0, event_type="step", insect_id="ant1",
            case=Case.NOMINATIVE, behavioral_state=BehavioralState.FORAGING,
            position=[1.0, 2.0, 0.0], performance={"score": 0.9},
            context={"food_nearby": True},
        )
        assert event.event_type == "step"
        assert event.case == Case.NOMINATIVE

    def test_case_performance_record(self):
        record = CasePerformanceRecord(
            case=Case.ACCUSATIVE, timestamp=2.0,
            performance_metrics={"actions": 10},
            context_factors={"density": 0.5},
            success_rate=0.8, energy_efficiency=0.6, information_gain=0.3,
        )
        assert record.success_rate == 0.8


# ─── InsectSimulationLogger ──────────────────────────────────────────

class TestInsectSimulationLogger:
    def test_init_creates_dirs(self, sim_logger):
        assert os.path.isdir(sim_logger.insect_log_dir)

    def test_log_event(self, sim_logger, insect):
        insect.transform_case(Case.DATIVE)
        insect.position[0] = 2.5
        sim_logger.log_event(insect, "test_event", {"detail": "test"})
        assert len(sim_logger.events) == 1
        assert sim_logger.events[0].case is Case.DATIVE
        assert sim_logger.events[0].insect_id == insect.id
        assert sim_logger.events[0].position == [2.5, 0.0, 0.0]
        assert os.path.exists(sim_logger.event_log_file)

    def test_default_ids_separate_same_species_in_assessment(self, sim_logger):
        first, second = AntModel(), AntModel()
        assert second.transform_case(Case.DATIVE)
        for _ in range(2):
            sim_logger.log_event(first, "step", {})
            sim_logger.log_event(second, "step", {})

        assert [event.insect_id for event in sim_logger.events] == [first.id, second.id] * 2
        analyzer = SimulationEffectivenessAnalyzer(sim_logger.output_dir)
        stationary = analyzer.analyze_case_effectiveness()
        assert stationary["case_usage"]["case_distribution"] == {"NOM": 2, "DAT": 2}
        assert stationary["case_transitions"] == {"total_transitions": 0, "transition_types": {}}

        assert first.transform_case(Case.DATIVE)
        sim_logger.log_event(first, "step", {})
        assert analyzer.analyze_case_effectiveness()["case_transitions"] == {
            "total_transitions": 1, "transition_types": {"NOM->DAT": 1},
        }

    def test_explicit_event_id_overrides_model_id(self, sim_logger, insect):
        sim_logger.log_event(insect, "step", {"insect_id": "worker-17"})
        assert sim_logger.events[0].insect_id == "worker-17"
        with open(sim_logger.event_log_file) as stream:
            assert json.loads(stream.readline())["insect_id"] == "worker-17"

    def test_reused_buffers_preserve_raw_and_exported_attribution(self, tmp_path):
        logger = InsectSimulationLogger(output_dir=str(tmp_path), max_history=1)
        context = {"sensors": {"reading": np.array([0, 7])}}
        metadata = {"annotations": [{"owner": None}]}
        ants = (AntModel(), AntModel())
        for step, ant in enumerate(ants):
            context["insect_id"] = f"ant-{step}"
            context["sensors"]["reading"][0] = step
            metadata["annotations"][0]["owner"] = ant.id
            logger.log_event(ant, "step", context, metadata)
            logger.log_case_performance(ant, context, 0.9, 0.8, 0.5)

        # The caller can reuse both buffers again, even after the final event.
        context["insect_id"] = "unused"
        context["sensors"]["reading"].fill(-1)
        metadata["annotations"].clear()
        with open(logger.event_log_file) as stream:
            raw = [json.loads(line) for line in stream]
        with open(logger.case_log_file, newline="") as stream:
            raw_cases = [json.loads(row["context_factors"]) for row in csv.DictReader(stream)]
        with open(logger.export_data("json")) as stream:
            exported = json.load(stream)
        with open(logger.export_data("csv"), newline="") as stream:
            rows = list(csv.DictReader(stream))

        assert len(logger.events) == 1
        assert len(raw) == len(rows) == len(raw_cases) == 2
        assert exported["events"] == raw
        assert [r["context_factors"] for r in exported["case_performance"]["NOM"]] == raw_cases
        for step, (event, row) in enumerate(zip(raw, rows, strict=True)):
            assert event["insect_id"] == row["insect_id"] == f"ant-{step}"
            assert event["context"] == raw_cases[step] == json.loads(row["context"]) == {
                "insect_id": f"ant-{step}", "sensors": {"reading": [step, 7]},
            }
            assert event["metadata"] == json.loads(row["metadata"]) == {
                "annotations": [{"owner": ants[step].id}],
            }

    def test_log_case_performance(self, sim_logger, insect):
        for step in range(2):
            action = insect.select_action({})
            sim_logger.log_case_performance(
                insect, {"case": action.case, "step": np.int64(step)}, 0.9, 0.8, 0.5
            )
        assert len(sim_logger.case_performance[Case.NOMINATIVE]) == 2
        with open(sim_logger.case_log_file, newline="") as stream:
            rows = list(csv.DictReader(stream))
        assert [row["total_actions"] for row in rows] == ["1", "2"]
        assert [json.loads(row["context_factors"]) for row in rows] == [
            {"case": "NOM", "step": 0}, {"case": "NOM", "step": 1},
        ]

    def test_log_behavioral_pattern(self, sim_logger, insect):
        sim_logger.log_behavioral_pattern(
            insect, "foraging", 5.0, True, 0.3
        )
        assert sim_logger.behavioral_patterns["foraging"][0]["insect_id"] == insect.id
        with open(sim_logger.behavior_log_file, newline="") as stream:
            row, = csv.DictReader(stream)
        assert row["insect_id"] == insect.id
        assert row["case"] == insect.current_case.value

    def test_log_simulation_statistics(self, sim_logger):
        stats = {"counts": {"total_steps": 100}}
        sim_logger.log_simulation_statistics(stats)
        stats["counts"]["total_steps"] = 200
        assert len(sim_logger.simulation_statistics["overall"]) == 1
        with open(sim_logger.statistics_file) as stream:
            raw = json.loads(stream.readline())["statistics"]
        with open(sim_logger.export_data("json")) as stream:
            summary = json.load(stream)["summary"]
        assert summary["simulation_statistics"] == raw == {"counts": {"total_steps": 100}}

    def test_get_simulation_summary(self, sim_logger, insect):
        sim_logger.log_event(insect, "step", {"x": 1})
        sim_logger.log_case_performance(insect, {}, 0.8, 0.7, 0.4)
        sim_logger.log_behavioral_pattern(insect, "exploring", 2.0, True, 0.1)
        sim_logger.log_simulation_statistics({"total_steps": 50})
        summary = sim_logger.get_simulation_summary()
        assert summary["total_events"] == 1
        assert "case_performance" in summary
        assert "behavioral_patterns" in summary

    def test_export_json(self, sim_logger):
        insect = AntModel()
        assert insect.transform_case(Case.DATIVE)
        insect.update_behavioral_state(BehavioralState.FORAGING)
        action = insect.select_action({})
        sim_logger.log_event(insect, action.action_type, {"confidence": action.confidence})
        with open(sim_logger.export_data(format="json")) as stream:
            data = json.load(stream)
        assert data["summary"]["total_events"] == 1
        event, = data["events"]
        assert event["insect_id"] == insect.id
        assert event["case"] == event["performance"]["current_case"] == "DAT"
        assert event["behavioral_state"] == event["performance"]["current_behavioral_state"] == "foraging"
        assert event["performance"]["total_actions"] == 1
        assert event["context"] == {"confidence": 0.9}

    def test_export_csv(self, tmp_path):
        insect = AntModel()
        logger = InsectSimulationLogger(output_dir=str(tmp_path), max_history=1)
        for step, (case, state) in enumerate((
            (Case.NOMINATIVE, BehavioralState.IDLE),
            (Case.DATIVE, BehavioralState.FORAGING),
        )):
            assert insect.transform_case(case)
            insect.update_behavioral_state(state)
            action = insect.select_action({})
            logger.log_event(
                insect, action.action_type,
                {"case": action.case, "input": np.array([step, 2])},
                metadata={"state": state, "step": np.int64(step)},
            )

        with open(logger.export_data(format="csv"), newline="") as stream:
            rows = list(csv.DictReader(stream))
        with open(logger.export_data(format="json")) as stream:
            events = json.load(stream)["events"]
        with open(logger.event_log_file) as stream:
            assert [json.loads(line) for line in stream] == events
        assert len(logger.events) == 1
        assert len(rows) == len(events) == 2
        assert [row["case"] for row in rows] == ["NOM", "DAT"]
        assert [row["behavioral_state"] for row in rows] == ["idle", "foraging"]
        for step, (row, event) in enumerate(zip(rows, events, strict=True)):
            assert row["insect_id"] == event["insect_id"] == insect.id
            assert row["event_type"] == event["event_type"] == insect.action_history[step].action_type
            metrics = json.loads(row["performance_metrics"])
            assert metrics == event["performance"]
            assert metrics["current_case"] == row["case"]
            assert metrics["current_behavioral_state"] == row["behavioral_state"]
            assert metrics["total_actions"] == step + 1
            assert json.loads(row["context"]) == event["context"] == {
                "case": row["case"], "input": [step, 2],
            }
            assert json.loads(row["metadata"]) == event["metadata"] == {
                "state": row["behavioral_state"], "step": step,
            }

    def test_max_history(self, tmp_path):
        insect = InsectModel(species="MaxAnt")
        logger = InsectSimulationLogger(output_dir=str(tmp_path), max_history=5)
        for i in range(10):
            logger.log_event(insect, "step", {"i": i})
        assert len(logger.events) == 5


# ─── CasePerformanceLogger ───────────────────────────────────────────

class TestCasePerformanceLogger:
    def test_init(self, case_logger):
        assert os.path.isdir(case_logger.case_log_dir)

    def test_log_case_metrics(self, case_logger):
        case_logger.log_case_metrics(
            Case.NOMINATIVE, {"accuracy": 0.95}, {"env": "dense"}, 10.0
        )
        assert len(case_logger.case_metrics[Case.NOMINATIVE]) == 1

    def test_metrics_and_context_are_recorded_at_submission(self, case_logger):
        metrics = {"confidence": 0.75}
        context = {"sensors": {"reading": [2]}}
        case_logger.log_case_metrics(Case.DATIVE, metrics, context, 1.0)
        metrics["confidence"] = 0.25
        context["sensors"]["reading"].clear()
        assert case_logger.case_metrics[Case.DATIVE][0]["context"] == {"sensors": {"reading": [2]}}
        assert case_logger.context_analysis["sensors"][0]["factor_value"] == {"reading": [2]}
        with open(case_logger.export_case_report()) as stream:
            assert json.load(stream)["case_effectiveness"]["DAT"]["avg_performance"] == 0.75

    def test_effectiveness_report_empty(self, case_logger):
        report = case_logger.get_case_effectiveness_report()
        assert report["case_effectiveness"] == {}

    def test_effectiveness_report_with_data(self, case_logger):
        for _ in range(3):
            case_logger.log_case_metrics(
                Case.NOMINATIVE, {"accuracy": 0.9, "speed": 0.8}, {"density": 0.5}, 5.0
            )
        report = case_logger.get_case_effectiveness_report()
        assert "NOM" in report["case_effectiveness"]
        assert report["case_effectiveness"]["NOM"]["total_usage"] == 3

    def test_export_json(self, case_logger):
        case_logger.log_case_metrics(Case.DATIVE, {"score": 0.7}, {}, 3.0)
        path = case_logger.export_case_report(format="json")
        assert os.path.exists(path)

    def test_export_csv(self, case_logger):
        case_logger.log_case_metrics(Case.DATIVE, {"score": 0.7}, {}, 3.0)
        path = case_logger.export_case_report(format="csv")
        assert os.path.exists(path)


# ─── BehavioralLogger ────────────────────────────────────────────────

class TestBehavioralLogger:
    def test_init(self, behavior_logger):
        assert os.path.isdir(behavior_logger.behavior_log_dir)

    def test_log_behavior_sequence(self, behavior_logger, insect):
        behavior_logger.log_behavior_sequence(
            insect,
            ["explore", "forage", "return"],
            [{"food": False}, {"food": True}, {"food": True}],
            15.0,
        )
        assert len(behavior_logger.behavior_sequences) == 1
        assert len(behavior_logger.behavior_transitions) == 2
        sequence = behavior_logger.behavior_sequences["explore->forage->return"][0]
        assert sequence["insect_id"] == insect.id
        for transitions in behavior_logger.behavior_transitions.values():
            assert transitions[0]["insect_id"] == insect.id

    def test_log_behavior_context(self, behavior_logger):
        behavior_logger.log_behavior_context("foraging", {"density": 0.5}, True, 3.0)
        behavior_logger.log_behavior_context("foraging", {"density": 0.8}, False, 2.0)
        assert len(behavior_logger.behavior_contexts["foraging"]) == 2

    def test_context_reuse_preserves_behavior_history_and_report(self, behavior_logger, insect):
        sequence = ["explore", "forage"]
        context = {"density": [0.25]}
        behavior_logger.log_behavior_sequence(insect, sequence, [context, {}], 2.0)
        behavior_logger.log_behavior_context("explore", context, True, 1.0)
        context["density"][0] = 0.75
        sequence.clear()
        recorded = behavior_logger.behavior_sequences["explore->forage"][0]
        assert recorded["behavior_sequence"] == ["explore", "forage"]
        assert recorded["context_sequence"][0] == {"density": [0.25]}
        transition = behavior_logger.behavior_transitions["explore->forage"][0]
        assert transition["context"] == {"density": [0.25]}
        with open(behavior_logger.export_behavioral_report()) as stream:
            report = json.load(stream)["context_effectiveness"]["explore"]
        assert report["context_analysis"]["density"]["avg_value"] == 0.25

    def test_behavioral_analysis_empty(self, behavior_logger):
        analysis = behavior_logger.get_behavioral_analysis()
        assert analysis["behavior_sequences"] == {}

    def test_constant_outcomes_do_not_divide_by_zero(self, behavior_logger):
        for step in range(3):
            behavior_logger.log_behavior_context("idle", {"step": step}, True, 1.0)
        with np.errstate(invalid="raise", divide="raise"):
            result = behavior_logger.get_behavioral_analysis()
        factors = result["context_effectiveness"]["idle"]["context_analysis"]
        assert factors["step"]["correlation_with_success"] == 0.0

    def test_behavioral_analysis_with_data(self, behavior_logger, insect):
        behavior_logger.log_behavior_sequence(
            insect, ["explore", "forage"], [{"x": 1}, {"x": 2}], 10.0
        )
        behavior_logger.log_behavior_context("explore", {"density": 0.5}, True, 5.0)
        behavior_logger.log_behavior_context("explore", {"density": 0.3}, False, 4.0)
        analysis = behavior_logger.get_behavioral_analysis()
        assert len(analysis["behavior_sequences"]) >= 1
        assert "explore" in analysis["context_effectiveness"]

    def test_export_json(self, behavior_logger, insect):
        behavior_logger.log_behavior_sequence(
            insect, ["a", "b"], [{}, {}], 5.0
        )
        path = behavior_logger.export_behavioral_report(format="json")
        assert os.path.exists(path)

    def test_export_csv(self, behavior_logger, insect):
        behavior_logger.log_behavior_sequence(
            insect, ["a", "b"], [{}, {}], 5.0
        )
        path = behavior_logger.export_behavioral_report(format="csv")
        assert os.path.exists(path)
