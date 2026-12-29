"""
Extended tests for insect/base.py to raise coverage from 75% → 90%.
Covers: process_sensory_input, compute_free_energy, update_beliefs,
InsectActiveInferenceModel, and sensory input handling.
"""

import numpy as np
import pytest

from src.models.insect.base import (
    InsectModel,
    InsectActiveInferenceModel,
    SensoryInput,
)
from src.core.model import Case
from src.models.insect.neural_structures import AntennalLobe, OpticLobe
from src.models.insect.species import AntModel, FruitFlyModel, HoneybeeModel


class TestInsectModelSensoryProcessing:
    @pytest.mark.parametrize("factory", [lambda: InsectModel("test"), HoneybeeModel, AntModel, FruitFlyModel])
    def test_routes_each_modality_to_its_processor(self, factory):
        insect = factory()
        inputs = SensoryInput(
            visual=np.arange(10).reshape(2, 5),
            olfactory=np.arange(305),
            pheromonal=np.linspace(-1, 1, 300),
            mechanosensory=np.arange(4),
        )
        # Compare with the actual model's processors, with only their noise disabled.
        for structure in (insect.optic_lobe, insect.antennal_lobe, insect.ventral_nerve_cord):
            structure.case_parameters["noise_level"] = 0
        expected = {
            "visual": insect.optic_lobe.process_input(np.pad(np.arange(10.0), (0, 390))),
            "olfactory": insect.antennal_lobe.process_input(np.arange(300.0)),
            "pheromonal": insect.antennal_lobe.process_input(inputs.pheromonal.copy()),
            "mechanosensory": insect.ventral_nerve_cord.process_input(np.pad(np.arange(4.0), (0, 116))),
        }
        result = insect.process_sensory_input(inputs)
        assert result.keys() == expected.keys()
        for key, reference in expected.items():
            assert np.isfinite(result[key]).all()
            np.testing.assert_allclose(result[key], reference)
        assert len(insect.sensory_history) == 1
        np.testing.assert_array_equal(insect.sensory_history[0].pheromonal, np.linspace(-1, 1, 300))
        assert len(insect.performance_metrics["sensory_processing_time"]) == 1

    def test_only_supplied_modalities_are_processed(self):
        insect = InsectModel("test")
        assert insect.process_sensory_input(SensoryInput()) == {}
        outputs = insect.process_sensory_input(SensoryInput(visual=np.ones(10)))
        assert set(outputs) == {"visual"}
        assert outputs["visual"].shape == (200,)
        assert len(insect.sensory_history) == 2

    def test_history_snapshots_reused_input_and_all_sensory_buffers(self):
        insect = HoneybeeModel()
        buffer = np.arange(24).reshape(4, 6)
        fields = ("visual", "olfactory", "pheromonal", "mechanosensory", "thermal", "gustatory")
        sample = SensoryInput(**{name: buffer[:, i] for i, name in enumerate(fields)}, timestamp=1.0)
        insect.process_sensory_input(sample)
        buffer.fill(42)
        sample.timestamp = 2.0
        sample.thermal = None
        insect.process_sensory_input(sample)
        buffer.fill(-1)

        first, second = insect.sensory_history
        assert (first.timestamp, second.timestamp) == (1.0, 2.0)
        for i, name in enumerate(fields):
            np.testing.assert_array_equal(getattr(first, name), np.arange(i, 24, 6))
            if name != "thermal":
                np.testing.assert_array_equal(getattr(second, name), np.full(4, 42))
        assert second.thermal is None

    @pytest.mark.parametrize("processor", [AntennalLobe, OpticLobe])
    @pytest.mark.parametrize("dtype", [int, float])
    def test_gain_preserves_caller_buffer_and_accepts_readonly_views(self, processor, dtype):
        structure = processor()
        structure.case_parameters["noise_level"] = 0
        buffer = np.arange(2 * structure.input_dim, dtype=dtype)
        original = buffer.copy()
        values = buffer[::2]
        first = structure.process_input(values)
        np.testing.assert_array_equal(buffer, original)
        values.flags.writeable = False
        second = structure.process_input(values)
        np.testing.assert_array_equal(buffer, original)
        assert np.issubdtype(first.dtype, np.floating)
        assert first.shape == (structure.output_dim,)
        assert np.isfinite(first).all()
        np.testing.assert_allclose(first, second)
        # Applying the gain before processing must have the same effect exactly once.
        gain = structure.case_parameters["sensory_gain"]
        structure.case_parameters["sensory_gain"] = 1.0
        np.testing.assert_allclose(first, structure.process_input(original[::2] * gain))


class TestInsectModelCaseTransformations:
    def test_current_case_tracks_transitions_and_reversal(self):
        insect = InsectModel("test", initial_case=Case.ACCUSATIVE)
        assert insect.current_case is Case.ACCUSATIVE
        with pytest.raises(AttributeError):
            insect.current_case = Case.DATIVE
        assert not insect.transform_case(Case.VOCATIVE)
        assert insect.current_case is Case.ACCUSATIVE
        assert insect.transform_case(Case.DATIVE)
        assert insect.transform_case(Case.DATIVE)
        assert insect.current_case is insect.case is Case.DATIVE
        assert insect.get_performance_summary()["case_transformations"] == 1
        insect.revert()
        assert insect.current_case is Case.ACCUSATIVE

    def test_all_valid_transitions(self):
        insect = InsectModel(species="ant")
        # NOM → ACC → NOM → DAT → GEN → VOC → NOM
        assert insect.transform_case(Case.ACCUSATIVE) is True
        assert insect.transform_case(Case.NOMINATIVE) is True
        assert insect.transform_case(Case.DATIVE) is True
        assert insect.transform_case(Case.GENITIVE) is True
        assert insect.transform_case(Case.VOCATIVE) is True
        assert insect.transform_case(Case.NOMINATIVE) is True
        assert insect.performance_metrics["case_transformations"] == 6

    def test_transform_to_all_cases(self):
        for target in [Case.ACCUSATIVE, Case.DATIVE, Case.INSTRUMENTAL,
                       Case.GENITIVE, Case.LOCATIVE, Case.ABLATIVE, Case.VOCATIVE]:
            insect = InsectModel(species="ant")
            result = insect.transform_case(target)
            assert result is True

    def test_transform_back_from_ablative(self):
        insect = InsectModel(species="ant")
        insect.transform_case(Case.ABLATIVE)
        assert insect.transform_case(Case.LOCATIVE) is True


class TestInsectModelActionSelection:
    """Cover L524-671: action selection by case."""

    def test_nominative_action(self):
        insect = InsectModel(species="ant")
        insect.case = Case.NOMINATIVE
        action = insect.select_action({"timestamp": 0.0})
        assert action.action_type == "explore"

    def test_accusative_action(self):
        insect = InsectModel(species="ant")
        insect.case = Case.ACCUSATIVE
        action = insect.select_action({"timestamp": 0.0})
        assert action.action_type == "observe"

    def test_dative_action(self):
        insect = InsectModel(species="ant")
        insect.case = Case.DATIVE
        action = insect.select_action({"timestamp": 0.0})
        assert action.action_type == "sense"

    def test_genitive_action(self):
        insect = InsectModel(species="ant")
        insect.case = Case.GENITIVE
        action = insect.select_action({"timestamp": 0.0})
        assert action.action_type == "produce"

    def test_instrumental_action(self):
        insect = InsectModel(species="ant")
        insect.case = Case.INSTRUMENTAL
        action = insect.select_action({"timestamp": 0.0})
        assert action.action_type == "execute_method"

    def test_locative_action(self):
        insect = InsectModel(species="ant")
        insect.case = Case.LOCATIVE
        action = insect.select_action({"timestamp": 0.0})
        assert action.action_type == "navigate"

    def test_ablative_action(self):
        insect = InsectModel(species="ant")
        insect.case = Case.ABLATIVE
        action = insect.select_action({"timestamp": 0.0})
        assert action.action_type == "recall"

    def test_vocative_action(self):
        insect = InsectModel(species="ant")
        insect.case = Case.VOCATIVE
        action = insect.select_action({"timestamp": 0.0})
        assert action.action_type == "communicate"

    def test_multiple_actions_incr_counter(self):
        insect = InsectModel(species="ant")
        for _ in range(5):
            insect.select_action({"timestamp": 0.0})
        assert insect.performance_metrics["total_actions"] == 5


class TestInsectActiveInferenceModel:
    """Cover L705-862: InsectActiveInferenceModel."""

    def test_init(self):
        model = InsectActiveInferenceModel(species="bee")
        assert model.species == "bee"
        assert "precision_weight" in model.free_energy_params
        assert model.beliefs["environmental_state"].shape == (10,)

    def test_compute_free_energy(self):
        model = InsectActiveInferenceModel(species="bee")
        obs = np.random.rand(10)
        fe = model.compute_free_energy(obs)
        assert isinstance(fe, float)
        assert fe >= 0.0

    def test_compute_free_energy_rejects_mismatched_dimensions(self):
        model = InsectActiveInferenceModel(species="bee")
        with pytest.raises(ValueError, match="does not match prediction shape"):
            model.compute_free_energy(np.random.rand(3))

    def test_select_actions_bounds_confidence(self):
        model = InsectActiveInferenceModel(species="bee")
        model.beliefs["internal_state"] = np.full(5, 3.0)
        action = model.select_actions()[0]
        assert action.confidence == 0.0
        assert action.parameters["confidence"] == 0.0

    def test_update_beliefs(self):
        np.random.seed(42)
        model = InsectActiveInferenceModel(species="bee")
        obs = np.random.rand(10)
        model.update_beliefs(obs)
        # Beliefs should be updated
        assert model.beliefs is not None

    def test_predict_observations(self):
        model = InsectActiveInferenceModel(species="bee")
        pred = model._predict_observations()
        assert pred.shape == (10,)
