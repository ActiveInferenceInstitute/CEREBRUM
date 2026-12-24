#!/usr/bin/env python3
"""
Tests for case_manager module.
Tests the centralized case transformation manager for CEREBRUM.
"""

import pytest
import sys
from pathlib import Path

# Ensure src is in path
sys.path.insert(0, str(Path(__file__).parent.parent.parent))

from src.cases.case_manager import CaseManager
from src.cases.genitive import GenitiveCase
from src.cases.locative import LocativeCase
from src.models.base import Model, Case
from src.transformations.case_transformations import revert_case


class TestCaseManagerInit:
    """Tests for CaseManager initialization."""
    
    def test_initialization(self):
        """Test CaseManager initializes with empty state."""
        manager = CaseManager()
        assert manager is not None
        assert manager.tracked_models == {}
        assert manager.case_relationships == []
        assert manager.default_case == Case.NOMINATIVE
    
    def test_has_case_handlers(self):
        """Test CaseManager has case handlers registered."""
        manager = CaseManager()
        assert Case.NOMINATIVE in manager.case_handlers
        assert Case.ACCUSATIVE in manager.case_handlers


class TestModelRegistration:
    """Tests for model registration functionality."""
    
    @pytest.fixture
    def manager(self):
        """Create a fresh CaseManager."""
        return CaseManager()
    
    @pytest.fixture
    def sample_model(self):
        """Create a sample model."""
        return Model(name="test_model", case=Case.NOMINATIVE)
    
    def test_register_model(self, manager, sample_model):
        """Test registering a model."""
        manager.register_model(sample_model)
        assert sample_model.id in manager.tracked_models
        assert manager.tracked_models[sample_model.id] == sample_model
    
    def test_register_multiple_models(self, manager):
        """Test registering multiple models."""
        model1 = Model(name="model1")
        model2 = Model(name="model2")
        manager.register_model(model1)
        manager.register_model(model2)
        assert len(manager.tracked_models) == 2
    
    def test_unregister_model(self, manager, sample_model):
        """Test unregistering a model."""
        manager.register_model(sample_model)
        result = manager.unregister_model(sample_model)
        assert result is True
        assert sample_model.id not in manager.tracked_models
    
    def test_unregister_nonexistent_model(self, manager, sample_model):
        """Test unregistering a model that's not registered."""
        result = manager.unregister_model(sample_model)
        assert result is False


class TestCaseTransformation:
    """Tests for case transformation functionality."""
    
    @pytest.fixture
    def manager(self):
        """Create a fresh CaseManager."""
        return CaseManager()
    
    @pytest.fixture
    def sample_model(self):
        """Create a sample model."""
        return Model(name="test_model", case=Case.NOMINATIVE)
    
    def test_transform_to_accusative(self, manager, sample_model):
        """Test transforming model to accusative case."""
        result = manager.transform_case(sample_model, Case.ACCUSATIVE)
        assert result is not None
        assert result.case == Case.ACCUSATIVE
    

class TestRelationshipTransformations:
    @pytest.fixture
    def contextualized_models(self):
        manager = CaseManager()
        context = Model(
            name="context",
            parameters={
                "context_type": "workspace",
                "max_capacity": 2,
                "isolation_level": 0.75,
                "context_persistence": False,
                "export_precision": 0.625,
                "derivation_depth": 4,
                "inheritance_mode": "explicit",
                "provenance_tracking": False,
            },
        )
        member = Model(name="member", parameters={"weight": 7})
        for model in (context, member):
            manager.register_model(model)
        assert manager.create_relationship(context, member, "contextualizes") == (context, member)
        assert LocativeCase.add_to_context(context, "sample")
        return manager, context, member

    @staticmethod
    def assert_direction(manager, context, member):
        assert manager.get_related_models(context) == context.connections == [
            (member, "contextualizes")
        ]
        assert manager.get_related_models(member) == member.connections == [
            (context, "inverse_contextualizes")
        ]

    def test_case_round_trip_retains_relationship_and_context(self, contextualized_models):
        manager, context, member = contextualized_models
        locative_parameters = {
            "context_type": "workspace",
            "max_capacity": 2,
            "isolation_level": 0.75,
            "context_persistence": False,
        }
        assert manager.get_models_by_case(Case.LOCATIVE) == [context]
        assert manager.get_models_by_case(Case.NOMINATIVE) == [member]
        assert LocativeCase.get_parameters(context) == locative_parameters
        self.assert_direction(manager, context, member)

        assert manager.transform_case(context, Case.GENITIVE) is context
        assert manager.get_models_by_case(Case.GENITIVE) == [context]
        assert manager.get_models_by_case(Case.LOCATIVE) == []
        assert GenitiveCase.get_parameters(context) == {
            "export_precision": 0.625,
            "derivation_depth": 4,
            "inheritance_mode": "explicit",
            "provenance_tracking": False,
        }
        assert LocativeCase.get_context_contents(context) == ["sample"]
        self.assert_direction(manager, context, member)

        assert revert_case(context) is context
        assert manager.get_models_by_case(Case.LOCATIVE) == [context]
        assert manager.get_models_by_case(Case.GENITIVE) == []
        assert manager.get_models_by_case(Case.NOMINATIVE) == [member]
        assert context.get_case_history()[-2:] == [
            (Case.LOCATIVE, Case.GENITIVE),
            (Case.GENITIVE, Case.LOCATIVE),
        ]
        assert LocativeCase.get_parameters(context) == locative_parameters
        assert LocativeCase.get_context_contents(context) == ["sample"]
        self.assert_direction(manager, context, member)

    @pytest.mark.parametrize(
        ("relationship_type", "missing_handler", "error", "reason"),
        [
            pytest.param(
                "inverse_contextualizes",
                None,
                ValueError,
                "Unknown relationship type: 'inverse_contextualizes'",
                id="unsupported-reverse",
            ),
            pytest.param(
                "receives_from", Case.GENITIVE, KeyError, "GENITIVE", id="missing-target-handler"
            ),
        ],
    )
    def test_rejected_relationship_leaves_models_unchanged(
        self, contextualized_models, relationship_type, missing_handler, error, reason
    ):
        manager, context, member = contextualized_models
        models = (member, context)
        before = [model.get_state() for model in models]
        if missing_handler is not None:
            del manager.case_handlers[missing_handler]

        # Try to create an edge in the opposite direction to the existing one.
        with pytest.raises(error, match=reason):
            manager.create_relationship(*models, relationship_type)

        assert [model.get_state() for model in models] == before
        assert LocativeCase.get_context_contents(context) == ["sample"]
        self.assert_direction(manager, context, member)


class TestGetModelsByCase:
    """Tests for filtering models by case."""
    
    @pytest.fixture
    def manager_with_models(self):
        """Create a manager with registered models."""
        manager = CaseManager()
        model1 = Model(name="nom1", case=Case.NOMINATIVE)
        model2 = Model(name="nom2", case=Case.NOMINATIVE)
        model3 = Model(name="acc1", case=Case.ACCUSATIVE)
        manager.register_model(model1)
        manager.register_model(model2)
        manager.register_model(model3)
        return manager
    
    def test_get_nominative_models(self, manager_with_models):
        """Test getting models with nominative case."""
        models = manager_with_models.get_models_by_case(Case.NOMINATIVE)
        assert len(models) == 2
        assert all(m.case == Case.NOMINATIVE for m in models)
    
    def test_get_accusative_models(self, manager_with_models):
        """Test getting models with accusative case."""
        models = manager_with_models.get_models_by_case(Case.ACCUSATIVE)
        assert len(models) == 1
    
    def test_get_empty_case(self, manager_with_models):
        """Test getting models with case that has none."""
        models = manager_with_models.get_models_by_case(Case.DATIVE)
        assert len(models) == 0


class TestCalculateFreeEnergy:
    """Tests for free energy calculation."""
    
    @pytest.fixture
    def manager(self):
        """Create a fresh CaseManager."""
        return CaseManager()
    
    def test_calculate_free_energy_default(self, manager):
        """Test default free energy calculation returns 1.0."""
        model = Model(name="test_model")
        result = manager.calculate_free_energy(model)
        assert isinstance(result, float)
        assert result == 1.0  # Default fallback
