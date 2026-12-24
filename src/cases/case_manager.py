"""
Case Manager for CEREBRUM framework.

This module provides a centralized manager for coordinating case transformations
and case-specific behavior across models.
"""

import logging
from typing import Any, Dict, List, Optional, Tuple

from ..core.model import Case, Model
from .ablative import AblativeCase
from .accusative import AccusativeCase
from .dative import DativeCase
from .genitive import GenitiveCase
from .instrumental import InstrumentalCase
from .locative import LocativeCase
from .nominative import NominativeCase
from .vocative import VocativeCase

logger = logging.getLogger(__name__)

class CaseManager:
    """
    Manager for case transformations and case-specific operations.
    
    This class provides a centralized way to handle case transformations,
    track case relationships, and apply consistent case-based reasoning
    to multiple models.
    """
    
    def __init__(self):
        """Initialize the case manager."""
        self.tracked_models: Dict[str, Model] = {}
        self.case_relationships: List[Tuple[Model, Model, str]] = []
        self.case_handlers = {
            Case.NOMINATIVE: NominativeCase,
            Case.ACCUSATIVE: AccusativeCase,
            Case.DATIVE: DativeCase,
            Case.GENITIVE: GenitiveCase,
            Case.INSTRUMENTAL: InstrumentalCase,
            Case.LOCATIVE: LocativeCase,
            Case.ABLATIVE: AblativeCase,
            Case.VOCATIVE: VocativeCase,
        }
        self.default_case = Case.NOMINATIVE
    
    def register_model(self, model: Model) -> None:
        """
        Register a model with the case manager.
        
        Args:
            model: The model to register
        """
        self.tracked_models[model.id] = model
        logger.info(f"Model {model.name} registered with case manager")
    
    def unregister_model(self, model: Model) -> bool:
        """
        Unregister a model from the case manager.
        
        Args:
            model: The model to unregister
            
        Returns:
            True if the model was unregistered, False if not found
        """
        if model.id in self.tracked_models:
            del self.tracked_models[model.id]
            # Remove any relationships involving this model
            self.case_relationships = [
                (src, tgt, rel) for src, tgt, rel in self.case_relationships
                if src.id != model.id and tgt.id != model.id
            ]
            logger.info(f"Model {model.name} unregistered from case manager")
            return True
        return False
    
    def transform_case(self, model: Model, target_case: Case) -> Model:
        """
        Transform a model to a target case.
        
        Args:
            model: The model to transform
            target_case: The target case to transform to
            
        Returns:
            The transformed model
        """
        handler = self.case_handlers[target_case]
        return handler.apply(model)
    
    def create_relationship(self, source: Model, target: Model, 
                           relationship_type: str) -> Tuple[Model, Model]:
        """
        Create a case relationship between two models.
        
        Args:
            source: The source model
            target: The target model
            relationship_type: The type of relationship
            
        Returns:
            Tuple of (source, target) models after transformation

        Raises:
            ValueError: The relationship type is not supported.
            KeyError: A required case handler is not registered.
        """
        # Define transformations based on relationship types
        transformations = {
            "generates": (Case.NOMINATIVE, Case.DATIVE),
            "updates": (Case.NOMINATIVE, Case.ACCUSATIVE),
            "receives_from": (Case.DATIVE, Case.GENITIVE),
            "implements": (Case.INSTRUMENTAL, Case.ACCUSATIVE),
            "contextualizes": (Case.LOCATIVE, Case.NOMINATIVE),
            "derives_from": (Case.NOMINATIVE, Case.ABLATIVE),
            "addresses": (Case.NOMINATIVE, Case.VOCATIVE),
        }
        
        if relationship_type in transformations:
            source_case, target_case = transformations[relationship_type]
            # Check both registrations before either model can change case.
            for case in (source_case, target_case):
                if case not in self.case_handlers:
                    raise KeyError(case)

            self.transform_case(source, source_case)
            self.transform_case(target, target_case)
            
            # Record the relationship
            self.case_relationships.append((source, target, relationship_type))
            
            # Connect the models
            source.connect(target, relationship_type)
            target.connect(source, f"inverse_{relationship_type}")
            
            logger.info(f"Created {relationship_type} relationship from {source.name} to {target.name}")
        else:
            logger.warning(f"Unknown relationship type: {relationship_type}")
            raise ValueError(f"Unknown relationship type: {relationship_type!r}. "
                             f"Valid types: {list(transformations.keys())}")

        return source, target
    
    def process_update(self, model: Model, data: Any) -> Dict[str, Any]:
        """
        Process an update using the appropriate case handler.
        
        Args:
            model: The model to update
            data: The update data
            
        Returns:
            Update result dictionary
        """
        case = model.case
        handler = self.case_handlers[case]
        return handler.process_update(model, data)
    
    def get_models_by_case(self, case: Case) -> List[Model]:
        """
        Get all tracked models with a specific case.
        
        Args:
            case: The case to filter by
            
        Returns:
            List of models with the specified case
        """
        return [model for model in self.tracked_models.values() if model.case == case]
    
    def get_related_models(self, model: Model, relationship_type: Optional[str] = None) -> List[Tuple[Model, str]]:
        """
        Get models related to the given model.
        
        Args:
            model: The model to find relationships for
            relationship_type: Optional type to filter by
            
        Returns:
            List of (related_model, relationship_type) tuples
        """
        related = []
        
        # Check source relationships
        for src, tgt, rel in self.case_relationships:
            if src.id == model.id and (relationship_type is None or rel == relationship_type):
                related.append((tgt, rel))
                
        # Check target relationships
        for src, tgt, rel in self.case_relationships:
            if tgt.id == model.id and (relationship_type is None or rel == relationship_type):
                related.append((src, f"inverse_{rel}"))
                
        return related
    
    def calculate_free_energy(self, model: Model) -> float:
        """
        Calculate free energy using the appropriate case handler.
        
        Prefers the model's own `free_energy()` implementation when available
        (it reflects the real Bayesian state); otherwise falls back to the
        case handler's default so the communication still returns a float.
        
        Args:
            model: The model to calculate free energy for
            
        Returns:
            The calculated free energy
        """
        # Prefer the genuinely computed model free energy; the base-class
        # Model.free_energy() raises NotImplementedError, which we treat as
        # "not overridden" and defer to the handler default.
        if hasattr(model, 'free_energy') and callable(model.free_energy):
            try:
                fe = model.free_energy()
                if fe is not None:
                    return float(fe)
            except (NotImplementedError, TypeError, ValueError):
                pass

        case = model.case
        handler = self.case_handlers[case]
        if hasattr(handler, 'calculate_free_energy'):
            return handler.calculate_free_energy(model)

        return 1.0