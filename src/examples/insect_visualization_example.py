#!/usr/bin/env python3
"""
Insect Visualization Example

This example demonstrates the comprehensive visualization capabilities for insect models,
including case-based reasoning visualization, neural activity tracking, behavioral patterns,
and swarm dynamics with special emphasis on case relevance and effectiveness.
"""

import os
import sys
import time
from collections.abc import Callable
from typing import Any, Dict, List

import matplotlib
import numpy as np

matplotlib.use("Agg")
import matplotlib.pyplot as plt

if not __package__:
    sys.path.insert(0, os.path.abspath(os.path.join(os.path.dirname(__file__), "../..")))

from src.core.model import Case
from src.models.insect import AntModel, FruitFlyModel, HoneybeeModel, InsectModel
from src.models.insect.base import BehavioralState, SensoryInput
from src.visualization.insect import (
    InsectSimulationVisualizer,
    CaseRelevanceVisualizer,
    BrainActivityVisualizer,
    BehaviorPatternVisualizer,
    SwarmBehaviorVisualizer,
    InsectCaseVisualizer,
    CaseTransitionVisualizer,
    CaseEffectivenessVisualizer,
    InsectSimulationLogger,
    CasePerformanceLogger,
    BehavioralLogger,
    SwarmAnimationCreator
)
from src.utils.path_utils import get_output_dir


def create_sample_environment() -> Dict[str, Any]:
    """Create a sample environment for the simulation."""
    return {
        'obstacles': [
            np.array([2.0, 2.0, 0.0]),
            np.array([-2.0, -1.0, 0.0]),
            np.array([1.0, -2.0, 0.0])
        ],
        'food_sources': [
            np.array([3.0, 3.0, 0.0]),
            np.array([-3.0, 3.0, 0.0]),
            np.array([0.0, -3.0, 0.0])
        ],
        'nest_location': np.array([0.0, 0.0, 0.0]),
        'temperature': 25.0,
        'humidity': 0.6,
        'light_level': 0.8
    }


def run_insect_simulation(
    insect: InsectModel,
    environment: Dict[str, Any],
    steps: int = 100,
    *,
    trial_context: Dict[str, Any] | None = None,
    on_step: Callable[[Dict[str, Any]], None] | None = None,
) -> List[Dict[str, Any]]:
    """Return one event per action, notifying the observer while the step is live.

    A supplied trial context holds the selected case and scenario fixed. Free runs
    periodically change case before selecting the next action.
    """
    events = []
    insect.position = np.zeros(3)
    action_states = {
        "foraging": BehavioralState.FORAGING,
        "navigate": BehavioralState.NAVIGATING,
        "navigating": BehavioralState.NAVIGATING,
        "communicate": BehavioralState.COMMUNICATING,
        "communicating": BehavioralState.COMMUNICATING,
    }

    for step in range(steps):
        if trial_context is None and step and step % 15 == 0:
            available = [case for case in Case if case != insect.current_case]
            insect.transform_case(np.random.choice(available))

        scenario = trial_context
        if scenario is None:
            scenario = {
                "energy_level": 0.8 - step * 0.001,
                "food_available": step % 20 < 10,
                "threat_level": 0.1 if step % 30 == 0 else 0.0,
                "colony_size": 50 + step // 10,
            }
        timestamp = time.time()
        context = {
            **scenario,
            "step": step,
            "timestamp": timestamp,
            "environment": environment,
            "insect_id": insect.id,
        }
        sensory_input = SensoryInput(
            visual=np.random.randn(10),
            olfactory=np.random.randn(5),
            pheromonal=np.random.randn(3),
            mechanosensory=np.random.randn(4),
            timestamp=timestamp,
        )
        processed_data = insect.process_sensory_input(sensory_input)
        action = insect.select_action(context)
        insect.update_behavioral_state(action_states.get(action.action_type, BehavioralState.IDLE))
        insect.position += np.random.randn(3) * 0.1

        event = {
            "step": step,
            "timestamp": timestamp,
            "insect_id": insect.id,
            "case": action.case,
            "behavioral_state": insect.behavioral_state,
            "position": insect.position.tolist(),
            "action": action.action_type,
            "performance": insect.get_performance_summary(),
            "context": {**context, "confidence": action.confidence},
            "processed_data": {
                "action_selected": action.action_type,
                "confidence": action.confidence,
            },
            "sensory_data": {
                key: value.tolist() if isinstance(value, np.ndarray) else value
                for key, value in processed_data.items()
            },
        }
        events.append(event)
        if on_step is not None:
            on_step(event)

    return events


def _simulate_individual(
    insect: InsectModel,
    environment: Dict[str, Any],
    simulation_logger: InsectSimulationLogger,
    case_logger: CasePerformanceLogger,
    behavior_logger: BehavioralLogger,
    steps: int = 50,
) -> tuple[CaseRelevanceVisualizer, BehaviorPatternVisualizer]:
    """Collect this individual's plots and append its observations to the cohort logs."""
    visualizer = CaseRelevanceVisualizer(output_dir=simulation_logger.output_dir)
    behavior_visualizer = BehaviorPatternVisualizer()

    def observe(event):
        visualizer.update_history(insect, event["timestamp"])
        behavior_visualizer.track_behavior(insect, event)
        context = event["context"]
        simulation_logger.log_event(insect, event["action"], context)
        case_logger.log_case_metrics(
            event["case"], {"confidence": context["confidence"]}, context, duration=1.0
        )
        # Here success means the model selected an action during the step.
        behavior_logger.log_behavior_context(
            event["action"], context, success=bool(event["action"]), duration=1.0
        )

    run_insect_simulation(insect, environment, steps=steps, on_step=observe)
    return visualizer, behavior_visualizer


def demonstrate_individual_insect_visualization():
    """Demonstrate individual insect visualization capabilities."""
    print("=== Individual Insect Visualization Demo ===")
    
    # Create environment
    environment = create_sample_environment()
    
    # Create insect models
    honeybee = HoneybeeModel()
    ant = AntModel()
    fruit_fly = FruitFlyModel()
    
    insects = [honeybee, ant, fruit_fly]
    insect_names = ['Honeybee', 'Ant', 'Fruit Fly']
    
    # Only the cohort reports share state across insects.
    cohort_dir = os.path.join(get_output_dir(), "insect_visualization_cohort")
    simulation_logger = InsectSimulationLogger(output_dir=cohort_dir)
    case_logger = CasePerformanceLogger(output_dir=cohort_dir)
    behavior_logger = BehavioralLogger(output_dir=cohort_dir)

    for insect, name in zip(insects, insect_names, strict=True):
        print(f"\nRunning simulation for {name}...")
        visualizer, behavior_visualizer = _simulate_individual(
            insect, environment, simulation_logger, case_logger, behavior_logger
        )
        brain_visualizer = BrainActivityVisualizer()

        # Create visualizations
        output_dir = get_output_dir()
        timestamp = time.strftime("%Y%m%d_%H%M%S")
        base_path = os.path.join(output_dir, f"insect_visualization_{name.lower().replace(' ', '_')}_{timestamp}")
        
        # Case transitions
        fig1 = visualizer.visualize_case_transitions()
        fig1.savefig(f"{base_path}_case_transitions.png", dpi=150, bbox_inches='tight')
        plt.close(fig1)
        
        # Behavioral patterns
        fig2 = visualizer.visualize_behavioral_patterns()
        fig2.savefig(f"{base_path}_behavioral_patterns.png", dpi=150, bbox_inches='tight')
        plt.close(fig2)
        
        # Neural activity
        fig3 = visualizer.visualize_neural_activity()
        fig3.savefig(f"{base_path}_neural_activity.png", dpi=150, bbox_inches='tight')
        plt.close(fig3)
        
        # Comprehensive dashboard
        fig4 = visualizer.create_comprehensive_dashboard(insect)
        fig4.savefig(f"{base_path}_dashboard.png", dpi=150, bbox_inches='tight')
        plt.close(fig4)
        
        # Case effectiveness
        fig5 = visualizer.visualize_case_relevance(insect, {})
        fig5.savefig(f"{base_path}_case_relevance.png", dpi=150, bbox_inches='tight')
        plt.close(fig5)
        
        # Brain activity
        fig6 = brain_visualizer.visualize_brain_activity(insect)
        fig6.savefig(f"{base_path}_brain_activity.png", dpi=150, bbox_inches='tight')
        plt.close(fig6)
        
        # Behavior timeline
        fig7 = behavior_visualizer.visualize_behavior_timeline()
        fig7.savefig(f"{base_path}_behavior_timeline.png", dpi=150, bbox_inches='tight')
        plt.close(fig7)
        
        print(f"Created visualizations for {name} in {base_path}")
    
    # Export the cohort once, after all individual dashboards are complete.
    simulation_logger.export_data('json')
    case_logger.export_case_report('json')
    behavior_logger.export_behavioral_report('json')
    
    print("\nIndividual insect visualization demo completed!")


def demonstrate_swarm_visualization():
    """Demonstrate swarm visualization capabilities."""
    print("\n=== Swarm Visualization Demo ===")
    
    # Create environment
    environment = create_sample_environment()
    
    # Create swarm of insects
    swarm_size = 10
    insects = []
    
    for i in range(swarm_size):
        if i < 3:
            insect = HoneybeeModel()
        elif i < 7:
            insect = AntModel()
        else:
            insect = FruitFlyModel()
        
        # Set initial positions in a circle
        angle = 2 * np.pi * i / swarm_size
        radius = 2.0
        insect.position = np.array([radius * np.cos(angle), radius * np.sin(angle), 0.0])
        
        insects.append(insect)
    
    # Initialize swarm visualizer
    swarm_visualizer = SwarmBehaviorVisualizer()
    simulation_visualizer = InsectSimulationVisualizer()
    
    # Initialize animation creator
    animation_creator = SwarmAnimationCreator()
    
    # Track swarm over time
    swarm_history = []
    
    for step in range(50):
        # Update each insect
        insect_positions = []
        insect_states = []
        insect_cases = []
        
        for insect in insects:
            # Simple swarm behavior
            center = np.mean([insect.position for insect in insects], axis=0)
            direction_to_center = center - insect.position
            insect.position += direction_to_center * 0.1
            
            # Add some random movement
            insect.position += np.random.randn(3) * 0.05
            
            # Update case randomly
            if step % 10 == 0:
                available_cases = [case for case in Case if case != insect.current_case]
                if available_cases:
                    new_case = np.random.choice(available_cases)
                    insect.transform_case(new_case)
            
            # Update behavioral state
            if np.random.random() < 0.3:
                insect.update_behavioral_state(BehavioralState.FORAGING)
            elif np.random.random() < 0.3:
                insect.update_behavioral_state(BehavioralState.NAVIGATING)
            else:
                insect.update_behavioral_state(BehavioralState.IDLE)
            
            insect_positions.append(insect.position.copy())
            insect_states.append(insect.behavioral_state)
            insect_cases.append(insect.current_case)
        
        # Calculate swarm metrics
        positions = np.array(insect_positions)
        center_of_mass = np.mean(positions, axis=0)
        
        # Calculate dispersion (average distance from center)
        distances = np.linalg.norm(positions - center_of_mass, axis=1)
        dispersion = np.mean(distances)
        
        # Calculate cohesion (inverse of dispersion)
        cohesion = 1.0 / (1.0 + dispersion)
        
        # Track swarm state
        swarm_visualizer.track_swarm_state(insects, center_of_mass, dispersion, cohesion)
        
        # Record swarm history
        swarm_history.append({
            'timestamp': time.time(),
            'swarm_center': center_of_mass,
            'swarm_dispersion': dispersion,
            'swarm_cohesion': cohesion,
            'insect_positions': insect_positions,
            'insect_states': insect_states,
            'insect_cases': insect_cases,
            'collective_performance': np.mean([insect.get_performance_summary()['total_actions'] for insect in insects])
        })
        
        time.sleep(0.01)
    
    # Create swarm visualizations
    output_dir = get_output_dir()
    timestamp = time.strftime("%Y%m%d_%H%M%S")
    base_path = os.path.join(output_dir, f"swarm_visualization_{timestamp}")
    
    # Swarm dynamics
    fig1 = swarm_visualizer.visualize_swarm_dynamics()
    fig1.savefig(f"{base_path}_swarm_dynamics.png", dpi=150, bbox_inches='tight')
    plt.close(fig1)
    
    # Current swarm state
    fig2 = swarm_visualizer.visualize_swarm_state(insects, environment)
    fig2.savefig(f"{base_path}_swarm_state.png", dpi=150, bbox_inches='tight')
    plt.close(fig2)
    
    # Simulation state
    fig3 = simulation_visualizer.visualize_simulation_state(insects, environment, time.time())
    fig3.savefig(f"{base_path}_simulation_state.png", dpi=150, bbox_inches='tight')
    plt.close(fig3)
    
    # Create animations
    try:
        # Swarm animation
        anim1 = animation_creator.create_swarm_animation(swarm_history, environment)
        if anim1:
            anim1.save(f"{base_path}_swarm_animation.gif", writer='pillow', fps=5)
        
        # Collective behavior animation
        anim2 = animation_creator.create_collective_behavior_animation(swarm_history)
        if anim2:
            anim2.save(f"{base_path}_collective_behavior.gif", writer='pillow', fps=5)
        
        print(f"Created swarm animations in {base_path}")
    except Exception as e:
        print(f"Animation creation failed: {e}")
    
    print("Swarm visualization demo completed!")


def _run_case_trial(
    insect: InsectModel,
    environment: Dict[str, Any],
    case: Case,
    context: Dict[str, Any],
    case_visualizer: InsectCaseVisualizer,
    transition_visualizer: CaseTransitionVisualizer,
    effectiveness_visualizer: CaseEffectivenessVisualizer,
    steps: int = 20,
) -> int:
    """Run one controlled trial and count only actions selected during this trial."""
    previous = insect.current_case
    if not insect.transform_case(case):
        raise ValueError(f"Cannot run trial for {case.value} from {previous.value}")
    if previous != case:
        transition_visualizer.track_transition(previous, case, context, success=True)

    def observe(event):
        case_visualizer.track_case_usage(insect, event["context"])

    before = insect.performance_metrics["total_actions"]
    run_insect_simulation(
        insect, environment, steps=steps, trial_context=context, on_step=observe
    )
    total_actions = insect.performance_metrics["total_actions"] - before
    effectiveness_visualizer.track_effectiveness(case, {"total_actions": total_actions}, context)
    return total_actions


def demonstrate_case_analysis():
    """Demonstrate comprehensive case analysis capabilities."""
    print("\n=== Case Analysis Demo ===")
    
    # Create environment
    environment = create_sample_environment()
    
    # Create insect for case analysis
    insect = HoneybeeModel()
    
    # Initialize case analysis visualizers
    case_visualizer = InsectCaseVisualizer()
    transition_visualizer = CaseTransitionVisualizer()
    effectiveness_visualizer = CaseEffectivenessVisualizer()
    
    # Test each case in different contexts
    contexts = [
        {'food_available': True, 'threat_level': 0.0, 'energy_level': 0.9},  # Optimal foraging
        {'food_available': False, 'threat_level': 0.8, 'energy_level': 0.3},  # High threat
        {'food_available': True, 'threat_level': 0.1, 'energy_level': 0.7},  # Normal conditions
        {'food_available': False, 'threat_level': 0.0, 'energy_level': 0.5},  # Low resources
    ]
    
    context_names = ['Optimal Foraging', 'High Threat', 'Normal Conditions', 'Low Resources']
    
    for context, context_name in zip(contexts, context_names):
        print(f"\nTesting cases in context: {context_name}")
        
        for case in Case:
            total_actions = _run_case_trial(
                insect, environment, case, context,
                case_visualizer, transition_visualizer, effectiveness_visualizer,
            )
            print(f"  {case.value}: {total_actions} actions")

    # Create case analysis visualizations
    output_dir = get_output_dir()
    timestamp = time.strftime("%Y%m%d_%H%M%S")
    base_path = os.path.join(output_dir, f"case_analysis_{timestamp}")
    
    # Case distribution
    fig1 = case_visualizer.visualize_case_distribution()
    fig1.savefig(f"{base_path}_case_distribution.png", dpi=150, bbox_inches='tight')
    plt.close(fig1)
    
    # Case effectiveness
    fig2 = case_visualizer.visualize_case_effectiveness(insect, {"trials": "All contexts"})
    fig2.savefig(f"{base_path}_case_effectiveness.png", dpi=150, bbox_inches='tight')
    plt.close(fig2)
    
    # Transition patterns
    fig3 = transition_visualizer.visualize_transition_patterns()
    fig3.suptitle("Scheduled changes between case trials")
    fig3.savefig(f"{base_path}_transition_patterns.png", dpi=150, bbox_inches='tight')
    plt.close(fig3)
    
    # Effectiveness trends
    fig4 = effectiveness_visualizer.visualize_effectiveness_trends()
    fig4.suptitle("Actions selected per trial")
    fig4.savefig(f"{base_path}_effectiveness_trends.png", dpi=150, bbox_inches='tight')
    plt.close(fig4)
    
    print("Case analysis demo completed!")


def main():
    """Main function to run all visualization demonstrations."""
    print("CEREBRUM Insect Visualization Example")
    print("=" * 50)
    
    demonstrate_individual_insect_visualization()
    demonstrate_swarm_visualization()
    demonstrate_case_analysis()

    print("\n" + "=" * 50)
    print("All visualization demonstrations completed successfully!")
    print(f"Check the output directory: {get_output_dir()}")


if __name__ == "__main__":
    main()
