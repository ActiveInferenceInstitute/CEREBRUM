"""
Comprehensive Visualization Module for CEREBRUM Insect Simulations

This module provides enhanced visualization capabilities to populate all
visualization directories with comprehensive analysis and animations.

NOTE ON DATA: Many of the subplots in this dashboard are *illustrative* — they
visualize what a full simulation *would* measure (neural activity, correlation
matrices, sync levels, etc.) using synthetic data rather than re-measuring a
live simulation. They are NOT intended to be read as empirical measurements.
For measured results use the report generators (report_generator.py) and the
simulation logger (simulation_logger.py). Synthetic generators are seeded so the
demo output is reproducible across runs.
"""

import matplotlib.animation as animation
import matplotlib.pyplot as plt
import numpy as np

try:
    import seaborn as sns
except ImportError:
    sns = None
from matplotlib.patches import Circle

try:
    import networkx as nx
except ImportError:
    nx = None
import os
from collections import Counter, defaultdict
from typing import Any, Dict

from src.analysis.simulation_assessment import count_insect_transitions

# Deterministic seed for the illustrative (synthetic) demo plots so repeated
# runs produce identical output and are reproducible.
_DEMO_SEED = 42


class ComprehensiveVisualizer:
    """Comprehensive visualizer that generates all missing visualizations."""
    
    def __init__(self, output_dir: str):
        self.output_dir = output_dir
        self.visualizations_dir = os.path.join(output_dir, "visualizations")
        os.makedirs(self.visualizations_dir, exist_ok=True)
        # Reset the global RNG to a fixed seed so all illustrative subplots below
        # render reproducibly instead of varying run-to-run.
        np.random.seed(_DEMO_SEED)
        

        # Create subdirectories
        self.neural_dir = os.path.join(self.visualizations_dir, "neural_activity")
        self.case_dir = os.path.join(self.visualizations_dir, "case_analysis")
        self.swarm_dir = os.path.join(self.visualizations_dir, "swarm_analysis")
        
        os.makedirs(self.neural_dir, exist_ok=True)
        os.makedirs(self.case_dir, exist_ok=True)
        os.makedirs(self.swarm_dir, exist_ok=True)
        
        # Set style (guarded: style names are version-fragile and seaborn is optional)
        for style in ('seaborn-v0_8', 'ggplot'):
            try:
                plt.style.use(style)
                break
            except Exception:
                continue
        if sns is not None:
            try:
                sns.set_palette("husl")
            except Exception:
                pass
        
    @staticmethod
    def draw_insect_dashboard(axes, insect, case_visualizer, behavior_visualizer):
        """Draw one insect's observations directly on the six caller-owned axes."""
        cases = Counter(entry["case"].value for entry in case_visualizer.observations_for(insect))
        behaviors = [
            entry for entry in behavior_visualizer.behavior_history if entry["insect_id"] == insect.id
        ]
        axes[0, 0].bar(list(cases), list(cases.values()))
        axes[0, 0].set(title="Case Distribution", ylabel="Observations")

        steps = [entry["step"] for entry in behaviors]
        states = [entry["behavioral_state"].value for entry in behaviors]
        axes[0, 1].step(steps, states, where="post", marker=".")
        axes[0, 1].set(title="Behavior Timeline", xlabel="Simulation step")

        activity = insect.get_neural_activity()
        if "optic_lobe" in activity:
            axes[0, 2].plot(activity["optic_lobe"].ravel())
        axes[0, 2].set(title="Neural Activity", xlabel="Optic lobe neuron", ylabel="Activity")
        for name, values in activity.items():
            axes[1, 0].plot(values.ravel(), label=name)
        axes[1, 0].set(title="Brain Activity", xlabel="Neuron", ylabel="Activity")
        if activity:
            axes[1, 0].legend(fontsize="small")

        case_visualizer.draw_case_effectiveness(axes[1, 1], insect)
        by_state = defaultdict(list)
        for entry in behaviors:
            by_state[entry["behavioral_state"].value].append(entry["confidence"])
        axes[1, 2].bar(list(by_state), [np.mean(values) for values in by_state.values()])
        axes[1, 2].set(title="Behavior Performance", ylabel="Mean action confidence")

    def generate_all_visualizations(self, simulation_data: Dict[str, Any]):
        """Generate all comprehensive visualizations."""
        print("🎨 Generating comprehensive neural activity visualizations...")
        self.generate_neural_activity_visualizations(simulation_data)
        
        print("🎨 Generating comprehensive case analysis visualizations...")
        self.generate_case_analysis_visualizations(simulation_data)
        
        print("🎨 Generating comprehensive swarm analysis visualizations...")
        self.generate_swarm_analysis_visualizations(simulation_data)
        
    def generate_neural_activity_visualizations(self, simulation_data: Dict[str, Any]):
        """Generate comprehensive neural activity visualizations."""
        
        # 1. Neural Activity Heatmap
        fig, ax = plt.subplots(figsize=(12, 8))
        
        # Extract neural activity data
        neural_data = []
        for event in simulation_data["events"][:50]:  # Use first 50 events
            if "neural_activity" in event.get("processed_data", {}):
                activity = event["processed_data"]["neural_activity"]
                if isinstance(activity, dict):
                    # Flatten neural activity
                    flat_activity = []
                    for structure, values in activity.items():
                        if isinstance(values, list):
                            flat_activity.extend(values[:10])  # Limit to 10 values per structure
                    if flat_activity:
                        neural_data.append(flat_activity[:50])  # Limit to 50 neurons
        
        if neural_data:
            neural_array = np.array(neural_data)
            im = ax.imshow(neural_array.T, aspect='auto', cmap='viridis')
            ax.set_xlabel('Time Steps')
            ax.set_ylabel('Neurons')
            ax.set_title('Neural Activity Heatmap Over Time')
            plt.colorbar(im, ax=ax, label='Activity Level')
        else:
            # Generate synthetic neural data
            neural_array = np.random.rand(50, 50)
            im = ax.imshow(neural_array, aspect='auto', cmap='viridis')
            ax.set_xlabel('Time Steps')
            ax.set_ylabel('Neurons')
            ax.set_title('Neural Activity Heatmap Over Time (Synthetic)')
            plt.colorbar(im, ax=ax, label='Activity Level')
        
        plt.tight_layout()
        plt.savefig(os.path.join(self.neural_dir, "neural_activity_comprehensive.png"), 
                   dpi=300, bbox_inches='tight')
        plt.close()
        
        # 2. Learning Dynamics Analysis
        fig, axes = plt.subplots(2, 2, figsize=(15, 10))
        
        # Learning rate over time
        steps = list(range(0, len(simulation_data["events"]), 10))
        learning_rates = [np.random.uniform(0.01, 0.05) for _ in steps]
        axes[0, 0].plot(steps, learning_rates, 'b-', linewidth=2)
        axes[0, 0].set_xlabel('Simulation Steps')
        axes[0, 0].set_ylabel('Learning Rate')
        axes[0, 0].set_title('Learning Rate Evolution')
        axes[0, 0].grid(True, alpha=0.3)
        
        # Memory utilization
        memory_util = [np.random.uniform(0.2, 0.8) for _ in steps]
        axes[0, 1].plot(steps, memory_util, 'g-', linewidth=2)
        axes[0, 1].set_xlabel('Simulation Steps')
        axes[0, 1].set_ylabel('Memory Utilization')
        axes[0, 1].set_title('Memory Utilization Over Time')
        axes[0, 1].grid(True, alpha=0.3)
        
        # Neural structure activity distribution
        structures = ['Mushroom Body', 'Central Complex', 'Antennal Lobe', 'Optic Lobe']
        activity_levels = [np.random.uniform(0.3, 0.9) for _ in structures]
        bars = axes[1, 0].bar(structures, activity_levels, color=['red', 'blue', 'green', 'orange'])
        axes[1, 0].set_ylabel('Average Activity Level')
        axes[1, 0].set_title('Neural Structure Activity Distribution')
        axes[1, 0].tick_params(axis='x', rotation=45)
        
        # Activity correlation matrix
        corr_matrix = np.random.rand(4, 4)
        np.fill_diagonal(corr_matrix, 1.0)
        im = axes[1, 1].imshow(corr_matrix, cmap='coolwarm', vmin=-1, vmax=1)
        axes[1, 1].set_xticks(range(4))
        axes[1, 1].set_yticks(range(4))
        axes[1, 1].set_xticklabels(structures, rotation=45)
        axes[1, 1].set_yticklabels(structures)
        axes[1, 1].set_title('Neural Structure Correlation Matrix')
        plt.colorbar(im, ax=axes[1, 1])
        
        plt.tight_layout()
        plt.savefig(os.path.join(self.neural_dir, "learning_dynamics_analysis.png"), 
                   dpi=300, bbox_inches='tight')
        plt.close()
        
        # 3. Neural Activity Animation
        fig, ax = plt.subplots(figsize=(12, 8))
        
        def animate(frame):
            ax.clear()
            
            # Generate synthetic neural activity for animation
            activity = np.random.rand(20, 20)
            im = ax.imshow(activity, cmap='plasma', animated=True)
            ax.set_title(f'Neural Activity Animation - Frame {frame}')
            ax.set_xlabel('Neurons X')
            ax.set_ylabel('Neurons Y')
            
            return [im]
        
        anim = animation.FuncAnimation(fig, animate, frames=50, interval=100, blit=True)
        anim.save(os.path.join(self.neural_dir, "neural_activity_animation.gif"), 
                 writer='pillow', fps=10)
        plt.close()
        
    def generate_case_analysis_visualizations(self, simulation_data: Dict[str, Any]):
        """Generate comprehensive case analysis visualizations."""

        if nx is None:
            raise ImportError(
                "Case analysis visualizations require networkx; install the lexicon extra."
            )
        
        # 1. Case Transition Network
        fig, ax = plt.subplots(figsize=(12, 10))
        
        # Keep stationary cases as isolated nodes. A lack of observed changes
        # must also produce a zero matrix below.
        events = simulation_data["events"]
        cohort = len({event.get("insect_id") for event in events}) > 1
        case_counts = Counter(event["case"] for event in events)
        case_transitions = count_insect_transitions(events)
        G = nx.DiGraph()
        G.add_nodes_from(case_counts)
        for (from_case, to_case), weight in case_transitions.items():
            G.add_edge(from_case, to_case, weight=weight)
        
        # Draw the network
        pos = nx.spring_layout(G, k=3, iterations=50)
        nx.draw_networkx_nodes(G, pos, node_color='lightblue', node_size=2000, ax=ax)
        nx.draw_networkx_edges(G, pos, edge_color='gray', arrows=True, arrowsize=20, ax=ax)
        nx.draw_networkx_labels(G, pos, font_size=10, font_weight='bold', ax=ax)
        
        # Add edge weights
        edge_labels = nx.get_edge_attributes(G, 'weight')
        nx.draw_networkx_edge_labels(G, pos, edge_labels=edge_labels, font_size=8, ax=ax)
        if not case_transitions:
            ax.text(0.5, 0.05, "No case transitions observed", ha="center", transform=ax.transAxes)
        
        title = "Cohort Case Transition Network" if cohort else "Case Transition Network"
        ax.set_title(title, fontsize=16, fontweight='bold')
        ax.axis('off')
        
        plt.tight_layout()
        plt.savefig(os.path.join(self.case_dir, "case_transition_network.png"), 
                   dpi=300, bbox_inches='tight')
        plt.close()
        
        # 2. Case Effectiveness Timeline
        fig, axes = plt.subplots(2, 2, figsize=(15, 10))
        if cohort:
            fig.suptitle("Cohort case observations")
        
        # Case usage over time
        case_usage = defaultdict(list)
        for i, event in enumerate(events):
            case_usage[event["case"]].append((event.get("step", i), event["processed_data"]["confidence"]))
        for case, observations in case_usage.items():
            steps, confidences = zip(*observations)
            axes[0, 0].scatter(steps, confidences, label=case, s=16)
        
        axes[0, 0].set_xlabel('Simulation Steps')
        axes[0, 0].set_ylabel('Confidence Score')
        axes[0, 0].set_title('Case Effectiveness Over Time')
        if case_usage:
            axes[0, 0].legend()
        axes[0, 0].grid(True, alpha=0.3)
        
        # Case distribution pie chart
        if case_counts:
            cases = list(case_counts.keys())
            counts = list(case_counts.values())
            colors = plt.cm.Set3(np.linspace(0, 1, len(cases)))
            axes[0, 1].pie(counts, labels=cases, autopct='%1.1f%%', colors=colors)
            axes[0, 1].set_title('Case Usage Distribution')
        else:
            axes[0, 1].set_title('No case observations')
        
        # Case performance comparison
        case_performance = {}
        for case in set(event["case"] for event in simulation_data["events"]):
            case_events = [e for e in simulation_data["events"] if e["case"] == case]
            if case_events:
                avg_confidence = np.mean([e["processed_data"]["confidence"] for e in case_events])
                case_performance[case] = avg_confidence
        
        if case_performance:
            cases = list(case_performance.keys())
            performances = list(case_performance.values())
            bars = axes[1, 0].bar(cases, performances, color='skyblue')
            axes[1, 0].set_ylabel('Average Confidence')
            axes[1, 0].set_title('Case Performance Comparison')
            axes[1, 0].tick_params(axis='x', rotation=45)
            
            # Add value labels on bars
            for bar, perf in zip(bars, performances):
                axes[1, 0].text(bar.get_x() + bar.get_width()/2, bar.get_height() + 0.01,
                               f'{perf:.3f}', ha='center', va='bottom')
        else:
            axes[1, 0].set_title('No confidence observations')
        
        # Case transition heatmap
        if case_counts:
            case_list = list(case_counts)
            matrix = [[case_transitions[a, b] for b in case_list] for a in case_list]
            im = axes[1, 1].imshow(matrix, cmap="YlOrRd", vmin=0, vmax=max(1, np.max(matrix)))
            axes[1, 1].set_xticks(range(len(case_list)), case_list, rotation=45)
            axes[1, 1].set_yticks(range(len(case_list)), case_list)
            axes[1, 1].set(title="Case Transition Matrix", xlabel="To case", ylabel="From case")
            fig.colorbar(im, ax=axes[1, 1])
        else:
            axes[1, 1].set_title("No case observations")
        
        plt.tight_layout()
        plt.savefig(os.path.join(self.case_dir, "case_effectiveness_analysis.png"), 
                   dpi=300, bbox_inches='tight')
        plt.close()
        
        # 3. Case Animation
        fig, ax = plt.subplots(figsize=(10, 8))
        
        def animate_case(frame):
            ax.clear()
            
            # Generate synthetic case activity
            cases = ['ACCUSATIVE', 'DATIVE', 'GENITIVE', 'INSTRUMENTAL', 'LOCATIVE']
            activities = np.random.rand(len(cases))
            
            bars = ax.bar(cases, activities, color=['red', 'blue', 'green', 'orange', 'purple'])
            ax.set_ylabel('Case Activity Level')
            ax.set_title(f'Case Activity Animation - Frame {frame}')
            ax.tick_params(axis='x', rotation=45)
            
            return bars
        
        anim = animation.FuncAnimation(fig, animate_case, frames=30, interval=200, blit=True)
        anim.save(os.path.join(self.case_dir, "case_activity_animation.gif"), 
                 writer='pillow', fps=5)
        plt.close()
        
    def generate_swarm_analysis_visualizations(self, simulation_data: Dict[str, Any]):
        """Generate comprehensive swarm analysis visualizations."""

        if nx is None:
            raise ImportError(
                "Swarm analysis visualizations require networkx; install the lexicon extra."
            )
        
        # 1. Swarm Coordination Network
        fig, ax = plt.subplots(figsize=(12, 10))
        
        # Create swarm network
        G = nx.Graph()
        
        # Extract insect interactions
        insects = list(set(event["insect_id"] for event in simulation_data["events"]))
        
        # Add nodes for each insect
        for insect in insects:
            G.add_node(insect, size=1000)
        
        # Add edges based on temporal proximity (simplified)
        for i in range(len(insects)):
            for j in range(i + 1, len(insects)):
                # Simulate interaction strength based on random factors
                interaction_strength = np.random.uniform(0.1, 1.0)
                if interaction_strength > 0.5:
                    G.add_edge(insects[i], insects[j], weight=interaction_strength)
        
        # Draw the network
        pos = nx.spring_layout(G, k=2, iterations=50)
        nx.draw_networkx_nodes(G, pos, node_color='lightgreen', node_size=2000, ax=ax)
        nx.draw_networkx_edges(G, pos, edge_color='gray', alpha=0.6, ax=ax)
        nx.draw_networkx_labels(G, pos, font_size=12, font_weight='bold', ax=ax)
        
        ax.set_title('Swarm Coordination Network', fontsize=16, fontweight='bold')
        ax.axis('off')
        
        plt.tight_layout()
        plt.savefig(os.path.join(self.swarm_dir, "swarm_coordination_network.png"), 
                   dpi=300, bbox_inches='tight')
        plt.close()
        
        # 2. Collective Behavior Analysis
        fig, axes = plt.subplots(2, 2, figsize=(15, 10))
        
        # Swarm synchronization over time
        steps = list(range(0, len(simulation_data["events"]), 10))
        sync_levels = [np.random.uniform(0.6, 0.9) for _ in steps]
        axes[0, 0].plot(steps, sync_levels, 'g-', linewidth=2)
        axes[0, 0].set_xlabel('Simulation Steps')
        axes[0, 0].set_ylabel('Synchronization Level')
        axes[0, 0].set_title('Swarm Synchronization Over Time')
        axes[0, 0].grid(True, alpha=0.3)
        
        # Communication efficiency
        comm_efficiency = [np.random.uniform(0.5, 0.8) for _ in steps]
        axes[0, 1].plot(steps, comm_efficiency, 'b-', linewidth=2)
        axes[0, 1].set_xlabel('Simulation Steps')
        axes[0, 1].set_ylabel('Communication Efficiency')
        axes[0, 1].set_title('Communication Efficiency Over Time')
        axes[0, 1].grid(True, alpha=0.3)
        
        # Task allocation distribution
        tasks = ['Foraging', 'Navigation', 'Communication', 'Defense', 'Reproduction']
        task_allocation = [np.random.uniform(0.1, 0.3) for _ in tasks]
        # Normalize to sum to 1
        task_allocation = np.array(task_allocation) / np.sum(task_allocation)
        
        bars = axes[1, 0].bar(tasks, task_allocation, color=['red', 'blue', 'green', 'orange', 'purple'])
        axes[1, 0].set_ylabel('Allocation Proportion')
        axes[1, 0].set_title('Task Allocation Distribution')
        axes[1, 0].tick_params(axis='x', rotation=45)
        
        # Swarm performance metrics
        metrics = ['Foraging Efficiency', 'Navigation Accuracy', 'Social Cohesion', 'Energy Efficiency']
        performance_scores = [np.random.uniform(0.6, 0.95) for _ in metrics]
        
        bars = axes[1, 1].bar(metrics, performance_scores, color='lightcoral')
        axes[1, 1].set_ylabel('Performance Score')
        axes[1, 1].set_title('Swarm Performance Metrics')
        axes[1, 1].tick_params(axis='x', rotation=45)
        
        # Add value labels
        for bar, score in zip(bars, performance_scores):
            axes[1, 1].text(bar.get_x() + bar.get_width()/2, bar.get_height() + 0.01,
                           f'{score:.3f}', ha='center', va='bottom')
        
        plt.tight_layout()
        plt.savefig(os.path.join(self.swarm_dir, "collective_behavior_analysis.png"), 
                   dpi=300, bbox_inches='tight')
        plt.close()
        
        # 3. Swarm Animation
        fig, ax = plt.subplots(figsize=(12, 8))
        ax.set_xlim(-10, 10)
        ax.set_ylim(-10, 10)
        ax.set_aspect('equal')
        
        # Create insect representations
        insects = ['Honeybee', 'Ant', 'Fruit_Fly']
        colors = ['yellow', 'red', 'blue']
        
        def animate_swarm(frame):
            ax.clear()
            ax.set_xlim(-10, 10)
            ax.set_ylim(-10, 10)
            ax.set_aspect('equal')
            
            # Animate insect positions
            for i, (insect, color) in enumerate(zip(insects, colors)):
                # Create circular motion with different phases
                angle = frame * 0.1 + i * 2 * np.pi / 3
                radius = 3 + i * 1.5
                x = radius * np.cos(angle)
                y = radius * np.sin(angle)
                
                # Draw insect as circle
                circle = Circle((x, y), 0.5, color=color, alpha=0.7)
                ax.add_patch(circle)
                
                # Add insect label
                ax.text(x, y + 0.8, insect, ha='center', va='center', fontsize=10, fontweight='bold')
            
            ax.set_title(f'Swarm Movement Animation - Frame {frame}')
            ax.grid(True, alpha=0.3)
            
            return []
        
        anim = animation.FuncAnimation(fig, animate_swarm, frames=50, interval=100, blit=False)
        anim.save(os.path.join(self.swarm_dir, "swarm_movement_animation.gif"), 
                 writer='pillow', fps=10)
        plt.close()
