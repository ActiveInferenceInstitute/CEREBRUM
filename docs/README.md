# CEREBRUM Documentation

Welcome to the CEREBRUM documentation. This directory contains comprehensive documentation for the Case-Enabled Reasoning Engine with Bayesian Representations for Unified Modeling (CEREBRUM) framework.

## Overview

CEREBRUM is a synthetic intelligence framework that integrates linguistic case systems with cognitive scientific principles to describe, design, and deploy generative models in an expressive fashion. By treating models as case-bearing entities that can play multiple contextual roles (like declinable nouns), CEREBRUM establishes a formal linguistic-type calculus for cognitive model use, relationships, and transformations.

## Documentation Structure

This documentation is organized as follows:

- **[Manuscript](manuscript/README.md)** — Read the paper and its twelve supplements, find the published PDF, or run the pinned template renderer.
- **[Core Specification](architecture/cerebrum_core_spec.md)**: Defines the core components, interfaces, and behaviors required for a compliant implementation
- **[How It Works](architecture/how_it_works.md)**: Overview of CEREBRUM's core mechanics and architecture
- **[Getting Started](guides/getting_started.md)**: A beginner's guide to help new developers start using CEREBRUM
- **[LEXICON Usage Guide](../src/lexicon/docs/lexicon_usage_guide.md)**: Comprehensive guide for CEREBRUM's linguistic analysis engine
- **[Language Implementations](architecture/language_implementations.md)**: Guidelines for implementing CEREBRUM in different programming languages
- **[Model Examples](guides/model_examples.md)**: Examples of CEREBRUM models in various domains
- **[Active Inference Integration](architecture/active_inference_integration.md)**: Details on how CEREBRUM integrates with Active Inference principles
- **[GNN model specification](../models/README.md)**: The Generalized Notation Notation source of truth for the framework's discrete generative model, its runtime axis orders, the case precision contract, and the pinned upstream revision
- **[Implementation Roadmap](guides/implementation_roadmap.md)**: Phased development plan for implementing the framework
- **[Language Nuance Handling](architecture/language_nuance_handling.md)**: Explanation of how CEREBRUM handles linguistic nuances

### Contributing Guides

- **[Technical Contributions](contributing/contributing_technical.md)**: Guide for developers and technical contributors
- **[Research Contributions](contributing/contributing_research.md)**: Guide for researchers and academic contributors
- **[Documentation Contributions](contributing/contributing_documentation.md)**: Guide for documentation and educational content contributors

### Subdirectories

Each subdirectory has its own index; start there for the full listings.

- **[Diagrams](diagrams/README.md)**: Mermaid diagram sources, templates, and the styling guide
- **[Dialogs](dialogs/README.md)**: Narrative dialog examples illustrating the case system
- **[Discussions](discussions/README.md)**: Archived community discussion notes
- **[Examples](examples/README.md)**: Detailed example playbooks
- **[Insects](insects/README.md)**: Insect cognition case studies and implementation notes
- **[Languages](languages/README.md)**: Natural- and programming-language case analyses
- **[Speculative Design](speculative_design/README.md)**: Experimental design essays

## Gates, generated pages, and the GNN pin

- **[RUN_GUIDE.md](RUN_GUIDE.md)**: the local gate. One entry point (`./run.sh`)
  with separately runnable arms (lint, types, docs, tests, GNN conformance),
  the CI job mapping, and the measured arm timings.
- **[documentation-index.md](documentation-index.md)**: generated flat index of
  every Markdown document under `docs/`. Regenerate with `./run.sh docs-index`;
  `./run.sh docs` fails when it is stale. Never edit it by hand.
- **[_generated/gate-metrics.md](_generated/gate-metrics.md)**: generated
  measured numbers (per-arm wall time, test counts, coverage, static-analysis
  debt, and the comparison against the commands the gate replaced). Regenerate
  with `./run.sh metrics` from the `.gate/` run artifacts.
- **[../.github/GNN.md](../.github/GNN.md)**: the GNN conformance job
  (`gnn conformance (pinned)`) and the pin it reads,
  [`../.github/gnn-pin.json`](../.github/gnn-pin.json) (`gnn-importer-pin/v1`,
  upstream `v6.0.0`, revision `fe5f9cc0d717e71e3855e0029843da4cc98ef3d4`).
- **[../models/README.md](../models/README.md)**: the specification itself, its
  loader (`src/core/gnn.py`), and the drift guard.

Generated pages are views over checked-in sources or run artifacts. If a number
or a file list is wrong, fix the producer and regenerate; do not patch the page.


## Core Concepts

CEREBRUM is built around several key concepts:

1. **Case-Bearing Models**: Cognitive models that can assume different functional roles through case transformations
2. **Linguistic Case System**: Using grammatical cases (nominative, accusative, etc.) to represent model relationships
3. **Active Inference Integration**: Applying free energy minimization to drive model transformations
4. **Intelligence Production Workflows**: Structured workflows for intelligence analysis and production

## Standard Cases

CEREBRUM implements eight standard cases that define different functional roles for models:

| Case | Abbreviation | Function |
|------|--------------|----------|
| Nominative | [NOM] | Model as active agent |
| Accusative | [ACC] | Model as object of process |
| Genitive | [GEN] | Model as source/possessor |
| Dative | [DAT] | Model as recipient |
| Instrumental | [INS] | Model as method/tool |
| Locative | [LOC] | Model as context |
| Ablative | [ABL] | Model as origin/cause |
| Vocative | [VOC] | Model as addressable entity |

## Getting Started

To get started with CEREBRUM:

1. Review the [Getting Started Guide](guides/getting_started.md) for a hands-on introduction
2. Explore the [Core Specification](architecture/cerebrum_core_spec.md) to understand the framework components
3. Study the [Model Examples](guides/model_examples.md) to see concrete implementations
4. Check the [Language Implementations](architecture/language_implementations.md) guide for your preferred language
5. Follow the [Implementation Roadmap](guides/implementation_roadmap.md) for a structured development approach

## Contributing

CEREBRUM is an open-source project and welcomes contributions from researchers, developers, and enthusiasts at all levels of experience. We offer diverse contribution opportunities:

### Contribution Categories

- **Research**: Theoretical development, empirical testing, mathematical refinements
- **Technical**: Core development, language implementations, testing, optimization
- **Documentation**: Educational content, API documentation, tutorials, use cases
- **Examples**: Model demonstrations, domain applications, interactive visualizations
- **Community**: Organizing events, mentoring, content creation, support

### Where to Start

- Browse our [GitHub Issues](https://github.com/ActiveInferenceInstitute/CEREBRUM/issues) for tagged opportunities
- Explore the [Implementation Roadmap](guides/implementation_roadmap.md) for phase-specific contributions
- Check our comprehensive contribution guides:
  - [Technical Contributions](contributing/contributing_technical.md)
  - [Research Contributions](contributing/contributing_research.md)
  - [Documentation Contributions](contributing/contributing_documentation.md)

For specific contribution ideas aligned with the current development phase, see the [Contribution Opportunities by Roadmap Phase](guides/implementation_roadmap.md#contribution-opportunities-by-roadmap-phase) section.

## License

CEREBRUM is released under the [CC BY 4.0](../LICENSE) license.

## Contact

For questions or feedback, please contact:

- Daniel Ari Friedman: <daniel@activeinference.institute>
- Active Inference Institute: <info@activeinference.institute>

## Acknowledgments

CEREBRUM is a project of the Active Inference Institute. We acknowledge the contributions of the active inference community and the theoretical foundations from cognitive science and linguistics that have made this work possible.

## Documentation areas

- [Framework and model architecture](architecture/README.md)
- [Using and extending the framework](guides/README.md)
- [Contributor guides](contributing/README.md)

## Research manuscript

- [CEREBRUM paper and template build](manuscript/README.md)

## What changes when a model takes a different case?

Choose a role from the
[case functions](manuscript/components/main_text/5_case_functions_in_cognitive_models.md)
and follow it through one of the
[workflow transformations](manuscript/components/main_text/6_model_workflows_as_case_transformations.md).
Identify which object is held fixed and how the transformation changes its relation to
other objects. Check the input and output roles before comparing model behavior.
