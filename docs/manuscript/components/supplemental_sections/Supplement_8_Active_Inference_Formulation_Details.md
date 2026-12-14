# Supplement 8: Active Inference Formulation Details

This supplement provides detailed mathematical derivations and formulations connecting the Active Inference framework to the CEREBRUM case system.

## 8.1 Generative Model Specification

Let $S$, $A$ and $\Omega$ be the hidden-state, action and observation spaces. Condition on a case $C$ and a fixed action sequence. A shared precision parameter $\lambda$ has prior $p(\lambda\mid C)$. Distinguish it from a policy $\pi$ and from the case inverse temperature $\gamma$. For horizon $T\geq1$ take

$$
\begin{aligned}
&p(o_{1:T},s_{1:T},\lambda\mid a_{1:T-1},C)\\
&=p(\lambda\mid C)p(s_1\mid C)
\prod_{t=1}^{T}p(o_t\mid s_t,\lambda,C)
\prod_{t=2}^{T}p(s_t\mid s_{t-1},a_{t-1},C).
\end{aligned}
$$ {#eq:case-trajectory-law}

The first state needs no predecessor. For $T=1$ the transition product is one. Fixing $\lambda$ recovers a case-specific likelihood as in Supplement 1.

## 8.2 Free Energy Principle in CEREBRUM

For one observation let $z=(s,\lambda)$ and let $q$ be a normalized recognition law over $z$. Under the support conditions of Supplement 1,

$$
\begin{aligned}
F[q,C]&=D_{\rm KL}(q\parallel p(z\mid o,C))-\log p(o\mid C)\\
&=\mathbb E_q[\log q(z)-\log p(z,o\mid C)]\\
&=D_{\rm KL}(q\parallel p(z\mid C))-\mathbb E_q[\log p(o\mid z,C)].
\end{aligned}
$$ {#eq:case-vfe-identity}

Complexity measures divergence from the prior in nats. Accuracy is expected log likelihood. Computing either term has a separate runtime cost. One may sum per-step scores for a sequence, but a joint trajectory ELBO requires specifying the trajectory recognition law and accounting for transition dependence.

### 8.2.1 Relationship Between Free Energy and Case Transformations

Case transformations in CEREBRUM can be characterized by changes in the free energy landscape:

$$\Delta F[C_1 \rightarrow C_2] = F[q, C_2] - F[q, C_1]$$ {#eq:case-transition-difference}

This difference may have either sign. For a collection of models, one possible coordination score is

$$F_{\rm total}=\sum_i F[q_i,C_i]+\sum_{i<j} I_{Q}(S_i;S_j).$$ {#eq:case-network-objective}

The second term penalizes pairwise dependence under a specified joint law $Q$ of the model states for the current cases. Marginal beliefs alone do not determine it. This design choice requires separate justification as a joint variational objective.

### 8.2.2 Mapping Between Active Inference and CEREBRUM

| Active Inference Concept | CEREBRUM Implementation | Mathematical Formulation |
|--------------------------|------------------------|--------------------------|
| Generative Model | Case-dependent joint | $p(o,z\mid C)$ |
| Variational Density | Case-specific beliefs | $q(z)$ |
| Free Energy | Fit to data | $F[q,C]$ |
| Policy Evaluation | Case transition | $G(\pi)$ |
| Precision Parameters | Likelihood precision | $\lambda$ |
| Belief Updating | Mean-field update | $q_i\propto\exp(\mathbb E_{q_{-i}}[\log p(o,z\mid C)])$ |
| Expected Free Energy | Future planning | Risk plus ambiguity (Supplement 1) |
| Markov Blankets | Case interfaces | $B_C(M)\subseteq\mathrm{MB}(M)$ |
| Hierarchical Models | Case Transformation Sequences | $C_1 \rightarrow C_2 \rightarrow C_3$ |
| Action Selection | Case-Based Policy | $\pi^*(C) = \arg\min_\pi G(\pi\mid C)$ |
| Prediction Errors | Case-Specific Prediction Errors | $\varepsilon_C = o - g(s, C)$ |
| Active Inference | Active Case Management | Minimizing $F[q, C]$ through case selection |

### 8.2.3 Case-Specific Free Energy Applications

The following case scores use fixed likelihood parameters. Weighting selected terms produces surrogate losses. Their negatives need not bound log evidence for the original model. For DAT take $s=(s_1,s_2)$.

$$F_{NOM}[q] = D_{KL}[q(s) || p(s | C_{NOM})] - \alpha_{NOM} \cdot E_q[\log p(o | s, C_{NOM})]$$ {#eq:nominative-conditional-objective}

$$F_{ACC}[q] = \beta_{ACC} \cdot D_{KL}[q(s) || p(s | C_{ACC})] - E_q[\log p(o | s, C_{ACC})]$$ {#eq:accusative-conditional-objective}

$$F_{DAT}[q] = D_{KL}[q(s) || p(s_1, s_2 | C_{DAT})] - E_q[\log p(o | s, C_{DAT})]$$ {#eq:dative-conditional-objective}

$$F_{INS}[q] = D_{KL}[q(s, a) || p(s, a | C_{INS})] - E_q[\log p(o | s, a, C_{INS})]$$ {#eq:instrumental-conditional-objective}

$$F_{GEN}[q] = D_{KL}[q(s) || p(s | C_{GEN})] - E_q[\log p(o | s, C_{GEN})] + \lambda_{GEN} \cdot E_q[\log p(r | s, C_{GEN})]$$ {#eq:genitive-conditional-objective}

Where:
- $\alpha_{NOM}$ weights accuracy in the Nominative case
- $\beta_{ACC}$ weights complexity in the Accusative case, independently of the selection weights $\beta(c,m)$
- $p(s_1, s_2 | C_{DAT})$ captures the mediating role of Dative case connecting two state spaces
- $p(s, a | C_{INS})$ jointly represents states and actions in Instrumental case
- $\lambda_{GEN} \cdot E_q[\log p(r | s, C_{GEN})]$ adds a relational term for Genitive case

These specialized forms enable principled adaptation of free energy minimization to different functional contexts.

#### Information Flow Patterns Across Case Transformations

A transition from NOM to ACC shifts emphasis from prediction to error correction. A change from NOM or ACC to DAT gives incoming data a mediating role. INS exposes action-dependent likelihoods and GEN can score relational outputs. None of these changes determines the sign of $\Delta F$ alone. For example, with a common prior and fixed $q$ the unweighted difference reduces to

$$\Delta F=\mathbb E_q\left[\log\frac{p(o\mid s,C_1)}{p(o\mid s,C_2)}\right].$$ {#eq:case-log-likelihood-ratio}

This comparison requires the same observation and common support. Changes to $q$ or the prior also affect the complexity difference.

#### Multi-Scale Free Energy Minimization

One can propose objectives at three scales.

1. **Within-Case Scale**: Each model minimizes free energy according to its current case assignment
   $$F_i[q_i, C_i] \to \min$$ {#eq:local-energy-minimization}

2. **Transformation Scale**: Case transformations are selected to minimize expected free energy
   $$G(\pi_{C_1 \rightarrow C_2}) \to \min$$ {#eq:transition-efe-minimization}

3. **System Scale**: One may optimize the coordination score in Section 8.2.1 across feasible configurations.
   $$F_{\rm total}\to\min$$ {#eq:global-energy-minimization}

This multi-scale optimization aligns with the nested Markov blanket formulation in the Free Energy Principle, where each scale offers a distinct perspective on the same underlying dynamics.

Each case modifies this formulation by emphasizing different components:

- **Nominative Case [NOM]**: Emphasizes accuracy of predictions, with higher precision on the likelihood term.
- **Accusative Case [ACC]**: Emphasizes complexity reduction through effective belief updates.
- **Dative Case [DAT]**: Balances complexity and accuracy for information mediation.
- **Instrumental Case [INS]**: Emphasizes action-dependent state transitions.

For fixed observations an optional switching penalty gives

$$F_{\rm trans}=F[q_2,C_2]+\rho D_{\rm KL}(q_2\parallel q_1),\qquad \rho\geq0.$$ {#eq:transition-kl-penalty}

Both laws must refer to the same variables. Finite cost for $\rho>0$ requires finite KL in the indicated direction. Section 8.8.3 gives the corresponding planning variant.

## 8.3 Message Passing Schemes

For a model $M$ with case $C$, belief updates follow a variational message passing scheme. Assuming factorized approximate posteriors:

$$q(s, \lambda) = \prod_i q(s_i) \prod_j q(\lambda_j)$$ {#eq:mean-field-factorization}

The update equations for each factor take the form:

$$q(s_i) \propto \exp(E_{q(\backslash s_i)}[\log p(o, s, \lambda | C)])$$ {#eq:latent-coordinate-update}

$$q(\lambda_j) \propto \exp(E_{q(\backslash \lambda_j)}[\log p(o, s, \lambda | C)])$$ {#eq:precision-coordinate-update}

where $q(\backslash x)$ denotes the approximate posterior for all variables except $x$.

These updates are implemented as message passing operations, with the form of messages determined by the model's case. Here the example messages hold precision fixed.

- **Nominative [NOM]** messages emphasize prediction generation:
  $$m_{\text{NOM}}(s_i \rightarrow o) = E_{q(s_{\backslash i})}[\log p(o | s, C=\text{NOM})]$$ {#eq:nominative-message}

- **Accusative [ACC]** messages emphasize belief updates:
  $$m_{\text{ACC}}(o \rightarrow s_i) = E_{q(s_{\backslash i})}[\log p(o | s, C=\text{ACC})]$$ {#eq:accusative-message}

- **Dative [DAT]** messages emphasize mediation:
  $$m_{\text{DAT}}(s_i \rightarrow s_j) = E_{q(s_{\backslash \{i,j\}})}[\log p(s_j | s_i, C=\text{DAT})]$$ {#eq:dative-message}

## 8.4 Expected Free Energy (EFE) for Case Selection

Let $\pi$ specify a candidate transformation. Construct its predictive law $Q_\pi(s,y)$ before observing the next reading. In the notation of Supplement 1,

$$
\begin{aligned}
G(\pi)&=-\sum_y u_\pi(y)\log P_*(y)-I_{Q_\pi}(S;Y),\\
I_{Q_\pi}(S;Y)&=\sum_{y:u_\pi(y)>0}u_\pi(y)
D_{\rm KL}(Q_\pi(s\mid y)\parallel r_\pi).
\end{aligned}
$$ {#eq:policy-preference-information}

The conditional state law follows from the same forecast as the predictive marginal $r_\pi$. A divergence between two likelihood models does not measure this gain. For a finite feasible set, choose a minimizer of $G$ or sample with weights proportional to $\exp(-\gamma G(\pi))$. Here $\gamma$ is a policy inverse temperature. Supplement 10 gives the case selection algorithm.

## 8.5 Precision Dynamics

Suppose likelihood block $i$ has $d_i$ conditionally independent Gaussian errors with common precision $\lambda_i>0$. Write $\varepsilon_i$ for the residual vector. With independent precision priors and the mean-field assumption of Section 8.3, the update is

$$q(\lambda_i)\propto p(\lambda_i\mid C)\lambda_i^{d_i/2}
\exp\left(-\tfrac12\lambda_i\mathbb E_{q(s)}[\|\varepsilon_i\|^2]\right).$$ {#eq:precision-posterior}

The power of $\lambda_i$ comes from the Gaussian normalizer. It cannot be omitted when inferring precision. Cases may change the prior on precision. These observation parameters are distinct from the inverse temperature in policy selection.

## 8.6 Connections to POMDPs

The CEREBRUM Active Inference formulation extends the traditional POMDP framework in several key ways:

1. **State Space Expansion**: States include not just environmental variables but also case assignments, interface configurations, and precision parameters.

2. **Action Space Enrichment**: Actions include case transformations alongside traditional actions, enabling models to modify their functional roles.

3. **Policy Evaluation**: A planning objective can combine preference cost and information gain as in Section 8.4.

4. **Belief Dynamics**: Case-dependent variational inference can approximate exact Bayesian belief updates.

The mapping between POMDP and CEREBRUM components can be formalized as:

| POMDP Component | CEREBRUM Extension |
|-----------------|-------------------|
| States $s$ | States $s$ + Case assignment $C$ |
| Actions $a$ | Actions $a$ + Case transformations |
| Transition $T(s'\mid s,a)$ | Case-dependent transitions $T(s'\mid s,a,C)$ |
| Observations $o$ | Observations with case-specific attention $o_C$ |
| Observation model $O(o\mid s)$ | Case-dependent observation model $O(o\mid s,C)$ |
| Reward function $R(s,a)$ | Outcome preferences $P_*$ in the planning objective |
| Value function $V(b)$ | Policy score $G(\pi)$, minimized |

This mapping shows how CEREBRUM specializes the POMDP framework through its case-based structure and free energy optimization approach.

## 8.7 Neurobiological Connections and Computational Complexity

### 8.7.1 Neurobiological Plausibility of Case-Based Active Inference

CEREBRUM's case-based active inference formulation connects to several neurobiological mechanisms:

| CEREBRUM Component | Neurobiological Correlate | Functional Role |
|-------------------|---------------------------|-----------------|
| Case Assignment | Neuromodulation | Context-dependent processing modes |
| Precision Parameters | Dopaminergic/Cholinergic Modulation | Attentional allocation and learning rate control |
| Message Passing | Canonical Microcircuits | Implementation of predictive coding |
| Case Transformation | Neural Gain Control | Dynamic reconfiguration of functional connectivity |
| Free Energy Minimization | Hierarchical Predictive Processing | Prediction error minimization across cortical hierarchies |
| Expected Free Energy | Prefrontal Planning | Counterfactual reasoning about future states |
| Markov Blankets | Functional Segregation | Maintaining conditional independence between neural subsystems |

The mapping demonstrates how CEREBRUM's formal apparatus aligns with empirical findings in neuroscience, particularly regarding:

1. **Multiple Simultaneous Objectives**: The brain optimizes multiple objectives simultaneously (accuracy, complexity, exploration), which maps to CEREBRUM's case-specific free energy formulations.

2. **Context-Sensitivity**: Neural circuits reconfigure based on contextual demands, similar to case transformations in CEREBRUM.

3. **Hierarchical Processing**: The brain implements hierarchical predictive processing, with distinct information flows matching CEREBRUM's case-specific message passing schemes.

### 8.7.2 Computational Complexity Implications

The table illustrates individual operations under particular implementations. In particular, a linear-time NOM prediction assumes bounded transition fan-out. Supplement 7 gives the cost of dense one-step policy scoring.

| Case | Time Complexity | Space Complexity | Dominant Operation |
|------|----------------|------------------|-------------------|
| NOM | $O(n)$ | $O(n)$ | Forward prediction |
| ACC | $O(n \log n)$ | $O(n)$ | Belief update |
| DAT | $O(nm)$ | $O(n+m)$ | Information mediation |
| GEN | $O(n^2)$ | $O(n^2)$ | Relational modeling |
| INS | $O(na)$ | $O(n+a)$ | Action selection |
| VOC | $O(\log n)$ | $O(1)$ | Attention allocation |

Where:
- $n$ is the dimensionality of state space
- $m$ is the dimensionality of connected model's state space
- $a$ is the dimensionality of action space

This complexity analysis reveals an important tradeoff: case assignments effectively manage computational resources by directing attention to specific aspects of inference. The system can strategically transform between cases to optimize computational efficiency based on current demands.

For a system with $k$ models in potentially different cases, the total computational complexity is bounded by:

$$O\left(\sum_{i=1}^{k} C(C_i) + \sum_{i,j} T(C_i, C_j)\right)$$ {#eq:case-network-complexity}

Where $C(C_i)$ is the complexity of inference in case $C_i$ and $T(C_i, C_j)$ is the transformation cost between cases.

This formulation demonstrates how CEREBRUM achieves scalable active inference through distributed processing and strategic case management, enabling computationally efficient implementation of the Free Energy Principle in complex systems.

## 8.8 Comparison with Other Active Inference Frameworks

CEREBRUM's case-based formulation of active inference extends traditional frameworks in several key directions. This section provides a mathematical comparison with other prominent active inference formalisms.

### 8.8.1 Comparative Free Energy Formulations

| Framework | Free Energy Formulation | Key Distinguishing Features |
|-----------|------------------------|------------------------------|
| **Standard** | $\mathbb E_q[\log q(s)-\log p(o,s)]$ | A single latent state |
| **Hierarchical** | $\mathbb E_q[\log q(z)-\log p(o,z)]$ | $z$ stacks all latent levels |
| **Deep** | $\mathbb E_q[\log q(z)-\log p(o,z)]$ | $z$ includes any uncertain network parameters |
| **CEREBRUM** | $\mathbb E_q[\log q(z)-\log p(o,z\mid C)]$ | $z=(s,\lambda)$ as in Section 8.2 |

The key mathematical distinction of CEREBRUM is the explicit parameterization of both the generative model and approximate posterior by the case assignment $C$, which enables dynamic reconfiguration of functional roles through case transformations.

### 8.8.2 Relationship to Variational Message Passing

Standard variational message passing updates take the form:

$$\log q(s_i) = E_{q(s_{\backslash i})}[\log p(o, s)] + \text{const}$$ {#eq:standard-log-update}

CEREBRUM generalizes this to case-dependent message passing:

$$\log q(s_i | C) = E_{q(s_{\backslash i}|C)}[\log p(o, s | C)] + \text{const}$$ {#eq:conditional-log-update}

The case parameter $C$ modifies both the form of the joint distribution $p(o, s | C)$ and the factorization of the approximate posterior $q(s | C)$.

### 8.8.3 Extensions to Expected Free Energy

For a fixed pair of cases one may add a switching cost to the predictive objective in Section 8.4. With a current belief $q_1$ and a policy-dependent candidate belief $q_{2,\pi}$ on the same state space,

$$J(\pi)=G(\pi)+\rho D_{\rm KL}(q_{2,\pi}\parallel q_1).$$ {#eq:policy-switch-cost}

This regularizer penalizes changes in belief. It is distinct from information gain, which averages over possible future readings. With finite KL, setting $\rho=0$ recovers the unpenalized EFE.

### 8.8.4 Mathematical Advances Over Prior Work

CEREBRUM makes several mathematical contributions to active inference theory:

1. **Case-Parameterized Generative Models**: The explicit conditioning of the generative model on case assignment $p(o, s | C)$ provides a formal mechanism for dynamic reconfiguration of functional roles.

2. **Transformation-Specific Free Energy**: The introduction of transformation costs in the free energy functional $F_{\text{trans}}$ enables principled evaluation of case transformations.

3. **Multi-Scale Free Energy Minimization**: The hierarchical organization of free energy minimization (within-case, transformation, system) provides a formal account of nested optimization processes.

4. **Precision-Weighted Case Selection**: The softmax formulation of case selection with precision weighting $\beta(c, m)$ formalizes how systems adaptively allocate resources across competing functional roles.

These advances extend active inference beyond its traditional formulation as a theory of brain function to a more general computational framework for adaptive systems with dynamic functional reconfiguration.
