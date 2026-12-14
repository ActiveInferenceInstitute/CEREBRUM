# Supplement 1: Mathematical Formalization

What changed when a model took a different case? Fit to an observation, an update's effect on fit, and the value of a future experiment answer different questions. Sections 1.1–1.7 keep these quantities separate. We use finite probability laws and natural logarithms (nats). Assume positive evidence and positive denominators on the support of each expectation. Zero-mass events contribute zero.

For a fixed observation, @eq:case-vfe-decomposition separates surprisal from the divergence between the recognition law and the posterior. On the same data, @eq:policy-expected-decrease scores the expected reduction in variational free energy after an update. For a future observation, @eq:policy-efe-decomposition balances outcome preferences and information gain. The two sensors in Section 1.7 illustrate why the last two criteria can disagree.

## 1.1 Variational Free Energy Framework

Fix a model $m$, a case $c$ and an observed outcome $o$. Write $p_c(s,o)=p_c(s)p_c(o\mid s)$ for the normalized joint law of hidden state and outcome after the case transformation $T_c(m)$. The recognition law $q_c(s)$ may depend on $o$. Bayes' rule gives

$$
\begin{aligned}
F_c(q_c;o)
 &= D_{\rm KL}(q_c\parallel p_c(s)) - \mathbb E_{q_c}[\log p_c(o\mid s)] \\
 &= -\log p_c(o) + D_{\rm KL}(q_c\parallel p_c(s\mid o)).
\end{aligned}
$$ {#eq:case-vfe-decomposition}

The first line is complexity minus accuracy. Averaging the log likelihood under the prior would generally change the objective. The second line shows that $-F_c$ is the evidence lower bound (ELBO) on $\log p_c(o)$. Minimizing $F_c$ tightens the bound, with equality exactly at the posterior.

## 1.2 Markov Blanket Formulation

For a node $M$ in a Bayesian network, the parents, children and other parents of its children form a Markov blanket $\mathrm{MB}(M)$. If a case exposes only some of these variables, describe the interface by a set

$$B_c(M)\subseteq\mathrm{MB}(M).$$ {#eq:case-blanket-subset}

The label $c$ selects the interface. Conditional independence given the full blanket need not hold given $B_c(M)$ alone.

## 1.3 Precision-Weighted Case Selection

For a finite menu $\mathcal C$ of cases scored on the same data, abbreviate $F_c(q_c;o)$ by $F_c$. One possible allocation with a uniform base measure is

$$\beta(c,m)=\frac{\exp(-\gamma F_c)}{\sum_{d\in\mathcal C}\exp(-\gamma F_d)}.$$ {#eq:case-softmax-weight}

The inverse temperature $\gamma\geq 0$ sets how strongly the allocation favors low scores. Zero gives a uniform distribution. At unit temperature and exact posteriors these are Bayesian case probabilities under equal case priors. Observation precision (inverse variance in one Gaussian dimension) instead affects the normalized likelihood, including its normalizing factor.

## 1.4 Dynamical Implementation

Keep the case, data and generative law fixed. Let $q_\theta$ have differentiable free energy $F_c(\theta)$ in unconstrained coordinates $\theta$. For $\kappa_c>0$ the continuous flow obeys

$$\dot\theta=-\kappa_c\nabla_\theta F_c,\qquad
\frac{dF_c}{dt}=-\kappa_c\|\nabla_\theta F_c\|^2\leq 0.$$ {#eq:case-gradient-flow}

This follows by the chain rule. A finite step or a switch of case requires its own decrease check.

## 1.5 Expected Decrease and Expected Free Energy

**Change in fit.** Take $x$ to record a current belief and case $c$ for fixed data. Let $f(x)$ be its variational free energy. Given action probabilities $\pi(a\mid x)$ and a normalized update kernel $K(x'\mid x,a)$ on a finite set of configurations, the mean decrease is

$$D_\pi(x)=\sum_{a,x'}\pi(a\mid x)K(x'\mid x,a)[f(x)-f(x')].$$ {#eq:policy-expected-decrease}

A decrease is positive here. The signed change $\Delta F$ in @eq:case-transition-difference subtracts the initial value from the final value instead. If the starting configuration is uncertain, average $D_\pi(x)$ over its specified law.

**Value of a future observation.** Use the risk and ambiguity convention for expected free energy (EFE) [@parrfriston2019]. Conditional on the current information, a policy predicts a future state $S$ and outcome $Y$ with joint law $Q_\pi(s,y)=r_\pi(s)L_\pi(y\mid s)$. Write $u_\pi(y)=\sum_s Q_\pi(s,y)$ and let $P_*$ be a normalized preference distribution over outcomes. Then

$$
\begin{aligned}
G(\pi)&=D_{\rm KL}(u_\pi\parallel P_*)+\sum_s r_\pi(s)H(L_\pi(\cdot\mid s))\\
&=\mathbb E_{u_\pi}[-\log P_*(Y)]-I_{Q_\pi}(S;Y).
\end{aligned}
$$ {#eq:policy-efe-decomposition}

Here $H$ is Shannon entropy. The first line adds outcome risk and ambiguity. In the second, $I=H(Y)-H(Y\mid S)$ rewards informative experiments when minimizing $G$. Supplement 9.2.3 derives the identity in @eq:predictive-efe-decomposition. Maximizing $D_\pi$ need not minimize $G$.

**Scope.** Generalised free energy is a separate variational construction [@parrfriston2019]. It treats future outcomes as latent variables and includes observed terms and a policy divergence. Its future term can include a state complexity cost evaluated on a candidate state law. Neither the decrease nor this predictive EFE alone computes that functional.

## 1.6 Bayesian Model Comparison Between Cases

For competing cases on the same observation space with the same data and reference measure, the Bayes factor is

$$BF_{12}=\frac{p_{c_1}(o)}{p_{c_2}(o)},\qquad
p_c(o)=\sum_s p_c(s)p_c(o\mid s).$$ {#eq:case-bayes-factor}

Posterior odds equal prior odds times $BF_{12}$. The approximation $\log BF_{12}\approx F_{c_2}-F_{c_1}$ is exact when the two posterior KL gaps in Section 1.1 are equal. Otherwise their difference can reverse the ranking.

## 1.7 Case-Specific Free Energy

When cases share a prior $p(s\mid m)$, only the recognition law and likelihood need vary in

$$F_c=D_{\rm KL}(q_c\parallel p(s\mid m))-\mathbb E_{q_c}[\log p(o\mid s,c,m)].$$ {#eq:model-case-vfe}

This is a specialization of Section 1.1. A case that changes the prior must use the resulting case-specific law throughout. The finite example below illustrates these definitions, independently of the software's quadratic prediction-error score.

### Worked example with two states

**Inference.** In state order $(1,2)$ take prior $(0.5, 0.5)$, likelihoods $(0.8, 0.2)$ for the observed event $o=1$, and recognition law $(0.6, 0.4)$. The binary likelihood for $o=0$ is the complement. Evidence is $0.5$ and the exact posterior is $(0.8, 0.2)$. Substituting the exact posterior for the recognition law reduces $F_c$ by the posterior KL below. The two ways to compute $F_c$ agree before rounding.

| Complexity | Accuracy | Surprise | Posterior KL | VFE |
|---:|---:|---:|---:|---:|
| 0.020136 | -0.777661 | 0.693147 | 0.104650 | 0.797797 |

**Planning.** Keep the state fixed, use the recognition law as the forecast, and set $P_*(Y=1)=0.70$. A diagnostic sensor has likelihoods $(0.8, 0.2)$ for $Y=1$. A blind sensor has $(0.56, 0.56)$. Both predict $u_\pi(1)=0.56$. Suppose neither action changes the current fit before the reading arrives, so $D_\pi=0$ for both.

| Sensor | Risk | Ambiguity | Information gain | EFE |
|---|---:|---:|---:|---:|
| Diagnostic | 0.043556 | 0.500402 | 0.185527 | 0.543959 |
| Blind | 0.043556 | 0.685930 | 0.000000 | 0.729486 |

The diagnostic sensor wins by its information gain. The blind sensor leaves beliefs unchanged after either reading. Identical forecast marginals and identical current decreases therefore do not imply identical EFE.

## 1.8 Core Linguistic Case Equations

The tuple in @eq:case-model-object lists the parts of a case-bearing model. The example in @eq:contextual-selection-example shows how a context can affect the choice of case. Once the case is chosen, how might the model respond?

The following illustrative message updates use $\leftarrow$ to distinguish assignment from equality. Here $\kappa$ denotes a gain.

$$\text{Nominative [NOM]}: \mu^0 \leftarrow \mu^0 + \kappa_{NOM} \cdot (\mu^1 - \mu^0)$$ {#eq:nominative-update}
*(Lower-level prediction $\mu^0$ updated by top-down prediction $\mu^1$, weighted by $\kappa_{NOM}$)*

$$\text{Accusative [ACC]}: \varepsilon^1 \leftarrow \varepsilon^1 + \kappa_{ACC} \cdot (\varepsilon^0 - \varepsilon^1)$$ {#eq:accusative-update}
*(Higher-level error $\varepsilon^1$ updated by bottom-up error $\varepsilon^0$, weighted by $\kappa_{ACC}$)*

$$\text{Dative [DAT]}: \mu^0 \leftarrow \mu^0 + \kappa_{DAT} \cdot (data - \mu^0)$$ {#eq:dative-update}
*(Lower-level prediction $\mu^0$ updated directly by incoming 'data', weighted by $\kappa_{DAT}$)*

$$\text{Genitive [GEN]}: output = \mu^0 + \kappa_{GEN} \cdot \eta$$ {#eq:genitive-output}
*(Output generated based on lower-level prediction $\mu^0$, weighted by $\kappa_{GEN}$ and noise $\eta$)*

$$\text{Instrumental [INS]}: process = f(\mu^1, \varepsilon^0) \cdot \kappa_{INS}$$ {#eq:instrumental-process}
*(Process defined as a function of top-down prediction and bottom-up error, scaled by $\kappa_{INS}$)*

$$\text{Vocative [VOC]}: activation = \sigma(\kappa_{VOC} \cdot sim(id, address))$$ {#eq:vocative-activation}
*(Activation determined by similarity between model's identity and the addressing signal, weighted by $\kappa_{VOC}$)*

## 1.9 Precision-Weighted Mixture of Cases

For the allocation in Section 1.3, the index $i$ runs over each eligible case exactly once.

$$\beta(c,m) = \frac{\exp(-\gamma \cdot F(c,m))}{\sum_i \exp(-\gamma \cdot F(c_i,m))}$$ {#eq:model-case-weight}

The resulting probabilities can also weight different roles in an ensemble.

## 1.10 Composite Free Energy

A relevance-weighted score for a mixture of cases is

$$F_{\beta}(m) = \sum_c \beta(c,m) \cdot F(c,m) \cdot R(c)$$ {#eq:composite-weighted-energy}

Here $R(c)\geq0$ sets the relevance of case $c$. This score generally differs from variational free energy for a latent case. With case prior $w$ and posterior weights $\beta$, that objective is $\sum_c\beta(c,m) F_c+D_{\rm KL}(\beta\parallel w)$ by the KL chain rule.

## 1.11 Conjunction of Models

For composite systems combining multiple models, the Conjunctive case [CNJ] has a specialized free energy:

$$F_{CNJ} = D_{KL}[q(s|CNJ,m) || p(s|m)] - \mathbb{E}_{q(s|CNJ,m)}[\log p(o|s,\{m_i\})]$$ {#eq:conjunctive-energy}

This formulation accounts for emergent properties arising from model interactions, where $\{m_i\}$ represents the set of constituent models.

## 1.12 Conjunctive Mean Distribution

The mean prediction in the Conjunctive case is:

$$\mu^{CNJ} = \sum_i w_i \cdot \mu_i + \kappa_{CNJ} \cdot (\prod_i \mu_i - \sum_i w_i \cdot \mu_i)$$ {#eq:conjunctive-belief}

This combines weighted averages with multiplicative interactions, controlled by $\kappa_{CNJ}$, representing nonlinear emergent effects.

## 1.13 Recursive Case Formulation

To add the Recursive case [REC] to the menu, sum over non-recursive cases in the first denominator term below.

$$\beta(REC,m) = \frac{\exp(-\gamma \cdot F(REC,m))}{\sum_i \exp(-\gamma \cdot F(c_i,m)) + \exp(-\gamma \cdot F(REC,m))}$$ {#eq:recursive-weight}

This creates a distinct pathway for models to operate on themselves, enabling self-modification capabilities.

## 1.14 Glossary of Variables

- $a$: Action (in MDP context, often selecting a case transition)
- $\alpha$: Learning rate (in Neural Process Models context)
- $BF$: Bayes Factor (for comparing model evidence between cases)
- $c, c_i, c', c_1, c_2$: Linguistic case assignment (e.g., NOM, ACC, specific case instances)
- $B_c(M)$: Blanket variables exposed by case $c$
- **Case Transformation**: An operation that changes the functional role (case) of a model within the system
- **CEREBRUM**: Case-Enabled Reasoning Engine with Bayesian Representations for Unified Modeling
- $D_{KL}$: Kullback-Leibler divergence
- $\text{data}$: Input data (in Dative case message passing; Section 1.8)
- **Declinability**: The capacity of a generative model within CEREBRUM to assume different morphological and functional roles (cases) through transformations
- $E_p[\cdot]$: Expectation with respect to distribution $p$ (Information Geometry)
- $\mathbb{E}[\cdot]$: Expectation operator
- $F$: Variational Free Energy
- $G(\pi)$: Predictive expected free energy for policy $\pi$
- $D_\pi(x)$: Expected decrease in the current fit objective under update kernel $K$
- $F_{\beta}(m)$: Relevance-weighted score for model $m$
- $F_{CNJ}$: Free energy for the speculative Conjunctive case
- $f(...)$: Function (used generally; e.g., in Instrumental message passing; Section 1.8)
- $g_{ij}$: Fisher information metric tensor component (Information Geometry)
- $i, j$: Indices for summation or tensor components
- $L(M)$: Lyapunov function for model $M$ (Dynamical Systems section)
- $m, M$: Cognitive model
- $\{m_i\}$: Assembly or set of connected models
- $\text{MB}(M)$: Markov blanket of model $M$
- **Morphological Marker (Computational Analogue)**: Specific computational properties (e.g., active interfaces; parameter access patterns; update dynamics) that signal a model's current case assignment within CEREBRUM
- $n$: Model parameter count (Complexity section)
- $O(...)$: Big O notation for computational complexity
- $o$: Observations or sensory data
- $\text{output}$: Output generated by a model (in Genitive case; Section 1.8)
- $p(s|...)$: Prior distribution over hidden states $s$
- $p(o|...)$: Likelihood distribution of observations $o$
- $p(x\mid\theta)$: Probability distribution of data $x$ given parameters $\theta$ (Information Geometry)
- $\text{process}$: Result of a process executed by a model (in Instrumental case; Section 1.8)
- $q(s|...)$: Approximate posterior distribution over hidden states $s$
- $R(c)$: Relevance of case $c$
- $REC$: Speculative Recursive case assignment
- $s$: Hidden states of a model
- $s'$: Next state in an MDP
- $t$: Time variable (in gradient descent context; Section 1.4)
- $T_c$: Transformation to case $c$
- $T(s'|s,a)$: State transition function in MDP (probability of transitioning to state $s'$ from state $s$ given action $a$)
- $w_i$: Model-specific weighting factors (in Conjunctive case; Section 1.12)
- $\Delta F$: Final minus initial variational free energy
- $\Delta w_{ij}$: Change in synaptic weight between neuron $i$ and $j$ (Neural Process Models section)
- $\beta(c,m)$: Probability weight assigned to model $m$ in case $c$
- $\gamma$: Inverse temperature parameter (controlling precision allocation sharpness)
- $\epsilon_i$: Error signal of neuron $i$ (Neural Process Models section)
- $\varepsilon^0, \varepsilon^1$: Error signals used in message passing (representing prediction errors at adjacent hierarchical levels; Section 1.8)
- $\eta$: Noise term (Section 1.8)
- $\kappa_c$: Case-specific learning rate or message gain
- $\mu^0, \mu^1$: Mean values used in message passing (representing predictions or beliefs at adjacent hierarchical levels)
- $\mu^{CNJ}$: Mean value resulting from Conjunctive case message passing
- $\pi(a|s)$: Policy in MDP (probability of taking action $a$ in state $s$)
- $\sigma'(a_j)$: Derivative of activation function of neuron $j$ (Neural Process Models section)
- $\theta, \theta_i, \theta_j$: Model parameters
