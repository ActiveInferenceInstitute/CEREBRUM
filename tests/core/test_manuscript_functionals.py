"""Verify Supplement 1 using finite laws, independently of the model code."""

import json
from math import log
from pathlib import Path

import pytest

MANUSCRIPT = Path(__file__).resolve().parents[2] / "docs/manuscript"


def kl(q, p):
    return sum(x * log(x / y) for x, y in zip(q, p, strict=True))


def check_row(example, *values, label=None):
    cells = [label] if label else []
    cells.extend(f"{value:.6f}" for value in values)
    assert "| " + " | ".join(cells) + " |" in example.splitlines()


def test_finite_case_example():
    section = (
        MANUSCRIPT / "components/supplemental_sections/Supplement_1_Mathematical_Formalization.md"
    )
    example = section.read_text(encoding="utf-8").split("### Worked example with two states", 1)[1]
    example = example.split("## 1.8", 1)[0]
    ledger = json.loads((MANUSCRIPT / "claim_ledger.json").read_text(encoding="utf-8"))
    claims = {
        row["claim_id"].removeprefix("case-example-"): row["value"]
        for row in ledger["claims"]
        if row["claim_id"].startswith("case-example-")
    }
    prior = (claims["prior"], 1 - claims["prior"])
    likelihood = (claims["diagnostic-1"], claims["diagnostic-2"])
    q = (claims["belief-1"], claims["belief-2"])
    assert sum(q) == pytest.approx(1)
    for name, pair in [("prior", prior), ("likelihoods", likelihood), ("recognition law", q)]:
        assert f"{name} ${pair}$" in example

    joint = [p * prob for p, prob in zip(prior, likelihood, strict=True)]
    evidence = sum(joint)
    posterior = tuple(v / evidence for v in joint)
    assert f"Evidence is ${evidence}$ and the exact posterior is ${posterior}$" in example
    accuracy = sum(v * log(prob) for v, prob in zip(q, likelihood, strict=True))
    complexity, surprise, gap = kl(q, prior), -log(evidence), kl(q, posterior)
    vfe = complexity - accuracy
    assert vfe == pytest.approx(surprise + gap)
    check_row(example, complexity, accuracy, surprise, gap, vfe)
    results = dict(complexity=complexity, accuracy=accuracy, surprise=surprise, gap=gap, vfe=vfe)

    # Average posterior KL over both readings before comparing policy scores.
    preference = (claims["preference"], 1 - claims["preference"])
    assert f"P_*(Y=1)={preference[0]:.2f}" in example
    blind = (claims["blind"],) * 2
    assert f"blind sensor has ${blind}$" in example
    for name, sensor in [("Diagnostic", likelihood), ("Blind", blind)]:
        outcomes = [sensor, [1 - x for x in sensor]]
        marginal = []
        gain = ambiguity = cost = 0.0
        for channel, preferred in zip(outcomes, preference, strict=True):
            mass = [v * like for v, like in zip(q, channel, strict=True)]
            prob = sum(mass)
            marginal.append(prob)
            gain += prob * kl([x / prob for x in mass], q)
            ambiguity -= sum(x * log(like) for x, like in zip(mass, channel, strict=True))
            cost -= prob * log(preferred)
        assert marginal == pytest.approx([blind[0], 1 - blind[0]])
        risk = kl(marginal, preference)
        assert cost - gain == pytest.approx(risk + ambiguity)
        check_row(example, risk, ambiguity, gain, cost - gain, label=name)
        results["risk"] = risk
        results[f"{name.lower()}-gain"] = gain
        results[f"{name.lower()}-ambiguity"] = ambiguity
        results[f"{name.lower()}-efe"] = cost - gain

    for field, value in results.items():
        assert claims[field] == round(value, 6), field
