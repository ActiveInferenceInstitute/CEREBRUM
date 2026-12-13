"""Verify Supplement 1 against explicit finite laws, independent of model code."""

from math import log
from pathlib import Path

import pytest

SUPPLEMENTS = (
    Path(__file__).resolve().parents[2] / "docs/manuscript/components/supplemental_sections"
)


def kl(q, p):
    return sum(x * log(x / y) for x, y in zip(q, p, strict=True))


def check_row(example, *values, label=None):
    cells = [label] if label else []
    cells.extend(f"{value:.6f}" for value in values)
    assert "| " + " | ".join(cells) + " |" in example.splitlines()


def test_finite_case_example():
    text = (SUPPLEMENTS / "Supplement_1_Mathematical_Formalization.md").read_text(encoding="utf-8")
    example = text.split("### Worked example with two states", 1)[1].split("## 1.8", 1)[0]
    prior, likelihood, q = (0.5, 0.5), (0.8, 0.2), (0.6, 0.4)
    for pair in (prior, likelihood, q):
        assert str(pair) in example
    joint = [p * prob for p, prob in zip(prior, likelihood, strict=True)]
    evidence = sum(joint)
    posterior = [v / evidence for v in joint]
    accuracy = sum(v * log(prob) for v, prob in zip(q, likelihood, strict=True))
    vfe = kl(q, prior) - accuracy
    assert vfe == pytest.approx(-log(evidence) + kl(q, posterior))
    check_row(example, kl(q, prior), accuracy, -log(evidence), kl(q, posterior), vfe)

    # Estimate information by averaging posterior KL over both possible readings.
    preference = (0.7, 0.3)
    assert f"P_*(Y=1)={preference[0]:.2f}" in example
    for name, sensor in [("Diagnostic", likelihood), ("Blind", (0.56, 0.56))]:
        assert str(sensor) in example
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
        assert marginal == pytest.approx([0.56, 0.44])
        risk = kl(marginal, preference)
        assert cost - gain == pytest.approx(risk + ambiguity)
        check_row(example, risk, ambiguity, gain, cost - gain, label=name)
