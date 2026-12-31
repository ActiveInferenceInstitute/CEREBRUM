"""Numerical checks for the losses and gradients used during training."""

import numpy as np
import pytest

from src.core.neural_network import NeuralNetworkModel


X = np.array([[0.2, -0.5], [0.8, 0.3], [-0.3, 0.7], [-0.9, -0.1]])
Y = np.array([[0.1], [-0.4], [0.8], [0.6]])
CLASSES = np.eye(3)[[2, 0, 1, 0]]


def _network(activation, outputs):
    model = NeuralNetworkModel(
        input_dim=2, hidden_dims=[3, 2], output_dim=outputs, activation=activation
    )
    rng = np.random.default_rng(42)
    for parameter in model.weights + model.biases:
        parameter[:] = rng.normal(scale=0.6, size=parameter.shape)
    return model


def _numerical_gradients(model, loss):
    """Differentiate only the scalar objective, independently of backpropagation."""
    step = 1e-6
    gradients = []
    for parameter in model.weights + model.biases:
        gradient = np.empty_like(parameter)
        for index in np.ndindex(parameter.shape):
            original = parameter[index]
            parameter[index] = original + step
            plus = loss()
            parameter[index] = original - step
            minus = loss()
            parameter[index] = original
            gradient[index] = (plus - minus) / (2 * step)
        gradients.append(gradient)
    return gradients


def _check_gradients(model, inputs, targets, loss, **options):
    expected = _numerical_gradients(model, loss)
    _, metrics = model._backward_with_metrics(inputs, targets, model.forward(inputs)[0])
    assert model.loss_history == []
    assert model.training_examples_seen == 0
    for actual, reference in zip(metrics, expected[:len(model.weights)], strict=True):
        np.testing.assert_allclose(actual, reference, atol=1e-8, rtol=1e-5)

    result = model.backward(inputs, targets, learning_rate=0.0, **options)
    assert result["loss"] == pytest.approx(loss())
    gradients = result["weight_grads"] + result["bias_grads"]
    for actual, reference in zip(gradients, expected, strict=True):
        np.testing.assert_allclose(actual, reference, atol=1e-8, rtol=1e-5)


@pytest.mark.parametrize("activation", ["relu", "sigmoid", "tanh"])
@pytest.mark.parametrize("outputs", [1, 3])
def test_gradients_match_finite_differences(activation, outputs):
    model = _network(activation, outputs)
    if outputs == 1:
        targets = Y
        options = {}

        def loss():
            return np.mean((model.forward(X)[0] - targets) ** 2)
    else:
        targets = CLASSES
        options = {"loss_function": "categorical_crossentropy"}

        def loss():
            return -np.log(model.forward(X)[0][targets.astype(bool)]).mean()

    _check_gradients(model, X, targets, loss, **options)


@pytest.mark.parametrize("dtype", [np.float32, np.float64])
def test_cross_entropy_gradient_uses_per_row_soft_target_mass(dtype):
    model = _network("tanh", 3)
    targets = np.array([
        [0.500004, 0.500004, 0.0],
        [0.2, 0.299992, 0.5],
        [0.1, 0.35, 0.55],
        [0.25, 0.750006, 0.0],
    ], dtype=dtype)

    def loss():
        return -np.mean(np.sum(targets * np.log(model.forward(X)[0]), axis=1))

    _check_gradients(model, X, targets, loss, loss_function="categorical_crossentropy")


def test_equal_logits_and_equal_soft_targets_are_stationary():
    model = NeuralNetworkModel(hidden_dims=[1], output_dim=2)
    model.weights[0].fill(1.0)
    model.weights[1].fill(0.0)
    inputs, targets = np.ones((1, 1)), np.array([[0.500004, 0.500004]])
    _, metrics = model._backward_with_metrics(inputs, targets, model.forward(inputs)[0])
    result = model.backward(inputs, targets, loss_function="categorical_crossentropy")
    assert result["loss"] == pytest.approx(targets.sum() * np.log(2), abs=1e-14)
    for gradient in metrics + result["weight_grads"] + result["bias_grads"]:
        np.testing.assert_array_equal(gradient, 0)


@pytest.mark.parametrize("samples", [[1.0], [1.0, 0.25]])
def test_clipped_relu_gradients_match_finite_differences(samples):
    model = NeuralNetworkModel(hidden_dims=[1])
    model.weights[0][:] = 600.0
    model.weights[1][:] = 0.001
    inputs = np.array(samples)[:, None]
    targets = np.zeros_like(inputs)

    def loss():
        return np.mean(model.forward(inputs)[0] ** 2)

    # The first sample saturates the hidden layer. The second, when present,
    # still contributes to the gradient of that same hidden unit.
    predictions = model.forward(inputs)[0]
    assert predictions[0, 0] == pytest.approx(0.5)
    _check_gradients(model, inputs, targets, loss)


@pytest.mark.parametrize("sign", [-1, 1])
@pytest.mark.parametrize("clipped", ["logit", "residual"])
def test_mse_flat_regions_have_zero_gradient(sign, clipped):
    model = NeuralNetworkModel(hidden_dims=[1])
    model.weights[0][:] = model.weights[1][:] = 1.0
    inputs = np.ones((1, 1))
    if clipped == "logit":
        model.biases[-1][:] = sign * 2e10
        targets = np.array([[sign * (1e10 - 2)]])
    else:
        targets = np.array([[sign * 2e10]])

    def loss():
        return np.mean(np.clip(model.forward(inputs)[0] - targets, -1e10, 1e10) ** 2)

    _check_gradients(model, inputs, targets, loss)


def test_cross_entropy_masks_only_saturated_logits():
    model = NeuralNetworkModel(hidden_dims=[1], output_dim=2)
    model.weights[0][:] = 1.0
    model.weights[1][:] = [[2.0, 3.0]]
    model.biases[-1][:] = [2e10, 0.0]
    inputs, targets = np.ones((1, 1)), np.array([[0.0, 1.0]])
    _, metrics = model._backward_with_metrics(inputs, targets, model.forward(inputs)[0])
    result = model.backward(
        inputs, targets, learning_rate=0.0, loss_function="categorical_crossentropy"
    )
    assert result["loss"] == 1e10 - 3.0
    for gradients in (metrics, result["weight_grads"]):
        np.testing.assert_array_equal(gradients[0], [[-3.0]])
        np.testing.assert_array_equal(gradients[1], [[0.0, -1.0]])
    np.testing.assert_array_equal(result["bias_grads"][1], [0.0, -1.0])


@pytest.mark.parametrize("objective", ["mse", "categorical_crossentropy"])
def test_train_uses_requested_softmax_objective_for_loss_and_updates(objective):
    model = _network("tanh", 3)

    def loss():
        probabilities, _ = model.forward(X)
        if objective == "mse":
            return np.mean((probabilities - CLASSES) ** 2)
        return -np.mean(np.sum(CLASSES * np.log(probabilities), axis=1))

    expected = loss()
    rate = 0.05
    gradients = _numerical_gradients(model, loss)
    original = [p.copy() for p in model.weights + model.biases]
    result = model.train(
        X, CLASSES, epochs=1, batch_size=len(X), learning_rate=rate,
        loss_function=objective, verbose=False,
    )
    assert result["final_loss"] == pytest.approx(expected)
    assert result["loss_history"] == pytest.approx([expected])
    assert model.loss_history == pytest.approx([expected])
    assert model.training_examples_seen == len(X)
    for after, before, gradient in zip(model.weights + model.biases, original, gradients, strict=True):
        np.testing.assert_allclose(after, before - rate * gradient, atol=1e-9, rtol=1e-8)


def test_cross_entropy_handles_underflow_and_partial_batches():
    model = _network("sigmoid", 3)
    model.weights[-1].fill(0)
    model.biases[-1][:] = [1e10, 0.0, -1e10]
    targets = np.tile([0.0, 0.0, 1.0], (len(X), 1))
    result = model.train(
        X, targets, epochs=1, batch_size=3, learning_rate=0.0,
        loss_function="categorical_crossentropy", verbose=False,
    )
    assert result["loss_history"] == pytest.approx([2e10, 2e10])
    assert model.loss_history == result["loss_history"]
    assert model.training_examples_seen == len(X)


@pytest.mark.parametrize(
    "outputs, objective, targets",
    [
        (3, "unsupported", CLASSES),
        (1, "categorical_crossentropy", Y),
        (3, "categorical_crossentropy", CLASSES[:, :1]),
        (3, "categorical_crossentropy", np.vstack([CLASSES[:3], [1.0, 1.0, 0.0]])),
        (3, "categorical_crossentropy", np.vstack([CLASSES[:3], [-0.1, 1.1, 0.0]])),
        (3, "categorical_crossentropy", np.vstack([CLASSES[:3], [np.nan, 0.0, 1.0]])),
    ],
)
def test_invalid_loss_or_targets_rejected_before_updates(outputs, objective, targets):
    model = _network("tanh", outputs)
    before = [p.copy() for p in model.weights + model.biases]
    with pytest.raises(ValueError):
        model.train(X, targets, epochs=1, batch_size=1, loss_function=objective, verbose=False)
    assert not model.trained
    assert model.training_examples_seen == 0
    assert model.loss_history == []
    for parameter, original in zip(model.weights + model.biases, before, strict=True):
        np.testing.assert_array_equal(parameter, original)
