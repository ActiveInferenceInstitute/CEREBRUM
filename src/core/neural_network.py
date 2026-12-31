import logging
from typing import Any, Dict, List, Optional, Tuple

import numpy as np

from src.core.model import Case, Model

logger = logging.getLogger(__name__)


class _ClippedValues:
    """Keep the local derivative of a symmetric clip alongside its forward values."""

    def __init__(self, raw: np.ndarray, limit: float):
        self.values = np.clip(raw, -limit, limit)
        # At an exact boundary, retain the derivative from inside the interval.
        self.unclipped = raw == self.values


class NeuralNetworkModel(Model):
    """
    Neural Network model in the CEREBRUM framework.
    
    This class extends the base Model with neural network capabilities,
    supporting different network architectures and training approaches based on the case.
    """
    
    def __init__(
        self, 
        name: Optional[str] = None,
        parameters: Optional[Dict[str, Any]] = None,
        input_dim: int = 1,
        output_dim: int = 1,
        hidden_dims: Optional[List[int]] = None,
        activation: str = 'relu'
    ):
        """
        Initialize a NeuralNetworkModel with the necessary components.
        
        Args:
            name: A unique identifier for the model
            parameters: Initial parameters for the model
            input_dim: Dimension of input features
            output_dim: Dimension of output features
            hidden_dims: List of hidden layer dimensions
            activation: Activation function to use ('relu', 'sigmoid', 'tanh')
        """
        super().__init__(name, parameters)
        
        # Network architecture
        self.input_dim = input_dim
        self.output_dim = output_dim
        self.hidden_dims = hidden_dims or [10]  # Default to one hidden layer with 10 units
        self.activation = activation
        
        # Determine output activation implicitly (e.g., softmax for multi-class)
        self.output_activation = 'softmax' if output_dim > 1 else 'linear'
        
        # Initialize weights and biases
        self.weights = []
        self.biases = []
        
        # Connect input layer to first hidden layer
        prev_dim = input_dim
        for dim in self.hidden_dims:
            # Initialize with Xavier/Glorot initialization
            limit = np.sqrt(6 / (prev_dim + dim))
            self.weights.append(np.random.uniform(-limit, limit, (prev_dim, dim)))
            self.biases.append(np.zeros(dim))
            prev_dim = dim
            
        # Connect last hidden layer to output layer
        limit = np.sqrt(6 / (prev_dim + output_dim))
        self.weights.append(np.random.uniform(-limit, limit, (prev_dim, output_dim)))
        self.biases.append(np.zeros(output_dim))
        
        # Training state
        self.loss_history: List[float] = []
        self.trained = False
        
        # Case-specific parameter access patterns
        self._case_configurations = {}
        self._setup_case_configurations()
        
        # Additional tracking
        self.prediction_history: List[Dict[str, np.ndarray]] = []
        self.training_examples_seen = 0
        
    def _setup_case_configurations(self):
        """Set up case-specific configurations for parameter access."""
        # NOMINATIVE: All parameters fully accessible for prediction generation
        self._case_configurations[Case.NOMINATIVE] = {
            "params_accessible": True,
            "training_allowed": True,
            "interface_mode": "prediction_generation",
            "param_focus": "all"
        }
        
        # ACCUSATIVE: Focus on evaluation metrics
        self._case_configurations[Case.ACCUSATIVE] = {
            "params_accessible": False,
            "training_allowed": False,
            "interface_mode": "evaluation_target",
            "param_focus": "accuracy"
        }
        
        # GENITIVE: Output-focused generation
        self._case_configurations[Case.GENITIVE] = {
            "params_accessible": True,
            "training_allowed": False,
            "interface_mode": "output_generation",
            "param_focus": "output_layers"
        }
        
        # DATIVE: Input processing focus
        self._case_configurations[Case.DATIVE] = {
            "params_accessible": True,
            "training_allowed": True,
            "interface_mode": "input_processor",
            "param_focus": "input_layers"
        }
        
        # INSTRUMENTAL: Method/tool orientation
        self._case_configurations[Case.INSTRUMENTAL] = {
            "params_accessible": True,
            "training_allowed": True,
            "interface_mode": "computational_method",
            "param_focus": "hidden_layers"
        }
        
        # LOCATIVE: Context awareness
        self._case_configurations[Case.LOCATIVE] = {
            "params_accessible": True,
            "training_allowed": False,
            "interface_mode": "context_provider",
            "param_focus": "activations"
        }
        
        # ABLATIVE: Source attribution
        self._case_configurations[Case.ABLATIVE] = {
            "params_accessible": False,
            "training_allowed": False,
            "interface_mode": "error_source",
            "param_focus": "gradients"
        }
        
        # VOCATIVE: Addressable interface
        self._case_configurations[Case.VOCATIVE] = {
            "params_accessible": False,
            "training_allowed": False,
            "interface_mode": "query_responder",
            "param_focus": "interface"
        }
    
    def _apply_case_transformation(self):
        """Apply transformations when changing between cases."""
        # Record the transformation in history
        logging.info(f"Neural network model '{self.name}' transformed to {self._case.value} case")
        
        # Check if configurations are set up yet (they might not be during initialization)
        if hasattr(self, '_case_configurations') and self._case in self._case_configurations:
            # Each case has specific parameter accessibility and behavior focus
            config = self._case_configurations[self._case]
            
            logging.info(f"Parameter focus: {config['param_focus']}")
            logging.info(f"Interface mode: {config['interface_mode']}")
        else:
            logging.debug("Case configurations not yet initialized")
    
    def _activation_function(self, x: np.ndarray) -> np.ndarray:
        """Apply the specified activation function."""
        if self.activation == 'relu':
            rectified: np.ndarray = np.maximum(0, x)
            return rectified
        elif self.activation == 'sigmoid':
            activated: np.ndarray = 1 / (1 + np.exp(-x))
            return activated
        elif self.activation == 'tanh':
            return np.tanh(x)
        else:
            logging.warning(f"Unknown activation '{self.activation}', using linear")
            return x
    
    def _activation_derivative(self, x: np.ndarray) -> np.ndarray:
        """Compute the hidden activation derivative at a pre-activation input."""
        if self.activation == 'relu':
            relu: np.ndarray = np.where(x > 0, 1, 0)
            return relu
        elif self.activation == 'sigmoid':
            s = 1 / (1 + np.exp(-x))
            sigmoid: np.ndarray = s * (1 - s)
            return sigmoid
        elif self.activation == 'tanh':
            tanh: np.ndarray = 1 - np.tanh(x)**2
            return tanh
        else:
            ones: np.ndarray = np.ones_like(x)
            return ones
    
    def _forward_pass(self, inputs: np.ndarray) -> Tuple[List[np.ndarray], List[_ClippedValues]]:
        """Cache clipped pre-activations and their masks for each layer."""
        activations = [inputs]
        preactivations = []
        for weights, bias in zip(self.weights[:-1], self.biases[:-1]):
            z = _ClippedValues(activations[-1] @ weights + bias, 500)
            preactivations.append(z)
            activations.append(self._activation_function(z.values))

        output_layer = _ClippedValues(activations[-1] @ self.weights[-1] + self.biases[-1], 1e10)
        preactivations.append(output_layer)
        logits = output_layer.values
        if self.output_activation == 'softmax':
            shifted = logits - np.max(logits, axis=1, keepdims=True)
            exp_scores = np.exp(shifted)
            output = exp_scores / np.sum(exp_scores, axis=1, keepdims=True)
        elif self.output_activation == 'sigmoid':
            output = 1 / (1 + np.exp(-logits))
        else:
            output = logits
        activations.append(output)
        return activations, preactivations

    def forward(self, inputs: np.ndarray) -> Tuple[np.ndarray, List[np.ndarray]]:
        """Return predictions and activations, including the inputs and outputs."""
        activations, _ = self._forward_pass(inputs)
        return activations[-1], activations

    def _forward_with_activations(self, X: np.ndarray) -> Tuple[np.ndarray, List[np.ndarray]]:
        """Use the same forward pass for metrics as for training."""
        return self.forward(X)

    def _backpropagate(
        self, activations: List[np.ndarray], preactivations: List[_ClippedValues], delta: np.ndarray
    ) -> Tuple[List[np.ndarray], List[np.ndarray]]:
        """Propagate a logit gradient without updating parameters or training state."""
        weight_grads = []
        bias_grads = []
        delta = np.clip(delta, -1e5, 1e5)
        for layer in reversed(range(len(self.weights))):
            # A saturated value is locally constant, even for a positive ReLU.
            delta = np.where(preactivations[layer].unclipped, delta, 0.0)
            weight_grads.append(np.clip(activations[layer].T @ delta, -1e5, 1e5))
            bias_grads.append(np.clip(np.sum(delta, axis=0), -1e5, 1e5))
            if layer > 0:
                delta = np.clip(delta @ self.weights[layer].T, -1e5, 1e5)
                delta *= self._activation_derivative(preactivations[layer - 1].values)
        return weight_grads[::-1], bias_grads[::-1]

    @staticmethod
    def _mse_loss_and_gradient(outputs: np.ndarray, targets: np.ndarray) -> Tuple[float, np.ndarray]:
        """Differentiate the same bounded residual used in the reported MSE."""
        residual = _ClippedValues(outputs - targets, 1e10)
        loss = np.mean(residual.values ** 2)
        gradient = 2.0 * residual.values / residual.values.size
        return loss, np.where(residual.unclipped, gradient, 0.0)

    @staticmethod
    def _cross_entropy_gradient(probabilities: np.ndarray, targets: np.ndarray) -> np.ndarray:
        """Differentiate the reported loss even when a row sums only approximately to one."""
        mass = np.sum(targets, axis=1, keepdims=True, dtype=np.result_type(probabilities, targets))
        gradient: np.ndarray = (probabilities * mass - targets) / len(probabilities)
        return gradient

    def _backward_with_metrics(
        self, X: np.ndarray, y: np.ndarray, y_pred: np.ndarray
    ) -> Tuple[List[np.ndarray], List[np.ndarray]]:
        """Return weight gradients for softmax cross-entropy or linear MSE, without updates."""
        activations, preactivations = self._forward_pass(X)
        if self.output_activation == 'softmax':
            delta = self._cross_entropy_gradient(y_pred, y)
        else:
            _, delta = self._mse_loss_and_gradient(y_pred, y)
        gradients, _ = self._backpropagate(activations, preactivations, delta)
        return [], gradients

    def _validate_loss(self, loss_function: str, targets: np.ndarray, n_samples: int) -> None:
        """Reject an invalid objective or target distribution before the first update."""
        if loss_function == 'mse':
            return
        if loss_function != 'categorical_crossentropy':
            raise ValueError(f"Unknown loss_function {loss_function!r}")
        if self.output_activation != 'softmax':
            raise ValueError("categorical_crossentropy requires softmax outputs")
        if targets.shape != (n_samples, self.output_dim):
            raise ValueError("categorical_crossentropy requires one target per sample and class")
        if (
            not np.isfinite(targets).all()
            or (targets < 0).any()
            or not np.allclose(targets.sum(axis=1), 1.0)
        ):
            raise ValueError("categorical_crossentropy targets must be probability distributions")

    def backward(
        self, inputs: np.ndarray, targets: np.ndarray, learning_rate: float = 0.01,
        loss_function: str = 'mse',
    ) -> Dict[str, Any]:
        """Update parameters and return the selected loss, weight gradients and bias gradients.

        Categorical cross-entropy expects softmax outputs and a target distribution
        per sample. MSE averages over every sample and output.
        """
        self._validate_loss(loss_function, targets, len(inputs))
        activations, preactivations = self._forward_pass(inputs)
        outputs = activations[-1]
        if loss_function == 'categorical_crossentropy':
            # Work in logit space even if a target class probability underflows to zero.
            logits = preactivations[-1].values
            shifted = logits - np.max(logits, axis=1, keepdims=True)
            log_probs = shifted - np.log(np.sum(np.exp(shifted), axis=1, keepdims=True))
            loss = -np.mean(np.sum(targets * log_probs, axis=1))
            delta = self._cross_entropy_gradient(outputs, targets)
        else:
            loss, delta = self._mse_loss_and_gradient(outputs, targets)
            if self.output_activation == 'softmax':
                # Jacobian-vector product for MSE applied to softmax probabilities.
                projection = np.sum(delta * outputs, axis=1, keepdims=True)
                delta = outputs * (delta - projection)

        weight_grads, bias_grads = self._backpropagate(activations, preactivations, delta)

        # Update weights and biases
        for i in range(len(self.weights)):
            self.weights[i] -= learning_rate * weight_grads[i]
            self.biases[i] -= learning_rate * bias_grads[i]
        
        # Preserve the MSE history bound. Logit differences can legitimately exceed it.
        recorded_loss = np.clip(loss, 0, 1e10) if loss_function == 'mse' else loss
        self.loss_history.append(float(recorded_loss))
        self.training_examples_seen += len(inputs)
        
        return {
            "loss": loss,
            "weight_grads": weight_grads,
            "bias_grads": bias_grads
        }
    
    def predict(self, inputs: np.ndarray) -> np.ndarray:
        """
        Make predictions with the model.
        
        Args:
            inputs: Input features
            
        Returns:
            Model predictions
        """
        outputs, _ = self.forward(inputs)
        self.prediction_history.append({"inputs": inputs, "outputs": outputs})
        return outputs
    
    def train(self, inputs: np.ndarray, targets: np.ndarray, 
              epochs: int = 100, learning_rate: float = 0.01, 
              batch_size: int = 32,
              loss_function: str = 'mse',
              verbose: bool = True) -> Dict[str, Any]:
        """
        Train the neural network.
        
        Args:
            inputs: Training inputs
            targets: Training targets
            epochs: Number of training epochs
            learning_rate: Learning rate for updates
            batch_size: Batch size for mini-batch training
            loss_function: 'mse' or 'categorical_crossentropy'. The latter requires
                softmax outputs and one-hot or probability targets of shape (samples, classes).
            verbose: Whether to print training progress
            
        Returns:
            Dictionary with training results
        """
        if not self._case_configurations[self._case]["training_allowed"]:
            logging.warning(f"Training not allowed in {self._case.value} case. Transform to appropriate case first.")
            return {"status": "error", "message": f"Training not allowed in {self._case.value} case"}
        
        n_samples = len(inputs)
        self._validate_loss(loss_function, targets, n_samples)
        losses = []
        
        for epoch in range(epochs):
            # Shuffle data
            indices = np.random.permutation(n_samples)
            inputs_shuffled = inputs[indices]
            targets_shuffled = targets[indices]
            
            # Mini-batch training
            for i in range(0, n_samples, batch_size):
                batch_inputs = inputs_shuffled[i:i+batch_size]
                batch_targets = targets_shuffled[i:i+batch_size]
                
                result = self.backward(
                    batch_inputs, batch_targets, learning_rate, loss_function=loss_function
                )
                losses.append(result["loss"])
            
            # Log progress
            if (epoch + 1) % 10 == 0:
                logging.info(f"Epoch {epoch+1}/{epochs}, Loss: {result['loss']:.6f}")
        
        self.trained = True
        return {
            "status": "success",
            "epochs_completed": epochs,
            "final_loss": losses[-1],
            "loss_history": losses
        }
    
    def evaluate(self, inputs: np.ndarray, targets: np.ndarray) -> Dict[str, float]:
        """
        Evaluate the model on test data.
        
        Args:
            inputs: Test inputs
            targets: Test targets
            
        Returns:
            Dictionary with evaluation metrics
        """
        predictions = self.predict(inputs)
        
        # Mean squared error
        mse = np.mean((predictions - targets) ** 2)
        
        # Mean absolute error
        mae = np.mean(np.abs(predictions - targets))
        
        # R-squared
        ss_total = np.sum((targets - np.mean(targets)) ** 2)
        ss_residual = np.sum((targets - predictions) ** 2)
        r2 = 1 - (ss_residual / ss_total) if ss_total != 0 else 0
        
        return {
            "mse": mse,
            "mae": mae,
            "r2": r2
        }
    
    def free_energy(self) -> float:
        """
        Calculate an approximation of variational free energy.
        
        For neural networks, this is approximated as the prediction error (loss)
        plus a regularization term.
        
        Returns:
            Approximated free energy value
        """
        # If no loss history, return high value
        if not self.loss_history:
            return 1000.0
        
        # Use latest prediction error as accuracy term
        accuracy = self.loss_history[-1]
        
        # Regularization term (L2 norm of weights) as complexity term
        complexity: float = 0
        for w in self.weights:
            complexity += np.sum(w ** 2)
        
        # Scale the complexity term
        complexity *= 0.001
        
        # Free energy = accuracy + complexity
        return accuracy + complexity
    
    def _update_nominative(self, data: Any) -> Dict[str, Any]:
        """Update for NOMINATIVE case: model as active agent generating predictions."""
        if not isinstance(data, dict):
            return {"status": "error", "message": "Expected dictionary with 'inputs' key"}
        
        if "inputs" not in data:
            return {"status": "error", "message": "Missing required 'inputs' key"}
        
        # Generate predictions actively
        predictions = self.predict(data["inputs"])
        
        return {
            "status": "success",
            "predictions": predictions,
            "model_case": Case.NOMINATIVE.value
        }
    
    def _update_accusative(self, data: Any) -> Dict[str, Any]:
        """Update for ACCUSATIVE case: model as object being evaluated."""
        if not isinstance(data, dict):
            return {"status": "error", "message": "Expected dictionary with 'inputs' and 'targets' keys"}
        
        if "inputs" not in data or "targets" not in data:
            return {"status": "error", "message": "Missing required 'inputs' and/or 'targets' keys"}
        
        # Model is evaluated, not active
        evaluation = self.evaluate(data["inputs"], data["targets"])
        
        return {
            "status": "success",
            "evaluation": evaluation,
            "model_case": Case.ACCUSATIVE.value
        }
    
    def _update_genitive(self, data: Any) -> Dict[str, Any]:
        """Update for GENITIVE case: model as source/generator of outputs."""
        if not isinstance(data, dict):
            return {"status": "error", "message": "Expected dictionary with 'inputs' key"}
        
        if "inputs" not in data:
            return {"status": "error", "message": "Missing required 'inputs' key"}
        
        # Generate outputs with confidence intervals (simple approximation)
        predictions = self.predict(data["inputs"])
        
        # Generate fake confidence intervals based on layers
        confidence = 0.1 * (1.0 / len(self.weights))
        lower_bound = predictions - confidence
        upper_bound = predictions + confidence
        
        return {
            "status": "success",
            "predictions": predictions,
            "lower_bound": lower_bound,
            "upper_bound": upper_bound,
            "confidence": confidence,
            "model_case": Case.GENITIVE.value
        }
    
    def _update_dative(self, data: Any) -> Dict[str, Any]:
        """Update for DATIVE case: model as recipient of data flows."""
        if not isinstance(data, dict):
            return {"status": "error", "message": "Expected dictionary with 'inputs' key"}
        
        if "inputs" not in data:
            return {"status": "error", "message": "Missing required 'inputs' key"}
        
        # Process inputs through first layer only
        inputs = data["inputs"]
        # Just process through first layer
        first_layer_output = self._activation_function(np.dot(inputs, self.weights[0]) + self.biases[0])
        
        # Store the processed data for later use
        self._processed_data = first_layer_output
        
        return {
            "status": "success", 
            "processed_data": first_layer_output,
            "model_case": Case.DATIVE.value
        }
    
    def _update_instrumental(self, data: Any) -> Dict[str, Any]:
        """Update for INSTRUMENTAL case: model as method/tool."""
        if not isinstance(data, dict):
            return {"status": "error", "message": "Expected dictionary with operation details"}
        
        # Model operates as a tool/method rather than an agent
        operation = data.get("operation", "forward")
        
        if operation == "forward":
            if "inputs" not in data:
                return {"status": "error", "message": "Missing required 'inputs' key"}
            outputs, activations = self.forward(data["inputs"])
            layer_outputs = [a.tolist() for a in activations]
            return {
                "status": "success",
                "operation": "forward",
                "outputs": outputs,
                "layer_outputs": layer_outputs,
                "model_case": Case.INSTRUMENTAL.value
            }
        
        elif operation == "train":
            if "inputs" not in data or "targets" not in data:
                return {"status": "error", "message": "Missing required 'inputs' and/or 'targets' keys"}
            
            epochs = data.get("epochs", 10)
            learning_rate = data.get("learning_rate", 0.01)
            batch_size = data.get("batch_size", 32)
            
            result = self.train(
                data["inputs"], 
                data["targets"], 
                epochs=epochs, 
                learning_rate=learning_rate,
                batch_size=batch_size,
                loss_function=data.get("loss_function", "mse"),
            )
            
            return {
                "status": "success",
                "operation": "train",
                "training_result": result,
                "model_case": Case.INSTRUMENTAL.value
            }
        
        else:
            return {
                "status": "error",
                "message": f"Unknown operation: {operation}",
                "model_case": Case.INSTRUMENTAL.value
            }
    
    def _update_locative(self, data: Any) -> Dict[str, Any]:
        """Update for LOCATIVE case: model as context."""
        if not isinstance(data, dict):
            return {"status": "error", "message": "Expected dictionary with context requests"}
        
        context_type = data.get("context_type", "architecture")
        
        if context_type == "architecture":
            # Provide neural network architecture information
            architecture = {
                "input_dim": self.input_dim,
                "hidden_dims": self.hidden_dims,
                "output_dim": self.output_dim,
                "activation": self.activation,
                "n_parameters": sum(w.size for w in self.weights) + sum(b.size for b in self.biases)
            }
            return {
                "status": "success",
                "context_type": "architecture",
                "architecture": architecture,
                "model_case": Case.LOCATIVE.value
            }
        
        elif context_type == "training":
            # Provide training context
            training_context = {
                "trained": self.trained,
                "examples_seen": self.training_examples_seen,
                "loss_history": self.loss_history[-10:] if self.loss_history else [],
                "current_loss": self.loss_history[-1] if self.loss_history else None
            }
            return {
                "status": "success",
                "context_type": "training",
                "training_context": training_context,
                "model_case": Case.LOCATIVE.value
            }
        
        else:
            return {
                "status": "error",
                "message": f"Unknown context type: {context_type}",
                "model_case": Case.LOCATIVE.value
            }
    
    def _update_ablative(self, data: Any) -> Dict[str, Any]:
        """Update for ABLATIVE case: model as origin/cause of errors."""
        if not isinstance(data, dict):
            return {"status": "error", "message": "Expected dictionary with 'inputs' and 'targets' keys"}
        
        if "inputs" not in data or "targets" not in data:
            return {"status": "error", "message": "Missing required 'inputs' and/or 'targets' keys"}
        
        # Calculate errors and their origins
        outputs, activations = self.forward(data["inputs"])
        errors = outputs - data["targets"]
        
        # Track errors through the network to identify sources
        # Simplified approach: identify which layers contribute most to error
        layer_contributions = []
        
        for i in range(len(self.weights)):
            # Estimate layer contribution to error by weight magnitude
            contribution = np.sum(np.abs(self.weights[i])) / np.sum([np.sum(np.abs(w)) for w in self.weights])
            layer_contributions.append(float(contribution))
        
        # Identify the layer with the largest contribution to error
        primary_error_layer = np.argmax(layer_contributions)
        
        return {
            "status": "success",
            "errors": errors.tolist(),
            "error_magnitude": float(np.mean(np.abs(errors))),
            "layer_contributions": layer_contributions,
            "primary_error_layer": int(primary_error_layer),
            "model_case": Case.ABLATIVE.value
        }
    
    def _update_vocative(self, data: Any) -> Dict[str, Any]:
        """Update for VOCATIVE case: model as addressable entity."""
        if not isinstance(data, dict):
            return {"status": "error", "message": "Expected dictionary with query details"}
        
        # Model responds to specific queries through an interface
        query_type = data.get("query_type", "")
        
        if query_type == "predict":
            if "inputs" not in data:
                return {"status": "error", "message": "Missing required 'inputs' key"}
            predictions = self.predict(data["inputs"])
            return {
                "status": "success",
                "query_type": "predict",
                "predictions": predictions.tolist(),
                "model_case": Case.VOCATIVE.value
            }
        
        elif query_type == "architecture":
            architecture = {
                "input_dim": self.input_dim,
                "hidden_dims": self.hidden_dims,
                "output_dim": self.output_dim,
                "activation": self.activation,
                "n_parameters": sum(w.size for w in self.weights) + sum(b.size for b in self.biases)
            }
            return {
                "status": "success",
                "query_type": "architecture",
                "architecture": architecture,
                "model_case": Case.VOCATIVE.value
            }
        
        elif query_type == "evaluate":
            if "inputs" not in data or "targets" not in data:
                return {"status": "error", "message": "Missing required 'inputs' and/or 'targets' keys"}
            evaluation = self.evaluate(data["inputs"], data["targets"])
            return {
                "status": "success",
                "query_type": "evaluate",
                "evaluation": evaluation,
                "model_case": Case.VOCATIVE.value
            }
        
        elif query_type == "summary":
            summary = {
                "name": self.name,
                "type": "Neural Network",
                "trained": self.trained,
                "architecture": f"Input({self.input_dim}) -> Hidden{self.hidden_dims} -> Output({self.output_dim})",
                "activation": self.activation,
                "parameters": sum(w.size for w in self.weights) + sum(b.size for b in self.biases),
                "current_case": self._case.value
            }
            return {
                "status": "success",
                "query_type": "summary",
                "summary": summary,
                "model_case": Case.VOCATIVE.value
            }
        
        else:
            return {
                "status": "error",
                "message": f"Unknown query type: {query_type}",
                "model_case": Case.VOCATIVE.value
            }
