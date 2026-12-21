# Neural Network in VOC Case

## Direct address/Invocation

Statistical role: Interactive interface

### Context

The neural network as an addressable entity with a query/response interface

### Mathematical Representation

```
API: query(NN, input) → response
```

### Methods Used

`predict()` and `evaluate()`

### Example

HEY NEURAL NETWORK, what is the prediction for this input?

### Analysis Results

* Model architecture: Input(2) → Hidden(10) → Output(2)
* Activation function: relu

### Reading the Plots

The VOCATIVE case disables training, so the network uses its initial weights. In the decision boundary plot, the background shows the predicted class across the two input features. The dots show the labeled samples.

The animation tracks mean squared error, mean absolute error and R² as each frame includes more of the same synthetic dataset. The lower panel stays empty because it plots only single-output predictions.

### Visualizations

1. [Network Structure](network_structure.png)
2. [Decision Boundary](decision_boundary.png)
3. [Evaluation Metrics Animation](decision_boundary_animation.gif)

### VOCATIVE Case Significance

The network answers queries with its current weights. Changing the inputs lets us explore its responses without updating the model.
