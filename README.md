
# glmnetconf

<!-- badges: start -->
<!-- badges: end -->

The glmnetconf package automatically provides appropriate configuration for glmnet function.
It selects the appropriate configuration for glmnet based on the given data.
Additionally, it can compare lars and glmnet in terms of computation time and choose the better package for the task.

## Installation

You can install the development version of glmnetconf from [GitHub](https://github.com/) with:

``` r
# install.packages("devtools")
library(devtools)
devtools::install_github("Shuhei-Muroya/glmnetconf")
```
or
``` r
remotes::install_github("Shuhei-Muroya/glmnetconf")
```

## Main function: `auto_lasso`

The main function `auto_lasso` automatically selects the appropriate package 
(`glmnet` or `lars`) and, when `glmnet` is used, tunes its configuration 
based on the input data and a user-specified time constraint.

**Arguments:**

- `x`: The training design matrix.
- `y`: The training response vector.
- `new_x`: The test design matrix for prediction.
- `T_hope`: The user-specified computation time constraint, **in seconds**. 
  The function selects the configuration that maximizes accuracy 
  while keeping the computation time within this constraint.

**Value:**

A list containing the estimated coefficients, predictions for `new_x`, 
the tuned configuration, and the Pareto front (when `glmnet` is used). 
The predicted computation time is also reported in seconds.


## Example

This is a basic example :

``` r
library(glmnetconf)
library(MASS)
library(glmnet)

# Prepare data (Generate dummy data)
dat <- data_generation(N_train = 1500, N_test = 100, p = 800, rho = 0.5, sparse_rate = 0.5, snr = 100)
X_train <- dat$X_train
y_train <- dat$y_train
X_test  <- dat$X_test
y_test  <- dat$y_test


# Automatically select the configuration and compute the lasso, predict for the test data.
# T_hope is the user-specified time constraint in seconds.
result <- auto_lasso(X_train, y_train, new_x = X_test, T_hope = 20)

# Check the estimated coefficients
print(result$coefficients)

# Check the Pareto front and the tuned configuration (if glmnet was used)
plot(result)

# Test error
mse_glmnetconf <-mean((y_test - result$prediction)^2)


# Compare the glmnet (default)
cv_glmnet <- cv.glmnet(X_train, y_train, alpha = 1)
pred_glmnet <- predict(cv_glmnet, newx = X_test, s = "lambda.min")
mse_default  <- mean((y_test - pred_glmnet)^2)


cat("Test MSE (glmnetconf):  ", mse_glmnetconf, "\n")
cat("Test MSE (glmnet default):", mse_default, "\n")

```

## Reproducibility materials for the paper

The code, the generated summary dataset (used to train glmnet-MLP), the trained
network and the raw simulation outputs behind all figures and tables of the paper

> Muroya, S. and Hirose, K. Data-driven configuration tuning of `glmnet` for
> balancing accuracy and computational efficiency.

are available in a separate repository:
<https://github.com/Shuhei-Muroya/glmnetconf-paper>

The trained network shipped with this package (`inst/extdata/model_params_glmnet/`)
is identical to the one in that repository (`02_glmnet_mlp/results/eig10/`).
The results in the paper were obtained with glmnetconf 1.0.3.

