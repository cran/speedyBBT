## ----include = FALSE----------------------------------------------------------
knitr::opts_chunk$set(
  collapse = TRUE,
  comment = "#>"
)

## ----setup, warning = FALSE---------------------------------------------------
library(speedyBBT)
library(coda)

## ----install_pkg--------------------------------------------------------------
# Install from CRAN
# install.packages("speedyBBT")
# Install the development version from GitHub
# remotes::install_github("rowlandseymour/speedyBBT")

## ----help_function------------------------------------------------------------
?speedyBBTm

## ----load_data----------------------------------------------------------------
data("forcedMarriage")

## ----covariance---------------------------------------------------------------
# Construct covariance matrix
if (requireNamespace("expm", quietly = TRUE)){
  expA <- expm::expm(forcedMarriage$adjacencyMatrix)
} else {
  e <- eigen(forcedMarriage$adjacencyMatrix)
  expA <- e$vectors %*% diag(exp(e$values)) %*% solve(e$vectors)
}
prior.var <- diag(diag(expA)^-0.5) %*% expA %*% diag(diag(expA)^-0.5)

## ----fit_model----------------------------------------------------------------
# Fit model
set.seed(432)
forcedMarriageModel <- speedyBBTm(
  outcome = rep(1, length(forcedMarriage$comparisons$win)),
  item1 = forcedMarriage$comparisons$win,
  item2 = forcedMarriage$comparisons$lost,
  item.prior.var = prior.var,
  n.iter = 1000,
  burn.in = 100
)

## ----view_output--------------------------------------------------------------
forcedMarriageModelMeans <- colMeans(forcedMarriageModel[, grep("lambda", varnames(forcedMarriageModel))])
forcedMarriageModelMeans
summary(forcedMarriageModel)

## ----some_diags---------------------------------------------------------------
effectiveSize(forcedMarriageModel)
geweke.diag(forcedMarriageModel)

## ----bayesplot_diagnostics, fig.width=8, fig.height=6, warning = FALSE, message = FALSE----
if (requireNamespace("bayesplot", quietly = TRUE)) {
  # Install bayesplot if not already installed
  # install.packages("bayesplot")
  # install.packages("ggplot2")
  library(bayesplot)
  library(ggplot2)
  # Trace plots
  bayesplot::mcmc_intervals(forcedMarriageModel, pars = c("lambda[10]", "lambda[20]", "lambda[30]", "lambda[40]")) +
    ggtitle("Posterior distributions with 95% credible intervals") +
    ylab(expression(lambda[i])) +
    xlab("Density")
  # Density plots
  bayesplot::mcmc_dens(forcedMarriageModel, pars = c("lambda[10]", "lambda[20]", "lambda[30]", "lambda[40]", "alpha.sq"))
} else {
  # Trace plots
  plot(forcedMarriageModel[, paste0("lambda[", c(10, 20, 30, 40), "]")], main = "Trace plots for item quality parameters")
}

