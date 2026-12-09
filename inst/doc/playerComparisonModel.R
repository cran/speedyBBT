## ----include = FALSE----------------------------------------------------------
knitr::opts_chunk$set(
  collapse = TRUE,
  comment = "#>"
)

## ----setup, warning = FALSE---------------------------------------------------
library(speedyBBT)
library(coda)

## ----wimbledon----------------------------------------------------------------
data(wimbledon, package = "speedyBBT")

# Fit BT model with covariates and comparison-specific effect
wimbledonModel <- BBTm(
  outcome = wimbledon$matches$outcome,
  item1 = wimbledon$matches$winner,
  item2 = wimbledon$matches$loser,
  advantage = wimbledon$matches$secondWeek,
  formula = ~ rank + points,
  data = wimbledon$players,
  n.iter = 4000,
  burn.in = 100,
  verbose = FALSE
)

## ----wimbledon_results--------------------------------------------------------
wimbledonModelCovariateMeans <- colMeans(parameter(wimbledonModel, "beta"))
wimbledonModelCovariateMeans
wimbledonModelComparisonMeans <- mean(parameter(wimbledonModel, "kappa"))
wimbledonModelComparisonMeans

## -----------------------------------------------------------------------------
djokovic <- which(wimbledon$players == "Djokovic N")
nadal <- which(wimbledon$players == "Nadal R")
mean(parameter(wimbledonModel, "lambda", djokovic))> mean(parameter(wimbledonModel,"lambda", nadal))

## ----some_diags---------------------------------------------------------------
effectiveSize(parameter(wimbledonModel, "beta"))
geweke.diag(parameter(wimbledonModel, "beta"))

## ----bayesplot_diagnostics, fig.width=8, fig.height=6, warning = FALSE, message = FALSE----
if (requireNamespace("bayesplot", quietly = TRUE)) {
  # Install bayesplot if not already installed
  # install.packages("bayesplot")
  # install.packages("ggplot2")
  library(bayesplot)
  library(ggplot2)
  # Trace plots
  bayesplot::mcmc_intervals(wimbledonModel, pars = c(paste0("lambda[", djokovic, "]"), paste0("lambda[", nadal, "]"))) +
    ggtitle("Posterior distributions with 95% credible intervals") +
    ylab(expression(lambda[i])) +
    xlab("Density")
  # Density plots
  bayesplot::mcmc_dens(wimbledonModel, pars = c(paste0("lambda[", djokovic, "]"), paste0("lambda[", nadal, "]")))
} else {
  # Trace plots
  plot(
    wimbledonModel[, paste0("lambda[", c(djokovic, nadal), "]")],
    main = "Trace plots for Djokovic and Nadal"
  )
}

