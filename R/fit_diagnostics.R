# Refuse to export unstable posterior estimates. Constant quantities (for
# example an inactive dummy) have no mixing diagnostic and are excluded.
nairu_fit_diagnostics <- function(fit, max_treedepth = 12L) {
  draws <- as.array(fit)
  varying <- apply(draws, 3, function(x) diff(range(x)) > 0)
  d <- draws[, , varying, drop = FALSE]
  params <- data.frame(
    parameter = dimnames(d)[[3]],
    rhat = apply(d, 3, rstan::Rhat),
    ess_bulk = apply(d, 3, rstan::ess_bulk),
    ess_tail = apply(d, 3, rstan::ess_tail), row.names = NULL
  )
  sp <- rstan::get_sampler_params(fit, inc_warmup = FALSE)
  chains <- do.call(rbind, lapply(seq_along(sp), function(i) {
    x <- sp[[i]]
    data.frame(chain = i, divergences = sum(x[, 'divergent__']),
      treedepth_hits = sum(x[, 'treedepth__'] >= max_treedepth),
      ebfmi = mean(diff(x[, 'energy__'])^2) / var(x[, 'energy__']))
  }))
  passed <- all(is.finite(as.matrix(params[, -1]))) &&
    all(params$rhat < 1.01) && all(params$ess_bulk >= 400) &&
    all(params$ess_tail >= 400) && all(chains$divergences == 0) &&
    all(chains$treedepth_hits == 0) && all(chains$ebfmi >= 0.3)
  list(passed = passed, parameters = params, chains = chains)
}

sample_nairu <- function(model, data) {
  # Keep the normal fit unchanged. If it fails diagnostics, reduce the
  # integrator step size and evaluate a fresh fit, never pool attempts.
  attempts <- list(
    list(adapt_delta = 0.95, max_treedepth = 12L, warmup = 2000L),
    list(adapt_delta = 0.99, max_treedepth = 14L, warmup = 2000L),
    list(adapt_delta = 0.995, max_treedepth = 15L, warmup = 3000L)
  )
  for (i in seq_along(attempts)) {
    a <- attempts[[i]]
    message(sprintf(
      "NAIRU sampler attempt %d/%d: adapt_delta %.3f; max_treedepth %d; warmup %d",
      i, length(attempts), a$adapt_delta, a$max_treedepth, a$warmup))
    fit <- rstan::sampling(model, data = data, chains = 4, cores = 4,
      iter = a$warmup + 2000L, warmup = a$warmup, seed = 27092026,
      control = list(adapt_delta = a$adapt_delta, max_treedepth = a$max_treedepth))
    diagnostics <- nairu_fit_diagnostics(fit, max_treedepth = a$max_treedepth)
    message(sprintf(
      paste0("NAIRU diagnostics: max R-hat %.4f; min bulk ESS %.0f; ",
             "min tail ESS %.0f; divergences %d; treedepth hits %d; min E-BFMI %.3f"),
      max(diagnostics$parameters$rhat), min(diagnostics$parameters$ess_bulk),
      min(diagnostics$parameters$ess_tail), sum(diagnostics$chains$divergences),
      sum(diagnostics$chains$treedepth_hits), min(diagnostics$chains$ebfmi)))
    if (diagnostics$passed) return(fit)

    print(diagnostics$chains)
    print(head(diagnostics$parameters[order(diagnostics$parameters$rhat,
      decreasing = TRUE), ], 10))
    rm(fit)
  }
  stop("NAIRU fit failed convergence checks after all sampler attempts; ",
       "no estimates from this fit exported.")
}
