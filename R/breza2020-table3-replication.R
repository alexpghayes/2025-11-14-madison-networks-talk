get_mean_transitivity <- function(
  village_data,
  num_monte_carlo_samples = 500
) {
  Y <- village_data |>
    select(contains("ard")) |>
    as.data.frame() |>
    as.matrix()

  s_ard <- svd(Y)

  deg_spectrum_est <- estimate_spectrum_degree(s_ard$u, village_data$degree)

  # might break if deg_spectrum_est have negative elements
  X <- s_ard$u %*% diag(sqrt(deg_spectrum_est))

  # transpose of typical n x k orientation of X to play nicely with igraph
  vecs <- t(X)

  simulate_transitivity_once <- function(vecs) {
    graph <- sample_dot_product(vecs)
    transitivity(graph, type = "local", isolates = "NaN") #isolates = "zero")
  }

  # warnings are fine and ignorable and come from clipping edge probabilities
  # to [0, 1]
  mc_transitivity <- map(1:num_monte_carlo_samples, \(dummy) {
    simulate_transitivity_once(vecs)
  })
  rowMeans(do.call(cbind, mc_transitivity), na.rm = TRUE)
}

mean_impute <- function(x) {
  x[is.na(x)] <- mean(x, na.rm = TRUE)
  x
}

replicate_breza2020_table3 <- function(hyderabad_data_path) {
  hyderabad_data_path <- here("data", "breza2020", "hyderabad-ard.csv")

  # Sample included neighborhoods with estimated sampling rate ≥ 20 percent
  # do this to match breza 2020 only
  ard_data <- hyderabad_data_path |>
    read_csv() |>
    mutate(
      frac_sampled = n() / pop,
      degree = mean_impute(degree),
      shared_degree = mean_impute(shared_degree),
      .by = slumid
    ) |>
    filter(
      frac_sampled >= 0.2
    ) |>
    mutate(
      local_clustering_coefficient = shared_degree / degree,
      trt_fct = as.factor(assignment),
      stratum_fct = as.factor(stratum),
    )

  ard_data |> count(is.na(degree))

  skimr::skim(ard_data)

  ard_data |> count(degree == 0)
  # nomimally this is the first column reported in Table 3 of breza2020, based on banerjee2024c

  unstratified_ols <- lm(
    local_clustering_coefficient ~ trt_fct,
    data = ard_data
  )

  # replicates number reported in table 3 of breza 2020
  stratified_ols <- lm(
    local_clustering_coefficient ~ trt_fct + stratum_fct,
    data = ard_data
  )

  broom::tidy(unstratified_ols, conf.int = TRUE)
  broom::tidy(stratified_ols, conf.int = TRUE)

  broom::glance(unstratified_ols, conf.int = TRUE)
  broom::glance(stratified_ols, conf.int = TRUE)

  # I think that shared_degree/degree is just local clustering coefficient

  # now we want to try to estimate that from ARD data

  mc_ard_data <- ard_data |>
    nest(village_data = -slumid) |>
    mutate(
      mc_trans = map(village_data, get_mean_transitivity, 500)
    ) |>
    unnest(c(village_data, mc_trans))

  skimr::skim(mc_ard_data)

  unstratified_ard <- lm(
    mc_trans ~ trt_fct,
    data = mc_ard_data
  )

  # broken probably because of some kind of multicollinearity wrt stratum
  stratified_ard <- lm(
    mc_trans ~ trt_fct + stratum_fct,
    data = mc_ard_data
  )

  broom::tidy(unstratified_ard, conf.int = TRUE)
  broom::tidy(stratified_ard, conf.int = TRUE)

  broom::glance(unstratified_ard, conf.int = TRUE)
  broom::glance(stratified_ard, conf.int = TRUE)
}
