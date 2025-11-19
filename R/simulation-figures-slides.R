create_sin_theta_loss_plot_slides <- function(results) {
  p <- ggplot(results) +
    aes(
      x = n,
      y = sin_theta_loss,
      color = as.factor(corr)
    ) +
    geom_jitter(width = 0.1, alpha = 0.6) +
    geom_smooth(method = "loess", se = FALSE) +
    scale_x_log10(labels = label_log(digits = 2)) +
    scale_y_log10(labels = label_log(digits = 2)) +
    # coord_fixed() +
    scale_color_viridis_d(begin = 0.15, end = 0.85) +
    labs(
      y = "Sin Theta Loss (log scale)",
      x = "Number of nodes (log scale)",
      color = "Corr(X, W)",
      # title = "Estimation error when using ARD to estimate singular vectors in a DC-SBM (5 blocks)",
      caption = glue("Based on {max(results$rep)} Monte Carlo replicates")
    ) +
    facet_grid(
      cols = vars(num_good_traits),
      rows = vars(num_bad_traits),
      labeller = labeller(
        num_good_traits = \(ng) glue("{ng} good traits"),
        num_bad_traits = \(nb) glue("{nb} bad traits")
      )
    ) +
    theme_classic(
      base_size = 36,
      base_family = "Charter"
    ) +
    theme(
      panel.background = element_rect(fill = "#FAFAFA"),
      plot.background = element_rect(fill = "#FAFAFA"),
      strip.background = element_rect(fill = "#FAFAFA"),
      legend.background = element_rect(fill = "#FAFAFA")
    )

  path <- here(
    "figures",
    "slides",
    "simulations",
    "sin-theta.png"
  )

  ggsave(
    filename = path,
    plot = p,
    width = 14 * 16 / 9,
    height = 14,
    dpi = 300,
    create.dir = TRUE
  )

  p2 <- results |>
    filter(num_good_traits == 5, num_bad_traits == 0) |>
    ggplot() +
    aes(
      x = n,
      y = sin_theta_loss,
      color = as.factor(corr)
    ) +
    geom_jitter(width = 0.1, alpha = 0.6) +
    geom_smooth(method = "loess", se = FALSE) +
    scale_x_log10(labels = label_log(digits = 2)) +
    scale_y_log10(labels = label_log(digits = 2)) +
    # coord_fixed() +
    scale_color_viridis_d(begin = 0.15, end = 0.85) +
    labs(
      y = "Sin Theta Loss (log scale)",
      x = "Number of nodes (log scale)",
      color = "Corr(X, W)",
      # title = "Estimation error when using ARD to estimate singular vectors in a DC-SBM (5 blocks)",
      # caption = glue("Based on {max(results$rep)} Monte Carlo replicates")
    ) +
    theme_classic(
      base_size = 16,
      base_family = "Charter"
    ) +
    theme(
      panel.background = element_rect(fill = "#FAFAFA"),
      plot.background = element_rect(fill = "#FAFAFA"),
      strip.background = element_rect(fill = "#FAFAFA"),
      legend.background = element_rect(fill = "#FAFAFA")
    )

  path2 <- here(
    "figures",
    "slides",
    "simulations",
    "sin-theta-last-slide.png"
  )

  ggsave(
    filename = path2,
    plot = p2,
    width = 5,
    height = 5,
    dpi = 300,
    create.dir = TRUE
  )

  c(path, path2)
}

create_entrywise_loss_plot_slides <- function(results) {
  p <- results |>
    select(-sin_theta_loss) |>
    filter(k == 5, num_good_traits == 5, num_bad_traits == 0) |> # can change later
    pivot_longer(
      contains("p_minus"),
      names_to = "comparison",
      values_to = "loss"
    ) |>
    summarize(
      mse = mean(loss),
      .by = c(
        n,
        k,
        corr,
        num_good_traits,
        num_bad_traits,
        comparison
      )
    ) |>
    mutate(
      comparison = recode(
        comparison,
        p_minus_phat = "P - Phat (known A)",
        p_minus_ptilde_degree = "P - Phat (degree)",
        p_minus_ptilde_ard = "P - Phat (ARD)",
        p_minus_ptilde_qard = "P - Phat (Q ARD)",
        p_minus_ptilde_geig = "P - Phat (GEigen)",
        p_minus_ptilde_pseudo = "P - Phat (Pseudo)"
      )
    ) |>
    ggplot() +
    aes(
      x = n,
      y = mse,
      color = as.factor(comparison),
      linetype = as.factor(comparison)
    ) +
    # geom_jitter(width = 0.1, alpha = 0.2) +
    # geom_smooth(method = "loess", se = FALSE) +
    geom_line() +
    scale_x_log10(labels = label_log(digits = 2)) +
    scale_y_log10(labels = label_log(digits = 2)) +
    coord_fixed() +
    scale_color_viridis_d(begin = 0.05, end = 0.95) +
    labs(
      y = "Entrywise mean squared error",
      x = "Number of nodes (log scale)",
      color = "Estimator",
      linetype = "Estimator",
      title = "Entrywise estimation error when recovering P using A versus ARD in a SBM (5 blocks)",
      caption = glue("Based on {max(results$rep)} Monte Carlo replicates")
    ) +
    facet_wrap(vars(corr)) +
    theme_classic(
      base_size = 11,
      base_family = "Charter"
    )

  path <- here(
    "figures",
    "slides",
    "simulations",
    "entrywise-mse.png"
  )

  ggsave(
    filename = path,
    plot = p,
    width = 5.5,
    height = 5,
    dpi = 300,
    create.dir = TRUE
  )

  path
}

create_spectrum_loss_plot_slides <- function(results) {
  p <- results |>
    filter(k == 5, num_good_traits == 5, num_bad_traits == 0) |>
    pivot_longer(
      contains("spectrum_loss"),
      names_to = "comparison",
      values_to = "loss"
    ) |>
    mutate(
      estimator = recode(
        comparison,

        spectrum_loss_a = "A",
        spectrum_loss_degree = "Degree",
        spectrum_loss_ard = "ARD",
        spectrum_loss_qard = "Q ARD",
        spectrum_loss_geig = "GEigen",
        spectrum_loss_pseudo = "Pseudo",
        spectrum_loss_true = "True"
      )
    ) |>
    summarize(
      mse = mean(loss),
      .by = c(
        n,
        k,
        corr,
        num_good_traits,
        num_bad_traits,
        estimator,
        comparison
      )
    ) |>
    ggplot() +
    aes(
      x = n,
      y = mse,
      color = as.factor(estimator),
      linetype = as.factor(estimator)
    ) +
    geom_line() +
    scale_x_log10(labels = label_log(digits = 2)) +
    scale_y_log10(labels = label_log(digits = 2)) +
    coord_fixed() +
    scale_color_viridis_d(begin = 0.05, end = 0.95) +
    labs(
      y = "Spectral loss in spectrum estimates",
      x = "Number of nodes (log scale)",
      color = "Corr",
      linetype = "Corr",
      title = "Spectrum estimation error",
      caption = glue("Based on {max(results$rep)} Monte Carlo replicates")
    ) +
    facet_wrap(vars(corr)) +
    theme_classic(
      base_size = 11,
      base_family = "Charter"
    )

  path <- here(
    "figures",
    "slides",
    "simulations",
    "spectrum-loss.png"
  )

  ggsave(
    filename = path,
    plot = p,
    width = 5.5,
    height = 5,
    dpi = 300,
    create.dir = TRUE
  )

  path
}
