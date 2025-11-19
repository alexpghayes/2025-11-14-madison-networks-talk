numeric_cols_sum_positive <- function(x) {
  if (!is.numeric(x)) {
    return(TRUE)
  }

  sum(x) > 0
}

run_pilot_microfinance <- function(graph) {
  results_file <- here("estimates", "microfinance-pilot-results.txt")

  sink(results_file)

  selected <- vector(mode = "list", length = 75)
  possible <- vector(mode = "list", length = 75)

  for (v in 1:75) {
    # in each village, test trait association with network
    try(
      {
        village <- graph |>
          filter(
            village == v,
            !is.na(caste),
            !is.na(sub_caste),
            !is.na(ownership),
            !is.na(roof_type),
            !is.na(num_rooms),
            !is.na(electricity),
            !is.na(occupation),
            !is.na(sex)
          )

        A <- as_adjacency_matrix(village)

        W_df <- village |>
          as_tibble() |>
          dplyr::select(
            caste,
            sub_caste,
            ownership,
            roof_type,
            num_rooms,
            electricity,
            occupation,
            sex
          ) |>
          # try to avoid W that is not full rank
          dplyr::select(where(\(x) numeric_cols_sum_positive(x))) |>
          mutate(across(where(is.factor), forcats::fct_drop)) |>
          dplyr::select(where(\(x) !is.factor(x) || nlevels(x) > 1))

        # caste vs sub_caste
        W <- model.matrix(~ . - 1, data = W_df)

        cca_village <- cca_full(A, W, num_perms = 300)

        dhat <- cca_village$rank_estimate

        sorted_trait_pvalues <- sort(cca_village$trait_pvalues)
        sorted_trait_pvalues <- sorted_trait_pvalues[
          sorted_trait_pvalues <= 0.05
        ]

        cca_traits <- paste0(
          names(sorted_trait_pvalues),
          " (",
          round(sorted_trait_pvalues, 3),
          ")",
          collapse = ", "
        )

        if (dhat > 2) {
          gl <- grplasso_select(A, W, dhat = dhat)
          gl_entry_picks <- gl$entry_order[1:dhat]
        } else {
          gl_entry_picks <- " "
        }

        selected[[v]] <- gl$traits_1se
        possible[[v]] <- gl$entry_order

        print(
          glue(
            "
          VILLAGE {v}

              Using trait data from {NROW(A)} nodes and W with {NCOL(W)} columns
              Estimated rank: {dhat}

              LASSO first picks: {paste(gl_entry_picks, collapse = ', ')}

              CCA first picks: {cca_traits}



          "
          )
        )
      }
    )
  }

  sink()

  p <- selected |>
    enframe(name = "village", value = "selected") |>
    unnest(c(selected)) |>
    mutate(
      color = "black",
      rank = n(),
      .by = village
    ) |>
    complete(village, selected) |>
    mutate(
      color = if_else(is.na(color), "#FAFAFA", "#000000")
    ) |>
    ggplot() +
    aes(
      x = village,
      y = selected,
      fill = color
    ) +
    geom_tile(color = "white") +
    scale_fill_identity() +
    labs(
      y = "Trait",
      x = "Village"
    ) +
    theme_classic(base_size = 36, base_family = "Charter") +
    theme(
      axis.text = element_blank(),
      axis.ticks = element_blank(),
      panel.background = element_rect(fill = "#FAFAFA"),
      plot.background = element_rect(fill = "#FAFAFA"),
      strip.background = element_rect(fill = "#FAFAFA"),
      legend.background = element_rect(fill = "#FAFAFA")
    )

  path <- here(
    "figures",
    "slides",
    "microfinance-selected-traits.png"
  )

  ggsave(
    filename = path,
    plot = p,
    width = 14 * 16 / 9,
    height = 14,
    dpi = 300,
    create.dir = TRUE
  )

  path
}
