scratch_work_using_pilot_data <- function() {
  edgelist_path <- here("data", "breza2020", "karnataka-edgelist.csv")
  village_sizes_path <- here("data", "breza2020", "karnataka-village-sizes.csv")
  nodedata_path <- here("data", "breza2020", "karnataka-node-data.csv")

  edgelist <- read_csv(edgelist_path)
  village_sizes <- read_csv(village_sizes_path)
  nodedata <- read_csv(nodedata_path)

  index_map <- village_sizes |>
    mutate(
      node_idx_wi = map(village_size, \(x) 1:x)
    ) |>
    unnest(c(node_idx_wi)) |>
    mutate(
      node_idx_gbl = row_number()
    ) |>
    select(-village_size)

  edgelist_gbl <- edgelist |>
    left_join(index_map, by = join_by(village, i == node_idx_wi)) |>
    rename(from = node_idx_gbl) |>
    left_join(index_map, by = join_by(village, j == node_idx_wi)) |>
    rename(to = node_idx_gbl) |>
    select(from, to)

  nodes <- index_map |>
    rename(
      name = node_idx_gbl,
      node_idx = node_idx_wi
    ) |>
    select(name, village, node_idx)

  # not symmetric!
  graph <- tbl_graph(nodes = nodes, edges = edgelist_gbl) |>
    activate(nodes) |>
    left_join(nodedata, join_by(village == village_id, node_idx))

  # subset to ~4800 nodes with traits
  ard_graph <- graph |>
    filter(!is.na(twin_birth))

  ard_graph |>
    as_tibble() |>
    skimr::skim()

  numeric_cols_sum_positive <- function(x) {
    if (!is.numeric(x)) {
      return(TRUE)
    }

    sum(x) > 0
  }

  for (v in village_sizes$village) {
    # in each village, test trait association with network

    village <- ard_graph |>
      filter(village == v)

    size <- village_sizes$village_size[v]

    A <- as_adjacency_matrix(village)

    W_df <- village |>
      as_tibble() |>
      select(-sub_caste) |>
      mutate(across(c(sex, caste, religion), as.factor)) |>
      mutate(across(c(sex, caste, religion), \(f) {
        fct_lump_prop(f, prop = 0.05)
      })) |>
      select(-c(name:hh_id)) |> # sex)) |>

      # try to avoid W that is not full rank
      select(where(\(x) numeric_cols_sum_positive(x))) |>
      select(where(\(x) !is.factor(x) || nlevels(x) > 1))

    # caste vs sub_caste
    W <- model.matrix(~ . - 1, data = W_df)

    cca_village <- cca_full(A, W, num_perms = 1000)

    dhat <- cca_village$rank_estimate

    if (dhat > 2) {
      gl <- grplasso_select(A, W, dhat = dhat)
      gl_entry_picks <- gl$entry_order[1:dhat]
    } else {
      gl_entry_picks <- " "
    }

    print(
      glue(
        "Village {v}
          Using trait data from {NROW(A)} out of {size} nodes
          Estimated rank: {dhat}
          LASSO first picks: {paste(gl_entry_picks, collapse = ', ')}
      "
      )
    )
  }

  # cf <- cca_full(A, traits)
  # cf$rank_estimate
  # cca_ase(A, traits, dhat = cf$rank_estimate)

  # grplasso_select(A, traits, dhat = cf$rank_estimate)

  # map_dfr(1:ncol(traits), \(j) cca_full(A, traits[, j, drop = FALSE]))
}
