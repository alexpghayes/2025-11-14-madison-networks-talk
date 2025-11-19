na_to_zero <- function(dgcmatrix) {
  dgcmatrix@x[is.na(dgcmatrix@x)] <- 0
  drop0(dgcmatrix)
}

aggregate_relationship_types <- function(village_all_layers) {
  # guard against NA values
  all_layers_no_na <- map(village_all_layers, \(layer) na_to_zero(layer[[1]]))

  # combine layers, including an edge in the final adjacency matrix if
  # there is an edge in any layer. also symmetrize
  sign(reduce(all_layers_no_na, `+`))
}

# not sure if this only include (from, to) or if it also produces (to, from)
# in the edgelist; handle this later
adjacency_to_edgelist <- function(dgcmatrix, village_index) {
  dgcmatrix |>
    summary() |>
    as_tibble() |>
    select(-x) |>
    mutate(
      village = village_index
    )
}


# how to link individuals, households and networks

# networks - Graphs.mat -- 77 entries with two empty villages
# wave2 file - w2_vertex -- newhhid unique across all villages

# .dta files doesn't show label. caste at household level, ownership
# Ind_coviarates_withmopup.dta

# newhhid -- because 2012 is the second wave. uniqueID is HHID with person ID

# any link from any member of the household to any member of another househould
# native to the village? isnative4_0

# household roster data / hh_roster_with_mopup

# ARD data sample -- mutual exclusive traits leads to sparsity

# ARD without mutually exclusive traits -- send to Vasu
# izabel aguiar

prepare_microfinance_data <- function() {
  networks_raw <- here(
    "data-raw",
    "Network Data",
    "MicroFinance Wave 2",
    "Graphs.mat"
  ) |>
    readMat()

  znets_no_nulls <- compact(networks_raw$Z)
  znets_indexed <- map(znets_no_nulls, \(x) compact(x[[1]]))
  sparse_adjacencies <- map(znets_indexed, aggregate_relationship_types)
  village_indices <- seq_along(sparse_adjacencies)
  edges_by_village <- map2_dfr(
    sparse_adjacencies,
    village_indices,
    adjacency_to_edgelist
  )

  w2_covars <- here(
    "data-raw",
    "Network Data",
    "MicroFinance Wave 2",
    "wave2_covars_9Nov2016.dta"
  ) |>
    read_dta() |>
    clean_names() |>
    mutate(
      # re-indexes from villages 1 to 77 with missing villages
      # to 1 to 75 without missing villages
      village = case_when(
        village > 22 ~ village - 2,
        village > 13 ~ village - 1,
        .default = village
      )
    )

  index_map <- w2_covars |>
    select(village, w2_vertex, newhhid)

  edges <- edges_by_village |>
    left_join(index_map, by = join_by(i == w2_vertex, village)) |>
    rename(
      from = newhhid
    ) |>
    left_join(index_map, by = join_by(j == w2_vertex, village)) |>
    rename(
      to = newhhid
    ) |>
    select(from, to, village) |>
    mutate(across(c(from, to), as.character))

  edges_path <- here("data", "microfinance", "karnataka-edgelist.csv")
  write_csv(edges, edges_path)

  sentinels_to_na <- function(x) {
    sentinels <- c(
      "Don't Know",
      "Refuse to say",
      "-111",
      "-333",
      "-666",
      "-888",
      "-999",
      "333",
      "409",
      "Don't know"
    )
    x_chr <- as.character(x)
    for (s in sentinels) {
      x_chr <- na_if(x_chr, s)
    }
    as.factor(x_chr)
  }

  hh_data <- here(
    "data-raw",
    "Network Data",
    "MicroFinance Wave 2",
    "HH_Covariates.dta"
  ) |>
    read_dta() |>
    clean_names() |>
    mutate(across(where(is.labelled), as_factor)) |>
    mutate(across(where(is.factor), sentinels_to_na)) |>
    dplyr::select(where(\(x) any(!is.na(x)))) |>
    mutate(
      name = as.character(new_hhid),
      roof_type_chr = case_when(
        hhroof4_1th == 1 ~ "Thatch",
        hhroof4_1ti == 1 ~ "Tile",
        hhroof4_1st == 1 ~ "Stone",
        hhroof4_1sh == 1 ~ "Sheet",
        hhroof4_1rcc == 1 ~ "Reinforced concrete",
        .default = "Other"
      ),
      roof_type = as.factor(roof_type_chr)
    ) |>
    dplyr::select(
      -contains("hhroof"),
      -roof_type_chr,
      -hhtype4_0other
    ) |>
    rename(
      caste = hhcaste2_0,
      sub_caste = hhsubc2_1,
      ownership = hhtype4_0,
      num_rooms = hhroom4_2,
      electricity = hhelec4_3,
      occupation = hhoccu3_0,
      sex = gender0_3
    )

  nodes_path <- here("data", "microfinance", "karnataka-node-data.csv")
  write_csv(hh_data, nodes_path)

  c(edges_path, nodes_path)
}

make_microfinance_graph <- function() {
  nodes_path <- here("data", "microfinance", "karnataka-node-data.csv")
  edges_path <- here("data", "microfinance", "karnataka-edgelist.csv")

  node_data <- read_csv(
    nodes_path,
    col_types = "nffnfnfncnnncncnnnffcfcfnnnfnccf"
  )
  edge_data <- read_csv(edges_path, col_types = "cci")

  tbl_graph(nodes = node_data, edges = edge_data, directed = FALSE)
}

# get_stata_label <- function(df_column) {
#   label <- attr(df_column, "label")
#   if (!is.null(label)) {
#     return(label)
#   } else {
#     character(1)
#   }
# }

# extract_data_dictionary <- function(dta_df) {
#   tibble(
#     column = colnames(dta_df),
#     type = map_chr(dta_df, class),
#     description = map_chr(dta_df, get_stata_label)
#   )
# }
