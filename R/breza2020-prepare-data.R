prepare_hyderabad_ard_data <- function() {
  sizes <- here(
    "data-raw",
    "110841-V2",
    "Hyderabad",
    "data",
    "SlumSize_Census.dta"
  ) |>
    read_dta() |>
    as_tibble()

  prepared_data_path <- here("data", "breza2020", "hyderabad-ard.csv")

  here("data-raw", "110841-V2", "Hyderabad", "data", "ARD_all.csv") |>
    read_csv() |>
    clean_names() |>
    select(-x1) |>
    left_join(sizes) |>
    write_csv(prepared_data_path)

  prepared_data_path
}

na_to_zero <- function(dgcmatrix) {
  dgcmatrix@x[is.na(dgcmatrix@x)] <- 0
  drop0(dgcmatrix)
}

aggregate_relationship_types <- function(village_all_layers) {
  # guard against NA values
  all_layers_no_na <- map(village_all_layers, \(layer) na_to_zero(layer[[1]]))

  # combine layers, including an edge in the final adjacency matrix if
  # there is an edge in any layer
  sign(reduce(all_layers_no_na, `+`))
}

adjacency_to_edgelist <- function(dgcmatrix, village_index) {
  dgcmatrix |>
    summary() |>
    as_tibble() |>
    select(-x) |>
    mutate(
      village = village_index
    )
}

prepare_karnataka_data <- function() {
  znets_path <- here(
    "data-raw",
    "110841-V2",
    "Karnataka",
    "data",
    "znets.RData"
  )
  load(znets_path)

  znets_no_nulls <- compact(znets$Z)
  znets_indexed <- map(znets_no_nulls, \(x) compact(x[[1]]))
  sparse_adjacencies <- map(znets_indexed, aggregate_relationship_types)
  village_indices <- seq_along(sparse_adjacencies)
  edge_tbl <- map2_dfr(
    sparse_adjacencies,
    village_indices,
    adjacency_to_edgelist
  )

  edge_tbl_path <- here("data", "breza2020", "karnataka-edgelist.csv")
  write_csv(edge_tbl, edge_tbl_path)

  # needed because edgelists drop dimensional informational
  village_size_tbl <- tibble(
    village = village_indices,
    village_size = map_int(sparse_adjacencies, NROW)
  )

  size_tbl_path <- here("data", "breza2020", "karnataka-village-sizes.csv")
  write_csv(village_size_tbl, size_tbl_path)

  zdata_path <- here(
    "data-raw",
    "110841-V2",
    "Karnataka",
    "data",
    "zdata.RData"
  )
  hh_features_path <- here(
    "data-raw",
    "110841-V2",
    "Karnataka",
    "data",
    "hh.features.new.RData"
  )
  load(zdata_path)
  load(hh_features_path)

  traits_for_ard <- c(
    "s2_1_twin_birth",
    "s2_3_kas",
    "s2_5_child_blw18",
    "s2_7_10th",
    "s2_9_hh_ug",
    "s2_11_hh_4whelr",
    "s2_13_hh_tractor",
    "s2_15_hh_vhcle",
    "s2_17_hh_disease",
    "s2_19_greatr_1wife_hh",
    "s2_21hh_widow",
    "s2_23hh_leader"
  )

  hh_data <- as_tibble(zdata) |>
    clean_names() |>
    distinct(calc_hh_id, .keep_all = TRUE) |>
    rename(
      village_id = calc_vlg_id
    ) |>
    mutate(
      # re-indexes from villages 1 to 77 with missing villages
      # to 1 to 75 without missing villages
      village_id = case_when(
        village_id > 22 ~ village_id - 2,
        village_id > 13 ~ village_id - 1,
        .default = village_id
      )
    ) |>
    mutate(
      # some ids are only unique within a village; notably, the ones used to construct
      # the village adjacency matrices. here we match the household (node) data from
      # all households to their node index within the adjacency matrix of a
      # particular village
      node_idx = match(
        calc_hh_id,
        hh.features.list[[village_id[1]]]$newhhid
      ),
      .by = village_id
    ) |>
    select(
      village_id,
      node_idx,
      calc_hh_id,
      calc_gender,
      religion,
      caste,
      sub_caste,
      age,
      all_of(traits_for_ard)
    ) |>
    mutate_at(vars(all_of(traits_for_ard)), \(x) as.numeric(x == 1)) |>
    rename(
      twin_birth = s2_1_twin_birth,
      gov_employee = s2_3_kas,
      minors = s2_5_child_blw18,
      passed_tenth_std = s2_7_10th,
      college = s2_9_hh_ug,
      vehicle = s2_11_hh_4whelr,
      tractor = s2_13_hh_tractor,
      vehicle_accident = s2_15_hh_vhcle,
      sick = s2_17_hh_disease,
      polygamous = s2_19_greatr_1wife_hh,
      widow = s2_21hh_widow,
      leader = s2_23hh_leader,

      hh_id = calc_hh_id,
      sex = calc_gender
    ) |>
    na.omit()

  hh_data_path <- here("data", "breza2020", "karnataka-node-data.csv")
  write_csv(hh_data, hh_data_path)

  c(edge_tbl_path, size_tbl_path, hh_data_path)
}
