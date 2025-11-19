make_microfinance_figure <- function(graph) {
  palette <- c(
    "#84994F",
    "#FCB53B",
    "#A72703",
    "#FFE797"
  )

  tbl_graph <- graph |>
    filter(
      village == 2
    ) |>
    mutate(
      popularity = centrality_degree(),
      lumped = fct_lump_n(sub_caste, 3),
      color_int = as.integer(lumped),
      color = palette[color_int]
    ) |>
    filter(popularity > 2)

  ggraph(tbl_graph, layout = 'fr') +
    geom_edge_link2(
      aes(color = node.color),
      alpha = 0.2
    ) +
    geom_node_point(
      aes(size = popularity, color = color)
    ) +
    geom_node_point(
      aes(size = popularity),
      stroke = 1,
      shape = 21,
      color = "white"
    ) +
    scale_edge_color_identity(guide = "none") +
    scale_color_identity(guide = "none") +
    theme_void() +
    theme(
      legend.position = "none"
    )

  path <- here("figures", "slides", "karnataka-village-2.png")

  ggsave(
    path,
    height = 5,
    width = 5,
    dpi = 300,
    create.dir = TRUE
  )

  path
}
