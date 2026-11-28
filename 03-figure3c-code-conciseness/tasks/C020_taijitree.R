p <- taijitree(tree_b_td) |>
  add_extra_data(tips_b, by = "label", quiet = TRUE) |>
  add_circular_tree(color = "Lineage", palette = pal_lineage) |>
  add_node_points(color = "Node value", size = 0.8, palette = "viridis") |>
  add_extra_tile(columns = "Cat 1", palette = pal_c1, width = 0.04) |>
  add_extra_tile(columns = "Cat 2", palette = pal_c2, width = 0.04) |>
  add_extra_absolute_bar(value = bar_value, color = "#023047", width = 0.1)
