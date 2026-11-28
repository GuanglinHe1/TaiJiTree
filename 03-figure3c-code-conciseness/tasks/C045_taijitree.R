p <- taijitree(tree_b_td) |>
  add_extra_data(tips_b, by = "label", quiet = TRUE) |>
  add_fan_tree(open_angle = 10) |>
  add_root_point(size = 2) |>
  add_node_range(range = height_0.95_HPD, color = "grey15", linewidth = 1, alpha = 0.7) |>
  add_node_points(color = "Node value", size = 0.8, palette = "viridis") |>
  add_extra_tile(columns = "Cat 2", palette = pal_c2, width = 0.04) |>
  add_extra_relative_bar(value = prop, data = comp_b, by = c(label = "sample_id"), color = Composition, palette = pal_comp, width = 0.1) |>
  add_extra_point(value = point_value, color = "#FB8500", size = 0.4, width = 0.1) |>
  add_extra_violin(value = violin_value, data = violin_b, by = c(label = "sample_id"), fill = `Violin value`, color = `Violin value`, palette = "viridis", linewidth = 0.1, width = 0.1)
