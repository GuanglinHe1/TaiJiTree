p <- taijitree(tree_b_td) |>
  add_extra_data(tips_b, by = "label", quiet = TRUE) |>
  add_fan_tree(open_angle = 10, color = "Lineage", palette = pal_lineage) |>
  add_highlight(node = lin_b$node, fill_color = "grey50", alpha = 0.15) |>
  add_node_points(color = "Node value", size = 0.8, palette = "viridis") |>
  add_extra_tile(columns = "Cat 2", palette = pal_c2, width = 0.04) |>
  add_extra_absolute_bar(value = bar_value, color = "#023047", width = 0.1) |>
  add_extra_relative_bar(value = prop, data = comp_b, by = c(label = "sample_id"), color = Composition, palette = pal_comp, width = 0.1) |>
  add_extra_boxplot(value = box_value, data = box_b, by = c(label = "sample_id"), fill = `Box value`, color = `Box value`, palette = "viridis", outliers = FALSE, linewidth = 0.15, width = 0.1)
