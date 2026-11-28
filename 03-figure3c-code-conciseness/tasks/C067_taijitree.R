p <- taijitree(tree_b_td) |>
  add_extra_data(tips_b, by = "label", quiet = TRUE) |>
  add_rectangular_tree(color = "Lineage", palette = pal_lineage) |>
  add_root_point(size = 2) |>
  add_node_points(color = "Node value", size = 0.8, palette = "viridis") |>
  add_tip_points(color = "Type", size = 0.8, palette = pal_type) |>
  add_extra_tile(columns = "Cat 1", palette = pal_c1, width = 0.04) |>
  add_extra_relative_bar(value = prop, data = comp_b, by = c(label = "sample_id"), color = Composition, palette = pal_comp, width = 0.1) |>
  add_extra_boxplot(value = box_value, data = box_b, by = c(label = "sample_id"), fill = `Box value`, color = `Box value`, palette = "viridis", outliers = FALSE, linewidth = 0.15, width = 0.1) |>
  add_extra_violin(value = violin_value, data = violin_b, by = c(label = "sample_id"), fill = `Violin value`, color = `Violin value`, palette = "viridis", linewidth = 0.1, width = 0.1)
