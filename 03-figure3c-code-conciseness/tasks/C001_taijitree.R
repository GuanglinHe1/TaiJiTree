p <- taijitree(tree_b_td) |>
  add_extra_data(tips_b, by = "label", quiet = TRUE) |>
  add_rectangular_tree() |>
  add_root_point(size = 2) |>
  add_extra_tile(columns = "Cat 2", palette = pal_c2, width = 0.04) |>
  add_extra_heatmap(columns = c("V1", "V2", "V3", "V4"), palette = "viridis", width = 0.1) |>
  add_extra_relative_bar(value = prop, data = comp_b, by = c(label = "sample_id"), color = Composition, palette = pal_comp, width = 0.1) |>
  add_extra_tip_connect_line(value = line_value, color = "#219EBC", linewidth = 0.3, width = 0.1) |>
  add_extra_boxplot(value = box_value, data = box_b, by = c(label = "sample_id"), fill = `Box value`, color = `Box value`, palette = "viridis", outliers = FALSE, linewidth = 0.15, width = 0.1)
