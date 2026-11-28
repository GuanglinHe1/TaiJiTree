p <- taijitree(tree_b_td) |>
  add_extra_data(tips_b, by = "label", quiet = TRUE) |>
  add_circular_tree(color = "Lineage", palette = pal_lineage) |>
  add_root_point(size = 2) |>
  add_tip_points(color = "Type", size = 0.8, palette = pal_type) |>
  add_extra_tile(columns = "Cat 2", palette = pal_c2, width = 0.04) |>
  add_extra_absolute_bar(value = bar_value, color = "#023047", width = 0.1) |>
  add_extra_tip_connect_line(value = line_value, color = "#219EBC", linewidth = 0.3, width = 0.1) |>
  add_extra_violin(value = violin_value, data = violin_b, by = c(label = "sample_id"), fill = `Violin value`, color = `Violin value`, palette = "viridis", linewidth = 0.1, width = 0.1)
