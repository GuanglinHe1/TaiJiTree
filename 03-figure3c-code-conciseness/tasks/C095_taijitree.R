p <- taijitree(tree_b_td) |>
  add_extra_data(tips_b, by = "label", quiet = TRUE) |>
  add_circular_tree(color = "Lineage", palette = pal_lineage) |>
  add_highlight(node = lin_b$node, fill_color = "grey50", alpha = 0.15) |>
  add_node_range(range = height_0.95_HPD, color = "grey15", linewidth = 1, alpha = 0.7) |>
  add_node_points(color = "Node value", size = 0.8, palette = "viridis") |>
  add_tip_points(color = "Type", size = 0.8, palette = pal_type) |>
  add_extra_tile(columns = "Cat 2", palette = pal_c2, width = 0.04) |>
  add_extra_heatmap(columns = c("V1", "V2", "V3", "V4"), palette = "viridis", width = 0.1) |>
  add_extra_point(value = point_value, color = "#FB8500", size = 0.4, width = 0.1) |>
  add_extra_tip_connect_line(value = line_value, color = "#219EBC", linewidth = 0.3, width = 0.1) |>
  add_extra_boxplot(value = box_value, data = box_b, by = c(label = "sample_id"), fill = `Box value`, color = `Box value`, palette = "viridis", outliers = FALSE, linewidth = 0.15, width = 0.1) |>
  add_extra_violin(value = violin_value, data = violin_b, by = c(label = "sample_id"), fill = `Violin value`, color = `Violin value`, palette = "viridis", linewidth = 0.1, width = 0.1)
for (i in seq_len(nrow(lin_b))) {
  p <- add_clade_label(p, node = lin_b$node[i], label = lin_b$lineage_label[i])
}
