p <- taijitree(tree_b_td) |>
  add_extra_data(tips_b, by = "label", quiet = TRUE) |>
  add_circular_tree(color = "Lineage", palette = pal_lineage) |>
  add_highlight(node = lin_b$node, fill_color = "grey50", alpha = 0.15) |>
  add_root_point(size = 2) |>
  add_node_points(color = "Node value", size = 0.8, palette = "viridis") |>
  add_tip_points(color = "Type", size = 0.8, palette = pal_type) |>
  add_extra_tile(columns = "Cat 1", palette = pal_c1, width = 0.04) |>
  add_extra_tile(columns = "Cat 2", palette = pal_c2, width = 0.04) |>
  add_extra_absolute_bar(value = bar_value, color = "#023047", width = 0.1) |>
  add_extra_relative_bar(value = prop, data = comp_b, by = c(label = "sample_id"), color = Composition, palette = pal_comp, width = 0.1) |>
  add_extra_tip_connect_line(value = line_value, color = "#219EBC", linewidth = 0.3, width = 0.1)
for (i in seq_len(nrow(lin_b))) {
  p <- add_clade_label(p, node = lin_b$node[i], label = lin_b$lineage_label[i])
}
