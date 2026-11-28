p <- taijitree(tree_b_td) |>
  add_extra_data(tips_b, by = "label", quiet = TRUE) |>
  add_rectangular_tree() |>
  add_highlight(node = lin_b$node, fill_color = "grey50", alpha = 0.15) |>
  add_node_pie(pies_b, columns = c("Type 1", "Type 2", "Type 3", "Type 4"), size = 3, palette = pal_type) |>
  add_extra_tile(columns = "Cat 2", palette = pal_c2, width = 0.04) |>
  add_extra_tip_connect_line(value = line_value, color = "#219EBC", linewidth = 0.3, width = 0.1)
for (i in seq_len(nrow(lin_b))) {
  p <- add_clade_label(p, node = lin_b$node[i], label = lin_b$lineage_label[i])
}
