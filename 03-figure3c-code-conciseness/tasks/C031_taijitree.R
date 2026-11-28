p <- taijitree(tree_b_td) |>
  add_extra_data(tips_b, by = "label", quiet = TRUE) |>
  add_rectangular_tree(color = "Lineage", palette = pal_lineage) |>
  add_highlight(node = lin_b$node, fill_color = "grey50", alpha = 0.15) |>
  add_root_point(size = 2) |>
  add_node_range(range = height_0.95_HPD, color = "grey15", linewidth = 1, alpha = 0.7) |>
  add_node_pie(pies_b, columns = c("Type 1", "Type 2", "Type 3", "Type 4"), size = 3, palette = pal_type) |>
  add_extra_relative_bar(value = prop, data = comp_b, by = c(label = "sample_id"), color = Composition, palette = pal_comp, width = 0.1) |>
  add_extra_tip_connect_line(value = line_value, color = "#219EBC", linewidth = 0.3, width = 0.1) |>
  add_extra_violin(value = violin_value, data = violin_b, by = c(label = "sample_id"), fill = `Violin value`, color = `Violin value`, palette = "viridis", linewidth = 0.1, width = 0.1)
for (i in seq_len(nrow(lin_b))) {
  p <- add_clade_label(p, node = lin_b$node[i], label = lin_b$lineage_label[i])
}
