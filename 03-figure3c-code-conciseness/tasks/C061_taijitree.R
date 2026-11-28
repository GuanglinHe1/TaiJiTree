p <- taijitree(tree_b_td) |>
  add_extra_data(tips_b, by = "label", quiet = TRUE) |>
  add_rectangular_tree() |>
  add_node_range(range = height_0.95_HPD, color = "grey15", linewidth = 1, alpha = 0.7) |>
  add_node_points(color = "Node value", size = 0.8, palette = "viridis") |>
  add_node_pie(pies_b, columns = c("Type 1", "Type 2", "Type 3", "Type 4"), size = 3, palette = pal_type) |>
  add_tip_points(color = "Type", size = 0.8, palette = pal_type) |>
  add_extra_tile(columns = "Cat 2", palette = pal_c2, width = 0.04) |>
  add_extra_heatmap(columns = c("V1", "V2", "V3", "V4"), palette = "viridis", width = 0.1) |>
  add_extra_absolute_bar(value = bar_value, color = "#023047", width = 0.1) |>
  add_extra_relative_bar(value = prop, data = comp_b, by = c(label = "sample_id"), color = Composition, palette = pal_comp, width = 0.1) |>
  add_extra_boxplot(value = box_value, data = box_b, by = c(label = "sample_id"), fill = `Box value`, color = `Box value`, palette = "viridis", outliers = FALSE, linewidth = 0.15, width = 0.1) |>
  add_extra_violin(value = violin_value, data = violin_b, by = c(label = "sample_id"), fill = `Violin value`, color = `Violin value`, palette = "viridis", linewidth = 0.1, width = 0.1)
for (i in seq_len(nrow(lin_b))) {
  p <- add_clade_label(p, node = lin_b$node[i], label = lin_b$lineage_label[i])
}
