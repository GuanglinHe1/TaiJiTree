p <- ggtree(tree_b_td, layout = "circular") %<+% tips_b +
  aes(color = Lineage) +
  scale_color_manual(values = pal_lineage) +
  geom_cladelab(node = lin_b$node, label = lin_b$lineage_label) +
  geom_range("height_0.95_HPD", color = "grey15", size = 1, alpha = 0.7) +
  geom_fruit(geom = geom_col, mapping = aes(y = label, x = 1, fill = `Cat 1`), orientation = "y", pwidth = 0.04) +
  scale_fill_manual(values = pal_c1) +
  new_scale_fill() +
  geom_fruit(geom = geom_col, mapping = aes(y = label, x = 1, fill = `Cat 2`), orientation = "y", offset = 0.02, pwidth = 0.04) +
  scale_fill_manual(values = pal_c2) +
  geom_fruit(geom = geom_col, mapping = aes(y = label, x = bar_value), orientation = "y", fill = "#023047", offset = 0.02, pwidth = 0.1) +
  new_scale_fill() +
  geom_fruit(data = comp_b, geom = geom_col, mapping = aes(y = sample_id, x = prop, fill = Composition), orientation = "y", offset = 0.02, pwidth = 0.1) +
  scale_fill_manual(values = pal_comp) +
  geom_fruit(geom = geom_point, mapping = aes(y = label, x = point_value), color = "#FB8500", size = 0.4, offset = 0.02, pwidth = 0.1) +
  geom_fruit(geom = geom_line, mapping = aes(y = label, x = line_value, group = 1), orientation = "y", color = "#219EBC", linewidth = 0.3, offset = 0.02, pwidth = 0.1) +
  new_scale_fill() +
  new_scale_color() +
  geom_fruit(data = box_b, geom = geom_boxplot, mapping = aes(y = sample_id, x = box_value, fill = `Box value`, color = `Box value`), outliers = FALSE, linewidth = 0.15, offset = 0.02, pwidth = 0.1) +
  scale_fill_viridis_c() +
  scale_color_viridis_c() +
  new_scale_fill() +
  new_scale_color() +
  geom_fruit(data = violin_b, geom = geom_violin, mapping = aes(y = sample_id, x = violin_value, fill = `Violin value`, color = `Violin value`), linewidth = 0.1, offset = 0.02, pwidth = 0.1) +
  scale_fill_viridis_c() +
  scale_color_viridis_c()
