p <- ggtree(tree_b_td, layout = "fan", open.angle = 10) %<+% tips_b +
  geom_cladelab(node = lin_b$node, label = lin_b$lineage_label) +
  geom_range("height_0.95_HPD", color = "grey15", size = 1, alpha = 0.7) +
  geom_tippoint(aes(color = Type), size = 0.8) +
  scale_color_manual(values = pal_type) +
  geom_fruit(geom = geom_col, mapping = aes(y = label, x = 1, fill = `Cat 1`), orientation = "y", pwidth = 0.04) +
  scale_fill_manual(values = pal_c1) +
  new_scale_fill() +
  geom_fruit(data = comp_b, geom = geom_col, mapping = aes(y = sample_id, x = prop, fill = Composition), orientation = "y", offset = 0.02, pwidth = 0.1) +
  scale_fill_manual(values = pal_comp) +
  geom_fruit(geom = geom_point, mapping = aes(y = label, x = point_value), color = "#FB8500", size = 0.4, offset = 0.02, pwidth = 0.1) +
  geom_fruit(geom = geom_line, mapping = aes(y = label, x = line_value, group = 1), orientation = "y", color = "#219EBC", linewidth = 0.3, offset = 0.02, pwidth = 0.1)
