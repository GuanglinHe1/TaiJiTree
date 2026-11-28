p <- ggtree(tree_b_td, layout = "circular") %<+% tips_b +
  geom_hilight(node = lin_b$node, fill = "grey50", alpha = 0.15) +
  geom_range("height_0.95_HPD", color = "grey15", size = 1, alpha = 0.7) +
  geom_fruit(geom = geom_col, mapping = aes(y = label, x = bar_value), orientation = "y", fill = "#023047", pwidth = 0.1) +
  geom_fruit(geom = geom_point, mapping = aes(y = label, x = point_value), color = "#FB8500", size = 0.4, offset = 0.02, pwidth = 0.1) +
  geom_fruit(data = violin_b, geom = geom_violin, mapping = aes(y = sample_id, x = violin_value, fill = `Violin value`, color = `Violin value`), linewidth = 0.1, offset = 0.02, pwidth = 0.1) +
  scale_fill_viridis_c() +
  scale_color_viridis_c()
