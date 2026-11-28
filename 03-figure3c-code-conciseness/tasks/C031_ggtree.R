p <- ggtree(tree_b_td) %<+% tips_b +
  aes(color = Lineage) +
  scale_color_manual(values = pal_lineage) +
  geom_hilight(node = lin_b$node, fill = "grey50", alpha = 0.15) +
  geom_cladelab(node = lin_b$node, label = lin_b$lineage_label) +
  geom_rootpoint(size = 2) +
  geom_range("height_0.95_HPD", color = "grey15", size = 1, alpha = 0.7) +
  geom_inset(nodepie(pies_b, cols = 2:5, color = pal_type), width = 0.05, height = 0.05) +
  geom_fruit(data = comp_b, geom = geom_col, mapping = aes(y = sample_id, x = prop, fill = Composition), orientation = "y", pwidth = 0.1) +
  scale_fill_manual(values = pal_comp) +
  geom_fruit(geom = geom_line, mapping = aes(y = label, x = line_value, group = 1), orientation = "y", color = "#219EBC", linewidth = 0.3, offset = 0.02, pwidth = 0.1) +
  new_scale_fill() +
  new_scale_color() +
  geom_fruit(data = violin_b, geom = geom_violin, mapping = aes(y = sample_id, x = violin_value, fill = `Violin value`, color = `Violin value`), linewidth = 0.1, offset = 0.02, pwidth = 0.1) +
  scale_fill_viridis_c() +
  scale_color_viridis_c()
