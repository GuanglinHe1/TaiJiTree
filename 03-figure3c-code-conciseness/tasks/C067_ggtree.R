p <- ggtree(tree_b_td) %<+% tips_b +
  aes(color = Lineage) +
  scale_color_manual(values = pal_lineage) +
  geom_rootpoint(size = 2) +
  new_scale_color() +
  geom_nodepoint(aes(color = `Node value`), size = 0.8) +
  scale_color_viridis_c() +
  new_scale_color() +
  geom_tippoint(aes(color = Type), size = 0.8) +
  scale_color_manual(values = pal_type) +
  geom_fruit(geom = geom_col, mapping = aes(y = label, x = 1, fill = `Cat 1`), orientation = "y", pwidth = 0.04) +
  scale_fill_manual(values = pal_c1) +
  new_scale_fill() +
  geom_fruit(data = comp_b, geom = geom_col, mapping = aes(y = sample_id, x = prop, fill = Composition), orientation = "y", offset = 0.02, pwidth = 0.1) +
  scale_fill_manual(values = pal_comp) +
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
