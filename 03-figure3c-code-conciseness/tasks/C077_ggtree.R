p <- ggtree(tree_b_td, layout = "circular") %<+% tips_b +
  aes(color = Lineage) +
  scale_color_manual(values = pal_lineage) +
  geom_rootpoint(size = 2) +
  new_scale_color() +
  geom_tippoint(aes(color = Type), size = 0.8) +
  scale_color_manual(values = pal_type) +
  geom_fruit(geom = geom_col, mapping = aes(y = label, x = 1, fill = `Cat 1`), orientation = "y", pwidth = 0.04) +
  scale_fill_manual(values = pal_c1) +
  geom_fruit(geom = geom_point, mapping = aes(y = label, x = point_value), color = "#FB8500", size = 0.4, offset = 0.02, pwidth = 0.1) +
  new_scale_fill() +
  new_scale_color() +
  geom_fruit(data = violin_b, geom = geom_violin, mapping = aes(y = sample_id, x = violin_value, fill = `Violin value`, color = `Violin value`), linewidth = 0.1, offset = 0.02, pwidth = 0.1) +
  scale_fill_viridis_c() +
  scale_color_viridis_c()
