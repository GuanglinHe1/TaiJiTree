p <- ggtree(tree_b_td, layout = "fan", open.angle = 10) %<+% tips_b +
  aes(color = Lineage) +
  scale_color_manual(values = pal_lineage) +
  geom_range("height_0.95_HPD", color = "grey15", size = 1, alpha = 0.7) +
  new_scale_color() +
  geom_nodepoint(aes(color = `Node value`), size = 0.8) +
  scale_color_viridis_c() +
  new_scale_color() +
  geom_tippoint(aes(color = Type), size = 0.8) +
  scale_color_manual(values = pal_type) +
  geom_fruit(geom = geom_col, mapping = aes(y = label, x = 1, fill = `Cat 1`), orientation = "y", pwidth = 0.04) +
  scale_fill_manual(values = pal_c1) +
  new_scale_fill() +
  geom_fruit(geom = geom_col, mapping = aes(y = label, x = 1, fill = `Cat 2`), orientation = "y", offset = 0.02, pwidth = 0.04) +
  scale_fill_manual(values = pal_c2) +
  new_scale_fill() +
  geom_fruit(data = comp_b, geom = geom_col, mapping = aes(y = sample_id, x = prop, fill = Composition), orientation = "y", offset = 0.02, pwidth = 0.1) +
  scale_fill_manual(values = pal_comp)
