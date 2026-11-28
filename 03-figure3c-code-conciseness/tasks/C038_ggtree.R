p <- ggtree(tree_b_td, layout = "circular") %<+% tips_b +
  aes(color = Lineage) +
  scale_color_manual(values = pal_lineage) +
  geom_rootpoint(size = 2) +
  geom_fruit(geom = geom_col, mapping = aes(y = label, x = 1, fill = `Cat 2`), orientation = "y", pwidth = 0.04) +
  scale_fill_manual(values = pal_c2) +
  geom_fruit(geom = geom_col, mapping = aes(y = label, x = bar_value), orientation = "y", fill = "#023047", offset = 0.02, pwidth = 0.1) +
  new_scale_fill() +
  geom_fruit(data = comp_b, geom = geom_col, mapping = aes(y = sample_id, x = prop, fill = Composition), orientation = "y", offset = 0.02, pwidth = 0.1) +
  scale_fill_manual(values = pal_comp)
