p <- ggtree(tree_b_td) %<+% tips_b +
  aes(color = Lineage) +
  scale_color_manual(values = pal_lineage) +
  geom_hilight(node = lin_b$node, fill = "grey50", alpha = 0.15) +
  geom_rootpoint(size = 2) +
  new_scale_color() +
  geom_nodepoint(aes(color = `Node value`), size = 0.8) +
  scale_color_viridis_c() +
  geom_inset(nodepie(pies_b, cols = 2:5, color = pal_type), width = 0.05, height = 0.05) +
  new_scale_color() +
  geom_tippoint(aes(color = Type), size = 0.8) +
  scale_color_manual(values = pal_type) +
  geom_fruit(data = pivot_longer(tips_b, c(V1, V2, V3, V4)), geom = geom_tile, mapping = aes(y = label, x = name, fill = value), pwidth = 0.1) +
  scale_fill_viridis_c() +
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
