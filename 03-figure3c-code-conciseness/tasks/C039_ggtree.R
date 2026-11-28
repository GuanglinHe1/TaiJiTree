p <- ggtree(tree_b_td, layout = "fan", open.angle = 10) %<+% tips_b +
  aes(color = Lineage) +
  scale_color_manual(values = pal_lineage) +
  geom_hilight(node = lin_b$node, fill = "grey50", alpha = 0.15) +
  geom_cladelab(node = lin_b$node, label = lin_b$lineage_label) +
  new_scale_color() +
  geom_nodepoint(aes(color = `Node value`), size = 0.8) +
  scale_color_viridis_c() +
  geom_fruit(data = pivot_longer(tips_b, c(V1, V2, V3, V4)), geom = geom_tile, mapping = aes(y = label, x = name, fill = value), pwidth = 0.1) +
  scale_fill_viridis_c() +
  geom_fruit(geom = geom_line, mapping = aes(y = label, x = line_value, group = 1), orientation = "y", color = "#219EBC", linewidth = 0.3, offset = 0.02, pwidth = 0.1)
