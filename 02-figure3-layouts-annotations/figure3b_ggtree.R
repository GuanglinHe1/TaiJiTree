library(ggtree)
library(ggtreeExtra)
library(ggnewscale)
library(ggplot2)
library(dplyr)
library(tidyr)

#* ===== Read the tree and annotation files written by figure3_data.R =====
args_all <- commandArgs(trailingOnly = FALSE)
file_arg <- sub("^--file=", "", args_all[grepl("^--file=", args_all)])
out_dir <- if (length(file_arg) == 1) dirname(normalizePath(file_arg)) else getwd()
d <- function(x) file.path(out_dir, "data", x)

tree_b <- treeio::read.tree(d("tree_B.nwk"))
tips_b <- read.csv(d("tips_B.csv"), check.names = FALSE)
nodes_b <- read.csv(d("nodes_B.csv"), check.names = FALSE)
pies_b <- read.csv(d("pies_B.csv"), check.names = FALSE)
box_b <- read.csv(d("box_B.csv"), check.names = FALSE)
violin_b <- read.csv(d("violin_B.csv"), check.names = FALSE)
comp_b <- read.csv(d("composition_B.csv"))

#* =====Panel B：ggtree + ggtreeExtra=====
# The palette has to be given explicitly
col_lineage <- c("#0072B2", "#56B4E9", "#009E73", "#F5C710", "#E69F00", "#D55E00")
names(col_lineage) <- paste("Lineage", 1:6)
col_type <- c("Type 1" = "#648FFF", "Type 2" = "#785EF0", "Type 3" = "#DC267F", "Type 4" = "#FE6100")
col_cat1 <- c("Class 1" = "#9B5DE5", "Class 2" = "#F15BB5", "Class 3" = "#FEE440")
col_cat2 <- c("Group 1" = "#8ECAE6", "Group 2" = "#219EBC", "Group 3" = "#023047", "Group 4" = "#FFB703", "Group 5" = "#FB8500")
col_comp <- c("Component 1" = "#E69F00", "Component 2" = "#56B4E9", "Component 3" = "#009E73")

# Internal branches are coloured by the majority clade of their descendant tips, which has to be computed manually
n_tip <- ape::Ntip(tree_b)
parts <- ape::prop.part(tree_b)
tip_lineage <- tips_b$Lineage[match(tree_b$tip.label, tips_b$label)]
node_lineage <- c(tip_lineage, vapply(parts, function(ix) names(which.max(table(tip_lineage[ix]))), ""))
node_df <- data.frame(node = seq_len(n_tip + tree_b$Nnode), Lineage = node_lineage) |>
  left_join(nodes_b[, c("node", "Node value", "bl_label", "range_lower", "range_upper")], by = "node")

heat_long <- pivot_longer(tips_b, c(V1, V2, V3, V4), names_to = "variable", values_to = "value")
lin_nodes <- nodes_b[!is.na(nodes_b$lineage), ]

p0 <- ggtree(tree_b, layout = "fan", open.angle = 10, size = 0.25) %<+% node_df %<+% tips_b[, c("label", "Type")]
range_df <- filter(p0$data, !is.na(range_lower))
pie_df <- inner_join(p0$data[, c("node", "x", "y")], pies_b, by = "node")

# Pie charts in polar coordinates: the sectors are built in Cartesian coordinates and mapped back to (x, y)
pp <- ggplot_build(p0)$layout$panel_params[[1]]
pie_poly <- pie_df |>
  mutate(r = 0.4 * (x - pp$r.range[1]) / diff(pp$r.range), th = 2 * pi * (y - pp$theta.range[1]) / diff(pp$theta.range)) |>
  pivot_longer(starts_with("Type"), names_to = "Type", values_to = "share") |>
  group_by(node) |>
  mutate(a1 = 2 * pi * cumsum(share) / sum(share), a0 = a1 - 2 * pi * share / sum(share)) |>
  ungroup() |>
  tidyr::crossing(k = 0:12) |>
  arrange(node, Type, k) |>
  mutate(ang = a0 + (a1 - a0) * pmax(k - 1, 0) / 11, rad = ifelse(k == 0, 0, 0.012),
         px = r * sin(th) + rad * sin(ang), py = r * cos(th) + rad * cos(ang),
         x = pp$r.range[1] + sqrt(px^2 + py^2) / 0.4 * diff(pp$r.range),
         y = pp$theta.range[1] + ((atan2(px, py) + 2 * pi) %% (2 * pi)) / (2 * pi) * diff(pp$theta.range),
         grp = paste(node, Type))

p <- p0 +
  aes(color = Lineage) +
  scale_color_manual(values = col_lineage, name = "Lineage") +
  geom_hilight(data = lin_nodes, mapping = aes(node = node, fill = lineage), alpha = 0.12, show.legend = FALSE) +
  scale_fill_manual(values = col_lineage, guide = "none") +
  geom_cladelab(data = lin_nodes, mapping = aes(node = node, label = lineage_label, color = lineage), offset = 0.05,
                offset.text = 0.03, barsize = 1.2, fontsize = 2.5, fontface = "bold", angle = "auto", show.legend = FALSE) +
  geom_rootpoint(size = 1.8, color = "black") +
  geom_segment(data = range_df, aes(x = range_lower, xend = range_upper, y = y, yend = y), color = "grey15", linewidth = 1, alpha = 0.7, inherit.aes = FALSE) +
  geom_text(data = range_df, aes(x = x, y = y, label = bl_label), size = 2.1, vjust = -0.9, color = "grey20", inherit.aes = FALSE) +
  new_scale_color() +
  geom_nodepoint(aes(color = `Node value`), size = 0.35) +
  scale_color_viridis_c(option = "G", name = "Node value") +
  new_scale_fill() +
  geom_polygon(data = pie_poly, aes(x = x, y = y, group = grp, fill = Type), color = "white", linewidth = 0.1, inherit.aes = FALSE) +
  scale_fill_manual(values = col_type, name = "Type") +
  new_scale_color() +
  geom_tippoint(aes(color = Type), size = 0.4) +
  scale_color_manual(values = col_type, name = "Type")

p <- p +
  new_scale_fill() +
  geom_fruit(data = tips_b, geom = geom_col, mapping = aes(y = label, x = 1, fill = `Cat 1`), orientation = "y", offset = 0.08, pwidth = 0.04) +
  scale_fill_manual(values = col_cat1, name = "Cat 1") +
  new_scale_fill() +
  geom_fruit(data = tips_b, geom = geom_col, mapping = aes(y = label, x = 1, fill = `Cat 2`), orientation = "y", offset = 0.01, pwidth = 0.04) +
  scale_fill_manual(values = col_cat2, name = "Cat 2") +
  new_scale_fill() +
  geom_fruit(data = heat_long, geom = geom_tile, mapping = aes(y = label, x = variable, fill = value), offset = 0.03, pwidth = 0.12) +
  scale_fill_gradient2(low = "blue", mid = "white", high = "red", name = "Heatmap value") +
  geom_fruit(data = tips_b, geom = geom_col, mapping = aes(y = label, x = bar_value), orientation = "y", fill = "#023047",
             offset = 0.02, pwidth = 0.09, axis.params = list(axis = "x", text.size = 1.5)) +
  new_scale_fill() +
  geom_fruit(data = comp_b, geom = geom_col, mapping = aes(y = sample_id, x = prop, fill = Composition), orientation = "y",
             offset = 0.01, pwidth = 0.09) +
  scale_fill_manual(values = col_comp, name = "Composition") +
  geom_fruit(data = tips_b, geom = geom_point, mapping = aes(y = label, x = point_value), color = "#FB8500", size = 0.4,
             offset = 0.02, pwidth = 0.09, axis.params = list(axis = "x", text.size = 1.5), grid.params = list()) +
  geom_fruit(data = tips_b, geom = geom_line, mapping = aes(y = label, x = line_value, group = 1), orientation = "y",
             color = "#219EBC", linewidth = 0.3, offset = 0.02, pwidth = 0.09) +
  new_scale_fill() + new_scale_color() +
  geom_fruit(data = box_b, geom = geom_boxplot, mapping = aes(y = sample_id, x = box_value, fill = `Box value`, color = `Box value`),
             outliers = FALSE, linewidth = 0.15, offset = 0.02, pwidth = 0.09) +
  scale_fill_viridis_c(option = "G", name = "Box value") + scale_color_viridis_c(option = "G", guide = "none") +
  new_scale_fill() + new_scale_color() +
  geom_fruit(data = violin_b, geom = geom_violin, mapping = aes(y = sample_id, x = violin_value, fill = `Violin value`, color = `Violin value`),
             linewidth = 0.1, offset = 0.02, pwidth = 0.09) +
  scale_fill_viridis_c(option = "F", name = "Violin value") + scale_color_viridis_c(option = "F", guide = "none") 
p <- p +
  theme(legend.key.height = unit(1.8, "mm"), legend.key.width = unit(2.5, "mm"), legend.text = element_text(size = 6),
        legend.title = element_text(size = 6.5, face = "bold"), legend.margin = margin(0, 0, 0, 0))

#* ===== Export =====
ggsave(file.path(out_dir, "figure3b_ggtree.png"), p, width = 183, height = 150, units = "mm", dpi = 300)
