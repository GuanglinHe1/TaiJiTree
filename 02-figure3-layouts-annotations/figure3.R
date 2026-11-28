library(ggplot2)
library(cowplot)
library(tidytree)
library(taijitree)

#* ===== Read the tree and annotation files written by figure3_data.R =====
args_all <- commandArgs(trailingOnly = FALSE)
file_arg <- sub("^--file=", "", args_all[grepl("^--file=", args_all)])
out_dir <- if (length(file_arg) == 1) dirname(normalizePath(file_arg)) else getwd()
d <- function(x) file.path(out_dir, "data", x)

tree_a <- taijiread_tree(d("tree_A.nwk"))
tips_a <- read.csv(d("tips_A.csv"))
nodes_a <- read.csv(d("nodes_A.csv"))

tree_b <- taijiread_tree(d("tree_B.nwk"))
tips_b <- read.csv(d("tips_B.csv"), check.names = FALSE)
nodes_b <- read.csv(d("nodes_B.csv"), check.names = FALSE)
pies_b <- read.csv(d("pies_B.csv"), check.names = FALSE)
box_b <- read.csv(d("box_B.csv"), check.names = FALSE)
violin_b <- read.csv(d("violin_B.csv"), check.names = FALSE)
comp_b <- read.csv(d("composition_B.csv"))
knitr::kable(head(tips_b[, 1:6]))

#* ===== Panel A: one tree and one annotation table drawn in 12 layouts =====
layouts <- c(Rectangular = "add_rectangular_tree", Slanted = "add_slanted_tree", Dendrogram = "add_dendrogram_tree",
             Circular = "add_circular_tree", Fan = "add_fan_tree", Radial = "add_radial_tree",
             `Inward circular` = "add_inward_circular_tree", Ape = "add_ape_tree",
             Ellipse = "add_ellipse_tree", `Round rectangle` = "add_roundrect_tree",
             `Equal angle` = "add_equal_angle_tree", Daylight = "add_daylight_tree")
in_studio <- seq_along(layouts) <= 8 #* the first 8 layouts are also available in TaiJiTree Studio

p_a <- list()
for (i in seq_along(layouts)) {
  p <- taijitree(tree_a) |>
    adjust_font(family = "Arial") |>
    add_extra_data(tips_a, quiet = TRUE) |>
    (get(layouts[[i]]))(color = "Clade", palette = "okabeito", linewidth = 0.3, internal_dominant_color = TRUE) |>
    add_highlight(node = nodes_a$node, fill_color = "grey50", alpha = 0.2) |>
    add_tip_points(color = "Trait", size = 0.9, palette = "viridis") |>
    adjust_size(width = NA, height = NA)
  p_a[[i]] <- p$plot + labs(title = names(layouts)[i]) + theme(plot.title = element_text(size = 7, hjust = 0.5, face = if (in_studio[i]) "bold" else "italic"), plot.margin = margin(0, 0, 0, 0))
}

#* ===== Panel B: fan tree with 500 tips, node annotations and 9 peripheral tracks =====
range_df <- nodes_b[!is.na(nodes_b$range_lower), ]
nodes_b$range <- Map(function(lo, hi) if (is.na(lo)) NULL else c(lo, hi), nodes_b$range_lower, nodes_b$range_upper)
tree_b <- treedata(phylo = tree_b, data = tibble::as_tibble(nodes_b[, c("node", "Node value")]) |>
                     dplyr::mutate(`height_0.95_HPD` = nodes_b$range))

p_b <- taijitree(tree_b) |>
  adjust_font(family = "Arial") |>
  add_extra_data(tips_b, by = "label", quiet = TRUE) |>
  add_fan_tree(open_angle = 10, color = "Lineage", palette = "friendly", linewidth = 0.25, internal_dominant_color = TRUE) |>
  add_scale_grid(extent = "tree", linetype = "dotted", fontsize = 6) |>
  add_root_point(size = 1.8) |>
  add_node_range(range = height_0.95_HPD, color = "grey15", linewidth = 1, alpha = 0.7) |>
  add_node_points(color = "Node value", size = 0.35, palette = "mako") |>
  add_node_pie(pies_b, columns = c("Type 1", "Type 2", "Type 3", "Type 4"), size = 3.2, palette = "ibm", legend = FALSE) |>
  add_tip_points(color = "Type", size = 0.4, palette = "ibm") |>
  add_extra_tile(columns = "Cat 1", palette = "candy", width = 0.04, gap = 0.22) |>
  add_extra_tile(columns = "Cat 2", palette = "seaside", width = 0.04, gap = 0.01) |>
  add_extra_heatmap(columns = c("V1", "V2", "V3", "V4"), palette = "blue2red", width = 0.12, gap = 0.03) |>
  add_extra_absolute_bar(value = bar_value, color = "#023047", width = 0.09, gap = 0.02, axis = TRUE) |>
  add_extra_relative_bar(value = prop, data = comp_b, by = c(label = "sample_id"), color = Composition,
                         palette = "okabeito", width = 0.09, gap = 0.01) |>
  add_extra_tip_connect_line(value = line_value, color = "#219EBC", linewidth = 0.3, width = 0.09, gap = 0.02) |>
  add_extra_boxplot(value = box_value, data = box_b, by = c(label = "sample_id"), fill = `Box value`, color = `Box value`,
                    palette = "mako", box_width = 0.6, linewidth = 0.15, outliers = FALSE, width = 0.09, gap = 0.02) |>
  add_extra_violin(value = violin_value, data = violin_b, by = c(label = "sample_id"), fill = `Violin value`, color = `Violin value`,
                   palette = "rocket", box_width = 0.9, linewidth = 0.1, width = 0.09, gap = 0.02) |>
  adjust_legend_title("Heatmap value", field = "value")
for (i in which(!is.na(nodes_b$lineage))) {
  p_b <- add_highlight(p_b, node = nodes_b$node[i], fill_color = nodes_b$lineage_color[i], alpha = 0.12)
}
p_b <- adjust_size(p_b, width = NA, height = NA)$plot + coord_fixed(clip = "off") +
  theme(legend.key.height = unit(1.8, "mm"), legend.key.width = unit(2.5, "mm"), legend.text = element_text(size = 6),
        legend.title = element_text(size = 6.5, face = "bold"), legend.spacing.y = unit(0.3, "mm"), legend.margin = margin(0, 0, 0, 0)) +
  guides(colour_ggnewscale_1 = guide_legend(override.aes = list(linewidth = 1.2)),
         colour_ggnewscale_3 = guide_legend(override.aes = list(size = 2)))

#* ===== Compose and export (183 x 205 mm) =====
legend_a <- get_plot_component(p_a[[1]] + guides(colour_ggnewscale_1 = guide_legend(override.aes = list(linewidth = 1.2))) + theme(legend.position = "bottom", legend.direction = "horizontal", legend.key.size = unit(2.5, "mm"),
                                               legend.text = element_text(size = 6.5), legend.title = element_text(size = 7, face = "bold")),
                               "guide-box-bottom")
legend_b <- get_plot_component(p_b, "guide-box-right")
fig <- ggdraw(xlim = c(0, 183), ylim = c(0, 205)) +
  draw_plot(ggdraw(legend_a), x = 25, y = 125, width = 100, height = 10) +
  annotate("text", x = 181, y = 124, hjust = 1, label = "Bold: Studio + R    Italic: R only", size = 6.5 / .pt, family = "Arial") +
  draw_plot(p_b + theme(legend.position = "none"), x = 0, y = 0, width = 125, height = 123) +
  draw_plot(ggdraw(legend_b), x = 126, y = 2, width = 56, height = 118) +
  annotate("text", x = 1, y = 204, label = "A", size = 13 / .pt, fontface = "bold", family = "Arial", hjust = 0, vjust = 1) +
  annotate("text", x = 1, y = 123, label = "B", size = 13 / .pt, fontface = "bold", family = "Arial", hjust = 0, vjust = 1)
for (i in seq_along(p_a)) {
  fig <- fig + draw_plot(p_a[[i]] + theme(legend.position = "none", text = element_text(family = "Arial")),
                         x = ((i - 1) %% 6) * 30.5, y = c(169, 138)[(i - 1) %/% 6 + 1], width = 30.5, height = 31)
}

arial <- grDevices::Type1Font("Arial", file.path(out_dir, "font", c("Arial.afm", "Arial-Bold.afm", "Arial-Italic.afm", "Arial-BoldItalic.afm")))
grDevices::pdfFonts(Arial = arial)
grDevices::pdf(file.path(out_dir, "figure3.pdf"), width = 183 / 25.4, height = 205 / 25.4, family = "Arial", useDingbats = FALSE)
print(fig)
dev.off()
ragg::agg_png(file.path(out_dir, "figure3.png"), width = 183, height = 205, units = "mm", res = 600)
print(fig)
dev.off()
