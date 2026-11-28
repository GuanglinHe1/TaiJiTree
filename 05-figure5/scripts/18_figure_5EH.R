library(ggplot2)
library(data.table)
library(grid)
library(knitr)

#* ===== Paths, fonts, layout and palettes =====
base <- file.path(Sys.getenv("PG_ROOT", "."), "05-figure5")
res <- file.path(base, "data")
out_pdf <- file.path(base, "figures", "Figure_5Ee-h.pdf")
arial <- grDevices::Type1Font("Arial", file.path(res, "font", c("Arial.afm", "Arial-Bold.afm", "Arial-Italic.afm", "Arial-BoldItalic.afm")))
grDevices::pdfFonts(Arial = arial)
side <- 44    #* side length of each square sub-panel (mm)
gut <- 23     #* width of the axis labels left of a sub-panel (mm)
head_h <- 13  #* height of the title and legend above a sub-panel (mm)
foot_h <- 10  #* height of the axis below a sub-panel (mm)
W <- 210      #* width of a portrait A4 page (mm)
PH <- 297     #* height of a portrait A4 page (mm)
xoff <- 4     #* left margin of the text block (mm)
H <- PH - 8   #* distance from the top of the text block to the bottom of the page (mm)
cols_sp <- c("chrY" = "#0072B2", "mtDNA" = "#D55E00", "MTBC" = "#009E73", "A. baumannii" = "#CC79A7")
cols_lang <- c("Same language family" = "#009E73", "Different language family" = "#E69F00")
theme_sq <- theme_classic(base_size = 7, base_family = "Arial") +
  theme(axis.line = element_line(linewidth = 0.25), axis.ticks = element_line(linewidth = 0.25, colour = "black"),
        axis.text = element_text(size = 6.5, colour = "black"), axis.title = element_text(size = 7),
        plot.title = element_text(size = 7, hjust = 0.5, margin = margin(0, 0, 2, 0)), legend.position = "none",
        plot.margin = margin(0, 0, 0, 0), plot.background = element_blank(), panel.background = element_blank())

#* ===== Read the analysis results =====
df1 <- fread(file.path(res, "topology_association.tsv"))
df2 <- fread(file.path(res, "fig_fitch_null.tsv"))
df4 <- fread(file.path(res, "fig_unit_pairs_fine.tsv"))
df5 <- fread(file.path(res, "cross_species_sensitivity.tsv"))[scheme == "country" & min_n == 20 & resolution == "fine"]
kable(head(df1))
kable(head(df2))
kable(head(df4))
kable(df5)

#* ===== Panel E: standardised Fitch score and permutation null distribution =====
# Combine the observed values with the null distribution
df2 <- df2[trait != "province"]
df_e <- merge(df2[, .(dataset, trait, draw, ps_null)], df1[, .(dataset, trait, ps_null_mean, ps_norm)], by = c("dataset", "trait"))
df_e[, null_std := ps_null / ps_null_mean]
df_e[, panel := fifelse(dataset %in% c("MTBC", "A. baumannii"), "pathogen", "human")]
# Place the population attribute of mtDNA on the same row as that of chrY
df_e[, trait_row := fifelse(trait == "population", "ethnic", trait)]
df_e_obs <- unique(df_e[, .(panel, dataset, trait, trait_row, ps_norm)])
df_e_obs[, lab := formatC(ps_norm, digits = 4, format = "fg", flag = "#")]
kable(df_e_obs)

# Draw the two sub-panels in turn
e_set <- list(
  human = list(title = "Human markers", lev = c("language", "ethnic", "country", "region"), lab = c("Language family", "Population", "Country", "Region")),
  pathogen = list(title = "Pathogens", lev = c("country", "region"), lab = c("Country", "Region")))
p_e <- list()
for (k in names(e_set)) {
  dd <- df_e[panel == k]
  do <- df_e_obs[panel == k]
  off <- c("chrY" = 0.19, "mtDNA" = -0.19, "MTBC" = 0.19, "A. baumannii" = -0.19)
  dd[, y := match(trait_row, e_set[[k]]$lev) + unname(off[dataset])]
  do[, y := match(trait_row, e_set[[k]]$lev) + unname(off[dataset])]
  p_e[[k]] <- ggplot() +
    geom_vline(xintercept = 1, linewidth = 0.25, linetype = "dashed", colour = "grey40") +
    geom_violin(data = dd, aes(x = null_std, y = y, group = interaction(dataset, trait), fill = dataset, colour = dataset),
                orientation = "y", width = 0.34, scale = "width", linewidth = 0.25) +
    geom_segment(data = do, aes(x = ps_norm, xend = 0.95, y = y, yend = y, colour = dataset), linewidth = 0.25, alpha = 0.5) +
    geom_point(data = do, aes(x = ps_norm, y = y, fill = dataset), shape = 23, size = 2.2, stroke = 0.3) +
    geom_text(data = do, aes(x = ps_norm + 0.03, y = y + 0.18, label = lab), hjust = 0, size = 6 / .pt, family = "Arial") +
    scale_fill_manual(values = cols_sp) +
    scale_colour_manual(values = cols_sp) +
    scale_x_continuous(limits = c(0, 1.08), breaks = seq(0, 1, 0.25), labels = c("0", "0.25", "0.50", "0.75", "1.00"), expand = c(0, 0)) +
    scale_y_continuous(breaks = seq_along(e_set[[k]]$lev), labels = e_set[[k]]$lab) +
    coord_cartesian(ylim = c(0.5, length(e_set[[k]]$lev) + 0.5), expand = FALSE, clip = "off") +
    labs(x = "Standardised Fitch score", y = NULL, title = e_set[[k]]$title) +
    theme_sq
}

#* ===== Panel F: geographic distance, language family and genetic distance =====
# Assemble the unit pairs and compare pairs within and between language families
df4[, lang := factor(ifelse(same_lang, "Same language family", "Different language family"), levels = names(cols_lang))]
df4[, geo_1000 := geo_km / 1000]
df_g_n <- df4[, .(units = length(unique(c(unit_i, unit_j))), pairs = .N, p = wilcox.test(gen_dist ~ same_lang)$p.value), by = dataset]
df_g_n[, lab := ifelse(p < 0.0001, 'italic(p)*" < 0.0001"', sprintf('italic(p)*" = %s"', formatC(p, digits = 4, format = "fg", flag = "#")))]
kable(df_g_n)

# Draw the scatter plots and the marginal violins in turn
p_gs <- list()
p_gv <- list()
for (k in c("chrY", "mtDNA")) {
  dd <- df4[dataset == k]
  nn <- df_g_n[dataset == k]
  p_gs[[k]] <- ggplot(dd, aes(x = geo_1000, y = gen_dist, colour = lang, fill = lang)) +
    geom_point(size = ifelse(k == "chrY", 0.9, 0.45), alpha = ifelse(k == "chrY", 0.6, 0.3), stroke = 0) +
    geom_smooth(method = "loess", formula = y ~ x, se = TRUE, level = 0.95, linewidth = 0.6, alpha = 0.25) +
    scale_colour_manual(values = cols_lang) +
    scale_fill_manual(values = cols_lang) +
    scale_x_continuous(breaks = seq(0, 20, 5)) +
    scale_y_continuous(breaks = seq(0, 1, 0.25)) +
    coord_cartesian(ylim = c(0, 1.1), expand = FALSE, xlim = c(0, max(dd$geo_1000) * 1.04)) +
    labs(x = "Geographic distance (1,000 km)", y = "Chord distance", title = sprintf("%s (%d units, %s pairs)", k, nn$units, format(nn$pairs, big.mark = ","))) +
    theme_sq
  p_gv[[k]] <- ggplot(dd, aes(x = lang, y = gen_dist, fill = lang)) +
    geom_violin(width = 0.95, scale = "width", colour = NA, alpha = 0.75) +
    geom_boxplot(width = 0.18, outlier.shape = NA, linewidth = 0.2, fill = "white") +
    annotate("text", x = 1.5, y = 1.055, label = nn$lab, parse = TRUE, size = 6 / .pt, family = "Arial") +
    scale_fill_manual(values = cols_lang) +
    coord_cartesian(ylim = c(0, 1.1), expand = FALSE, clip = "off") +
    theme_void() +
    theme(legend.position = "none")
}

#* ===== Panel G: Procrustes and partial Mantel networks =====
# Assemble the node and edge coordinates
df_nodes <- data.frame(sp = c("chrY", "mtDNA", "MTBC", "Ab"), x = c(0, 1, 1, 0), y = c(1, 1, 0, 0),
                       lab = c('plain("chrY")', 'plain("mtDNA")', 'plain("MTBC")', 'italic("A. baumannii")'),
                       ly = c(1.36, 1.36, -0.36, -0.36))
df_edge <- copy(df5)
df_edge[, c("sp1", "sp2") := tstrsplit(comparison, " vs ")]
df_edge[, `:=`(x1 = df_nodes$x[match(sp1, df_nodes$sp)], y1 = df_nodes$y[match(sp1, df_nodes$sp)],
               x2 = df_nodes$x[match(sp2, df_nodes$sp)], y2 = df_nodes$y[match(sp2, df_nodes$sp)])]
# Set the position of each edge label
pos <- data.table(comparison = c("chrY vs mtDNA", "MTBC vs Ab", "chrY vs Ab", "mtDNA vs MTBC", "chrY vs MTBC", "mtDNA vs Ab"),
                  xm = c(0.5, 0.5, -0.1, 1.1, 0.30, 0.30), ym = c(1.14, -0.14, 0.5, 0.5, 0.70, 0.30), hj = c(0.5, 0.5, 1, 0, 0.5, 0.5))
df_edge <- merge(df_edge, pos, by = "comparison")
lw_k <- 2.4   #* line width is proportional to the absolute coefficient, with the same scale in both networks

# Draw the two networks in turn
net_set <- list(Procrustes = c("protest_r", "protest_p"), "Partial Mantel" = c("partial_r", "partial_p"))
p_net <- list()
for (k in names(net_set)) {
  dd <- copy(df_edge)
  dd[, `:=`(r = get(net_set[[k]][1]), p = get(net_set[[k]][2]))]
  dd[, sig := ifelse(p < 0.05, "sig", "ns")]
  dd[, r_lab := formatC(r, digits = 4, format = "fg", flag = "#")]
  dd[, p_lab := ifelse(p <= 0.00010001, 'italic(p)*" < 0.0001"', sprintf('italic(p)*" = %s"', formatC(p, digits = 4, format = "fg", flag = "#")))]
  kable(dd[, .(comparison, r, p, sig)])
  p_net[[k]] <- ggplot() +
    geom_segment(data = dd, aes(x = x1, y = y1, xend = x2, yend = y2, linewidth = abs(r) * lw_k, linetype = sig), colour = "grey55") +
    geom_point(data = df_nodes, aes(x = x, y = y, fill = c("chrY", "mtDNA", "MTBC", "A. baumannii")), shape = 21, size = 4.5, colour = "white", stroke = 0.4) +
    geom_text(data = df_nodes, aes(x = x, y = ly, label = lab), parse = TRUE, size = 6.5 / .pt, family = "Arial") +
    geom_label(data = dd, aes(x = xm, y = ym + 0.058, label = r_lab, hjust = hj), size = 6 / .pt, family = "Arial", linewidth = 0, label.padding = unit(0.2, "mm"), fill = "white") +
    geom_label(data = dd, aes(x = xm, y = ym - 0.058, label = p_lab, hjust = hj), parse = TRUE, size = 6 / .pt, family = "Arial", linewidth = 0, label.padding = unit(0.2, "mm"), fill = "white") +
    scale_fill_manual(values = cols_sp) +
    scale_linewidth_identity() +
    scale_linetype_manual(values = c(sig = "solid", ns = "22")) +
    coord_cartesian(xlim = c(-0.4, 1.4), ylim = c(-0.45, 1.45), expand = FALSE, clip = "off") +
    labs(title = k) +
    theme_void(base_family = "Arial") +
    theme(legend.position = "none", plot.title = element_text(size = 7, hjust = 0.5, margin = margin(0, 0, 2, 0)))
}

#* ===== Arrange the square grid and export =====
# Collect the sub-panels and their grid positions (column, row, left shift of the plotting area and its width)
g_shift <- (gut + side) / 2   #* centring offset of the sub-panels in the first two rows
cell <- list(
  list(p_e$human, 1, 1, g_shift, side), list(p_e$pathogen, 2, 1, g_shift, side),
  list(p_gs$chrY, 1, 2, g_shift, side * 0.76), list(p_gv$chrY, 1, 2, g_shift + side * 0.78, side * 0.22),
  list(p_gs$mtDNA, 2, 2, g_shift, side * 0.76), list(p_gv$mtDNA, 2, 2, g_shift + side * 0.78, side * 0.22),
  list(p_net$Procrustes, 1, 3, g_shift, side), list(p_net$`Partial Mantel`, 2, 3, g_shift, side))

grDevices::pdf(out_pdf, width = W / 25.4, height = PH / 25.4, family = "Arial", useDingbats = FALSE)
grid.newpage()
# Place the sub-panels at absolute plotting area coordinates, so that size and alignment are identical
for (ce in cell) {
  g <- ggplotGrob(ce[[1]])
  pn <- g$layout[g$layout$name == "panel", ]
  g$widths[pn$l] <- unit(ce[[5]], "mm")
  g$heights[pn$t] <- unit(side, "mm")
  left <- sum(convertWidth(g$widths[seq_len(pn$l - 1)], "mm", valueOnly = TRUE))
  below <- sum(convertHeight(g$heights[-seq_len(pn$t)], "mm", valueOnly = TRUE))
  x0 <- xoff + (ce[[2]] - 1) * (gut + side) + gut + ce[[4]]
  y0 <- H - (ce[[3]] - 1) * (head_h + side + foot_h) - head_h - side
  # the title of a scatter plot with marginal violins is centred over the whole square
  if (ce[[5]] == side * 0.76) {
    title_text <- ce[[1]]$labels$title
    g$grobs[[which(g$layout$name == "title")]] <- nullGrob()
    grid.text(title_text, x = unit(x0 + side / 2, "mm"), y = unit(y0 + side + 2.2, "mm"), gp = gpar(fontfamily = "Arial", fontsize = 7))
  }
  pushViewport(viewport(x = unit(x0 - left, "mm"), y = unit(y0 - below, "mm"), width = sum(g$widths), height = sum(g$heights), just = c("left", "bottom")))
  grid.draw(g)
  popViewport()
}
# Add the panel letters
tag_df <- data.frame(tag = c("E", "F", "G"), col = c(1, 1, 1), row = c(1, 2, 3))
for (i in seq_len(nrow(tag_df))) {
  grid.text(tag_df$tag[i], x = unit(xoff + (tag_df$col[i] - 1) * (gut + side) + 1 + g_shift, "mm"), y = unit(H - (tag_df$row[i] - 1) * (head_h + side + foot_h) - 3, "mm"),
            just = c("left", "top"), gp = gpar(fontfamily = "Arial", fontface = "bold", fontsize = 11))
}
# Add the dataset legend
leg <- list(list(1, 1, c("chrY", "mtDNA"), c(8, 24)), list(2, 1, c("MTBC", "A. baumannii"), c(5, 20)))
for (lg in leg) {
  for (j in 1:2) {
    x0 <- xoff + g_shift + (lg[[1]] - 1) * (gut + side) + gut + lg[[4]][j] + 2
    y0 <- H - (lg[[2]] - 1) * (head_h + side + foot_h) - 4.5
    grid.points(x = unit(x0, "mm"), y = unit(y0, "mm"), pch = 23, size = unit(1.8, "mm"), gp = gpar(col = "black", fill = cols_sp[[lg[[3]][j]]], lwd = 0.6))
    grid.text(lg[[3]][j], x = unit(x0 + 2, "mm"), y = unit(y0, "mm"), just = "left", gp = gpar(fontfamily = "Arial", fontsize = 7))
  }
}
# Add the language family legend
for (j in 1:2) {
  x0 <- xoff + g_shift + gut + c(8, 62)[j]
  y0 <- H - (head_h + side + foot_h) - 4
  grid.rect(x = unit(x0, "mm"), y = unit(y0, "mm"), width = unit(2.4, "mm"), height = unit(2.4, "mm"), gp = gpar(col = NA, fill = cols_lang[[j]]))
  grid.text(names(cols_lang)[j], x = unit(x0 + 2.4, "mm"), y = unit(y0, "mm"), just = "left", gp = gpar(fontfamily = "Arial", fontsize = 7))
}
# Add the line type and line width legend below the networks
y0 <- H - 2 * (head_h + side + foot_h) - head_h - side - 7
x0 <- (W - 114) / 2   #* the network legend is centred horizontally
key_x <- c(0, 24)
for (j in 1:2) {
  grid.segments(unit(x0 + key_x[j], "mm"), unit(y0, "mm"), unit(x0 + key_x[j] + 7, "mm"), unit(y0, "mm"), gp = gpar(col = "grey55", lwd = 1.8, lty = c("solid", "22")[j]))
}
grid.text(expression(italic(p)*" < 0.05"), x = unit(x0 + 8.5, "mm"), y = unit(y0, "mm"), just = "left", gp = gpar(fontfamily = "Arial", fontsize = 7))
grid.text("Not significant", x = unit(x0 + 32.5, "mm"), y = unit(y0, "mm"), just = "left", gp = gpar(fontfamily = "Arial", fontsize = 7))
grid.text("Line width (|r|)", x = unit(x0 + 60, "mm"), y = unit(y0, "mm"), just = "left", gp = gpar(fontfamily = "Arial", fontsize = 7))
for (j in 1:3) {
  rv <- c(0.2, 0.5, 0.8)[j]
  xk <- x0 + 82 + (j - 1) * 14
  grid.segments(unit(xk, "mm"), unit(y0, "mm"), unit(xk + 6, "mm"), unit(y0, "mm"), gp = gpar(col = "grey55", lwd = rv * lw_k * ggplot2::.pt, lineend = "butt"))
  grid.text(sprintf("%.1f", rv), x = unit(xk + 7.5, "mm"), y = unit(y0, "mm"), just = "left", gp = gpar(fontfamily = "Arial", fontsize = 7))
}
dev.off()
cat("size (mm):", W, PH, "\n")
