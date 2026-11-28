library(tidyplots)
library(taijitree)
library(ape)
library(data.table)
library(ggplot2)
library(cowplot)

args <- commandArgs(trailingOnly = TRUE)
get_arg <- function(k, default) { v <- sub(paste0("^--", k, "="), "", args[grepl(paste0("^--", k, "="), args)]); if (length(v)) v else default }
base <- file.path(Sys.getenv("PG_ROOT", "."), "04-figure4-bacterial-genomes")
prepare_dir <- get_arg("prepare_dir", file.path(base, "data")); coupling_dir <- get_arg("coupling_dir", file.path(base, "data"))
result_dir <- get_arg("result_dir", file.path(base, "data")); font_dir <- get_arg("font_dir", file.path(base, "data", "font"))
out_dir <- get_arg("out_dir", file.path(base, "figures"))
width_mm <- as.numeric(get_arg("width_mm", "183")); height_mm <- as.numeric(get_arg("height_mm", "205"))
modes_arg <- get_arg("modes", Sys.getenv("FIGURE_MODES", "embedded,editable,araster"))

#* ===== Read the tree, traits and statistics =====
tr <- taijiread_tree(file.path(coupling_dir, "gtdb_primary_tree.nwk"))
df_t <- fread(file.path(prepare_dir, "gtdb_traits_all.tsv"))
df_t <- df_t[match(tr$tip.label, accession)]
knitr::kable(head(df_t[, .(accession, phylum, genome_size, gc_percentage)]))
ev <- fread(file.path(result_dir, "2-1-gtdb-sister-clade-contrasts.tsv"))[setting == "Primary"]
et <- fread(file.path(coupling_dir, "gtdb_primary_event_tips.tsv"))
st <- fread(file.path(result_dir, "2-1-gtdb-coupling-statistics.tsv"))
st_w <- fread(file.path(result_dir, "2-1-wol-coupling-statistics.tsv"))
ph <- fread(file.path(result_dir, "3-1-phylum-coupling.tsv"))
pw <- fread(file.path(result_dir, "3-1-phylum-pairwise.tsv"))
om <- fread(file.path(result_dir, "3-1-phylum-omnibus.tsv"))
ov <- fread(file.path(result_dir, "1-3-wol-gtdb-overlap.tsv"))
mono <- fread(file.path(result_dir, "6-1-phylum-monophyly.tsv"))

fmt <- function(x) formatC(signif(x, 4), digits = 4, format = "fg", flag = "#")
pal_phylum <- c(Pseudomonadota = "#0072B2", Actinomycetota = "#D55E00", Bacteroidota = "#009E73", Bacillota = "#CC79A7", Patescibacteriota = "#E69F00", Other = "grey70")
pal_lineage <- c(pal_phylum[1:5], Acidobacteriota = "#F5C710", Chloroflexota = "#56B4E9", Desulfobacterota = "#8DA0CB", Planctomycetota = "#A6D854",
                 Verrucomicrobiota = "#725DEE", Cyanobacteriota = "#66C2A5", `Other phyla` = "grey75")
pal_clade <- c(`Smaller genome clade` = "#E8A33D", `Larger genome clade` = "#5B8DB8")

#* ===== Only phyla confirmed to be monophyletic are labelled =====
focal <- c("Pseudomonadota", "Actinomycetota", "Bacteroidota", "Bacillota", "Patescibacteriota")
lineage <- setdiff(names(pal_lineage), "Other phyla")
stopifnot(all(mono[phylum %in% lineage, monophyletic]))
lineage_node <- vapply(lineage, function(x) getMRCA(tr, df_t[phylum == x, accession]), 1L)
label_phyla <- lineage[1:8]

#* ===== Binned traits (panels A and B share the same bins and legend) =====
size_lv <- c("< 1", "1 to 2", "2 to 3", "3 to 5", "5 to 7", "> 7")
gc_lv <- c("< 30", "30 to 40", "40 to 50", "50 to 60", "60 to 70", "> 70")
bin_trait <- function(d) data.table(label = d$accession, Phylum = factor(fifelse(d$phylum %in% lineage, d$phylum, "Other phyla"), levels = names(pal_lineage)),
  `Genome size (Mb)` = cut(d$genome_size / 1e6, c(0, 1, 2, 3, 5, 7, Inf), labels = size_lv),
  `GC content (%)` = cut(d$gc_percentage, c(0, 30, 40, 50, 60, 70, Inf), labels = gc_lv))
df_a <- as.data.frame(bin_trait(df_t)[, Lineage := Phylum])

#* ===== The two sister clade comparisons with the largest differences, shown in panel B =====
top2 <- ev[order(-d_size)][1:2]
sum_b <- rbindlist(lapply(seq_len(2), function(k) {
  x <- et[event == top2$event[k]]
  x[, `:=`(size = df_t$genome_size[match(accession, df_t$accession)] / 1e6, gc = df_t$gc_percentage[match(accession, df_t$accession)])]
  x[, .(n = .N, size = mean(size), gc = mean(gc)), by = side][, panel := k]
}))
print(sum_b)

#* ===== Data for panels C and D =====
df_c <- copy(ev)
df_c[, group := factor(fifelse(phylum %in% names(pal_phylum), phylum, "Other"), levels = names(pal_phylum))]
r_row <- st[setting == "Primary" & metric == "Pearson r of genome size and GC shifts"]
p_null <- st[setting == "Primary" & metric == "Null proportion concordant (mean)", p_value]
lab_c <- sprintf("italic(r)~'= %s (95%% CI %s to %s)'", fmt(r_row$estimate), fmt(r_row$ci_low), fmt(r_row$ci_high))
lab_c2 <- sprintf("'Brownian motion null'~italic(p)~'< %s'", sprintf("%.4f", ceiling(p_null * 1e4) / 1e4))

prow <- function(d, s, group, label) {
  a <- d[setting == s & metric == "Proportion with lower GC in smaller genome"]
  b <- d[setting == s & metric == "Pearson r of genome size and GC shifts"]
  data.table(group = group, label = label, taxon = label, n = a$n, prop = a$estimate, prop_low = a$ci_low, prop_high = a$ci_high,
             r = b$estimate, r_low = b$ci_low, r_high = b$ci_high)
}
rows <- list(prow(st, "Primary", "All", "All contrasts"))
for (i in seq_len(nrow(ph))) {
  rows[[length(rows) + 1]] <- data.table(group = "By phylum", label = ph$phylum[i], taxon = ph$phylum[i], n = ph$n_events[i], prop = ph$prop[i],
    prop_low = ph$prop_low[i], prop_high = ph$prop_high[i], r = ph$r_events[i], r_low = ph$r_low[i], r_high = ph$r_high[i])
}
rows[[length(rows) + 1]] <- prow(st_w, "Primary", "External", "Web of Life")
df_d <- rbindlist(rows)
df_d[, group := factor(group, levels = c("All", "By phylum", "External"))]
df_d[, colour_key := fifelse(taxon %in% names(pal_phylum), taxon, "Neutral")]
df_d[, label := factor(sprintf("%s (n = %d)", label, n), levels = rev(sprintf("%s (n = %d)", label, n)))]
pal_d <- c(pal_phylum, Neutral = "grey20")
p_pw <- pw[, min(p_adj)]
lab_d <- sprintf("'Fisher exact across phyla'~italic(p)~'= %s;'~'pairwise Holm adjusted'~italic(p)~'≥ %s'", fmt(om$p_value), fmt(p_pw))
lab_d2 <- sprintf("'Web of Life shares %s of genomes with GTDB high quality species'", paste0(fmt(ov[grepl("120,230 high", item), proportion] * 100), "%"))

#* Rasterize the branch and heatmap layers: only geometry layers above the primitive count threshold are rasterized, while text and legends stay vector
rasterise_dense <- function(g, min_rows, filled = FALSE, dpi = 600) {
  geoms <- c("GeomSegment", "GeomPath", "GeomCurve", "GeomRect", "GeomTile", "GeomPolygon", "GeomRaster", "GeomTaijitreeHighlightRect")
  #* The pdf device reuses the transparency of the preceding vector primitive when drawing a raster, so the translucent highlight layer is rasterized as well to keep the heatmap free of that transparency
  translucent <- function(l) inherits(l$geom, c("GeomRect", "GeomPolygon")) && !is.null(l$aes_params$alpha) && l$aes_params$alpha < 1
  dense <- vapply(g$layers, function(l) inherits(l$geom, geoms) && (translucent(l) || (filled && inherits(l$geom, c("GeomRect", "GeomPolygon", "GeomTaijitreeHighlightRect"))) || (is.data.frame(l$data) && nrow(l$data) > min_rows)), NA)
  seal <- function(l) {
    fill_aes <- grep("^fill", names(l$mapping), value = TRUE)
    if (inherits(l$geom, c("GeomRect", "GeomTile", "GeomPolygon")) && length(fill_aes) == 1) {
      l$mapping$colour <- rlang::new_quosure(call("after_scale", as.name(fill_aes)), asNamespace("ggplot2"))
      l$aes_params$colour <- NULL
      l$aes_params$linewidth <- 0.1
    }
    ggrastr::rasterise(l, dpi = dpi)
  }
  g$layers[dense] <- lapply(g$layers[dense], seal)
  g
}

modes <- c(embedded = "Liberation Sans", editable = "Arial", araster = "Arial")
modes <- modes[strsplit(modes_arg, ",")[[1]]]
for (mode in names(modes)) {
  fam <- modes[[mode]]
  base_theme <- theme_classic(base_size = 6, base_family = fam) +
    theme(plot.title.position = "plot", plot.title = element_text(size = 7, face = "plain", hjust = 0, margin = margin(l = 9, b = 2)), axis.title = element_text(size = 6.5),
          axis.text = element_text(size = 6), legend.text = element_text(size = 5.5), legend.title = element_text(size = 6),
          legend.key.size = unit(2.2, "mm"), legend.ticks = element_blank(), axis.line = element_line(linewidth = 0.3),
          axis.ticks = element_line(linewidth = 0.3), plot.margin = margin(1, 2, 1, 2))
  no_axes <- theme(axis.line = element_blank(), axis.text = element_blank(), axis.ticks = element_blank(), axis.title = element_blank())

  #* ===== Panel A: the complete tree with branches coloured by phylum and outer rings for genome size and GC content =====
  pa <- taijitree(tr, branch.length = "none") |>
    adjust_font(family = fam) |>
    add_extra_data(df_a, by = "label", quiet = TRUE) |>
    add_fan_tree(color = "Lineage", palette = pal_lineage, linewidth = 0.08, show_all_tip = TRUE, open_angle = 10, internal_dominant_color = TRUE)
  for (f in label_phyla) pa <- add_highlight(pa, node = lineage_node[[f]], fill_color = pal_lineage[[f]], alpha = 0.10)
  pa <- pa |>
    add_extra_tile(columns = "Phylum", palette = pal_lineage, width = 0.025, gap = 0.012) |>
    add_extra_tile(columns = "Genome size (Mb)", palette = "plasma", width = 0.06, gap = 0.012) |>
    add_extra_tile(columns = "GC content (%)", palette = "mako", width = 0.06, gap = 0.012)
  g0 <- pa$plot
  ring_titles <- c("Phylum", "Genome size (Mb)", "GC content (%)", "Clade")
  g0$layers <- Filter(function(l) !(inherits(l$geom, "GeomText") && any(as.character(l$data$label) %in% ring_titles)), g0$layers)
  seg <- as.data.table(g0$layers[[1]]$data)[node <= Ntip(tr)]
  tip_theta <- function(acc) { i <- seg[match(match(acc, tr$tip.label), node)]; atan2(i$y, i$x) }
  poly_r <- vapply(g0$layers, function(l) if (inherits(l$geom, "GeomPolygon") && ".node" %in% names(l$data)) max(sqrt(l$data$x^2 + l$data$y^2)) else 0, 1)
  r_out <- max(poly_r) + 3
  arcs <- rbindlist(lapply(label_phyla, function(f) {
    th <- tip_theta(df_t[phylum == f, accession])
    ang <- seq(min(th), max(th), length.out = 200)
    data.table(phylum = f, x = r_out * cos(ang), y = r_out * sin(ang))
  }))
  labs_a <- arcs[, .(x = x[100], y = y[100]), by = phylum]
  labs_a[, `:=`(x = x * (r_out + 10) / r_out, y = y * (r_out + 10) / r_out)]
  mk <- rbindlist(lapply(seq_len(2), function(k) {
    th <- tip_theta(et[event == top2$event[k], accession]); m <- atan2(mean(sin(th)), mean(cos(th)))
    data.table(id = as.character(k), x = r_out * cos(m), y = r_out * sin(m), lx = (r_out + 7) * cos(m), ly = (r_out + 7) * sin(m))
  }))
  g_a <- g0 + geom_path(data = arcs, aes(x, y, group = phylum, colour = phylum), linewidth = 0.8, inherit.aes = FALSE, show.legend = FALSE) +
    scale_colour_manual(values = pal_lineage, guide = "none") +
    geom_label(data = labs_a, aes(x, y, label = phylum, colour = phylum), inherit.aes = FALSE, fill = "white", size = 5.0 / .pt, family = fam,
               linewidth = 0.3, label.padding = unit(1, "pt"), show.legend = FALSE) +
    geom_point(data = mk, aes(x, y), inherit.aes = FALSE, shape = 25, fill = "black", colour = "black", size = 1.6) +
    geom_text(data = mk, aes(lx, ly, label = id), inherit.aes = FALSE, size = 6 / .pt, family = fam) +
    geom_blank(data = data.frame(x = c(-1, 1, 0, 0) * (r_out + 20), y = c(0, 0, -1, 1) * (r_out + 20)), aes(x, y), inherit.aes = FALSE)
  g_a <- g_a + labs(title = "Complete bacterial phylogeny, 120,230 species") + base_theme + no_axes +
    theme(legend.position = "bottom", legend.box = "horizontal", legend.direction = "horizontal", legend.title.position = "top",
          legend.key.spacing.x = unit(1, "mm"), legend.spacing.x = unit(4, "mm"), legend.box.spacing = unit(0, "mm")) +
    coord_fixed(clip = "off") +
    guides(colour = "none", fill_ggnewscale_1 = "none", fill_ggnewscale_2 = guide_legend(nrow = 2, order = 2), fill = guide_legend(nrow = 2, order = 3))
  leg_a <- get_plot_component(g_a, "guide-box-bottom")
  g_a <- g_a + theme(legend.position = "none")
  if (mode == "araster") g_a <- rasterise_dense(g_a, 10000)
  g_leg_ph <- ggplot(data.frame(x = 1, y = 1, Phylum = factor(names(pal_lineage), levels = names(pal_lineage))), aes(x, y, fill = Phylum)) + geom_tile() +
    scale_fill_manual(values = pal_lineage, name = "Phylum") + theme_void(base_family = fam) +
    guides(fill = guide_legend(nrow = 3, title.position = "top")) +
    theme(legend.position = "bottom", legend.text = element_text(size = 5.5), legend.title = element_text(size = 6), legend.key.size = unit(2.2, "mm"),
          legend.key.spacing.x = unit(1, "mm"))
  leg_ph <- get_plot_component(g_leg_ph, "guide-box-bottom")

  #* ===== Panel B: subtrees of the two largest sister clade comparisons =====
  g_b <- list(); callout <- list()
  for (k in seq_len(2)) {
    sub <- keep.tip(tr, et[event == top2$event[k], accession])
    dd <- df_t[match(sub$tip.label, accession)]
    clade_tab <- et[event == top2$event[k]]
    dd <- as.data.frame(cbind(bin_trait(dd)[, Lineage := factor(as.character(Phylum), levels = c(as.character(Phylum[1]), "Other phyla"))][, Phylum := NULL], Clade = factor(fifelse(clade_tab$side[match(dd$accession, clade_tab$accession)] == "Smaller genome", "Smaller genome clade", "Larger genome clade"),
                                                          levels = names(pal_clade))))
    nd_s <- getMRCA(sub, clade_tab[side == "Smaller genome", accession])
    nd_l <- getMRCA(sub, clade_tab[side == "Larger genome", accession])
    pb <- taijitree(sub) |>
      adjust_font(family = fam) |>
      add_extra_data(dd, by = "label", quiet = TRUE) |>
      add_rectangular_tree(color = "Lineage", palette = pal_lineage[levels(dd$Lineage)], linewidth = 0.15, show_all_tip = TRUE, internal_dominant_color = TRUE) |>
      add_highlight(node = nd_s, fill_color = pal_clade[["Smaller genome clade"]], alpha = 0.22) |>
      add_highlight(node = nd_l, fill_color = pal_clade[["Larger genome clade"]], alpha = 0.16) |>
      add_extra_tile(columns = "Clade", palette = pal_clade, width = 0.03, gap = 0.03) |>
      add_extra_tile(columns = "Genome size (Mb)", palette = "plasma", width = 0.07, gap = 0.01) |>
      add_extra_tile(columns = "GC content (%)", palette = "mako", width = 0.07, gap = 0.008) |>
      adjust_size(width = NA, height = NA)
    ttl <- paste(c(paste0(k, "  ", top2$phylum[k]), strwrap(if (top2$family_small[k] == top2$family_large[k]) paste(top2$family_small[k], "sister clades") else
      paste(top2$family_small[k], "and", top2$family_large[k]), 30)), collapse = "\n")
    gb <- pb$plot
    gb$layers <- Filter(function(l) !(inherits(l$geom, "GeomText") && any(as.character(l$data$label) %in% c("Genome size (Mb)", "GC content (%)", "Clade"))), gb$layers)
    if (mode == "araster") gb <- rasterise_dense(gb, 300, filled = TRUE)
    g_b[[k]] <- gb + base_theme + no_axes + labs(title = ttl) + theme(plot.title = element_text(size = 6, hjust = 0, margin = margin(l = 9, b = 2)), legend.position = "none")
    s <- sum_b[panel == k]; sm <- s[side == "Smaller genome"]; lg <- s[side == "Larger genome"]
    callout[[k]] <- ggplot() + theme_void(base_family = fam) + xlim(0, 1) + ylim(0, 1) +
      annotate("rect", xmin = 0, xmax = 1, ymin = 0.68, ymax = 1, fill = pal_clade[["Smaller genome clade"]], alpha = 0.25) +
      annotate("rect", xmin = 0, xmax = 1, ymin = 0.36, ymax = 0.66, fill = pal_clade[["Larger genome clade"]], alpha = 0.2) +
      annotate("text", x = 0.04, y = 0.84, hjust = 0, size = 5.2 / .pt, family = fam, lineheight = 1.05,
               label = sprintf("Smaller genome clade, n = %d\nmean %s Mb, GC %s%%", sm$n, fmt(sm$size), fmt(sm$gc))) +
      annotate("text", x = 0.04, y = 0.51, hjust = 0, size = 5.2 / .pt, family = fam, lineheight = 1.05,
               label = sprintf("Larger genome clade, n = %d\nmean %s Mb, GC %s%%", lg$n, fmt(lg$size), fmt(lg$gc))) +
      annotate("text", x = 0.04, y = 0.17, hjust = 0, size = 5.2 / .pt, family = fam, lineheight = 1.05,
               label = sprintf("Size difference %s log10\nGC difference %s points", fmt(top2$d_size[k]), fmt(top2$d_gc[k])))
  }
  vio_dat <- rbindlist(lapply(seq_len(2), function(k) {
    x <- et[event == top2$event[k]]
    data.table(panel = k, Clade = factor(fifelse(x$side == "Smaller genome", "Smaller genome clade", "Larger genome clade"), levels = names(pal_clade)),
               gc = df_t$gc_percentage[match(x$accession, df_t$accession)])
  }))
  tp_font <- function(p) tidyplots::adjust_font(p, family = fam)
  g_vio <- lapply(seq_len(2), function(k) {
    tidyplot(vio_dat[panel == k], x = Clade, y = gc, color = Clade, width = NA, height = NA) |>
      add_violin() |> add_median_dot() |>
      adjust_x_axis(labels = c("Smaller", "Larger")) |>
      remove_x_axis_title() |> adjust_y_axis_title("GC (%)") |> remove_legend() |> tp_font()
  })
  #* Legend of panel B: the two clade categories
  g_leg_b <- ggplot(data.frame(x = 1, y = 1, Clade = factor(names(pal_clade), levels = names(pal_clade))), aes(x, y, fill = Clade)) + geom_tile() +
    scale_fill_manual(values = alpha(pal_clade, 0.6), name = NULL) + theme_void(base_family = fam) +
    theme(legend.position = "bottom", legend.text = element_text(size = 5.5), legend.key.size = unit(2.2, "mm"))
  leg_b <- get_plot_component(g_leg_b, "guide-box-bottom")

  #* ===== Panel C: all nonoverlapping sister clade comparisons =====
  g_c <- tidyplot(df_c, x = d_size, y = d_gc, color = group, width = NA, height = NA) |>
    add_reference_lines(y = 0) |>
    add_data_points() |>
    adjust_title("Genome size and GC content contrasts") |>
    adjust_x_axis_title("Genome size difference (log10 ratio)") |> adjust_y_axis_title("GC content difference (percentage points)") |>
    remove_legend() |> tp_font()
  g_c <- g_c +
    annotate("text", x = Inf, y = -Inf, label = lab_c, parse = TRUE, hjust = 1.02, vjust = -3.6, size = 5.5 / .pt, family = fam) +
    annotate("text", x = Inf, y = -Inf, label = lab_c2, parse = TRUE, hjust = 1.02, vjust = -2.2, size = 5.5 / .pt, family = fam) +
    annotate("text", x = Inf, y = -Inf, label = sprintf("n = %d nonoverlapping contrasts", nrow(df_c)), hjust = 1.02, vjust = -0.8, size = 5.5 / .pt, family = fam)

  #* ===== Panel D: heterogeneity among phyla and the external dataset, with phylum colours matching panel A =====
  forest <- function(xv, lo, hi, xint, xlab, left) {
    g <- tidyplot(copy(df_d), x = !!sym(xv), y = label, color = colour_key, width = NA, height = NA) |>
      adjust_x_axis_title(xlab) |> remove_y_axis_title() |> remove_legend() |> tp_font()
    g <- g + geom_vline(xintercept = xint, linetype = "dashed") +
      geom_errorbar(aes(xmin = .data[[lo]], xmax = .data[[hi]]), width = 0, orientation = "y") + geom_point()
    if (left) g else g + theme(axis.text.y = element_blank())
  }
  g_d1 <- forest("prop", "prop_low", "prop_high", 0.5, "Proportion with\nlower GC content", TRUE)
  g_d2 <- forest("r", "r_low", "r_high", 0, "Pearson r\n ", FALSE)

  #* ===== Compose and export =====
  fig <- ggdraw(xlim = c(0, width_mm), ylim = c(0, height_mm)) +
    draw_plot(g_a, x = 0, y = 102, width = 104, height = 103) +
    draw_plot(ggdraw(leg_ph), x = 2, y = 92, width = 104, height = 15) +
    draw_plot(ggdraw(leg_a), x = 14, y = 78, width = 80, height = 12) +
    draw_plot(g_b[[1]], x = 105, y = 133, width = 38, height = 72) +
    draw_plot(g_b[[2]], x = 144, y = 133, width = 38, height = 72) +
    draw_plot(callout[[1]], x = 106, y = 111, width = 37, height = 22) +
    draw_plot(callout[[2]], x = 145, y = 111, width = 37, height = 22) +
    draw_plot(g_vio[[1]], x = 106, y = 88, width = 37, height = 22) +
    draw_plot(g_vio[[2]], x = 145, y = 88, width = 37, height = 22) +
    draw_plot(ggdraw(leg_b), x = 112, y = 80, width = 64, height = 6) +
    draw_plot(g_c, x = 2, y = 0, width = 74, height = 75) +
    draw_plot(g_d1, x = 80, y = 10, width = 58, height = 65) +
    draw_plot(g_d2, x = 138, y = 10, width = 45, height = 65) +
    annotate("text", x = 131, y = 75.5, label = "Lineage heterogeneity and external dataset", size = 7 / .pt, family = fam) +
    annotate("text", x = 82, y = 6.2, label = lab_d, parse = TRUE, hjust = 0, size = 5.5 / .pt, family = fam) +
    annotate("text", x = 82, y = 2.4, label = lab_d2, parse = TRUE, hjust = 0, size = 5.5 / .pt, family = fam)
  for (lab in list(c("A", 1, 205), c("B", 105, 205), c("C", 1, 75), c("D", 79, 75))) {
    fig <- fig + annotate("text", x = as.numeric(lab[2]), y = as.numeric(lab[3]), label = lab[1], size = 9 / .pt, family = fam, hjust = 0, vjust = 1)
  }
  if (mode == "embedded") {
    grDevices::cairo_pdf(file.path(out_dir, "Figure4.pdf"), width = width_mm / 25.4, height = height_mm / 25.4, family = fam)
  } else {
    if (!"Arial" %in% names(grDevices::pdfFonts())) {
      arial <- grDevices::Type1Font("Arial", file.path(font_dir, c("Arial.afm", "Arial-Bold.afm", "Arial-Italic.afm", "Arial-BoldItalic.afm")))
      grDevices::pdfFonts(Arial = arial)
    }
    grDevices::pdf(file.path(out_dir, if (mode == "araster") "Figure4-editable-Araster.pdf" else "Figure4-editable.pdf"), width = width_mm / 25.4, height = height_mm / 25.4, family = "Arial", useDingbats = FALSE)
  }
  print(fig)
  dev.off()
  if (mode == "embedded") {
    ragg::agg_png(file.path(out_dir, "Figure4.png"), width = width_mm, height = height_mm, units = "mm", res = 300)
    print(fig)
    dev.off()
  }
}

fwrite(df_c[, .(event, phylum, group, family_small, family_large, n_small, n_large, d_size, d_gc)], file.path(out_dir, "Figure4-panel-C.tsv"), sep = "\t")
fwrite(df_d, file.path(out_dir, "Figure4-panel-D.tsv"), sep = "\t")
fwrite(sum_b, file.path(out_dir, "Figure4-panel-B.tsv"), sep = "\t")
