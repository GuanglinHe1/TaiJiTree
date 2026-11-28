# Common fonts, palettes and theme of the manuscript figures
suppressMessages({library(ggplot2); library(data.table)})
FAM <- "Liberation Sans"
fmt4 <- function(x) formatC(signif(x, 4), digits = 4, format = "fg", flag = "#")
fmt_p <- function(p) ifelse(p < 1e-4, "< 0.0001", fmt4(p))

base_theme <- theme_classic(base_size = 6, base_family = FAM) +
  theme(plot.title.position = "plot",
        plot.title = element_text(size = 7, face = "plain", hjust = 0, margin = margin(b = 2)),
        axis.title = element_text(size = 6.5), axis.text = element_text(size = 6),
        legend.text = element_text(size = 6), legend.title = element_text(size = 6.5),
        legend.key.size = unit(2.5, "mm"), axis.line = element_line(linewidth = 0.3),
        axis.ticks = element_line(linewidth = 0.3), plot.margin = margin(1, 3, 1, 2),
        strip.background = element_blank(), strip.text = element_text(size = 6.5))

# Common region palette, shared by all datasets
PAL_REGION <- c(
  "Africa" = "#B2182B", "West Asia" = "#E08214", "South Asia" = "#F0C041",
  "Central Asia" = "#8C7B55", "East Asia" = "#2166AC", "Southeast Asia" = "#4EB3D3",
  "North Asia" = "#762A83", "Europe" = "#1B7837", "North America" = "#9970AB",
  "South America" = "#C994C7", "Oceania" = "#35978F")

# Paternal haplogroup palette (the 13 largest macro haplogroups by sample size, the rest merged into Other)
PAL_CHRY <- c("E" = "#B2182B", "R" = "#2166AC", "O" = "#E08214", "J" = "#1B7837",
              "Q" = "#762A83", "H" = "#F0C041", "I" = "#4EB3D3", "N" = "#8C7B55",
              "C" = "#D6604D", "G" = "#35978F", "L" = "#9970AB", "D" = "#5AAE61",
              "B" = "#C994C7", "Other" = "grey72")
# Maternal haplogroup palette (the 12 largest macro haplogroups by sample size, the rest merged into Other)
PAL_MT <- c("M" = "#E08214", "H" = "#2166AC", "D" = "#B2182B", "B" = "#4EB3D3",
            "U" = "#1B7837", "L3" = "#762A83", "F" = "#F0C041", "C" = "#D6604D",
            "L2" = "#8C7B55", "J" = "#35978F", "T" = "#9970AB", "A" = "#5AAE61",
            "Other" = "grey72")
# MTBC lineage palette
PAL_MTBC <- c("L1" = "#F0C041", "L2" = "#2166AC", "L3" = "#1B7837", "L4" = "#B2182B",
              "L5" = "#762A83", "L6" = "#35978F", "L7" = "#8C7B55", "La1" = "#9970AB",
              "La2" = "#C994C7", "La3" = "#D6604D", "Other" = "grey72",
              "Undetermined" = "grey85")
PAL_MARKER <- c("chrY" = "#2166AC", "mtDNA" = "#B2182B", "MTBC" = "#1B7837")

# MTBC branch palette: the lineage sets the hue and each sublineage takes a colour of the same family with a slightly different lightness and hue, in a low chroma scheme
# sub: sublineage name, truncated to two levels such as "4.1"; lin: the lineage it belongs to, a key of base. The lineage itself, such as "4", takes the base colour.
# In polar Luv space the colours are placed around the base colour, within +/-17 in lightness and +/-9 degrees in hue, assigned along a golden ratio sequence,
# so that sublineages with adjacent names remain distinguishable; chroma stays close to the base colour, keeping the overall low chroma scheme.
branch_pal <- function(sub, lin, base, dl = 17, dh = 9) {
  u <- unique(data.frame(sub = sub, lin = lin, stringsAsFactors = FALSE)); u <- u[!is.na(u$sub), ]
  stopifnot(!anyDuplicated(u$sub))
  out <- character(0)
  for (g in unique(u$lin)) {
    bc <- if (g %in% names(base)) base[[g]] else base[["Other"]]
    b <- grDevices::convertColor(t(grDevices::col2rgb(bc) / 255), "sRGB", "Luv")
    L0 <- b[1, 1]; C0 <- sqrt(b[1, 2]^2 + b[1, 3]^2); H0 <- atan2(b[1, 3], b[1, 2]) * 180 / pi
    ss <- u$sub[u$lin == g]
    ss <- ss[order(vapply(strsplit(ss, ".", fixed = TRUE), function(z) paste(sprintf("%03d", suppressWarnings(as.integer(z))), collapse = "."), ""))]
    dep <- lengths(strsplit(ss, ".", fixed = TRUE)) - 1L
    for (i in seq_along(ss)) {
      if (length(ss) == 1 || dep[i] == 0) { out[ss[i]] <- bc; next }
      fl <- (i * 0.6180339887) %% 1; fh <- (i * 0.3819660113 + 0.25) %% 1
      out[ss[i]] <- grDevices::hcl(h = H0 + dh * (2 * fh - 1), c = C0 * (0.9 + 0.2 * fl),
                                   l = min(90, max(35, L0 + dl * (2 * fl - 1))), fixup = TRUE)
    }
  }
  out
}

# Keep the first `keep` categories, record the rest as Other and return a factor with fixed levels
# Keep the categories present in the palette and record the rest as Other; missing values stay missing and are not merged into Other
top_levels <- function(x, pal, na_level = NULL) {
  lv <- intersect(names(pal), unique(x))
  v <- ifelse(is.na(x) | x == "", NA_character_, ifelse(x %in% lv, x, "Other"))
  if (!is.null(na_level)) v[is.na(v)] <- na_level
  factor(v, levels = c(setdiff(names(pal), "Other"), "Other"))
}

# Ticks of the pie size legend: 1, two intermediate values and the observed maximum
pie_breaks <- function(n) unique(c(1, signif(n^(1 / 3), 1), signif(n^(2 / 3), 1), n))

panel_tag <- function(label, x, y, size = 9) {
  grid::grid.text(sprintf("(%s)", label), x = grid::unit(x, "mm"), y = grid::unit(1, "npc") - grid::unit(y, "mm"),
                  gp = grid::gpar(fontfamily = FAM, fontsize = size), just = c("left", "top"))
}

# Acinetobacter baumannii international clone palette
PAL_CLONE <- c("IC2" = "#2166AC", "IC1" = "#B2182B", "IC7" = "#E08214", "IC8" = "#1B7837",
               "IC3" = "#762A83", "IC5" = "#35978F", "IC4" = "#F0C041", "IC11" = "#8C7B55",
               "IC6" = "#D6604D", "IC9" = "#9970AB", "IC10" = "#5AAE61", "Unassigned" = "#C8C8C8",
               "Other" = "grey72")

# Language family palette, shared by the paternal and maternal datasets
PAL_LANG <- c("Indo-European" = "#2166AC", "Austronesian" = "#4EB3D3", "Sino-Tibetan" = "#B2182B",
              "Niger-Congo" = "#E08214", "Tai-Kadai" = "#1B7837", "Altaic" = "#762A83",
              "Austroasiatic" = "#F0C041", "Papuan" = "#35978F", "Afroasiatic" = "#D6604D",
              "Dravidian" = "#8C7B55", "Uralic" = "#9970AB", "Hmong-Mien" = "#5AAE61",
              "Other" = "grey72")
# MTBC drug resistance phenotype palette
PAL_DRTYPE <- c("Susceptible" = "#4393C3", "HR-TB" = "#F0C041", "RR-TB" = "#E08214",
                "MDR-TB" = "#D6604D", "Pre-XDR-TB" = "#B2182B", "XDR-TB" = "#67001F",
                "Other" = "grey72")
# Acinetobacter baumannii carbapenemase palette
PAL_CARB <- c("None" = "#BDBDBD", "OXA-23-like" = "#B2182B", "OXA-24/40-like" = "#E08214",
              "OXA-58-like" = "#F0C041", "NDM" = "#2166AC", "Other OXA" = "#35978F",
              "Multiple" = "#762A83")
# Marker for the paired individuals
PAL_PAIRED <- c("Paired" = "#1B7837", "Unpaired" = "grey88")

NA_GREY <- "grey93"   # fill colour of missing values, distinct from Other (grey72)

# Discrete palette: keep the n most frequent categories and merge the rest into Other
make_pal <- function(x, n = 12, cols = c("#2166AC", "#B2182B", "#E08214", "#1B7837", "#762A83",
                                         "#4EB3D3", "#F0C041", "#D6604D", "#35978F", "#8C7B55",
                                         "#9970AB", "#5AAE61")) {
  tb <- sort(table(x[!is.na(x) & x != ""]), decreasing = TRUE)
  lv <- names(tb)[seq_len(min(n, length(tb)))]
  c(stats::setNames(cols[seq_along(lv)], lv), "Other" = "grey72")
}

# Pie size: the radius follows the fourth root of the sample size, so that large and small sites stay comparable
# Return the site by category counts needed in long mode, keeping the composition of each site unchanged while compressing its total to sqrt(n)
pie_counts <- function(d, cat) {
  s <- d[!is.na(site) & !is.na(latitude) & !is.na(longitude),
         .(n = .N), by = c("site", "longitude", "latitude", cat)]
  setnames(s, cat, "category")
  s[, total := sum(n), by = site]
  s[, count := n * sqrt(total) / total]
  s[]
}
PIE_MIN <- 0.8

# Hand drawn legend in page millimetre coordinates, with y measured downwards from the top of the page
.topy <- function(y) grid::unit(1, "npc") - grid::unit(y, "mm")

legend_block <- function(x, y, title, labels, colors, ncol = 1, key = 1.9, lead = 3.2,
                         text_size = 5.5, title_size = 6, col_w = NULL, shape = "square",
                         na_label = NULL) {
  if (!is.null(na_label)) { labels <- c(labels, na_label); colors <- c(colors, NA_GREY) }
  gp_t <- grid::gpar(fontfamily = FAM, fontsize = title_size)
  gp_l <- grid::gpar(fontfamily = FAM, fontsize = text_size)
  tw <- function(s, gp) grid::convertWidth(grid::grobWidth(grid::textGrob(s, gp = gp)), "mm", valueOnly = TRUE)
  grid::grid.text(title, x = grid::unit(x, "mm"), y = .topy(y), just = c("left", "top"), gp = gp_t)
  if (is.null(col_w)) col_w <- key + 1.2 + max(vapply(labels, tw, numeric(1), gp = gp_l)) + 2.8
  y0 <- y + title_size * 0.352778 + 1.4
  nrw <- ceiling(length(labels) / ncol)
  for (i in seq_along(labels)) {
    cx <- x + ((i - 1) %/% nrw) * col_w
    cy <- y0 + ((i - 1) %% nrw) * lead
    if (identical(shape, "circle")) {
      grid::grid.circle(x = grid::unit(cx + key / 2, "mm"), y = .topy(cy + key / 2),
                        r = grid::unit(key / 2, "mm"), gp = grid::gpar(fill = colors[i], col = NA))
    } else {
      grid::grid.rect(x = grid::unit(cx, "mm"), y = .topy(cy), width = grid::unit(key, "mm"),
                      height = grid::unit(key, "mm"), just = c("left", "top"),
                      gp = grid::gpar(fill = colors[i], col = NA))
    }
    grid::grid.text(labels[i], x = grid::unit(cx + key + 1.2, "mm"), y = .topy(cy + key / 2),
                    just = c("left", "centre"), gp = gp_l)
  }
  invisible(y0 + nrw * lead)
}

# Three pie size tiers: sites are split into 3 tiers by sample size (breaks gives the two boundaries) and each tier has a fixed diameter in mm, with small differences between tiers
# add_map_panel sets the diameter to max_size * sqrt(site total / largest site total), so the total of each tier is set to (diameter / largest diameter)^2
PIE_TIER_BREAKS <- c(5, 20)
PIE_TIER_SIZES  <- c(2.0, 3.0, 4.0)
pie_tier_counts <- function(d, cat, breaks = PIE_TIER_BREAKS, sizes = PIE_TIER_SIZES) {
  s <- d[!is.na(site) & !is.na(latitude) & !is.na(longitude),
         .(n = .N), by = c("site", "longitude", "latitude", cat)]
  setnames(s, cat, "category")
  s[, total := sum(n), by = site]
  s[, tier := findInterval(total, breaks) + 1L]
  s[, count := n / total * (sizes[tier] / max(sizes))^2]
  s[]
}
tier_labels <- function(breaks = PIE_TIER_BREAKS)
  c(sprintf("1\u2013%d", breaks[1] - 1), sprintf("%d\u2013%d", breaks[1], breaks[2] - 1), sprintf("\u2265%d", breaks[2]))

# Three tier size legend, without outlines
tier_legend <- function(x, y, sizes = PIE_TIER_SIZES, labels = tier_labels(), title = "Samples per site",
                        text_size = 5.5, title_size = 6) {
  grid::grid.text(title, x = grid::unit(x, "mm"), y = .topy(y), just = c("left", "top"),
                  gp = grid::gpar(fontfamily = FAM, fontsize = title_size))
  cx <- x + max(sizes) / 2
  cy <- y + title_size * 0.352778 + 1.4
  for (i in seq_along(sizes)) {
    cc <- cy + sizes[i] / 2
    grid::grid.circle(x = grid::unit(cx, "mm"), y = .topy(cc), r = grid::unit(sizes[i] / 2, "mm"),
                      gp = grid::gpar(fill = "grey70", col = NA))
    grid::grid.text(labels[i], x = grid::unit(cx + max(sizes) / 2 + 1.2, "mm"), y = .topy(cc),
                    just = c("left", "centre"), gp = grid::gpar(fontfamily = FAM, fontsize = text_size))
    cy <- cy + sizes[i] + 1.4
  }
  invisible(cy)
}

# Pie size legend: the real sample sizes are converted to millimetre diameters with the mapping of add_map_panel()
size_legend <- function(x, y, ns, vmax, max_size, title = "Samples", text_size = 5.5, title_size = 6) {
  grid::grid.text(title, x = grid::unit(x, "mm"), y = .topy(y), just = c("left", "top"),
                  gp = grid::gpar(fontfamily = FAM, fontsize = title_size))
  d <- pmax(PIE_MIN, max_size * sqrt(sqrt(ns) / vmax))
  cx <- x + max(d) / 2
  cy <- y + title_size * 0.352778 + 1.4
  for (i in seq_along(ns)) {
    cc <- cy + d[i] / 2
    grid::grid.circle(x = grid::unit(cx, "mm"), y = .topy(cc), r = grid::unit(d[i] / 2, "mm"),
                      gp = grid::gpar(fill = "grey70", col = "#303030", lwd = 0.3))
    grid::grid.text(format(ns[i], big.mark = ","), x = grid::unit(cx + max(d) / 2 + 1.2, "mm"),
                    y = .topy(cc), just = c("left", "centre"),
                    gp = grid::gpar(fontfamily = FAM, fontsize = text_size))
    cy <- cy + d[i] + 1.1
  }
  invisible(cy)
}

# Continuous variable legend: a colour bar with ticks at both ends
cont_legend <- function(x, y, title, rng, cols, w = 24, h = 2.4, text_size = 5.5, title_size = 6) {
  grid::grid.text(title, x = grid::unit(x, "mm"), y = .topy(y), just = c("left", "top"),
                  gp = grid::gpar(fontfamily = FAM, fontsize = title_size))
  y0 <- y + title_size * 0.352778 + 1.4
  ramp <- grDevices::colorRampPalette(cols)(64)
  grid::grid.raster(matrix(ramp, nrow = 1), x = grid::unit(x, "mm"), y = .topy(y0),
                    width = grid::unit(w, "mm"), height = grid::unit(h, "mm"),
                    just = c("left", "top"), interpolate = TRUE)
  gp <- grid::gpar(fontfamily = FAM, fontsize = text_size)
  grid::grid.text(format(rng[1]), x = grid::unit(x, "mm"), y = .topy(y0 + h + 0.6),
                  just = c("left", "top"), gp = gp)
  grid::grid.text(format(rng[2]), x = grid::unit(x + w, "mm"), y = .topy(y0 + h + 0.6),
                  just = c("right", "top"), gp = gp)
  invisible(y0 + h + 4)
}

# Panel label at the top left of the page, in millimetre coordinates measured from the top
page_tag <- function(label, x, y, size = 9) {
  grid::grid.text(label, x = grid::unit(x, "mm"), y = .topy(y),
                  gp = grid::gpar(fontfamily = FAM, fontsize = size), just = c("left", "top"))
}
