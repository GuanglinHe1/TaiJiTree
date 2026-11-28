# Figure 5: linked phylogenetic tree and map panels for four real datasets, written as four pages
# Layout: a rectangular tree sits directly above the map with the root at the top and the tips at the bottom, tree and map have the same width, and the tips are linked to the sampling sites on the map below
# The base map is the Natural Earth II high resolution raster, drawn directly in its native WGS84 equirectangular projection without reprojection
suppressMessages({library(ape); library(data.table); library(TaiJiTree); library(grid)})
root <- Sys.getenv("PG_ROOT", ".")
base <- file.path(root, "05-figure5"); res <- file.path(base, "data")
figd <- file.path(base, "figures"); dir.create(figd, showWarnings = FALSE, recursive = TRUE)
source(file.path(base, "scripts/lib_style.R"))
# ---- For PDF output the tree panel (tree plus annotation tracks) is rasterized, which keeps the file editable in Adobe Illustrator ----
# Method: the internal figure_draw_tree of TaiJiTree is replaced; when enabled, the tree panel is first drawn to a transparent PNG at TREE_DPI and then placed back into the current viewport as a bitmap;
# the returned tip anchors are converted back to the current device coordinates, so the links, map, legends and lineage labels stay vector
RASTER_ON <- FALSE; RASTER_BOT <- NA_real_; TREE_DPI <- 600
local({
  ns <- asNamespace("TaiJiTree"); orig <- get("figure_draw_tree", ns)
  wrapper <- function(x, legend = TRUE, fill = FALSE) {
    if (!isTRUE(get("RASTER_ON", envir = globalenv()))) return(orig(x, legend, fill))
    w <- grid::convertWidth(grid::unit(1, "npc"), "in", valueOnly = TRUE)
    h <- grid::convertHeight(grid::unit(1, "npc"), "in", valueOnly = TRUE)
    org <- grid::deviceLoc(grid::unit(0, "npc"), grid::unit(0, "npc"), valueOnly = TRUE)
    cur <- grDevices::dev.cur(); tmp <- tempfile(fileext = ".png")
    grDevices::png(tmp, width = w, height = h, units = "in", res = get("TREE_DPI", envir = globalenv()),
                   type = "cairo", family = get("FAM", envir = globalenv()), bg = "transparent")
    anc <- orig(x, legend, fill)
    grDevices::dev.off(); grDevices::dev.set(cur)
    img <- png::readPNG(tmp); unlink(tmp)
    ink <- (img[, , 1] < 0.97 | img[, , 2] < 0.97 | img[, , 3] < 0.97) & (if (dim(img)[3] == 4) img[, , 4] > 0.5 else TRUE)
    rows <- which(rowSums(ink) > 0)
    assign("RASTER_BOT", org$y + (1 - max(rows) / nrow(img)) * h, envir = globalenv())   # lowest row that holds content, in device inches
    grid::grid.raster(img, x = 0, y = 0, width = grid::unit(1, "npc"), height = grid::unit(1, "npc"),
                      just = c("left", "bottom"), interpolate = FALSE)
    list(x = anc$x + org$x, y = anc$y + org$y)
  }
  unlockBinding("figure_draw_tree", ns); assign("figure_draw_tree", wrapper, envir = ns); lockBinding("figure_draw_tree", ns)
})

# Lineage labels (vector): the horizontal extent of a bar spans all tip anchors of that lineage, and bar_mm gives its distance from the top of the page, matching the PNG version
draw_clade_labels <- function(labs, ax, bar_mm, line = 2.2) {
  vp <- grid::viewport(x = 0, y = 0, width = grid::unit(1, "in"), height = grid::unit(1, "in"), just = c("left", "bottom"))
  for (lb in labs) {
    xs <- ax[lb$idx]; x0 <- min(xs); x1 <- max(xs)
    yb <- grid::deviceLoc(grid::unit(0, "npc"), grid::unit(1, "npc") - grid::unit(bar_mm, "mm"), valueOnly = TRUE)$y
    grid::grid.segments(x0, yb, x1, yb, default.units = "in", vp = vp,
                        gp = grid::gpar(col = lb$color, lwd = 0.8 * ggplot2::.pt, lineend = "butt"))
    grid::grid.text(lb$label, x = (x0 + x1) / 2, y = yb - (line * (1 + lb$lvl)) / 25.4, default.units = "in", vp = vp,
                    gp = grid::gpar(col = lb$color, fontsize = 6, fontfamily = FAM))
  }
}

# Panel 5c uses the low chroma lineage colours; the override applies within this script only
PAL_MTBC <- c("L1" = "#D4B483", "L2" = "#6F8FAF", "L3" = "#8FA98B", "L4" = "#BC7468",
              "L5" = "#8E7CA8", "L6" = "#6FA3A0", "L7" = "#9C8672", "La1" = "#B59BB5",
              "La2" = "#D4A5B5", "La3" = "#D49A89", "Other" = "#B8B3AD", "Undetermined" = "#D8D4CE")
NE2 <- Sys.getenv("NE2_TIF", "")   # Natural Earth II shaded relief raster NE2_HR_LC_SR_W_DR.tif
if (!file.exists(NE2)) stop("base map file not found: ", NE2)

paired <- readLines(file.path(res, "paired_chrY_mtDNA_ids.txt"))
y  <- fread(file.path(res, "harmonised_chrY.tsv"), na.strings = "NA")
m  <- fread(file.path(res, "harmonised_mtDNA.tsv"), na.strings = "NA")
b  <- fread(file.path(res, "harmonised_MTBC.tsv"), na.strings = "NA")
ab <- fread(file.path(res, "harmonised_Abaumannii.tsv"), na.strings = "NA")
ytr  <- read.tree(file.path(res, "chrY_PAML.nwk"))
mtr  <- read.tree(file.path(res, "mtDNA_timetree_95HPD.nwk"))
btr  <- read.tree(file.path(res, "MTBC_tree.nwk"))
abtr <- read.tree(file.path(res, "Abaumannii_tree.nwk"))

# All records of a sampling site take the coordinates of its first occurrence, so that floating point noise does not split one location in two
for (d in list(y, m, b, ab)) d[!is.na(site), `:=`(latitude = latitude[1], longitude = longitude[1]), by = site]
# Haplogroup palette: data/*_haplogroup_palette.tsv gives the colour of each haplogroup, and
# data/haplogroup_color_map_*.tsv maps the haplogroup of every sample
# to the closest key of the palette (mtDNA uses the upstream Mitotree lineage of my_hapname and chrY the longest prefix of the ISOGG name),
# so every sample receives a colour from the palette and none falls back to the grey Other category
hap_colors <- function(d, ds, conf_file, macro_fun, top_n = 28) {
  cf <- fread(file.path(res, conf_file), header = FALSE, col.names = c("key", "color"), sep = "\t")
  mp <- fread(file.path(res, sprintf("haplogroup_color_map_%s.tsv", ds)), sep = "\t", quote = "\"")
  stopifnot(all(d$haplogroup %in% mp$haplogroup), !anyNA(mp$key), all(mp$key %in% cf$key))
  d[, key := mp$key[match(haplogroup, mp$haplogroup)]]
  pal <- setNames(cf$color, cf$key); pal <- pal[intersect(names(pal), unique(d$key))]
  d[, grp := factor(key, levels = names(pal))]
  # The legend lists the macro haplogroups only (the top_n largest by sample size), each with its own colour from the palette
  d[, mac := macro_fun(key)]
  cnt <- d[, .N, by = mac][order(-N)][seq_len(min(top_n, .N))]
  cnt <- cnt[mac %in% cf$key]
  list(pal = pal, leg = setNames(cf$color[match(cnt$mac, cf$key)], cnt$mac))
}
HC_Y  <- hap_colors(y, "chrY",  "chrY_haplogroup_palette.tsv",  function(k) substr(k, 1, 1))
HC_MT <- hap_colors(m, "mtDNA", "mtDNA_haplogroup_palette.tsv",
                    function(k) sub("^(HV|JT|L[0-9]|[A-Z]).*$", "\\1", k))
PAL_CHRY <- HC_Y$pal; PAL_MT <- HC_MT$pal
b[,  grp := factor(fifelse(lineage %in% names(PAL_MTBC), lineage, "Other"), levels = names(PAL_MTBC))]
ab[, grp := top_levels(clone, PAL_CLONE, na_level = "Unassigned")]
PAL_REGION_O <- c(PAL_REGION, "Other" = "grey72")
for (d in list(ab)) d[, reg := factor(region, levels = names(PAL_REGION))]
# Geography comes from the sample workbook and covers every sample except the 4,240 tips of undetermined lineage; the map shows every tip with coordinates
b[, reg := factor(fifelse(is.na(region), "Other", region), levels = names(PAL_REGION_O))]   # missing values are merged into Other
for (d in list(y, m)) {
  d[, lang := top_levels(language_family, PAL_LANG, na_level = "Other")]
  d[, reg := factor(fifelse(is.na(region), "Other", region), levels = names(PAL_REGION_O))]   # missing values are merged into Other
}
y[,  pair := factor(fifelse(sample %in% paired, "Paired", "Unpaired"), levels = names(PAL_PAIRED))]
m[,  pair := factor(fifelse(sample %in% paired, "Paired", "Unpaired"), levels = names(PAL_PAIRED))]
b[,  sub := sub("^lineage", "", sub_lineage)]
b[sub == "", sub := NA_character_]
# Branch colours: the lineage gives the hue and each sublineage takes a neighbouring colour of the same family; tips without a sublineage use the lineage base colour
# Sublineages are truncated to two levels, for example 4.1.2.1 -> 4.1
b[, sub2 := fifelse(is.na(sub), NA_character_,
                    vapply(strsplit(sub, ".", fixed = TRUE), function(z) paste(head(z, 2), collapse = "."), ""))]
PAL_BR <- branch_pal(b$sub2, b$lineage, PAL_MTBC)
b[, br := fifelse(is.na(sub2), lineage, sub2)]
PAL_BRANCH <- c(PAL_BR, PAL_MTBC[setdiff(names(PAL_MTBC), names(PAL_BR))])
stopifnot(all(b$br %in% names(PAL_BRANCH)))
b[, br := factor(br, levels = names(PAL_BRANCH))]
PAL_SUB <- make_pal(b$sub, 12)
b[,  sub := top_levels(sub, PAL_SUB)]
b[,  dr  := factor(fifelse(is.na(drtype) | drtype == "NA", NA_character_, drtype), levels = names(PAL_DRTYPE))]
ab[, carb := factor(fifelse(is.na(carbapenemase) | carbapenemase == "NA", NA_character_, carbapenemase),
                    levels = names(PAL_CARB))]
ab[, genes := as.numeric(acquired_gene_n)]
PAL_GENES <- c("#F7F4E9", "#C8A063", "#8C6B3F", "#3B2607")

# The legend lists only the categories present in this tree, sorted by name with Other last
present <- function(pal, x) { p <- pal[names(pal) %in% as.character(x)]; p[order(names(p) == "Other", names(p))] }
alpha_leg <- function(leg) leg[order(names(leg))]

# Common page layout, in millimetres
# MAPH is set to 69.7: the map fills the panel by height, and this height makes its drawn width match the tip span of the tree (163.6 mm)
W <- 180; TOP <- 7; TH <- 80; MAPH <- 69.7; GAPL <- 4; LB <- 30
LBY <- TOP + TH + MAPH + GAPL; H <- LBY + LB + 2
# Map extent: the full longitude range and latitudes clipped to -56..78, which contains every sampling site of the four datasets
MAP_EXT <- c(-180, -56, 180, 78)

# Map panel: the Natural Earth II raster base map plus one pie chart per site, with the radius following the fourth root of the sample size
add_geo_map <- function(fig, d, cat, pal, id, max_size = 7, extent = MAP_EXT, graticule = FALSE, tiers = FALSE, tier_breaks = PIE_TIER_BREAKS,
                       tier_sizes = PIE_TIER_SIZES) {
  s <- if (tiers) pie_tier_counts(d[!is.na(get(cat))], cat, breaks = tier_breaks, sizes = tier_sizes) else pie_counts(d[!is.na(get(cat))], cat)
  fig <- fig |>
    add_map_panel(id = id, extent = extent, projection = "equirectangular",
                  ocean_color = NA, land_color = NA, land_border_color = NA,
                  graticule = graticule, graticule_labels = FALSE, legend_position = "none") |>
    add_map_raster_layer(NE2, panel = id, name = "Natural Earth 2") |>
    add_map_layer(as.data.frame(s), panel = id, longitude = "longitude", latitude = "latitude",
                  site = "site", category = "category", count = "count", mode = "long", glyph = "pie",
                  palette = pal, border_color = if (tiers) "white" else "#303030", linewidth = if (tiers) 0.15 else 0.1,
                  alpha = 0.95, min_size = PIE_MIN, max_size = if (tiers) max(tier_sizes) else max_size)
  tot <- s[, .(n = sum(n), v = sum(count)), by = site]
  list(fig = set_panel_layout(fig, id, x = 0, y = TOP + TH, width = W, height = MAPH),
       vmax = max(tot$v), nmax = max(tot$n))
}

# Tree panel: a rectangular tree rotated 90 degrees clockwise so that the root is at the top and the tips at the bottom, with the annotation tracks below the tips
tree_panel <- function(tr, df, pal, tracks, branch_len, linewidth, color_col = names(tracks)[1]) {
  p <- taijitree(tr, branch.length = branch_len, width = W - 3, height = TH - 2, verbose = FALSE) |>
    add_extra_data(df, tree_by = "label", data_by = "ID", quiet = TRUE) |>
    adjust_font(family = FAM)
  p <- do.call(add_rectangular_tree, list(p, color = color_col, palette = pal,
                                          linewidth = linewidth, show_all_tip = TRUE,
                                          internal_dominant_color = TRUE))
  for (i in seq_along(tracks)) {
    t <- tracks[[i]]
    fn <- if (identical(t$type, "heatmap")) add_extra_heatmap else add_extra_tile
    p <- do.call(fn, list(p, columns = names(tracks)[i], palette = t$pal, width = t$w,
                          gap = t$gap, na_color = NA_GREY, show_colnames = FALSE))
  }
  p
}

# Time axis: a pale blue dashed line every 10,000 years from the tips (0) towards the root; the tree is an ultrametric time tree and the labels give years before present
add_time_axis <- function(p) add_scale_grid(p, time = "age", interval = 10000, color = "#9ECAE1",
                                            linetype = "dashed", linewidth = 0.2, alpha = 0.9,
                                            labels = FALSE, to_bottom = TRUE)

finish <- function(p) p |> adjust_tree_rotation(angle = 90) |> adjust_legend_position("none")

# Link colour is the haplogroup colour of the tip, matching its branch; the Haplogroup column of rows holds the group of the tip
link_style <- function(fig, rows, pal, lw = 0.045, alpha = 0.22)
  add_panel_links(fig, rows, from = "tree", from_id = "sample", to = "map", to_id = "site",
                  color_by = "Haplogroup", palette = pal, linewidth = lw, alpha = alpha,
                  curvature = 0.35)

new_fig <- function(p, h = H) taijifigure(arrange = "vertical", width = W, height = h) |>
  add_tree_panel(p, id = "tree") |> set_panel_layout("tree", x = 0, y = TOP, width = W, height = TH)

pages <- list()

# ---- Page 1: paternal chrY, keeping the branch lengths of the PAML tree, with all 2,237 tip to site links ----
pages$a <- local({
  MX <- 6.5
  df <- as.data.frame(y[, .(ID = tip, Haplogroup = grp, Region = reg, Language = lang, Paired = pair)])
  tracks <- list(Haplogroup = list(pal = PAL_CHRY, w = 0.035, gap = 0.012),
                 Region     = list(pal = PAL_REGION_O, w = 0.035, gap = 0.008),
                 Language   = list(pal = PAL_LANG, w = 0.035, gap = 0.008))
  p <- finish(add_time_axis(tree_panel(ytr, df, PAL_CHRY, tracks, "branch.length", 0.09)))
  tf <- new_fig(p)
  g <- add_geo_map(tf, y, "grp", PAL_CHRY, "map", MX, tiers = TRUE)
  fig <- link_style(g$fig, as.data.frame(y[!is.na(site), .(sample = tip, site, Haplogroup = as.character(grp))]), PAL_CHRY)
  list(fig = fig, fig0 = g$fig, draw = function() {
    page_tag("(a) Human Y chromosome, 2,237 men, branch lengths to scale", 2, 2)
    grid::grid.text("Dashed lines: every 10,000 years before present", x = grid::unit(W - 2, "mm"),
                    y = grid::unit(1, "npc") - grid::unit(4.5, "mm"), just = c("right", "top"),
                    gp = grid::gpar(fontfamily = FAM, fontsize = 5.5, col = "#5B9BC4"))
    lh <- alpha_leg(HC_Y$leg); lr <- present(PAL_REGION_O, y$reg); ll <- present(PAL_LANG, y$lang)
    legend_block(2, LBY, "1 · Paternal haplogroup", names(lh), unname(lh), ncol = 4)
    legend_block(44, LBY, "2 · Sampling region", names(lr), unname(lr), ncol = 2)
    legend_block(90, LBY, "3 · Language family", names(ll), unname(ll), ncol = 2)
    tier_legend(160, LBY)
  })
})

# ---- Page 2: maternal mtDNA, keeping the branch lengths of the time tree, with links for the 2,016 paired individuals ----
pages$b <- local({
  MX <- 7
  df <- as.data.frame(m[, .(ID = tip, Haplogroup = grp, Region = reg, Language = lang, Paired = pair)])
  tracks <- list(Haplogroup = list(pal = PAL_MT, w = 0.035, gap = 0.012),
                 Region     = list(pal = PAL_REGION_O, w = 0.035, gap = 0.008),
                 Language   = list(pal = PAL_LANG, w = 0.035, gap = 0.008))
  p <- finish(add_time_axis(tree_panel(mtr, df, PAL_MT, tracks, "branch.length", 0.04)))
  tf <- new_fig(p)
  g <- add_geo_map(tf, m, "grp", PAL_MT, "map", MX, tiers = TRUE)
  fig <- link_style(g$fig, as.data.frame(m[!is.na(site) & pair == "Paired",
                                           .(sample = tip, site, Haplogroup = as.character(grp))]),
                    PAL_MT, lw = 0.04, alpha = 0.2)
  list(fig = fig, fig0 = g$fig, draw = function() {
    page_tag("(b) Human mitochondrial DNA, 28,774 individuals, branch lengths to scale", 2, 2)
    grid::grid.text("Dashed lines: every 10,000 years before present", x = grid::unit(W - 2, "mm"),
                    y = grid::unit(1, "npc") - grid::unit(4.5, "mm"), just = c("right", "top"),
                    gp = grid::gpar(fontfamily = FAM, fontsize = 5.5, col = "#5B9BC4"))
    lh <- alpha_leg(HC_MT$leg); lr <- present(PAL_REGION_O, m$reg); ll <- present(PAL_LANG, m$lang)
    legend_block(2, LBY, "1 · Maternal haplogroup", names(lh), unname(lh), ncol = 4)
    legend_block(44, LBY, "2 · Sampling region", names(lr), unname(lr), ncol = 2)
    legend_block(90, LBY, "3 · Language family", names(ll), unname(ll), ncol = 2)
    tier_legend(160, LBY)
  })
})

# ---- Page 3: Mycobacterium tuberculosis complex; the branch lengths sit at their lower bound and contain extreme outliers, so the tree is drawn by topology ----
# The same function draws both the full tree (the 161,562 tips with coordinates) and the tree pruned to the 19,061 cohort tips
TIER_C <- c(5, 50)   # tier boundaries of the panel 5c pies: 1-4, 5-49 and 50 or more
SIZE_C <- c(1.4, 2.1, 2.8)   # diameters of the three tiers in panel 5c (mm), smaller than in 5a and 5b
make_mtbc_page <- function(bb, tr, title, slim = FALSE) {
  MX <- 7
  bb <- bb[match(tr$tip.label, tip)]
  stopifnot(!anyNA(bb$tip))
  df <- as.data.frame(bb[, .(ID = tip, Lineage = grp, Sublineage = sub, Region = reg, Resistance = dr, Branch = br)])
  if (!slim) for (cl in c("Sublineage", "Resistance")) df[[cl]][is.na(df[[cl]])] <- "Other"   # missing values are merged into Other so that the legend holds a single Other entry
  # slim: keep only the Lineage and Region annotation tracks and show every branch colour in the legend (full tree, panel 5c); otherwise keep all four tracks (resistance cohort)
  tracks <- if (slim) list(Lineage = list(pal = PAL_MTBC, w = 0.035, gap = 0.012),
                           Region  = list(pal = PAL_REGION_O, w = 0.035, gap = 0.008))
            else list(Lineage    = list(pal = PAL_MTBC, w = 0.035, gap = 0.012),
                      Sublineage = list(pal = PAL_SUB, w = 0.035, gap = 0.008),
                      Region     = list(pal = PAL_REGION_O, w = 0.035, gap = 0.008),
                      Resistance = list(pal = PAL_DRTYPE, w = 0.035, gap = 0.008))
  # Branch colour legend: every branch colour present on this page, sorted by lineage and then by sublineage name
  ent <- unique(bb[, .(br = as.character(br), lineage)])
  ent[, lo := match(lineage, names(PAL_MTBC), nomatch = 99L)]
  ent[, nat := vapply(strsplit(br, ".", fixed = TRUE),
                      function(z) paste(sprintf("%03d", suppressWarnings(as.integer(z))), collapse = "."), "")]
  ent <- ent[order(lo, nat, br)]
  br_lab <- ifelse(grepl("^[0-9]+$", ent$br), paste0("L", ent$br), ent$br)
  br_col <- unname(PAL_BRANCH[ent$br])
  nc <- 9; nr <- ceiling(length(br_lab) / nc)   # branch colour legend: 9 columns
  HP <- if (slim) LBY + 4 + nr * 2.6 + 3 + 26 else H   # the full tree page is extended at the bottom to hold the complete branch colour legend
  p <- tree_panel(tr, df, PAL_BRANCH, tracks, "none", 0.16, color_col = "Branch")
  p_nolab <- p   # for the PDF the lineage labels are made transparent, which keeps their space and therefore the geometry identical to the PNG, and the labels are redrawn as vector
  labs <- list()
  pp <- prop.part(tr); nt <- Ntip(tr)
  dep <- max(p$layout_data$x, na.rm = TRUE)
  lab_off <- c(L5 = 0.07, L6 = 0.035)   # labels of narrow clades are offset vertically so that they do not overlap
  for (g in c("L1", "L2", "L3", "L4", "La1", "L5", "L6")) {
    idx <- which(bb$grp == g)
    if (length(idx) < 2) next
    nd <- getMRCA(tr, idx)
    if (length(pp[[nd - nt]]) * 0.9 > length(idx)) next
    p <- add_clade_label(p, node = nd, label = g, color = PAL_MTBC[[g]], bar_color = PAL_MTBC[[g]],
                         fontsize = 6, linewidth = 0.8, align = TRUE, bar_offset = 0.185 * dep,
                         label_offset = (if (g %in% names(lab_off)) lab_off[[g]] else 0.035) * dep, font_family = FAM)
    p_nolab <- add_clade_label(p_nolab, node = nd, label = g, color = "transparent", bar_color = "transparent",
                               fontsize = 6, linewidth = 0.8, align = TRUE, bar_offset = 0.185 * dep,
                               label_offset = (if (g %in% names(lab_off)) lab_off[[g]] else 0.035) * dep, font_family = FAM)
    labs[[g]] <- list(label = g, idx = idx, color = PAL_MTBC[[g]], lvl = if (g == "L5") 1 else 0)
  }
  # slim (full tree, panel 5c): the pies take the branch colours of the sublineages, and tip to site links are drawn as in 5a and 5b, each in the branch colour of its tip
  if (slim) {
    # 165,802 individual tip links would be unreadable, so one line is drawn per combination of branch colour and sampling site with at least LINK_MIN_N samples,
    # starting at the median tip of that group along the tree (bb is already in tip order), in the branch colour of the group
    LINK_MIN_N <- 5
    bb[, pos := .I]
    lk <- bb[!is.na(site), .(n = .N, tip = tip[order(pos)][(.N + 1L) %/% 2L]), by = .(br, site)][n >= LINK_MIN_N]
    cat(sprintf("panel 5c links: %d, covering %.1f%% of the tips with coordinates\n", nrow(lk), 100 * sum(lk$n) / bb[!is.na(site), .N]))
  }
  build <- function(pp) {
    g <- add_geo_map(new_fig(finish(pp), HP), bb, if (slim) "br" else "grp", if (slim) PAL_BRANCH else PAL_MTBC,
                     "map", MX, graticule = TRUE, tiers = TRUE, tier_breaks = TIER_C, tier_sizes = SIZE_C)
    fig <- g$fig
    if (slim) fig <- link_style(g$fig, as.data.frame(lk[, .(sample = tip, site, Haplogroup = as.character(br))]),
                                PAL_BRANCH, lw = 0.045, alpha = 0.3)
    list(fig = fig, fig0 = g$fig)
  }
  fa <- build(p); fb <- build(p_nolab)
  list(fig = fa$fig, fig0 = fa$fig0, pdf_fig = fb$fig, pdf_fig0 = fb$fig0, labs = labs, bar_mm = if (slim) 79.1 else 81.2, H = HP, draw = function() {
    page_tag(title, 2, 2)
    if (slim) {
      yb <- legend_block(2, LBY, "1 · Branch colour (hue: lineage; shade: sub-lineage)", br_lab, br_col,
                         ncol = nc, key = 1.9, lead = 2.6, text_size = 4.8, title_size = 5.8,
                         col_w = (W - 4) / nc)
      lr <- present(PAL_REGION_O, bb$reg)
      legend_block(2, yb + 3, "2 · Sampling region", names(lr), unname(lr), ncol = 3)
      tier_legend(100, yb + 3, sizes = SIZE_C, labels = tier_labels(TIER_C))
      return(invisible())
    }
    legend_block(2, LBY, "1 · Lineage", names(PAL_MTBC), unname(PAL_MTBC), ncol = 2)
    legend_block(50, LBY, "2 · Sub-lineage", names(PAL_SUB), unname(PAL_SUB), ncol = 2)
    lr <- present(PAL_REGION_O, bb$reg)
    legend_block(88, LBY, "3 · Sampling region", names(lr), unname(lr), ncol = 2)
    legend_block(136, LBY, "4 · Drug resistance", names(PAL_DRTYPE), unname(PAL_DRTYPE), ncol = 1)
    tier_legend(162, LBY, sizes = SIZE_C, labels = tier_labels(TIER_C))
  })
}
pages$c <- make_mtbc_page(b, btr, "(c) Mycobacterium tuberculosis complex, 165,802 genomes, topology only", slim = TRUE)
# Resistance cohort only (19,061 tips with a resistance genotype): the tree is pruned to these tips and the map shows their sampling sites only
pages$c_cohort <- local({
  bc <- b[in_cohort == TRUE & !is.na(site)]
  make_mtbc_page(bc, keep.tip(btr, bc$tip),
                 sprintf("(c') Mycobacterium tuberculosis complex, drug-resistance cohort, %s genomes, topology only",
                         format(nrow(bc), big.mark = ",")))
})

# ---- Page 4: Acinetobacter baumannii; the branch lengths again contain extreme outliers, so the tree is drawn by topology ----
pages$d <- local({
  MX <- 7
  df <- as.data.frame(ab[, .(ID = tip, Clone = grp, Region = reg, Carbapenemase = carb, Genes = genes)])
  tracks <- list(Clone         = list(pal = PAL_CLONE, w = 0.035, gap = 0.012),
                 Region        = list(pal = PAL_REGION, w = 0.035, gap = 0.008),
                 Carbapenemase = list(pal = PAL_CARB, w = 0.035, gap = 0.008),
                 Genes         = list(pal = PAL_GENES, w = 0.035, gap = 0.008, type = "heatmap"))
  p <- finish(tree_panel(abtr, df, PAL_CLONE, tracks, "none", 0.04))
  g <- add_geo_map(new_fig(p), ab, "grp", PAL_CLONE, "map", MX)
  rng <- range(ab$genes, na.rm = TRUE)
  list(fig = g$fig, draw = function() {
    page_tag("(d) Acinetobacter baumannii, 20,881 clinical genomes, topology only", 2, 2)
    legend_block(2, LBY, "1 · International clone", names(PAL_CLONE), unname(PAL_CLONE), ncol = 2)
    legend_block(52, LBY, "2 · Sampling region", names(PAL_REGION), unname(PAL_REGION),
                 ncol = 2, na_label = "No data")
    legend_block(100, LBY, "3 · Carbapenemase", names(PAL_CARB), unname(PAL_CARB),
                 ncol = 1, na_label = "No data")
    cont_legend(127, LBY, "4 · Acquired genes", rng, PAL_GENES, w = 24)
    size_legend(157, LBY, pie_breaks(g$nmax), g$vmax, MX)
  })
})

# Panels 5a and 5b: the tree and map are drawn first without links, and the links are added separately starting at the lower edge of the annotation tracks so that they do not cover them
LINK_Y0 <- 85   # distance of the link origin from the top of the page (mm); the annotation tracks end at about 83 mm and the map starts at 87 mm
draw_page <- function(pg, pdf = FALSE) {
  assign("RASTER_ON", pdf, envir = globalenv()); on.exit(assign("RASTER_ON", FALSE, envir = globalenv()))
  fg <- if (pdf && !is.null(pg$pdf_fig)) pg$pdf_fig else pg$fig
  f0 <- if (pdf && !is.null(pg$pdf_fig0)) pg$pdf_fig0 else pg$fig0
  if (is.null(f0)) { print(fg); return(pg$draw()) }
  grid::grid.newpage()
  anc <- TaiJiTree:::draw_taijifigure(f0)
  for (l in fg$links) {
    a <- anc[[l$from]]; b <- anc[[l$to]]
    y0 <- grid::deviceLoc(grid::unit(0, "npc"), grid::unit(1, "npc") - grid::unit(LINK_Y0, "mm"), valueOnly = TRUE)$y
    ax <- a$x[l$report$from_tip]
    TaiJiTree:::figure_draw_links(ax, rep(y0, length(ax)), b$x[l$report$to_tip], b$y[l$report$to_tip],
                                  fg$arrange, l$style, TaiJiTree:::figure_link_colors(l))
  }
  if (pdf && length(pg$labs)) draw_clade_labels(pg$labs, anc$tree$x, pg$bar_mm)
  pg$draw()
}
sel <- strsplit(Sys.getenv("PAGES", "a,b,c,c_cohort,d"), ",")[[1]]
fast <- nzchar(Sys.getenv("FAST", ""))
for (k in intersect(names(pages), sel)) {
  pg <- pages[[k]]; Hk <- if (!is.null(pg$H)) pg$H else H
  png(file.path(figd, sprintf("Figure5%s.png", k)), width = W / 25.4, height = Hk / 25.4,
      units = "in", res = 300, type = "cairo", family = FAM, bg = "white")
  draw_page(pg); dev.off()
  if (!fast) {
    cairo_pdf(file.path(figd, sprintf("Figure5%s.pdf", k)), width = W / 25.4, height = Hk / 25.4, family = FAM)
    draw_page(pg, pdf = TRUE); dev.off()
    tiff(file.path(figd, sprintf("Figure5%s.tif", k)), width = W / 25.4, height = Hk / 25.4,
         units = "in", res = 600, type = "cairo", family = FAM, bg = "white", compression = "lzw")
    draw_page(pg); dev.off()
  }
  cat("Figure 5", k, "done\n")
}
# Combine the four pages into a single submission PDF
all_pdf <- file.path(figd, sprintf("Figure5%s.pdf", c("a", "b", "c", "d")))
if (!fast && all(file.exists(all_pdf))) {
  if (nzchar(Sys.which("pdfunite"))) system2("pdfunite", c(all_pdf, file.path(figd, "Figure5.pdf")))
  else if (requireNamespace("qpdf", quietly = TRUE)) qpdf::pdf_combine(all_pdf, file.path(figd, "Figure5.pdf"))
}
cat("Figure 5 complete\n")
