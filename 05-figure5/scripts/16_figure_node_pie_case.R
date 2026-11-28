# TaiJiTree case study: phylogeny of 20,881 Acinetobacter baumannii genomes in a fan layout with a 15 degree opening angle
# Features shown: pie charts at arbitrary internal nodes (add_node_pie) at the root of each international clone and at selected subclades, plus an outer bar track of gene counts with a reference axis
suppressMessages({library(ape); library(data.table); library(TaiJiTree); library(png)})
root <- Sys.getenv("PG_ROOT", ".")
base <- file.path(root, "05-figure5"); res <- file.path(base, "data")
figd <- file.path(base, "figures"); dir.create(figd, showWarnings = FALSE, recursive = TRUE)
source(file.path(base, "scripts/lib_style.R"))
PAL_CLONE["Unassigned"] <- "#9ECAE1"   # unassigned clone: light blue
PAL_CARB["None"] <- "#C9DEDA"         # carbapenemase category None
BAR_COL <- "#A1D4BB"                   # bar colour

ROT <- as.numeric(Sys.getenv("ROT", "275"))
tr <- read.tree(file.path(res, "Abaumannii_tree.nwk"))
ab <- fread(file.path(res, "harmonised_Abaumannii.tsv"), na.strings = "NA")
ab[, carb := fifelse(is.na(carbapenemase), "None", carbapenemase)]
ab[, Clone := fifelse(is.na(clone), "Unassigned", clone)]
stopifnot(all(tr$tip.label %in% ab$tip)); ab <- ab[match(tr$tip.label, tip)]
n <- Ntip(tr); pp <- prop.part(tr)
child_key <- function(nd) {
  ch <- tr$edge[tr$edge[, 1] == nd, 2]
  paste(vapply(ch[1:2], function(k) if (k <= n) tr$tip.label[k] else tr$tip.label[pp[[k - n]][1]], ""), collapse = ",")
}

# (1) Root node of each international clone: the carbapenemase composition of the isolates of that clone; clones that are not monophyletic (IC7) are skipped
ics <- setdiff(names(PAL_CLONE), c("Unassigned", "Other"))
roots <- rbindlist(lapply(ics, function(ic) {
  idx <- which(ab$Clone == ic); nd <- getMRCA(tr, tr$tip.label[idx]); sz <- length(pp[[nd - n]])
  if (length(idx) / sz < 0.75) { message("skip ", ic, " (not monophyletic, purity=", round(length(idx) / sz, 2), ")"); return(NULL) }
  data.table(node = nd, lab = ic, n_tips = length(idx), idx = list(idx))
}))
# (2) Selected subclades (ape node numbers, taken from the outermost node of each subclade in a node by node scan)
subs <- data.table(node = c(26965, 30879, 32337, 35042, 34926), lab = c("1", "2", "3", "4", "5"),
                   desc = c("IC2 OXA-24/40 subclade", "IC2 multi-enzyme subclade", "IC1 multi-enzyme subclade",
                            "IC9 NDM subclade", "Unassigned OXA-58 subclade"))
subs[, `:=`(n_tips = lengths(lapply(node, function(x) pp[[x - n]])), idx = lapply(node, function(x) pp[[x - n]]))]
sel <- rbind(roots[, .(node, lab, n_tips, idx)], subs[, .(node, lab, n_tips, idx)])
stopifnot(!anyDuplicated(sel$node))

pie_long <- rbindlist(lapply(seq_len(nrow(sel)), function(i) {
  cnt <- ab[sel$idx[[i]], .N, by = carb]
  data.table(lab = sel$lab[i], n_tips = sel$n_tips[i], tips = child_key(sel$node[i]),
             Carbapenemase = factor(cnt$carb, levels = names(PAL_CARB)), n = cnt$N)
}))

tr$node.label <- rep("", Nnode(tr)); tr$node.label[sel$node - n] <- sel$lab
df <- as.data.frame(ab[, .(ID = tip, Clone = factor(Clone, levels = names(PAL_CLONE)),
                           Carbapenemase = factor(carb, levels = names(PAL_CARB)), Genes = acquired_gene_n)])
# Layered output: the branches and the first ring (Clone) are rasterized (ras) and the remaining layers stay vector (vec).
# Both layers use the same tree and the same track widths and gaps, and only set the layers handled by the other pass to fully transparent, so the coordinates align pixel by pixel.
TR <- "#FFFFFF00"
mk <- function(layer = c("ras", "vec")) {
  layer <- match.arg(layer); ras <- layer == "ras"
  pal_clone <- if (ras) PAL_CLONE else setNames(rep(TR, length(PAL_CLONE)), names(PAL_CLONE))
  pal_carb  <- PAL_CARB
  q <- taijitree(tr, branch.length = "none", width = 175, height = 175, verbose = FALSE) |>
    add_extra_data(df, tree_by = "label", data_by = "ID", quiet = TRUE) |>
    adjust_font(family = FAM) |>
    add_fan_tree(open_angle = 15, color = "Clone", palette = pal_clone, linewidth = 0.15, show_all_tip = TRUE,
                 internal_dominant_color = TRUE) |>
    add_extra_tile(columns = "Clone", palette = PAL_CLONE, width = 0.05, gap = 0.01, show_colnames = FALSE, na_color = NA_GREY, alpha = if (ras) 1 else 0, legend = FALSE) |>
    add_extra_tile(columns = "Carbapenemase", palette = pal_carb, width = 0.05, gap = 0.01, show_colnames = FALSE, na_color = NA_GREY, alpha = if (ras) 0 else 1, legend = FALSE) |>
    identity()
  q <- if (ras) add_extra_absolute_bar(q, value = Genes, color = "#A1D4BB", width = 0.12, gap = 0.01, limits = c(0, 36), alpha = 0, axis = TRUE, legend = FALSE) else
    add_extra_absolute_bar(q, value = Genes, color = "#A1D4BB", width = 0.12, gap = 0.01, limits = c(0, 36), axis = TRUE, legend = FALSE)
  # The layer structure is identical in both passes, because the package fits the canvas to the complete content; alpha alone hides the layers handled by the other pass
  q <- q |>
    add_node_pie(as.data.frame(pie_long), tips = "tips", category = Carbapenemase, value = n,
                 size_by = n_tips, size_range = c(5, 11), palette = PAL_CARB, border_color = if (ras) NA else "white", linewidth = 0.25,
                 alpha = if (ras) 0 else 1, legend = FALSE) |>
    add_node_labels(fontsize = 6, hjust = 0.5, vjust = -3.2, color = "black", alpha = if (ras) 0 else 1)
  q |> adjust_tree_rotation(angle = ROT) |> adjust_legend_position("none")
}
# Raster pass: rendered to a transparent PNG at 600 dpi and placed into the tree viewport as a bitmap; the vector pass is drawn on top
png_tmp <- tempfile(fileext = ".png")
grDevices::png(png_tmp, width = 200, height = 200, units = "mm", res = 600, type = "cairo", family = FAM, bg = "transparent")
print(mk("ras"))
invisible(grDevices::dev.off())
img <- png::readPNG(png_tmp); unlink(png_tmp)
# The raster pass also contains the reference axis, so that the automatic layout matches in both passes; the area holding the axis (above the opening when ROT = 275) is erased to transparent so that only the vector axis remains
if (ROT == 275) {
  mm2px <- function(v) round(v / 25.4 * 600)
  rr <- mm2px(22):mm2px(40.5); cc <- mm2px(92):mm2px(104)
  img[rr, cc, ] <- 0
}

cairo_pdf(file.path(figd, "Figure_node_pie_carbapenemase.pdf"), width = 265 / 25.4, height = 200 / 25.4, family = FAM)
grid::pushViewport(grid::viewport(x = 0, width = grid::unit(200, "mm"), just = "left"))
grid::grid.raster(img, x = 0, y = 0, width = grid::unit(1, "npc"), height = grid::unit(1, "npc"), just = c("left", "bottom"), interpolate = FALSE)
print(mk("vec"), newpage = FALSE)
grid::popViewport()
leg <- function(title, labs, cols, x, y) {
  grid::grid.text(title, x = grid::unit(x, "mm"), y = grid::unit(200 - y, "mm"), just = c("left", "top"), gp = grid::gpar(fontfamily = FAM, fontsize = 7, fontface = "bold"))
  for (i in seq_along(labs)) {
    yy <- 200 - y - 4.5 - (i - 1) * 4
    if (!is.na(cols[i])) grid::grid.rect(grid::unit(x, "mm"), grid::unit(yy, "mm"), grid::unit(3, "mm"), grid::unit(3, "mm"), just = c("left", "center"), gp = grid::gpar(fill = cols[i], col = NA))
    grid::grid.text(labs[i], x = grid::unit(x + if (is.na(cols[i])) 0 else 4.5, "mm"), y = grid::unit(yy, "mm"), just = c("left", "center"), gp = grid::gpar(fontfamily = FAM, fontsize = 6))
  }
}
cl <- names(PAL_CLONE)[names(PAL_CLONE) != "Other"]
y2 <- 5 + 4.5 + 4 * length(cl) + 4
y3 <- y2 + 4.5 + 4 * length(PAL_CARB) + 4
leg("Clone (branches, inner ring)", cl, unname(PAL_CLONE[cl]), 208, 5)
leg("Carbapenemase (middle ring, pies)", names(PAL_CARB), unname(PAL_CARB), 208, y2)
leg("Pie nodes", c("IC1-IC11: clone root (IC7 omitted, not monophyletic)",
                   paste0(subs$lab, "  ", subs$desc, " (n = ", subs$n_tips, ")")), rep(NA, 1 + nrow(subs)), 208, y3)
leg("Outer bars: acquired genes (0-36)", character(0), character(0), 208, y3 + 4.5 + 4 * 6 + 4)
grid::grid.rect(grid::unit(208, "mm"), grid::unit(200 - (y3 + 4.5 + 4 * 6 + 4 + 8), "mm"), grid::unit(3, "mm"), grid::unit(3, "mm"), just = c("left", "center"), gp = grid::gpar(fill = BAR_COL, col = NA))
invisible(dev.off())
cat("done\n")
