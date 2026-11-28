library(ape)
library(tibble)
library(dplyr)
library(taijitree)
#* generate the simulated data
#* ===== Output directory =====
args_all <- commandArgs(trailingOnly = FALSE)
file_arg <- sub("^--file=", "", args_all[grepl("^--file=", args_all)])
out_dir <- if (length(file_arg) == 1) dirname(normalizePath(file_arg)) else getwd()
data_dir <- file.path(out_dir, "data")
dir.create(data_dir, showWarnings = FALSE)
set.seed(2026)

# Graft clades onto a backbone tree so that every clade is monophyletic; the Newick file is read back with taijiread_tree() so that node numbering matches the plotting script
make_tree <- function(sizes, prefix, backbone_height, sub_height) {
  backbone <- rcoal(length(sizes))
  backbone$tip.label <- paste0(prefix, seq_along(sizes))
  backbone$edge.length <- backbone$edge.length * backbone_height / max(node.depth.edgelength(backbone))
  tree <- backbone
  for (k in seq_along(sizes)) {
    sub_tree <- rcoal(sizes[k])
    sub_tree$tip.label <- sprintf("%s%d_%03d", prefix, k, seq_len(sizes[k]))
    sub_tree$edge.length <- sub_tree$edge.length * sub_height / max(node.depth.edgelength(sub_tree))
    tree <- bind.tree(tree, sub_tree, where = which(tree$tip.label == paste0(prefix, k)))
  }
  tree
}

#* ===== Panel A: 40 tips in 5 clades =====
tree_a <- make_tree(rep(8, 5), "", 0.7, 0.3)
tip_idx <- strsplit(tree_a$tip.label, "_")
tree_a$tip.label <- vapply(tip_idx, function(x) sprintf("%s%d", LETTERS[as.integer(x[1])], as.integer(x[2])), "")
ape::write.tree(tree_a, file.path(data_dir, "tree_A.nwk"))
tree_a <- taijiread_tree(file.path(data_dir, "tree_A.nwk"))

clade_a <- paste("Clade", substr(tree_a$tip.label, 1, 1))
df_tip_a <- tibble(label = tree_a$tip.label, Clade = clade_a,
                   Trait = rnorm(Ntip(tree_a), mean = match(substr(tree_a$tip.label, 1, 1), LETTERS), sd = 0.6))
df_node_a <- tibble(node = getMRCA(tree_a, tree_a$tip.label[clade_a == "Clade C"]), Clade = "Clade C")
knitr::kable(head(df_tip_a))
write.csv(df_tip_a, file.path(data_dir, "tips_A.csv"), row.names = FALSE)
write.csv(df_node_a, file.path(data_dir, "nodes_A.csv"), row.names = FALSE)

#* ===== Panel B: 500 tips in 6 clades =====
sub_sizes <- c(84, 84, 83, 83, 83, 83)
n_lin <- length(sub_sizes)
tree_b <- make_tree(sub_sizes, "S", 0.6, 0.4)
ape::write.tree(tree_b, file.path(data_dir, "tree_B.nwk"))
tree_b <- taijiread_tree(file.path(data_dir, "tree_B.nwk"))
tips_b <- tree_b$tip.label
n_tip_b <- Ntip(tree_b)
n_all_b <- n_tip_b + Nnode(tree_b)
sub_id <- as.integer(substr(tips_b, 2, 2))

# Simulated tip level variables
types <- paste("Type", 1:4)
type_pref <- matrix(0.1, n_lin, 4)
type_pref[cbind(1:n_lin, c(1, 2, 3, 4, 1, 3))] <- 0.7
tip_type <- vapply(sub_id, function(k) sample(types, 1, prob = type_pref[k, ]), "")
env_grad <- as.numeric(scale(sub_id + rnorm(n_tip_b, 0, 0.9)))
group_names <- paste("Group", 1:5)
df_tip_b <- tibble(label = tips_b,
                   Lineage = paste("Lineage", sub_id),
                   Type = tip_type,
                   `Cat 1` = paste("Class", c(1, 2, 1, 2, 3, 3)[sub_id]),
                   `Cat 2` = vapply(sub_id, function(k) sample(group_names, 1, prob = dnorm(1:5, k * 5 / 6 + 0.3, 1)), ""),
                   V1 = rnorm(n_tip_b, env_grad * 0.8, 0.5),
                   V2 = rnorm(n_tip_b, env_grad * 1.2, 0.6),
                   V3 = rnorm(n_tip_b, -env_grad * 1.0, 0.6),
                   V4 = rnorm(n_tip_b, env_grad * 0.4, 0.8),
                   bar_value = round(pmax(0.1, 0.8 - 0.07 * sub_id + rnorm(n_tip_b, 0, 0.08)), 3),
                   point_value = env_grad,
                   line_value = round(7 + 0.6 * sin(seq_len(n_tip_b) / 15) + rnorm(n_tip_b, 0, 0.12), 2))
knitr::kable(head(df_tip_b))

# Long tables of replicate measurements and compositional proportions
df_box <- bind_rows(lapply(seq_len(n_tip_b), function(j) {
  tibble(sample_id = tips_b[j], box_value = rnorm(5, 1 + 0.25 * df_tip_b$V1[j], 0.18))
})) |> group_by(sample_id) |> mutate(`Box value` = median(box_value)) |> ungroup()
df_violin <- bind_rows(lapply(seq_len(n_tip_b), function(j) {
  tibble(sample_id = tips_b[j], violin_value = rnorm(20, 2 - 0.3 * df_tip_b$V2[j], 0.35 + 0.05 * sub_id[j]))
})) |> group_by(sample_id) |> mutate(`Violin value` = mean(violin_value)) |> ungroup()
df_comp <- bind_rows(lapply(seq_len(n_tip_b), function(j) {
  w <- rgamma(3, shape = c(2, 1.5, 1) + (sub_id[j] %% 3 == 0:2) * 4)
  tibble(sample_id = tips_b[j], Composition = paste("Component", 1:3), prop = w / sum(w))
}))

# Internal nodes: composition of the descendant tips, shown as pie charts
depth_b <- node.depth.edgelength(tree_b)
parts_b <- prop.part(tree_b)
n_desc <- lengths(parts_b)
df_pie <- bind_rows(lapply(seq_along(parts_b), function(j) {
  tab <- table(factor(tip_type[parts_b[[j]]], types))
  as_tibble(c(list(node = n_tip_b + j, n_tips = n_desc[j]), setNames(as.list(as.integer(tab) / sum(tab) * 100), types)))
})) |> filter(n_tips >= 14, n_tips <= 40)
used_tips <- integer(0)
keep_pie <- logical(nrow(df_pie))
for (j in seq_len(nrow(df_pie))) {
  tips_j <- parts_b[[df_pie$node[j] - n_tip_b]]
  if (!any(tips_j %in% used_tips) && sum(keep_pie) < 12) {
    keep_pie[j] <- TRUE
    used_tips <- c(used_tips, tips_j)
  }
}
df_pie <- df_pie[keep_pie, ] |> select(-n_tips)

# Node table: support values, intervals, branch length labels, clade root nodes and their colours
internal_b <- (n_tip_b + 1):n_all_b
range_nodes <- setdiff(internal_b[n_desc >= 45 & internal_b != n_tip_b + 1], df_pie$node)
half <- runif(length(range_nodes), 0.03, 0.07)
mrca_b <- vapply(1:n_lin, function(k) getMRCA(tree_b, tips_b[sub_id == k]), 0L)
df_node_b <- tibble(node = internal_b, `Node value` = round(runif(Nnode(tree_b), 0.55, 1), 2),
                    range_lower = NA_real_, range_upper = NA_real_, bl_label = NA_character_,
                    lineage = NA_character_, lineage_label = NA_character_, lineage_color = NA_character_)
idx <- match(range_nodes, df_node_b$node)
df_node_b$range_lower[idx] <- depth_b[range_nodes] - half
df_node_b$range_upper[idx] <- depth_b[range_nodes] + half
df_node_b$bl_label[idx] <- sprintf("%.2f", tree_b$edge.length[match(range_nodes, tree_b$edge[, 2])])
idx <- match(mrca_b, df_node_b$node)
df_node_b$lineage[idx] <- paste("Lineage", 1:n_lin)
df_node_b$lineage_label[idx] <- paste0("L", 1:n_lin)
df_node_b$lineage_color[idx] <- taijitree:::lookup_palette("friendly")[1:n_lin]

for (nm in c("tips_B", "nodes_B", "pies_B", "box_B", "violin_B", "composition_B")) {
  tab <- list(tips_B = df_tip_b, nodes_B = df_node_b, pies_B = df_pie, box_B = df_box,
              violin_B = df_violin, composition_B = df_comp)[[nm]]
  write.csv(tab, file.path(data_dir, paste0(nm, ".csv")), row.names = FALSE)
}
