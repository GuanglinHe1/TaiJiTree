library(ggplot2)
library(tidyplots)
library(jsonlite)

#* ===== Measure the code size of each script =====
meta <- fromJSON("tasks/tasks.json")
count_code <- function(f) {
  src <- readLines(f)
  pd <- getParseData(parse(text = src, keep.source = TRUE))
  pd <- pd[pd$terminal & pd$token != "COMMENT", ]
  code <- trimws(sub("\\s+#.*$", "", src))
  code <- code[nzchar(code) & !startsWith(code, "#")]
  c(loc = length(code), chars = sum(nchar(code)), tokens = nrow(pd), calls = sum(pd$token == "SYMBOL_FUNCTION_CALL"))
}
status <- read.csv("run_status.csv")
stopifnot(all(status$ok))
ids <- sprintf("C%03d", 1:100)
tj <- t(sapply(ids, function(i) count_code(sprintf("tasks/%s_taijitree.R", i))))
gg <- t(sapply(ids, function(i) count_code(sprintf("tasks/%s_ggtree.R", i))))
df1 <- data.frame(Row_type = "Task", ID = ids, Category = cut(as.numeric(sapply(meta[ids], `[[`, 2)), c(4, 6, 8, 10, 12), c("5-6 modules", "7-8 modules", "9-10 modules", "11-12 modules")),
                  Task = sapply(meta[ids], function(m) paste0(m[[1]], "; ", m[[2]], " modules: ", m[[3]])),
                  TaiJiTree_LOC = tj[, "loc"], ggtree_LOC = gg[, "loc"],
                  TaiJiTree_Characters = tj[, "chars"], ggtree_Characters = gg[, "chars"],
                  TaiJiTree_Tokens = tj[, "tokens"], ggtree_Tokens = gg[, "tokens"],
                  TaiJiTree_Function_calls = tj[, "calls"], ggtree_Function_calls = gg[, "calls"], row.names = NULL)
red <- function(a, b) 100 * (1 - a / b)
df1$Reduction_LOC <- red(tj[, "loc"], gg[, "loc"])
df1$Reduction_Characters <- red(tj[, "chars"], gg[, "chars"])
df1$Reduction_Tokens <- red(tj[, "tokens"], gg[, "tokens"])
df1$Reduction_Function_calls <- red(tj[, "calls"], gg[, "calls"])
df1$Category <- as.character(df1$Category)
cats <- c("5-6 modules", "7-8 modules", "9-10 modules", "11-12 modules")

#* ===== Summaries by complexity group and overall (median, bootstrap 95% CI, paired Wilcoxon test) =====
set.seed(2026)
boot_ci <- function(x) {
  m <- replicate(10000, median(sample(x, replace = TRUE)))
  quantile(m, c(0.025, 0.975), names = FALSE)
}
metrics <- c("LOC", "Characters", "Tokens", "Function_calls")
summ <- function(d, label, type) {
  out <- data.frame(Row_type = type, ID = label, Category = label, Task = paste(nrow(d), "tasks"))
  for (m in metrics) {
    x <- d[[paste0("Reduction_", m)]]
    ci <- boot_ci(x)
    out[[paste0("Median_reduction_", m)]] <- median(x)
    out[[paste0("CI95_low_", m)]] <- ci[1]
    out[[paste0("CI95_high_", m)]] <- ci[2]
  }
  out$Prop_TaiJiTree_fewer_LOC <- mean(d$TaiJiTree_LOC < d$ggtree_LOC)
  w <- suppressWarnings(wilcox.test(d$TaiJiTree_LOC, d$ggtree_LOC, paired = TRUE, exact = FALSE))
  out$Wilcoxon_V <- unname(w$statistic)
  out$Wilcoxon_p <- w$p.value
  out
}
df2 <- do.call(rbind, c(lapply(cats, function(k) summ(df1[df1$Category == k, ], k, "Category summary")),
                        list(summ(df1, "All tasks", "Overall summary"))))
res <- dplyr::bind_rows(df1, df2)
write.csv(res, "code_conciseness_benchmark.csv", row.names = FALSE, na = "")
print(df2[, c("ID", "Median_reduction_LOC", "CI95_low_LOC", "CI95_high_LOC", "Prop_TaiJiTree_fewer_LOC", "Wilcoxon_p")])

#* ===== Plot with the tidyplots default size and colours =====
lev <- c(cats, "All tasks")
pts <- data.frame(Group = factor(c(df1$Category, rep("All tasks", 100)), lev), Reduction_LOC = rep(df1$Reduction_LOC, 2))
sm <- df2[, c("ID", "Median_reduction_LOC", "CI95_low_LOC", "CI95_high_LOC")]
sm$Group <- factor(sm$ID, lev)
ov <- df2[df2$ID == "All tasks", ]
lab <- sprintf("All tasks: median %.1f%% (95%% CI %.1f to %.1f%%)\nTaiJiTree shorter in %d/100 tasks; Wilcoxon P = %.1e",
               ov$Median_reduction_LOC, ov$CI95_low_LOC, ov$CI95_high_LOC, sum(df1$TaiJiTree_LOC < df1$ggtree_LOC), ov$Wilcoxon_p)
p <- tidyplot(pts, x = Group, y = Reduction_LOC, color = Group) |>
  add_reference_lines(y = 0) |>
  add_boxplot(show_outliers = FALSE) |>
  add_data_points_jitter() |>
  add_caption(lab) |>
  adjust_x_axis(title = NULL, rotate_labels = 90) |>
  adjust_y_axis_title("Reduction in lines of code (%)") |>
  adjust_title("TaiJiTree vs ggtree + ggtreeExtra") |>
  adjust_font(family = "Arial") |>
  remove_legend()
arial <- grDevices::Type1Font("Arial", file.path("../02-figure3-layouts-annotations/font", c("Arial.afm", "Arial-Bold.afm", "Arial-Italic.afm", "Arial-BoldItalic.afm")))
grDevices::pdfFonts(Arial = arial)
grDevices::pdf("code_conciseness_benchmark.pdf", width = 204 / 72, height = 275 / 72, family = "Arial", useDingbats = FALSE)
print(p)
dev.off()
writeLines(c(R.version.string, paste(c("taijitree", "ggtree", "ggtreeExtra", "ggplot2", "treeio", "ggnewscale", "dplyr", "tidyr"),
  sapply(c("taijitree", "ggtree", "ggtreeExtra", "ggplot2", "treeio", "ggnewscale", "dplyr", "tidyr"), function(x) as.character(packageVersion(x))))), "versions.txt")
