# Run the task scripts one by one and record the preview figures and the run status
dir.create("figs", showWarnings = FALSE)
ids <- sprintf("C%03d", 1:100)
res <- list()
for (id in ids) for (pk in c("taijitree", "ggtree")) {
  env <- new.env()
  sys.source("prelude.R", envir = env)
  t0 <- Sys.time()
  err <- tryCatch({
    suppressWarnings(suppressMessages(sys.source(sprintf("tasks/%s_%s.R", id, pk), envir = env)))
    g <- if (inherits(env$p, "taijitree")) env$p$plot else env$p
    ragg::agg_png(sprintf("figs/%s_%s.png", id, pk), width = 120, height = 100, units = "mm", res = 100)
    suppressWarnings(print(g)); dev.off()
    ""
  }, error = function(e) conditionMessage(e))
  res[[length(res) + 1]] <- data.frame(task = id, package = pk, ok = err == "", seconds = round(as.numeric(Sys.time() - t0, units = "secs"), 1), error = err)
  cat(id, pk, res[[length(res)]]$ok, res[[length(res)]]$seconds, err, "\n")
}
write.csv(do.call(rbind, res), "run_status.csv", row.names = FALSE)
