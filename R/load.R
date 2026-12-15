# Source once from the repository root, in RStudio or Rscript.
local({
  source_files <- Filter(Negate(is.null), lapply(sys.frames(), function(frame) frame$ofile))
  source_file <- if (length(source_files)) tail(source_files, 1)[[1]] else NULL
  root <- if (is.null(source_file)) normalizePath(".", winslash = "/") else
    dirname(dirname(normalizePath(source_file, winslash = "/")))
  options(wrapped.root = root)
  for (name in c("preprocess", "checks", "stats", "interactive", "assets", "poster", "run_wrapped")) {
    source(file.path(root, "R", paste0(name, ".R")), local = parent.env(environment()), encoding = "UTF-8")
  }
})
