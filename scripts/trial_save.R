# Trial: why a process of R 3.0 saves no counts. covr's own save function, with its handlers made to speak.
{
  cat("SAVE names:", names(.covr), "\n")
  for (n in setdiff(names(.covr), c("save", "call"))) cat("SAVE", n, class(.covr[[n]]), typeof(.covr[[n]]), "\n")
  x <- stats::median(c(1, 5, 9)); y <- tools::file_ext("a.txt")
  counts <- tryCatch(.Call(.covr$take, TRUE), error = function(e) { cat("SAVE take:", conditionMessage(e), "\n"); NULL })
  cat("SAVE counts:", class(counts), length(counts), "\n")
  x <- stats::median(c(1, 5, 9))
  text <- deparse(.covr$save)
  text <- gsub("(e) NULL", "(e) cat(\"SAVE error:\", conditionMessage(e), \"\\n\")", text, fixed = TRUE)
  text <- gsub("(w) NULL", "(w) cat(\"SAVE warning:\", conditionMessage(w), \"\\n\")", text, fixed = TRUE)
  cat(paste("SAVE |", text), sep = "\n")
  Sys.setenv(COVR_TRACE_DIR = file.path(Sys.getenv("TRACES"), "debug"))
  f <- eval(parse(text = text), .BaseNamespaceEnv); try(f())
  cat("SAVE files:", list.files(file.path(Sys.getenv("TRACES"), "debug"), all.files = TRUE), "\n")
  quit(status = 0)
}
