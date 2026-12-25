# Trial: why R 3.0 counts nothing. Are the counting calls in the code, and do they count when made by hand?
{
  say <- function(...) cat("SAVE", ..., "\n")
  lib <- file.path(Sys.getenv("BUILD"), "library")
  counters <- try(readRDS(file.path(lib, "base", "R", "covr_counters.rds")))
  say("counters:", length(counters)); print(utils::head(names(as.list(counters)), 3))
  .covr$call(.covr$count, "a:1:1"); say("by hand:", length(.Call(.covr$take, TRUE)))
  for (f in c("stats::median.default", "tools::file_ext", "base::sapply")) {
    text <- deparse(eval(parse(text = sub("::", ":::", f))))
    say(f, "lines with .covr:", sum(grepl(".covr", text, fixed = TRUE))); cat(paste("SAVE |", utils::head(text, 6)), sep = "\n")
  }
  for (p in c("base", "stats", "tools", "methods")) {
    say("loader", p, ":", sum(grepl("covr", readLines(file.path(lib, p, "R", p)), fixed = TRUE)), "lines with covr")
    e <- new.env(); lazyLoad(file.path(lib, p, "R", p), e); f <- mget(ls(e, all.names = TRUE), envir = e)
    f <- f[sapply(f, is.function) & !sapply(f, is.primitive)]
    refs <- lapply(f, attr, "srcref"); has <- !sapply(refs, is.null)
    say(" installed functions", length(f), "with srcref", sum(has), " bodies with srcref", sum(!sapply(lapply(f, function(x) attr(body(x), "srcref")), is.null)))
    if (any(has)) { s <- attr(refs[has][[1L]], "srcfile"); say(" srcfile", class(s), ":", ls(s)); say(" parse data rows:", NROW(utils::getParseData(refs[has][[1L]]))) }
    g <- new.env(); lazyLoad(file.path(lib, p, "R", paste0(p, ".covr")), g); g <- mget(ls(g, all.names = TRUE), envir = g)
    g <- g[sapply(g, is.function) & !sapply(g, is.primitive)]
    say(" instrumented functions with a counting call:", sum(sapply(g, function(x) ".covr" %in% all.names(body(x)))))
  }
  quit(status = 0)
}
