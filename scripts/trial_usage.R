# Trial: what covr asks of this R that it doesn't have, by covr's own code: functions and arguments.
ns <- asNamespace("covr"); found <- character()
note <- function(x) found <<- c(found, x)
for (n in ls(ns, all.names = TRUE)) if (is.function(ns[[n]])) try(codetools::checkUsage(ns[[n]], n, report = note, all = FALSE), silent = TRUE)
found <- grep("no visible global function|unused argument|possible error|not found", found, value = TRUE)
cat(sprintf("USAGE %s: %s", as.character(getRversion()), sub("\n$", "", found)), sep = "\n")
