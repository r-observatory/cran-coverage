# Trial: lines run by R's examples, by package. <source> <build> <traces>
for (s in c("config.R", "coverage.R", "base_r.R")) source(file.path("scripts", s))
if (getRversion() < "3.3.0") startsWith <- function(x, prefix) substring(x, 1L, nchar(prefix)) == prefix
a <- commandArgs(TRUE)
figures <- function(what, cov) {
  if (!length(cov)) { cat(what, ": nothing\n"); return(invisible()) }
  t <- covr::tally_coverage(cov, by = "line"); f <- sub(paste0("^", a[1], "/?"), "", t$filename)
  o <- base_r_owner(f); o[is.na(o)] <- "(none)"
  n <- tapply(t$value, o, length); k <- tapply(t$value > 0, o, sum)
  cat(sprintf("FIGURE %s %s %s %d %d %.1f\n", as.character(getRversion()), what, names(n), k, n, 100 * k / n), sep = "")
}
try(figures("code", covr::base_r_code_coverage(file.path(a[3], "examples"), a[1])))
try(figures("compiled", covr::base_r_compiled_coverage(a[2], a[1], cores = 1L)))
