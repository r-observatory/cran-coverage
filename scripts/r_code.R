# A trial: the coverage of the R code of R before 3.0.0, where covr can't be installed. Today's R reads the old source
# text, covr's own code says which expressions get a counter, and each of them gets one in that text, in its own line:
#   x  becomes  .COUNT(17); x  between braces, and  {.COUNT(17); x}  elsewhere.
# .COUNT is a primitive that is put into the C code of that R (scripts/r_code_counter.c). R is then built from this text
# and runs its examples and its tests, and covr's own code turns the counts into lines. See scripts/r_code.sh.
#
# covr 4.1.0 is needed, and some functions of it that it doesn't export.

# Functions that covr leaves out of R 3.0.0 by their names, since R's own tests look at their code: base_r_exclusions()
# as it is in that release.
R_CODE_LEFT_OUT <- list(
  base = c("simplify2array", "atan2", "besselY", "beta", "choose", "drop", "inherits", "is.vector", "lbeta", "lchoose", "nchar",
           "polyroot", "typeof", "vector", "which.max", "which.min", "is.loaded", "identical"),
  methods = "rematchDefinition", stats = "pbinom")
# Calls that make a method or a generic function of the functions they are given.
R_CODE_SETTERS <- c("setMethod", "setReplaceMethod", "setGeneric", "setGroupGeneric", "setAs")
# The lists of functions in methods that become the methods of every reference class.
R_CODE_METHOD_LISTS <- c(".envRefMethods", ".GeneratorMethods")
# Folders below src/library that are no package with R code of its own.
R_CODE_NO_PACKAGE <- c("profile", "Recommended", "translations", "datasets")

#' The text of a file as it is, each byte one character.
r_code_read <- function(path) {
  text <- readChar(path, file.size(path), useBytes = TRUE)
  Encoding(text) <- "latin1"
  text
}
#' The lines of a text, and with an empty one at the end when the text ends with a line break.
r_code_split <- function(text) {
  lines <- strsplit(paste0(text, "."), "\n", fixed = TRUE, useBytes = TRUE)[[1]]
  n <- length(lines)
  lines[n] <- substr(lines[n], 1L, nchar(lines[n], "bytes") - 1L)
  lines
}

#' `text` as today's parser takes it, with every byte where it was: no byte outside ASCII, and nothing in a text in
#' quotes that it could refuse. Tabs stay, as they matter to covr. R before 1.8.0 assigns by an underscore. That becomes `<-`, and `added` has for each line
#' where a byte was added so.
r_code_clean <- function(text, release) {
  Encoding(text) <- "bytes"
  text <- gsub("[\\x80-\\xff]", "x", text, perl = TRUE, useBytes = TRUE)
  text <- gsub("[\r\f]", " ", text, useBytes = TRUE)
  tokens <- gregexpr("(?s)\"(?:[^\"\\\\]++|\\\\.)*+\"|'(?:[^'\\\\]++|\\\\.)*+'|`(?:[^`\\\\]++|\\\\.)*+`|#[^\n]*+|_", text, perl = TRUE, useBytes = TRUE)
  found <- regmatches(text, tokens)[[1]]
  quoted <- grepl("^[\"']", found)
  found[quoted] <- gsub("\\\\[^\n]", "..", found[quoted], perl = TRUE)
  found[quoted] <- gsub("\\", ".", found[quoted], fixed = TRUE)
  found[startsWith(found, "#")] <- gsub("_", ".", found[startsWith(found, "#")], fixed = TRUE)
  assigns <- numeric_version(sub("-.*$", "", release)) < "1.8.0"
  if (assigns) found[found == "_"] <- "\001"
  if (length(found)) regmatches(text, tokens) <- list(found)
  lines <- r_code_split(text)
  added <- lapply(gregexpr("\001", lines, fixed = TRUE), function(at) if (at[1] < 0) integer() else as.integer(at) + seq_along(at))
  list(lines = gsub("\001", "<-", lines, fixed = TRUE), added = added)
}

#' `text` read by today's parser: `exprs`, and `lines` and `added` as r_code_clean() gives them. Old R took `0 <= x <= n`,
#' which has been an error since. The second comparison becomes a sum of the same length: only the places matter here.
r_code_parse <- function(text, file, release, keep.source = TRUE) {
  clean <- r_code_clean(text, release)
  repeat {
    exprs <- tryCatch(parse(text = clean$lines, srcfile = if (keep.source) srcfilecopy(file, clean$lines), keep.source = keep.source), error = conditionMessage)
    if (!is.character(exprs)) return(c(list(exprs = exprs), clean))
    at <- regmatches(exprs, regexec("(^|:)([0-9]+):([0-9]+): unexpected '(<=|>=|==|!=|<|>)'", exprs))[[1]][-(1:2)]
    line <- as.integer(at[1])
    from <- as.integer(at[2])
    if (!length(at) || substr(clean$lines[line], from, from + nchar(at[3]) - 1L) != at[3]) {
      stop(file, " of R ", release, " can't be read: ", exprs, call. = FALSE)
    }
    substr(clean$lines[line], from, from + nchar(at[3]) - 1L) <- formatC("+", width = -nchar(at[3]))
  }
}

#' The functions that are the value of the expression `e`, as calls of `function`: R makes some by local(), structure(),
#' selfStart() or a choice between two systems.
r_code_value <- function(e) {
  if (!is.call(e)) return(list())
  if (identical(e[[1]], as.name("function"))) return(list(e))
  head <- if (is.name(e[[1]])) as.character(e[[1]]) else ""
  args <- as.list(e)[-1]
  if (head == "if") return(unlist(lapply(r_code_branches(e), r_code_value), FALSE))
  if (head == "{" && length(args)) return(r_code_value(args[[length(args)]]))
  if (head %in% c("(", "structure", "selfStart") && length(args)) return(r_code_value(args[[1]]))
  if (head == "local" && length(args) && is.call(args[[1]]) && identical(args[[1]][[1]], as.name("{"))) {
    block <- as.list(args[[1]])[-1]
    last <- if (length(block)) block[[length(block)]]
    if (!is.name(last)) return(r_code_value(last))
    made <- Filter(function(d) !is.null(d) && as.character(last) %in% d$names, lapply(block, covr:::function_definition))
    return(lapply(utils::tail(made, 1L), `[[`, "fun"))
  }
  list()
}
#' What an `if` can do here: both of its branches, but only one of them where it asks for the system. These releases are
#' built on Linux.
r_code_branches <- function(e) {
  asked <- paste(deparse(e[[2]]), collapse = " ")
  branches <- as.list(e)[-(1:2)]
  if (grepl("^(F|FALSE)$|OS.type == \"windows\"|GUI == \"AQUA\"", asked)) return(branches[-1])
  if (grepl("OS.type (!= \"windows\"|== \"unix\")|R.version[$]os.* != \"darwin\"", asked)) return(branches[1])
  branches
}

#' The functions that covr counts of a top-level expression `e` of `package`: `names`, which tell one from another, and
#' `fun`, a call of `function`. Of base covr takes those that are given a name by themselves.
r_code_traced <- function(e, package) {
  d <- covr:::function_definition(e)
  if (!is.null(d)) return(c(list(d), if (package == "methods") r_code_set_inside(d$fun)))
  if (package == "base" || !is.call(e) || !is.name(e[[1]])) return(list())
  head <- as.character(e[[1]])
  each <- function(exprs) unlist(lapply(exprs, r_code_traced, package), FALSE)
  if (head %in% c("{", "(")) return(each(as.list(e)[-1]))
  if (head == "if") return(each(r_code_branches(e)))
  if (head %in% R_CODE_SETTERS) return(r_code_set(e))
  if (head %in% c("<-", "=") && length(e) == 3L && (is.name(e[[2]]) || is.character(e[[2]]))) {
    name <- as.character(e[[2]])
    funs <- if (package == "methods" && name %in% R_CODE_METHOD_LISTS) Filter(length, lapply(as.list(e[[3]])[-1], function(x) r_code_value(x))) else
      list(r_code_value(e[[3]]))
    funs <- unlist(funs, FALSE)
    return(lapply(seq_along(funs), function(i) list(names = if (length(funs) == 1L) name else paste(name, i), fun = funs[[i]])))
  }
  list()
}
r_code_set <- function(e) {
  args <- as.list(e)[-1]
  is_fun <- vapply(args, function(a) is.call(a) && identical(a[[1]], as.name("function")), NA)
  what <- paste(c(as.character(e[[1]]), vapply(args[!is_fun], function(a) paste(deparse(a), collapse = " "), "")), collapse = " ")
  lapply(args[is_fun], function(f) list(names = what, fun = f))
}
#' The methods and generic functions that are set inside a function of methods, as it does when it is built.
r_code_set_inside <- function(e) {
  if (!is.call(e) && !is.pairlist(e)) return(list())
  own <- if (is.call(e) && is.name(e[[1]]) && as.character(e[[1]]) %in% R_CODE_SETTERS) r_code_set(e)
  inside <- lapply(seq_along(e), function(i) if (is.call(e[[i]])) r_code_set_inside(e[[i]]))
  c(own, unlist(inside, FALSE))
}

#' covr's counters for the functions `traced`: each one's place in the file as covr has it (a line and a byte for the first
#' and the last), the columns of the two, and which function it is in. Where covr takes a place from the parse data, its
#' bytes are columns too, and differ from the real ones after a tab.
r_code_covr <- function(traced) {
  the <- get("the", asNamespace("covr"))
  was <- list(the$count_routine, the$count_call, the$trace_formals)
  on.exit({
    the$count_routine <- was[[1]]; the$count_call <- was[[2]]; the$trace_formals <- was[[3]]
    covr:::clear_counters()
    covr:::clean_parse_data()
  })
  # As covr::instrument_base_r() sets them.
  the$count_routine <- quote(.covr$count)
  the$count_call <- quote(.covr$call)
  the$trace_formals <- FALSE
  covr:::clear_counters()
  found <- lapply(seq_along(traced), function(i) {
    fun <- eval(traced[[i]]$fun, baseenv())
    own <- as.integer(attr(fun, "srcref"))[1:4]
    before <- ls(covr:::.counters, all.names = TRUE)
    covr:::trace_calls(fun, traced[[i]]$names[1])
    new <- mget(setdiff(ls(covr:::.counters, all.names = TRUE), before), envir = covr:::.counters)
    at <- vapply(new, function(x) as.integer(x$srcref)[1:6], integer(6))
    if (!length(new)) return()
    data.frame(first_line = at[1, ], first_byte = at[2, ], last_line = at[3, ], last_byte = at[4, ], first_col = at[5, ], last_col = at[6, ], functions = traced[[i]]$names[1],
               definition = i, whole = colSums(at[1:4, , drop = FALSE] == own) == 4L, row.names = NULL, stringsAsFactors = FALSE)
  })
  do.call(rbind, found)
}

#' The bytes of `lines` at which the columns `col` of R's parser are, which counts a tab up to the next multiple of 8.
r_code_byte <- function(lines, col) {
  unname(mapply(function(line, col) {
    bytes <- charToRaw(line)
    if (!any(bytes == 9L)) return(col)
    at <- Reduce(function(was, tab) if (tab) (was %/% 8L + 1L) * 8L else was + 1L, bytes == 9L, 0L, accumulate = TRUE)[-1]
    match(col, at)
  }, lines, col))
}

#' The counters of one file of `package`, in the order of the text: covr's places, what each one counts (`place`: a
#' statement between braces, the body of a function without them, or a value elsewhere), and where in the text it has to
#' go. Stops, and names the file, when today's parser can't read it.
r_code_counters <- function(text, file, package, release) {
  clean <- r_code_parse(text, file, release)
  traced <- unlist(lapply(as.list(clean$exprs), r_code_traced, package), FALSE)
  names_of <- lapply(traced, `[[`, "names")
  traced <- traced[!vapply(traced, function(d) covr:::is_fixed_body(d$fun[[3]]), NA) &
                     !vapply(names_of, function(n) any(n %in% R_CODE_LEFT_OUT[[package]]), NA)]
  none <- data.frame(first_line = integer(), first_byte = integer(), last_line = integer(), last_byte = integer(), functions = character(),
                     definition = integer(), place = character(), from_line = integer(), from_byte = integer(), to_line = integer(),
                     to_byte = integer(), brackets = logical(), stringsAsFactors = FALSE)
  defined <- unique(unlist(names_of))
  found <- r_code_covr(traced)
  if (is.null(found)) return(structure(none, defined = defined))

  # Where each expression is, by bytes. covr has read the text with its tabs: it compares bytes with columns to find the
  # parts of an `if` or a loop, and gives them no counter when a tab is before it in the line, in R 3.0.0 as well.
  plain <- gsub("\t", " ", clean$lines, fixed = TRUE)
  nodes <- utils::getParseData(parse(text = plain, srcfile = srcfilecopy(file, plain), keep.source = TRUE), includeText = FALSE)
  nodes <- nodes[nodes$token != "COMMENT", ]
  at <- paste(nodes$line1, nodes$col1, nodes$line2, nodes$col2)
  many <- !nodes$terminal
  in_braces <- nodes$parent %in% nodes$parent[nodes$token == "'{'"]
  part <- function(parent) {
    inside <- which(nodes$parent == nodes$id[parent] & nodes$token %in% c("expr", "expr_or_assign_or_help", "equal_assign"))
    inside[order(nodes$line1[inside], nodes$col1[inside])][length(inside)]
  }
  key <- paste(found$first_line, r_code_byte(clean$lines[found$first_line], found$first_col),
               found$last_line, r_code_byte(clean$lines[found$last_line], found$last_col))
  found$place <- "value"
  node <- integer(nrow(found))
  for (i in seq_len(nrow(found))) {
    same <- which(at == key[i] & many)
    if (!length(same)) stop(package, "'s ", file, " of R ", release, ": no code at ", key[i], call. = FALSE)
    if (found$whole[i]) {
      found$place[i] <- "body"
      node[i] <- part(same[1])
    } else if (nodes$token[same[1]] == "forcond") {
      node[i] <- part(same[1])
    } else {
      node[i] <- same[1]
      if (any(in_braces[same])) found$place[i] <- "statement"
    }
  }
  where <- nodes[node, ]
  # An expression can go on in the next line only because it is in brackets. Between braces it needs its own.
  found$brackets <- vapply(seq_along(node), function(i) {
    if (found$place[i] == "statement" || where$line1[i] == where$line2[i]) return(FALSE)
    lines <- clean$lines[where$line1[i]:where$line2[i]]
    lines[length(lines)] <- substr(lines[length(lines)], 1L, where$col2[i])
    lines[1] <- substring(lines[1], where$col1[i])
    alone <- tryCatch(parse(text = c("{", lines, "}"), keep.source = FALSE), error = function(e) NULL)
    is.null(alone) || length(alone) != 1L || length(alone[[1]]) != 2L
  }, NA)
  # Back to the bytes of the file, where an underscore assigned.
  byte <- function(line, byte) byte - mapply(function(l, b) sum(clean$added[[l]] <= b), line, byte)
  out <- data.frame(first_line = found$first_line, first_byte = byte(found$first_line, found$first_byte), last_line = found$last_line,
                    last_byte = byte(found$last_line, found$last_byte), functions = found$functions, definition = found$definition,
                    place = found$place, from_line = where$line1, from_byte = byte(where$line1, where$col1), to_line = where$line2,
                    to_byte = byte(where$line2, where$col2), brackets = found$brackets, stringsAsFactors = FALSE)
  out <- out[order(out$first_line, out$first_byte, -out$last_line, -out$last_byte), ]
  rownames(out) <- NULL
  structure(out, defined = defined)
}

#' `text` with the calls of its `counters`, whose numbers are `id`, or else begin with 0. No line is added.
r_code_mark <- function(text, counters, id = if (is.null(counters$id)) seq_len(nrow(counters)) - 1L else counters$id) {
  if (!nrow(counters)) return(text)
  Encoding(text) <- "bytes"
  lines <- r_code_split(text)
  n <- nrow(counters)
  alone <- counters$place == "statement"
  open <- sprintf("%s.COUNT(%d); %s", ifelse(alone, "", "{"), id, ifelse(counters$brackets, "(", ""))
  close <- paste0(ifelse(counters$brackets, ")", ""), "}")
  size <- (counters$to_line - counters$from_line) * 1e5 + counters$to_byte - ifelse(counters$to_line == counters$from_line, counters$from_byte, 0)
  # At one place: what ends there first, the inner one before the outer, and then what begins there, the outer one first.
  add <- rbind(data.frame(line = counters$from_line, byte = counters$from_byte, rank = 2, within = -size, tie = seq_len(n), text = open),
               data.frame(line = counters$to_line, byte = counters$to_byte + 1L, rank = 1, within = size, tie = -seq_len(n), text = close)[!alone, ])
  add <- add[order(add$line, add$byte, add$rank, add$within, add$tie), ]
  for (l in unique(add$line)) {
    here <- add[add$line == l, ]
    cuts <- unique(here$byte)
    pieces <- substring(lines[l], c(1L, cuts), c(cuts - 1L, nchar(lines[l], "bytes")))
    between <- vapply(cuts, function(b) paste(here$text[here$byte == b], collapse = ""), "")
    lines[l] <- paste0(pieces, c(between, ""), collapse = "")
  }
  paste(lines, collapse = "\n")
}

#' Stops unless `marked` is the code of `text` and its `counters`, nothing else, as today's parser reads the two.
r_code_check <- function(text, marked, counters, file, release) {
  read <- function(x) r_code_parse(x, file, release, keep.source = FALSE)$exprs
  n_lines <- function(x) length(r_code_split(x))
  place <- counters$place[order(counters$id)]
  brackets <- counters$brackets[order(counters$id)]
  first <- if (nrow(counters)) min(counters$id)
  number <- function(e) if (is.call(e) && identical(e[[1]], as.name(".COUNT"))) e[[2]] - first + 1 else 0
  strip <- function(e) {
    if (!is.call(e)) return(if (is.pairlist(e) && !is.null(e)) as.pairlist(lapply(e, strip)) else e)
    if (identical(e[[1]], as.name("{")) && length(e) > 1L) {
      n <- number(e[[2]])
      if (n && place[n] != "statement") return(strip(if (brackets[n]) e[[3]][[2]] else e[[3]]))
      e <- as.call(as.list(e)[vapply(as.list(e), number, 1) == 0])
    }
    # By [<-, as a branch can be NULL.
    for (i in seq_along(e)) if (is.call(e[[i]]) || is.pairlist(e[[i]])) e[i] <- list(strip(e[[i]]))
    e
  }
  got <- tryCatch(read(marked), error = function(e) stop("with its counters, ", conditionMessage(e), call. = FALSE))
  same <- identical(lapply(as.list(got), strip), as.list(read(text)))
  if (!same || n_lines(text) != n_lines(marked)) stop(file, " of R ", release, " isn't the same code with its counters", call. = FALSE)
}

#' The counters of a package and its files with them: `files` are its texts, by name, in the order in which R reads them,
#' and `first` is the first counter's number. A function that is defined again later isn't counted, as covr takes the
#' package as it is in the end.
r_code_package <- function(files, package, release, first = 0L) {
  found <- Map(function(text, file) r_code_counters(text, file, package, release), files, names(files))
  last <- character()
  for (i in rev(seq_along(found))) {
    x <- found[[i]]
    if (nrow(x)) {
      # Within a file too: the last definition of the name.
      newest <- tapply(x$definition, x$functions, max)
      x <- x[!x$functions %in% last & x$definition == newest[x$functions], ]
    }
    last <- c(last, attr(found[[i]], "defined"))
    found[[i]] <- cbind(package = rep(package, nrow(x)), file = rep(names(files)[i], nrow(x)), x)
  }
  counters <- do.call(rbind, unname(found))
  counters$id <- first + seq_len(nrow(counters)) - 1L
  text <- Map(function(text, file) {
    own <- counters[counters$file == file, ]
    new <- r_code_mark(text, own)
    r_code_check(text, new, own, paste0(package, "'s ", file), release)
    new
  }, files, names(files))
  rownames(counters) <- NULL
  list(counters = counters, text = text)
}

#' The files with R code of each package in R's source, as R's build for Linux joins them: names below the package's folder.
r_code_files <- function(source_dir) {
  library <- file.path(source_dir, "src", "library")
  packages <- setdiff(list.files(library), c(R_CODE_NO_PACKAGE, list.files(library, "[.](in|win)$"), "Makefile"))
  files <- lapply(stats::setNames(nm = packages), function(p) {
    dir <- file.path(library, p)
    here <- function(folder, pattern) {
      found <- sort(list.files(file.path(dir, folder), pattern), method = "radix")
      if (length(found)) file.path(folder, found)
    }
    with_ending <- c(here("R", "[.]R$"), here("R/unix", "[.]R$"))
    if (length(with_ending)) return(with_ending)
    # Up to 0.50-a4 the folder is funs, and up to 0.61.3 its files have no ending. One of them is for each system.
    found <- c(here("funs", "^[a-z]"), here("R", "^[a-z]"))
    found[!grepl("~$|[.](orig|bak)$|/system[.](?!unix$)", found, perl = TRUE)]
  })
  # The second is for an R without Tcl.
  files <- lapply(files, function(f) f[f != "R/unix/zzzstub.R"])
  files[lengths(files) > 0L]
}

#' names.c, R's table of its own functions, with the code of the counter and its entry in the table.
r_code_primitive <- function(text, code) {
  entry <- "(\\{\")proc.time(\",[ \t]*do_)proctime(,[ \t]*0,[ \t]*)1(,[ \t]*)0(,)"
  found <- gregexpr(entry, text, perl = TRUE)[[1]]
  table <- gregexpr("\n[^\n]*R_FunTab\\[\\][ \t]*=", text)[[1]]
  if (length(found) != 1L || found < 0L) stop("names.c has not one entry of proc.time", call. = FALSE)
  if (length(table) != 1L || table < 0L) stop("names.c has not one table R_FunTab", call. = FALSE)
  line <- regmatches(text, regexpr(paste0(entry, "[^\n]*\n"), text, perl = TRUE))
  new <- sub(entry, "\\1.COUNT\\2COUNT\\30\\41\\5", line, perl = TRUE)
  text <- paste0(substr(text, 1L, table), code, substring(text, table + 1L))
  text <- sub(line, paste0(new, line), text, fixed = TRUE)
  paste0("#include <sys/mman.h>\n#include <sys/types.h>\n#include <fcntl.h>\n#include <sys/stat.h>\n", text)
}

#' Puts the counters into R's unpacked source and gives them.
r_code_release <- function(source_dir, release, code) {
  write <- function(text, path) writeBin(charToRaw(text), path)
  all <- list()
  first <- 0L
  files <- r_code_files(source_dir)
  for (p in names(files)) {
    paths <- file.path(source_dir, "src", "library", p, files[[p]])
    got <- r_code_package(lapply(stats::setNames(paths, files[[p]]), r_code_read), p, release, first)
    for (i in seq_along(paths)) write(got$text[[i]], paths[i])
    first <- first + nrow(got$counters)
    all[[p]] <- got$counters
  }
  names_c <- file.path(source_dir, "src", "main", "names.c")
  write(r_code_primitive(r_code_read(names_c), code), names_c)
  memory <- file.path(source_dir, "src", "include", "Defn.h")
  write(r_code_memory(r_code_read(memory), first, release), memory)
  do.call(rbind, unname(all))
}

#' The lines of R code that covr counts for `counters` of one package, and whether each of them ran, by the counts. covr's
#' own code says which lines these are: a line ran when all the innermost expressions in it did. `texts` are the files as
#' they were without counters, by name.
r_code_lines <- function(counters, counts, texts) {
  if (!nrow(counters)) return(data.frame(file = character(), line = integer(), run = logical()))
  used <- unique(counters$file <- if (is.null(counters$file)) names(texts)[1] else counters$file)
  sources <- lapply(stats::setNames(nm = used), function(f) {
    text <- texts[[f]]
    Encoding(text) <- "bytes"
    srcfilecopy(f, r_code_split(gsub("[\\x80-\\xff]", "x", text, perl = TRUE, useBytes = TRUE)))
  })
  cov <- lapply(seq_len(nrow(counters)), function(i) {
    at <- as.integer(counters[i, c("first_line", "first_byte", "last_line", "last_byte")])
    list(value = counts[i], srcref = srcref(sources[[counters$file[i]]], at[c(1:4, 2L, 4L, 1L, 3L)]), functions = counters$functions[i])
  })
  names(cov) <- paste(counters$file, seq_along(cov))
  lines <- .physical_lines(covr::tally_coverage(structure(cov, class = "coverage"), by = "line"))
  lines <- lines[order(match(lines$filename, used), lines$line), ]
  data.frame(file = lines$filename, line = as.integer(lines$line), run = lines$value > 0, row.names = NULL, stringsAsFactors = FALSE)
}

#' The numbers of the counters after a run, from the file of 8 bytes each that scripts/earliest_r.sh leaves. Only whether
#' one is 0 matters here, and that is exact.
r_code_counts <- function(path, n) {
  bytes <- matrix(as.integer(readBin(path, "raw", file.size(path))), nrow = 8L)
  if (ncol(bytes) != n) stop(path, " has ", ncol(bytes), " numbers, and there are ", n, " counters", call. = FALSE)
  colSums(bytes * 256^(0:7))
}

#' Which counters are in functions that are gone once R is built: covr counts those that are there then. `there` is the file
#' of scripts/earliest_r.sh with a package, a name and the numbers of the counters in the function of that name. The
#' package methods renames functions while it is built, so that one without its name is still there when its counters are,
#' and the one whose name it took is gone. Methods and functions in lists have no name to look for, and count as there.
r_code_gone <- function(counters, there) {
  gone <- logical(nrow(counters))
  if (!file.exists(there)) return(gone)
  there <- strsplit(readLines(there, warn = FALSE), "\t", fixed = TRUE)
  ids <- lapply(there, function(x) if (length(x) > 2L) as.integer(as.numeric(strsplit(x[3], " ", fixed = TRUE)[[1]])))
  names <- vapply(there, function(x) paste(x[1:2], collapse = "\t"), "")
  own <- paste(counters$package, counters$functions, sep = "\t")
  named <- own %in% names
  gone <- counters$package %in% vapply(there, `[`, "", 1L) & !grepl(" ", counters$functions, fixed = TRUE) & !named
  renamed <- unique(own[gone & counters$id %in% unlist(ids)])
  gone <- gone & !own %in% renamed
  for (i in which(lengths(ids) > 0L)) {
    from <- intersect(own[match(ids[[i]], counters$id)], renamed)
    if (length(from)) gone <- gone | (own == names[i] & !counters$id %in% ids[[i]])
  }
  gone
}

#' Every line of R code of a release's packages and whether it ran in each run in `out`: start, examples, tests,
#' recommended and packages. Each of the last three has the ones before it in it. Functions that are gone once R is built,
#' by out/names.tsv, are left out. `kept` has the files as they were.
r_code_all_lines <- function(counters, out, kept) {
  runs <- c("start", "examples", "tests", "recommended", "packages")
  runs <- runs[file.exists(file.path(out, paste0("counts-", runs)))]
  counts <- lapply(stats::setNames(nm = runs), function(r) r_code_counts(file.path(out, paste0("counts-", r)), nrow(counters)))
  gone <- r_code_gone(counters, file.path(out, "names.tsv"))
  missing <- unique(paste(counters$package, counters$functions)[gone])
  message(sum(gone), " counters are in ", length(missing), " functions that are gone once R is built: ", paste(missing, collapse = ", "))
  one <- function(p) {
    of <- which(counters$package == p & !gone)
    if (!length(of)) return()
    files <- unique(counters$file[of])
    texts <- lapply(stats::setNames(file.path(kept, p, files), files), r_code_read)
    got <- lapply(counts, function(count) r_code_lines(counters[of, ], count[of], texts))
    data.frame(package = p, got[[1]][c("file", "line")], lapply(got, `[[`, "run"), stringsAsFactors = FALSE)
  }
  packages <- unique(counters$package)
  do.call(rbind, parallel::mclapply(packages, one, mc.cores = min(4L, parallel::detectCores(), length(packages))))
}

#' A table in Markdown of a release's packages: lines of R code, and the share that its examples, its tests and either ran.
r_code_table <- function(lines, release) {
  last <- utils::tail(intersect(c("tests", "recommended", "packages"), names(lines)), 1L)
  tests <- if (length(last)) lines[[last]]
  pct <- function(run) if (is.null(run)) "" else sprintf("%.1f", 100 * mean(run))
  row <- function(name, of) sprintf("| %s | %d | %s | %s | %s |", name, sum(of), pct(lines$examples[of]), pct(tests[of]), pct(if (!is.null(tests)) (lines$examples | tests)[of]))
  c(sprintf("### R code of R %s", release), "", "| Package | Lines | Examples | Tests | Either |", "|---|---:|---:|---:|---:|",
    row("all", rep(TRUE, nrow(lines))), vapply(unique(lines$package), function(p) row(p, lines$package == p), "", USE.NAMES = FALSE))
}

#' Defn.h, with more memory for R to start with. From 1.2.0 on, as much more as `n` counters take: about 6 cells each, and 32
#' bytes. Before that R's memory doesn't grow. R clears it when it is full, and its C code of that time doesn't protect all
#' that it still needs, so that an object is lost at a time that depends on all that ran before: R 1.0.0's test no-segfault,
#' which calls every function, ended early in one run and not in another. With 10 million cells and 500 MB it hardly ever
#' clears its memory. R 1.0.0 allows 20 million cells, and its tests ask for twice what it starts with.
r_code_memory <- function(text, n, release) {
  fixed <- numeric_version(sub("-.*$", "", release)) < "1.2.0"
  for (more in list(c("R_NSIZE", 6, 1e7), c("R_VSIZE", 32, 5e8))) {
    line <- regmatches(text, regexec(paste0("(#define[ \t]+", more[1], "[ \t]+)([0-9]+)(L?)"), text))[[1]]
    if (length(line) != 4L) stop("Defn.h does not define ", more[1], call. = FALSE)
    size <- if (fixed) as.numeric(more[3]) else as.numeric(line[3]) + n * as.numeric(more[2])
    text <- sub(line[1], paste0(line[2], format(size, scientific = FALSE), line[4]), text, fixed = TRUE)
  }
  text
}
