# Helpers of the print methods and of the row order of the output tables.

# Wrap one line at a space so that no part is longer than `width`
# characters; continuation lines are indented by the line's own leading
# spaces plus `extra`. Lines that already fit are returned unchanged
# (spacing included), and a word longer than the width is never broken.
.wrap_line <- function(l, width = 70L, extra = 4L) {
  if (is.na(l) || nchar(l) <= width) return(l)
  lead <- nchar(l) - nchar(sub("^ +", "", l))
  pad <- strrep(" ", lead + extra)
  out <- character()
  while (nchar(l) > width) {
    sp <- gregexpr(" ", substr(l, 1L, width + 1L), fixed = TRUE)[[1]]
    sp <- sp[sp > nchar(l) - nchar(sub("^ +", "", l)) + 1L]
    if (!length(sp)) break
    cut <- max(sp)
    out <- c(out, sub(" +$", "", substr(l, 1L, cut - 1L)))
    l <- paste0(pad, sub("^ +", "", substr(l, cut + 1L, nchar(l))))
  }
  c(out, l)
}

# cat() for the header and summary lines of the print methods: the pieces
# are concatenated as cat(..., sep = "") would (numbers with 7 significant
# digits, vectors without separator), split at "\n", and every line is
# wrapped at 70 characters (the width of JSS code output and of most
# consoles). Tables printed with print.data.frame() follow
# getOption("width").
.catw <- function(..., width = 70L) {
  piece <- function(a) {
    if (!length(a)) return("")
    if (is.numeric(a) && !is.object(a))
      a <- vapply(a, function(e) format(e, digits = 7L), "")
    paste(as.character(a), collapse = "")
  }
  txt <- paste(vapply(list(...), piece, ""), collapse = "")
  lines <- strsplit(txt, "\n", fixed = TRUE)[[1]]
  if (!length(lines)) lines <- ""
  cat(paste0(unlist(lapply(lines, .wrap_line, width = width)), "\n"),
      sep = "")
  invisible(NULL)
}

# "1 region", "2 regions", "1 country", "3 countries", "1,234 households"
.nn <- function(n, one, many = paste0(one, "s")) {
  n <- as.numeric(n)[1]
  paste(format(n, big.mark = ",", scientific = FALSE, trim = TRUE),
        if (isTRUE(n == 1)) one else many)
}

# Natural ("human") sort key: runs of digits compare as numbers, so that
# "Region 9" sorts before "Region 10"; text without digits keeps its key
# (and therefore its usual order). NA stays NA.
.natural_key <- function(x) {
  x <- as.character(x)
  ok <- !is.na(x)
  if (!any(ok)) return(x)
  y <- x[ok]
  m <- gregexpr("[0-9]+", y)
  regmatches(y, m) <- lapply(regmatches(y, m), function(d)
    paste0(strrep("0", pmax(0L, 20L - nchar(d))), d))
  x[ok] <- y
  x
}

# order() over several columns in natural order (numeric columns as they
# are, character and factor columns through .natural_key())
.natural_order <- function(...) {
  args <- lapply(list(...), function(a)
    if (is.numeric(a)) a else .natural_key(a))
  if (!length(args)) return(integer(0))
  do.call(order, args)
}
