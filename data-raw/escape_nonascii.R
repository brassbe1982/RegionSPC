# Converts non-ASCII characters in R code lines (not roxygen comments) to
# backslash-u escapes so that the R sources are ASCII, as CRAN requires.
bs <- intToUtf8(92L)
for (f in list.files("R", full.names = TRUE)) {
  s <- readLines(f, encoding = "UTF-8", warn = FALSE)
  rox <- startsWith(trimws(s), "#'")
  for (i in which(!rox)) {
    cp <- utf8ToInt(enc2utf8(s[i]))
    if (all(cp < 128L)) next
    ch <- vapply(cp, function(u)
      if (u > 127L) paste0(bs, "u", sprintf("%04x", u)) else intToUtf8(u), "")
    s[i] <- paste(ch, collapse = "")
  }
  writeLines(enc2utf8(s), f, useBytes = TRUE)
}
