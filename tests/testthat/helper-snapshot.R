# Compact, stable summary of a data frame for characterization snapshots.
# The hash covers values only (columns formatted as text, full precision,
# POSIXct as UTC epoch), so it does not depend on R's serialization format,
# which differs across R versions.
df_signature <- function(df) {
  df <- as.data.frame(df)
  as_text <- function(x) {
    if (inherits(x, "POSIXct")) x <- as.numeric(x)
    if (is.factor(x)) x <- as.character(x)
    if (is.double(x)) return(ifelse(is.na(x), "NA", sprintf("%.10g", x)))
    ifelse(is.na(x), "NA", as.character(x))
  }
  text <- vapply(df, function(x) paste(as_text(x), collapse = "\x1f"), character(1))
  list(
    dim = dim(df),
    names = names(df),
    classes = vapply(df, function(x) class(x)[1], character(1)),
    n_na = vapply(df, function(x) sum(is.na(x)), integer(1)),
    hash = digest::digest(paste(names(df), text, collapse = "\x1e"),
                          algo = "md5", serialize = FALSE)
  )
}
