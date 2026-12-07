# Compact, stable summary of a data frame for characterization snapshots
df_signature <- function(df) {
  df <- as.data.frame(df)
  list(
    dim = dim(df),
    names = names(df),
    classes = vapply(df, function(x) class(x)[1], character(1)),
    n_na = vapply(df, function(x) sum(is.na(x)), integer(1)),
    hash = digest::digest(df, algo = "md5")
  )
}
