#' Build a soft-deprecated alias for a renamed function
#'
#' Returns a wrapper with the same formals as `new` that emits a
#' `lifecycle::deprecate_soft()` signal for `old` and forwards all arguments.
#' Used in zzz-deprecated.R (collated last so `new` already exists).
#' @noRd
deprecated_alias <- function(old, new) {
  f <- get(new, mode = "function")
  args <- formals(f)
  arg_syms <- lapply(names(args), as.name)
  names(arg_syms) <- ifelse(names(args) == "...", "", names(args))
  call <- as.call(c(as.name(new), arg_syms))
  body <- bquote({
    lifecycle::deprecate_soft("0.2.0", .(paste0(old, "()")), .(paste0(new, "()")))
    .(call)
  })
  rlang::new_function(args, body, env = environment(f))
}
