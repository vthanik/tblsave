# losses.R: what a conversion could not keep.
#
# A reader calls .lose() where it meets something paper cannot show, and
# .collect() gathers those notes for the whole conversion.

the <- new.env(parent = emptyenv())
the$losses <- NULL
# Set by tblsave() for one conversion: make wide tables fit, on which page.
the$fit <- FALSE
the$orientation <- NULL

# `kind` is "dropped" or "approximated"; `what` names it for the user.
.lose <- function(kind, what) {
  the$losses <- rbind(the$losses, data.frame(kind = kind, what = what))
  invisible()
}

# Evaluate `code` and return its value with the notes it made, each once.
.collect <- function(code, fit = FALSE, orientation = NULL) {
  outer <- mget(c("losses", "fit", "orientation"), envir = the)
  on.exit(list2env(outer, envir = the))
  the$fit <- fit
  the$orientation <- orientation
  the$losses <- data.frame(kind = character(), what = character())
  value <- force(code)
  list(value = value, losses = unique(the$losses))
}

# A warning, or an error when `strict`, that names every loss.
.report_losses <- function(losses, strict, call) {
  if (nrow(losses) == 0L) {
    return(invisible())
  }
  lines <- .braces(paste0(losses$kind, ": ", losses$what))
  names(lines) <- ifelse(losses$kind == "dropped", "x", "!")
  head <- "{nrow(losses)} thing{?s} in the table cannot be saved as {?it is/they are}."
  if (strict) {
    cli::cli_abort(
      c(head, lines, "i" = "Use {.code strict = FALSE} to save anyway."),
      class = "tblsave_error_strict",
      call = call
    )
  }
  cli::cli_warn(c(head, lines), class = "tblsave_warning_loss", call = call)
}

# Text from a table is never a cli template.
.braces <- function(x) {
  gsub("}", "}}", gsub("{", "{{", x, fixed = TRUE), fixed = TRUE)
}
