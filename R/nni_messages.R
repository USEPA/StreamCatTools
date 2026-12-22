.metric_name_message <- function(text, missing) {
  condition <- simpleMessage(text, call = NULL)
  condition$missing <- missing
  class(condition) <- c("streamcat_metric_name_message", class(condition))
  message(condition)
}

.with_nni_catalog_check <- function(query) {
  pending <- NULL
  # On errors, preserve the original diagnostic as well as the error itself.
  on.exit(if (!is.null(pending)) message(pending))
  result <- withCallingHandlers(query, streamcat_metric_name_message = function(m) {
    pending <<- m
    invokeRestart("muffleMessage")
  })
  if (!is.null(pending) && is.data.frame(result) && nrow(result) > 0L) {
    returned <- sub("(cat|ws)(rp100)?$", "", tolower(names(result)))
    if (all(pending$missing %in% returned)) pending <- NULL
  }
  result
}
