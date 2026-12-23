library(missForest)

## Regression test for issue #41:
## R 4.6 changed summary.factor() NA label from "NA's" to "NAs", causing
## categorical initialization to pick "NAs" when NA count ties with the modal
## level frequency.
df_tie <- data.frame(
  x = c(NA, 2:10),
  f = factor(c("a", "a", "a", "b", "b", "b", "c", NA, NA, NA))
)

for (be in c("randomForest", "ranger")) {
  for (s in 1:10) {
    set.seed(s)
    warnings_seen <- character()
    res <- withCallingHandlers(
      missForest(df_tie, backend = be, maxiter = 1, ntree = 10),
      warning = function(w) {
        warnings_seen <<- c(warnings_seen, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    )
    if (length(warnings_seen) > 0L) {
      stop(sprintf(
        "Unexpected warning(s) for backend '%s' (seed %d): %s",
        be, s, paste(warnings_seen, collapse = "; ")
      ))
    }
    stopifnot(!anyNA(res$ximp))
  }
}

## Factors with literal levels named "NAs" or "NA's" must also work cleanly.
df_literal <- data.frame(
  x = c(NA, 2:8),
  f1 = factor(c("NAs", "NAs", "NAs", "a", "a", NA, NA, NA)),
  f2 = factor(c("NA's", "NA's", "NA's", "b", "b", NA, NA, NA))
)

for (be in c("randomForest", "ranger")) {
  set.seed(1)
  res <- missForest(df_literal, backend = be, maxiter = 1, ntree = 10)
  stopifnot(!anyNA(res$ximp))
}
