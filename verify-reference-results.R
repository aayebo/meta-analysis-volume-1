# Meta-Analysis Made Practical, Volume I
# Verify the prepared JASP benchmark data using base R only.
# Run with the working directory set to the folder containing the CSV files.
# This verifies numerical results, not the JASP interface or all chapter scripts.
refs <- read.csv("jasp-reference-results.csv", stringsAsFactors=FALSE)
tol <- 1e-8
for (i in seq_len(nrow(refs))) {
  r <- refs[i, ]
  d <- read.csv(r$file, stringsAsFactors=FALSE)
  stopifnot(nrow(d) == r$studies, !anyDuplicated(d$study),
            all(is.finite(d$yi)), all(is.finite(d$sei)), all(d$sei > 0),
            all(abs(d$vi - d$sei^2) < tol))
  w <- 1 / d$vi
  y <- weighted.mean(d$yi, w)
  se <- sqrt(1 / sum(w))
  ci <- y + c(-1, 1) * 1.96 * se
  transform <- if (startsWith(r$scale, "log")) exp else
    if (r$scale == "Fisher z") tanh else identity
  reported <- transform(c(y, ci))
  actual <- c(y, se, ci, reported)
  expected <- unlist(r[c("pooled_yi", "pooled_se", "lower_yi", "upper_yi",
                         "report_estimate", "report_lower", "report_upper")],
                     use.names=FALSE)
  stopifnot(all(abs(actual-expected) <= tol * pmax(1, abs(expected))))
  cat(sprintf("PASS %s: %.6f, %.6f to %.6f\n", r$file, reported[1],
              reported[2], reported[3]))
}
cat(sprintf("All %d reference syntheses passed.\n", nrow(refs)))
print(sessionInfo())
