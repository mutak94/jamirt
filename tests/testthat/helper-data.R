smokeItems <- paste0("Item_", 1:8)

smokeData <- function(n = 300, seed = 1) {
  set.seed(seed)
  a <- matrix(stats::rlnorm(8, 0.2, 0.2))
  d <- matrix(stats::rnorm(8))
  x <- as.data.frame(mirt::simdata(a, d, n, itemtype = "2PL"))
  names(x) <- smokeItems
  x$grp <- factor(rep(c("A", "B"), length.out = n))
  x$id <- factor(sprintf("P%03d", seq_len(n)))
  x
}

filledTables <- function(group) {
  count <- 0L
  for (item in group$items) {
    if (!isTRUE(item$visible))
      next
    if (inherits(item, "Table") && item$rowCount > 0L)
      count <- count + 1L
    else if (inherits(item, "Group") || inherits(item, "Array"))
      count <- count + filledTables(item)
  }
  count
}

runAnalysis <- function(fun, ...) {
  do.call(fun, list(...))
}
