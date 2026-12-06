jamirtUpdateCandVar <- function(PAs, CTVs, target = 0.5) {
  pick <- max(which(!is.na(PAs)))
  if (PAs[pick] < 0.4 & PAs[pick] > 0.3)
    return(CTVs[pick])
  if (PAs[pick] < 0.01)
    return(min(CTVs, na.rm = TRUE) / 10)
  if (PAs[pick] > 0.99)
    return(max(CTVs, na.rm = TRUE) * 5)
  if (length(unique(CTVs)) < 4L)
    return(CTVs[pick] * ifelse(PAs[pick] > 0.5, 1.1, 0.8))
  ok <- !is.na(PAs) & !is.na(CTVs)
  coefs <- stats::lm.fit(cbind(1, CTVs[ok]), stats::plogis(PAs[ok]))$coefficients
  if (anyNA(coefs))
    return(CTVs[pick])
  fn <- function(x) (target - stats::qlogis(coefs[[1L]] + coefs[[2L]] * x))^2
  root <- stats::nlm(f = fn, p = CTVs[pick])$estimate
  if (root < 0)
    root <- min(CTVs, na.rm = TRUE) / 2
  root
}

jamirtMirtPatch <- function() {
  none <- function() invisible(NULL)
  tryCatch({
    ns <- asNamespace("mirt")
    if (!exists("update_cand.var", envir = ns, inherits = FALSE))
      return(none)
    current <- get("update_cand.var", envir = ns)
    if (isTRUE(attr(current, "jamirt")))
      return(none)
    if (!identical(names(formals(current)), c("PAs", "CTVs", "target")) ||
        !any(grepl("plogis(PAs) ~ CTVs", deparse(body(current)), fixed = TRUE)))
      return(none)
    replacement <- jamirtUpdateCandVar
    environment(replacement) <- ns
    attr(replacement, "jamirt") <- TRUE
    put <- function(value) {
      locked <- bindingIsLocked("update_cand.var", ns)
      if (locked)
        unlockBinding("update_cand.var", ns)
      assign("update_cand.var", value, envir = ns)
      if (locked)
        lockBinding("update_cand.var", ns)
    }
    put(replacement)
    function() {
      try(put(current), silent = TRUE)
      invisible(NULL)
    }
  }, error = function(e) none)
}

appItemProb <- function(item, theta, par = NULL) {
  if (!is.null(par)) item@par <- as.numeric(par)
  P <- as.matrix(mirt::probtrace(item, matrix(theta, ncol = 1)))
  if (!all(is.finite(P)) || any(P < -1e-9) || max(abs(rowSums(P) - 1)) > 1e-6)
    stop("invalid category probabilities")
  P
}

appFreeMap <- function(fit, items, force = NULL) {
  constrain <- tryCatch(fit@Model$constrain, error = function(e) list())
  ids <- list(); next_id <- 0L
  gid <- new.env()
  for (cs in constrain) for (p in cs) gid[[as.character(p)]] <- NA_integer_
  group_of <- function(p) {
    for (k in seq_along(constrain)) if (p %in% constrain[[k]]) return(k)
    0L
  }
  group_id <- list()
  out <- vector("list", length(items))
  for (i in seq_along(items)) {
    it <- items[[i]]; free <- if (is.null(force)) which(it@est) else force[[i]]
    gl <- integer(length(free))
    for (h in seq_along(free)) {
      p <- it@parnum[free[h]]
      k <- group_of(p)
      if (k == 0L) { next_id <- next_id + 1L; gl[h] <- next_id }
      else {
        key <- as.character(k)
        if (is.null(group_id[[key]])) { next_id <- next_id + 1L; group_id[[key]] <- next_id }
        gl[h] <- group_id[[key]]
      }
    }
    out[[i]] <- list(free = free, id = gl)
  }
  list(map = out, total = next_id)
}

appItemFim <- function(item, theta, free, relative_step = 1e-4) {
  eta <- as.numeric(item@par); q <- length(free)
  P <- appItemProb(item, theta); J <- length(theta); K <- ncol(P)
  deriv <- array(NA_real_, dim = c(J, K, q))
  for (h in seq_len(q)) {
    k <- free[h]; delta <- relative_step * max(1, abs(eta[k]))
    plus <- eta; minus <- eta; plus[k] <- plus[k] + delta; minus[k] <- minus[k] - delta
    deriv[, , h] <- (appItemProb(item, theta, plus) - appItemProb(item, theta, minus)) / (2 * delta)
  }
  fim <- array(0, dim = c(q, q, J))
  for (j in seq_len(J)) {
    D <- sweep(matrix(deriv[j, , ], nrow = K, ncol = q), 1, sqrt(pmax(P[j, ], 1e-12)), "/")
    fim[, , j] <- crossprod(D)
  }
  fim
}

appLogDet <- function(M) {
  R <- tryCatch(chol(M), error = function(e) NULL)
  if (is.null(R)) NULL else list(logdet = 2 * sum(log(diag(R))), inverse = chol2inv(R))
}

appItemKinds <- function(item, free) {
  nm <- names(item@est)[free]
  ifelse(grepl("^a[0-9k]*$", nm), "slope", ifelse(grepl("^(d|b)[0-9]*$", nm), "location", "other"))
}

appItemTransform <- function(item, free) {
  if (!class(item)[1] %in% c("dich", "graded", "gpcm")) return(NULL)
  nm <- names(item@est); par <- as.numeric(item@par)
  ia <- match("a1", nm)
  if (is.na(ia) || !is.finite(par[ia]) || abs(par[ia]) < 1e-8) return(NULL)
  q <- length(free); Tm <- diag(q); pos <- match(free, seq_along(nm))
  ha <- match(ia, free)
  for (h in seq_len(q)) {
    k <- free[h]
    if (grepl("^d[0-9]*$", nm[k])) {
      b <- -par[k] / par[ia]
      Tm[h, h] <- -par[ia]
      if (!is.na(ha)) Tm[h, ha] <- -b
    }
  }
  Tm
}

appLDiag <- function(kinds, weights) {
  w <- c(slope = 1, location = 0, other = 0); w[names(weights)] <- weights
  as.numeric(w[kinds])
}

appEvaluateDesign <- function(G, w, ridge = 1e-8, ld = NULL, criterion = "D") {
  w <- w / sum(w); J <- length(w); Q <- dim(G$total)[1]
  if (is.null(ld)) ld <- rep(1, Q)
  M <- matrix(0, Q, Q)
  for (j in seq_len(J)) M <- M + w[j] * G$total[, , j]
  M <- M + diag(ridge, Q)
  L <- appLogDet(M)
  if (is.null(L)) stop("the information matrix is singular")
  Minv <- L$inverse
  A <- sum(diag(Minv)); Lv <- sum(ld * diag(Minv))
  B <- switch(criterion, D = Minv, A = Minv %*% Minv, L = Minv %*% (ld * Minv))
  scale <- switch(criterion, D = 1, A = Q / A, L = Q / max(Lv, 1e-300))
  sens <- scale * vapply(seq_len(J), function(j) sum(B * G$total[, , j]), 0)
  item <- NULL
  if (!is.null(G$blocks)) {
    item <- lapply(G$blocks, function(b) {
      Mi <- matrix(0, length(b$index), length(b$index))
      for (j in seq_len(J)) Mi <- Mi + w[j] * b$fim[, , j]
      Li <- appLogDet(Mi + diag(ridge, length(b$index)))
      list(logdet = Li$logdet, A = sum(diag(Li$inverse)), L = sum(ld[b$index] * diag(Li$inverse)))
    })
  }
  list(logdet = L$logdet, A = A, L = Lv, sensitivity = sens, item = item,
       item_logdet = if (is.null(item)) NULL else vapply(item, function(x) x$logdet, 0), q_total = Q, criterion = criterion)
}

appOptimizeDesign <- function(G, start_weights, tolerance = 0.005, max_iterations = 4000, ridge = 1e-8, ld = NULL, criterion = "D") {
  J <- dim(G$total)[3]; Q <- dim(G$total)[1]; w <- pmax(start_weights, 1e-12); w <- w / sum(w)
  value <- function(ev) switch(criterion, D = -ev$logdet, A = ev$A, L = ev$L)
  power <- 1
  trace <- matrix(NA_real_, max_iterations, 3, dimnames = list(NULL, c("iteration", "logdet", "gap")))
  iter <- 0
  for (iter in seq_len(max_iterations)) {
    ev <- appEvaluateDesign(G, w, ridge, ld, criterion)
    s <- ev$sensitivity
    gap <- max(s) - Q
    trace[iter, ] <- c(iter, ev$logdet, gap)
    if (gap <= tolerance) break
    if (any(s < 0) || !all(is.finite(s))) stop("invalid sensitivity")
    now <- value(ev)
    repeat {
      wn <- w * pmax(s, 1e-16)^power; wn <- wn / sum(wn)
      if (identical(criterion, "D") || power < 1e-4) break
      if (value(appEvaluateDesign(G, wn, ridge, ld, criterion)) <= now * (1 + 1e-12)) break
      power <- power / 2
    }
    w <- wn
    if (!identical(criterion, "D")) power <- min(1, power * 1.5)
  }
  ev <- appEvaluateDesign(G, w, ridge, ld, criterion)
  gap <- max(ev$sensitivity) - Q
  list(weights = w, eval = ev, gap = gap, converged = gap <= tolerance, iterations = iter, tolerance = tolerance,
       history = as.data.frame(trace[seq_len(iter), , drop = FALSE]), criterion = criterion)
}

appDefaultFree <- function(fit, items) {
  tryCatch({
    data <- mirt::extract.mirt(fit, "data"); type <- mirt::extract.mirt(fit, "itemtype"); ids <- mirt::extract.mirt(fit, "itemnames")
    vals <- mirt::mirt(data, 1, itemtype = type, pars = "values", technical = list(customK = as.integer(mirt::extract.mirt(fit, "K"))))
    out <- lapply(seq_along(items), function(i) which(names(items[[i]]@est) %in% vals$name[vals$item == ids[i] & vals$est]))
    if (sum(lengths(out)) < 1) NULL else out
  }, error = function(e) NULL)
}

appBlocks <- function(items, fm, theta, shared) {
  Q <- fm$total; J <- length(theta); nitems <- length(items)
  total <- array(0, dim = c(Q, Q, J)); blocks <- vector("list", nitems); kind <- rep("other", Q)
  label <- function(item, free, transformed) {
    nm <- names(item@est)[free]
    if (!transformed) return(nm)
    nm <- sub("^a1$", "a", nm); sub("^d([0-9]*)$", "b\\1", nm)
  }
  for (i in seq_len(nitems)) {
    free <- fm$map[[i]]$free; ids <- fm$map[[i]]$id
    if (!length(free)) { blocks[[i]] <- list(index = integer(), fim = array(0, c(0, 0, J)), names = character()); next }
    F <- appItemFim(items[[i]], theta, free)
    Tm <- if (shared) NULL else appItemTransform(items[[i]], free)
    if (!is.null(Tm)) for (j in seq_len(J)) F[, , j] <- crossprod(Tm, F[, , j] %*% Tm)
    kind[ids] <- appItemKinds(items[[i]], free)
    for (j in seq_len(J)) total[ids, ids, j] <- total[ids, ids, j] + F[, , j]
    est <- as.numeric(items[[i]]@par)[free]
    if (!is.null(Tm)) {
      slope <- as.numeric(items[[i]]@par)[match("a1", names(items[[i]]@est))]
      est <- ifelse(grepl("^d[0-9]*$", names(items[[i]]@est)[free]), -est / slope, est)
    }
    blocks[[i]] <- list(index = ids, fim = F, names = label(items[[i]], free, !is.null(Tm)), values = est)
  }
  list(total = total, blocks = blocks, kind = kind)
}

appCalibration <- function(fit, theta, ref_theta, ref_weights, tolerance = 0.005, max_iterations = 4000, ridge = 1e-8,
                           criteria = "D", lweights = c(slope = 1, location = 0, other = 0)) {
  nitems <- mirt::extract.mirt(fit, "nitems"); names_i <- mirt::extract.mirt(fit, "itemnames")
  items <- lapply(seq_len(nitems), function(i) mirt::extract.item(fit, i))
  fm <- appFreeMap(fit, items)
  assumed <- FALSE
  if (fm$total < 1) {
    forced <- appDefaultFree(fit, items)
    if (!is.null(forced)) { fm <- appFreeMap(fit, items, forced); assumed <- TRUE }
  }
  Q <- fm$total
  if (Q < 1) stop("the model has no free item parameters")
  J <- length(theta)
  shared <- anyDuplicated(unlist(lapply(fm$map, `[[`, "id"))) > 0
  bl <- appBlocks(items, fm, theta, shared)
  total <- bl$total; blocks <- bl$blocks; kind <- bl$kind
  keep <- vapply(blocks, function(b) length(b$index) > 0, TRUE)
  G <- list(total = total, blocks = if (shared) NULL else blocks[keep])
  rb <- appBlocks(items, fm, ref_theta, shared)
  rG <- list(total = rb$total, blocks = if (shared) NULL else rb$blocks[keep])
  ld <- appLDiag(kind, lweights)
  if (sum(ld) <= 0 && "L" %in% criteria) stop("the weights of the parameters for the L criterion are all zero")
  rw <- ref_weights / sum(ref_weights)
  base <- appEvaluateDesign(rG, rw, ridge, ld, "D")
  reference <- appBinWeights(theta, ref_theta, rw)
  start <- rep(1 / J, J)
  designs <- list()
  for (cr in criteria) {
    opt <- appOptimizeDesign(G, start, tolerance, max_iterations, ridge, ld, cr)
    mult <- switch(cr, D = exp((opt$eval$logdet - base$logdet) / Q), A = base$A / opt$eval$A, L = base$L / opt$eval$L)
    item_mult <- NULL
    if (!shared) {
      item_mult <- rep(NA_real_, nitems)
      q_i <- vapply(blocks[keep], function(b) length(b$index), 0)
      item_mult[keep] <- switch(cr,
        D = exp((opt$eval$item_logdet - base$item_logdet) / q_i),
        A = vapply(seq_along(q_i), function(h) base$item[[h]]$A / opt$eval$item[[h]]$A, 0),
        L = vapply(seq_along(q_i), function(h) base$item[[h]]$L / opt$eval$item[[h]]$L, 0))
      item_mult[!is.finite(item_mult)] <- NA_real_
    }
    opt$multiplier <- mult; opt$item_multiplier <- item_mult
    designs[[cr]] <- opt
  }
  first <- designs[[criteria[1]]]
  list(theta = theta, items = names_i, free = vapply(fm$map, function(m) length(m$free), 0L), parameters = Q, shared = shared,
       assumed = assumed, reference = reference, rtheta = ref_theta, rweights = rw, rG = rG, rblocks = rb$blocks,
       optimal = first, designs = designs, baseline = base, multiplier = first$multiplier,
       item_multiplier = first$item_multiplier, G = G, blocks = blocks, keep = which(keep), kind = kind, ld = ld, criteria = criteria,
       items_obj = items, fm = fm)
}

appBinWeights <- function(levels, x, w) {
  k <- length(levels)
  if (k == 1L) return(sum(w))
  o <- order(levels); cuts <- (levels[o][-1L] + levels[o][-k]) / 2
  bin <- findInterval(x, cuts) + 1L
  out <- vapply(seq_len(k), function(i) sum(w[bin == i]), 0)
  res <- numeric(k); res[o] <- out
  res / sum(res)
}

appReferenceGrid <- function(distribution = c("normal", "uniform"), mean = 0, sd = 1, positive = FALSE) {
  distribution <- match.arg(distribution)
  if (identical(distribution, "normal")) {
    theta <- seq(mean - 6 * sd, mean + 6 * sd, length.out = 481); w <- stats::dnorm(theta, mean, sd)
  } else {
    h <- sqrt(3) * sd; n <- 400L
    theta <- mean - h + (seq_len(n) - 0.5) * (2 * h / n); w <- rep(1, n)
  }
  if (positive) { w <- w[theta > 0]; theta <- theta[theta > 0] }
  if (!length(theta) || !is.finite(sum(w)) || sum(w) <= 0) return(NULL)
  list(theta = theta, weights = w / sum(w))
}

appPlan <- function(result, n = 1000, criterion = NULL) {
  design <- if (is.null(criterion)) result$optimal else result$designs[[criterion]]
  raw <- n * design$weights; counts <- floor(raw); rest <- n - sum(counts)
  if (rest > 0) { ord <- order(raw - counts, decreasing = TRUE); counts[ord[seq_len(rest)]] <- counts[ord[seq_len(rest)]] + 1L }
  data.frame(level = result$theta, optimal = design$weights, reference = result$reference, n = as.integer(counts))
}

appItemLocation <- function(fit, lower = -8, upper = 8) {
  grid <- seq(lower, upper, length.out = 1601)
  vapply(seq_len(mirt::extract.mirt(fit, "nitems")), function(i) {
    e <- tryCatch(as.numeric(mirt::expected.item(mirt::extract.item(fit, i), matrix(grid, ncol = 1))), error = function(e) NULL)
    if (is.null(e) || any(!is.finite(e)) || any(diff(e) < -1e-8) || abs(e[length(e)] - e[1]) < 1e-6) return(NA_real_)
    stats::approx(e, grid, xout = (e[1] + e[length(e)]) / 2, ties = "ordered")$y
  }, 0)
}

appItemSlope <- function(fit) {
  vapply(seq_len(mirt::extract.mirt(fit, "nitems")), function(i) {
    it <- mirt::extract.item(fit, i); a <- match("a1", names(it@est))
    if (is.na(a)) NA_real_ else as.numeric(it@par)[a]
  }, 0)
}

appMultistageGroups <- function(ranges, location) {
  k <- nrow(ranges)
  inside <- lapply(seq_len(k), function(g) which(location >= ranges[g, 1] - 1e-9 & location <= ranges[g, 2] + 1e-9))
  for (i in setdiff(seq_along(location), unlist(inside))) {
    g <- which.min(pmax(ranges[, 1] - location[i], location[i] - ranges[, 2], 0))
    inside[[g]] <- sort(c(inside[[g]], i))
  }
  lapply(seq_len(k), function(g) list(lo = ranges[g, 1], hi = ranges[g, 2], items = inside[[g]]))
}

appDefaultRanges <- function(k, lower, upper) {
  width <- (upper - lower) / (k - (k - 1) / 3); step <- width * 2 / 3
  lo <- lower + step * (seq_len(k) - 1)
  cbind(lo, lo + width)
}

appDefaultItems <- function(k, nitems, overlap = 1 / k) max(1L, min(nitems, as.integer(round(nitems / (1 + (k - 1) * (1 - overlap))))))

appMultistage <- function(result, groups, n_single, ridge = 1e-8, location = NULL, slope = NULL,
                          group_prob = NULL, group_weights = NULL) {
  theta <- result$rtheta; J <- length(theta); nitems <- length(result$items); Q <- result$parameters
  weights <- function(lo, hi) {
    inside <- theta >= lo - 1e-9 & theta <= hi + 1e-9
    w <- result$rweights * inside
    if (sum(w) <= 0) stop("a group has no examinee of the reference population in its range of abilities")
    w / sum(w)
  }
  ws <- result$rweights
  k <- length(groups); m <- vapply(groups, function(g) length(g$items), 0L)
  covered <- sort(unique(unlist(lapply(groups, `[[`, "items"))))
  responses <- n_single * nitems
  share <- if (is.null(group_prob)) rep(1 / k, k) else group_prob / sum(group_prob)
  total <- as.integer(round(responses / sum(share * m)))
  raw <- total * share; persons <- as.integer(floor(raw)); extra <- total - sum(persons)
  if (extra > 0) { ord <- order(raw - persons, decreasing = TRUE); persons[ord[seq_len(extra)]] <- persons[ord[seq_len(extra)]] + 1L }
  wg <- if (is.null(group_weights)) lapply(groups, function(g) weights(g$lo, g$hi)) else group_weights
  place <- function(Mm, ids, F) { Mm[ids, ids] <- Mm[ids, ids] + F; Mm }
  Ms <- matrix(0, Q, Q); Mg <- matrix(0, Q, Q)
  nb <- length(result$rblocks)
  item_re <- data.frame(item = result$items, location = if (is.null(location)) NA_real_ else location,
                        slope = if (is.null(slope)) NA_real_ else slope, groups = "", RE_D = NA_real_, RE_A = NA_real_,
                        RE_a = NA_real_, RE_b = NA_real_, stringsAsFactors = FALSE)
  for (i in seq_len(nb)) {
    b <- result$rblocks[[i]]
    if (!length(b$index)) next
    in_groups <- which(vapply(groups, function(g) i %in% g$items, TRUE))
    avg <- function(w) { F <- matrix(0, length(b$index), length(b$index)); for (j in seq_len(J)) F <- F + w[j] * b$fim[, , j]; F }
    Fs <- n_single * avg(ws)
    Fm <- matrix(0, length(b$index), length(b$index))
    for (g in in_groups) Fm <- Fm + persons[g] * avg(wg[[g]])
    Ms <- place(Ms, b$index, Fs); Mg <- place(Mg, b$index, Fm)
    item_re$groups[i] <- paste(in_groups, collapse = ", ")
    if (!result$shared && length(in_groups)) {
      Ls <- appLogDet(Fs + diag(ridge, nrow(Fs))); Lm <- appLogDet(Fm + diag(ridge, nrow(Fm)))
      if (!is.null(Ls) && !is.null(Lm)) {
        kd <- result$kind[b$index]; ds <- diag(Ls$inverse); dm <- diag(Lm$inverse)
        item_re$RE_D[i] <- exp((Ls$logdet - Lm$logdet) / length(b$index))
        item_re$RE_A[i] <- sum(dm) / sum(ds)
        if (any(kd == "slope")) item_re$RE_a[i] <- sum(dm[kd == "slope"]) / sum(ds[kd == "slope"])
        if (any(kd == "location")) item_re$RE_b[i] <- sum(dm[kd == "location"]) / sum(ds[kd == "location"])
      }
    }
  }
  overall <- NULL
  Ls <- appLogDet(Ms + diag(ridge, Q)); Lm <- appLogDet(Mg + diag(ridge, Q))
  if (!is.null(Ls) && !is.null(Lm)) {
    ds <- diag(Ls$inverse); dm <- diag(Lm$inverse); kd <- result$kind
    overall <- list(D = exp((Ls$logdet - Lm$logdet) / Q), A = sum(dm) / sum(ds),
                    a = if (any(kd == "slope")) sum(dm[kd == "slope"]) / sum(ds[kd == "slope"]) else NA_real_,
                    b = if (any(kd == "location")) sum(dm[kd == "location"]) / sum(ds[kd == "location"]) else NA_real_)
  }
  se <- NULL
  if (length(covered) == nitems) {
    Lg <- appLogDet(Mg + diag(ridge, Q))
    if (!is.null(Lg)) se <- appSeRows(result, sqrt(diag(Lg$inverse)) * sqrt(sum(persons)))
  }
  list(groups = groups, persons = persons, responses = responses, covered = length(covered) == nitems, per_item = item_re,
       overall = overall, n_single = n_single, weights_single = ws, weights_groups = wg, share = share, se = se)
}

appPlanEvaluate <- function(result, counts, ridge = 1e-8) {
  ev <- appEvaluateDesign(result$G, as.numeric(counts), ridge, result$ld, "D")
  list(eval = ev, G = result$G)
}

appEfficiency <- function(result, eval, criterion) {
  opt <- result$designs[[criterion]]$eval
  switch(criterion, D = exp((eval$logdet - opt$logdet) / result$parameters), A = opt$A / eval$A, L = opt$L / eval$L)
}

appItemOptimum <- function(fim, tolerance = 0.005, max_iterations = 4000, ridge = 1e-8, criterion = "D") {
  q <- dim(fim)[1]; J <- dim(fim)[3]; Fm <- matrix(fim, q * q, J)
  evaluate <- function(w) {
    L <- appLogDet(matrix(Fm %*% w, q, q) + diag(ridge, q))
    if (is.null(L)) return(NULL)
    A <- sum(diag(L$inverse))
    B <- if (identical(criterion, "D")) L$inverse else L$inverse %*% L$inverse
    s <- (if (identical(criterion, "D")) 1 else q / A) * colSums(as.vector(B) * Fm)
    list(logdet = L$logdet, A = A, sensitivity = s)
  }
  value <- function(ev) if (identical(criterion, "D")) -ev$logdet else ev$A
  w <- rep(1 / J, J); power <- 1
  ev <- evaluate(w)
  if (is.null(ev)) return(NULL)
  for (iter in seq_len(max_iterations)) {
    s <- ev$sensitivity
    if (max(s) - q <= tolerance || any(!is.finite(s))) break
    now <- value(ev)
    repeat {
      wn <- w * pmax(s, 1e-16)^power; wn <- wn / sum(wn); en <- evaluate(wn)
      if (identical(criterion, "D") || power < 1e-4 || (!is.null(en) && value(en) <= now * (1 + 1e-12))) break
      power <- power / 2
    }
    if (is.null(en)) break
    w <- wn; ev <- en
    if (!identical(criterion, "D")) power <- min(1, power * 1.5)
  }
  c(ev, list(weights = w))
}

appItemEfficiency <- function(result, candidates, criteria = result$criteria, tolerance = 0.005, max_iterations = 4000, ridge = 1e-8) {
  if (isTRUE(result$shared) || is.null(result$G$blocks)) return(NULL)
  nitems <- length(result$items); keep <- result$keep
  out <- lapply(criteria, function(cr) {
    m <- matrix(NA_real_, nitems, length(candidates), dimnames = list(result$items, names(candidates)))
    for (h in seq_along(keep)) {
      b <- result$G$blocks[[h]]; q <- length(b$index)
      opt <- appItemOptimum(b$fim, min(tolerance, 1e-4), max(max_iterations, 20000L), ridge, cr)
      if (is.null(opt)) next
      for (k in seq_along(candidates)) {
        it <- candidates[[k]]$item[[h]]
        if (is.null(it) || is.null(it$logdet)) next
        m[keep[h], k] <- if (identical(cr, "D")) exp((it$logdet - opt$logdet) / q) else opt$A / it$A
      }
    }
    m[!is.finite(m)] <- NA_real_
    m
  })
  names(out) <- criteria
  out
}

appCriteriaAt <- function(result, eval, n) c(D = eval$logdet + result$parameters * log(n), A = eval$A / n, L = eval$L / n)

appStandardErrors <- function(result, w, total = result$G$total, ridge = 1e-8) {
  w <- w / sum(w); Q <- result$parameters
  M <- matrix(0, Q, Q); for (j in seq_along(w)) M <- M + w[j] * total[, , j]
  appSeRows(result, sqrt(diag(appLogDet(M + diag(ridge, Q))$inverse)))
}

appSeRows <- function(result, se) {
  rows <- list()
  for (i in seq_along(result$blocks)) {
    b <- result$blocks[[i]]
    if (length(b$index)) rows[[length(rows) + 1L]] <- data.frame(item = result$items[i], parameter = b$names, kind = result$kind[b$index],
                                                                 se1 = se[b$index], value = if (is.null(b$values)) NA_real_ else b$values,
                                                                 stringsAsFactors = FALSE)
  }
  do.call(rbind, rows)
}

appRequiredN <- function(se, target_a = NA_real_, target_b = NA_real_, relative = FALSE, near = 0.1) {
  need <- rep(NA_real_, nrow(se)); left <- character()
  scale <- if (relative) abs(se$value) else rep(1, nrow(se))
  if (relative) {
    out <- which(!is.finite(scale) | scale < near)
    left <- unique(paste0(se$item[out], " ", se$parameter[out]))
    scale[out] <- NA_real_
  }
  if (is.finite(target_a) && target_a > 0) need[se$kind == "slope"] <- (se$se1[se$kind == "slope"] / (target_a * scale[se$kind == "slope"]))^2
  if (is.finite(target_b) && target_b > 0) need[se$kind == "location"] <- (se$se1[se$kind == "location"] / (target_b * scale[se$kind == "location"]))^2
  if (all(is.na(need))) return(structure(NA_real_, driver = "", left_out = left))
  w <- which.max(need)
  structure(ceiling(need[w] - 1e-9), driver = paste(se$item[w], se$parameter[w]), left_out = left)
}

appRECurve <- function(result, ms, ranges, a, b) {
  theta <- result$rtheta; z <- theta - b
  p <- 1 / (1 + exp(-a * z)); pq <- p * (1 - p)
  average <- function(w) { F <- matrix(0, 2, 2)
    F[1, 1] <- sum(w * pq * z^2); F[1, 2] <- F[2, 1] <- -a * sum(w * pq * z); F[2, 2] <- a^2 * sum(w * pq); F }
  inside <- which(b >= ranges[, 1] - 1e-9 & b <= ranges[, 2] + 1e-9)
  if (!length(inside)) inside <- which.min(pmax(ranges[, 1] - b, b - ranges[, 2], 0))
  Fs <- ms$n_single * average(ms$weights_single)
  Fm <- Reduce(`+`, lapply(inside, function(g) ms$persons[g] * average(ms$weights_groups[[g]])))
  Ls <- appLogDet(Fs + diag(1e-8, 2)); Lm <- appLogDet(Fm + diag(1e-8, 2))
  if (is.null(Ls) || is.null(Lm)) return(c(D = NA, A = NA, a = NA, b = NA))
  ds <- diag(Ls$inverse); dm <- diag(Lm$inverse)
  c(D = exp((Ls$logdet - Lm$logdet) / 2), A = sum(dm) / sum(ds), a = dm[1] / ds[1], b = dm[2] / ds[2])
}

appCategoryProbs <- function(fit, i, theta) {
  as.matrix(mirt::probtrace(mirt::extract.item(fit, i), matrix(theta, ncol = 1)))
}

appConvolve <- function(dist, p) {
  K <- ncol(p); new <- matrix(0, nrow(dist), ncol(dist) + K - 1L)
  for (k in seq_len(K)) { idx <- seq_len(ncol(dist)) + k - 1L; new[, idx] <- new[, idx] + dist * p[, k] }
  new
}

appRouteScoreDist <- function(fit, items, theta) {
  dist <- matrix(1, length(theta), 1L)
  for (i in items) dist <- appConvolve(dist, appCategoryProbs(fit, i, theta))
  dist
}

appRoutingCuts <- function(dist, pop, k) {
  S <- ncol(dist) - 1L
  q <- as.numeric(crossprod(pop, dist))
  nc <- min(k - 1L, S)
  if (nc < 1L) return(list(assign = rep(1L, S + 1L), share = c(1, rep(0, k - 1L)), cuts = integer()))
  cand <- utils::combn(seq_len(S) - 1L, nc)
  best <- NULL; score <- Inf
  for (j in seq_len(ncol(cand))) {
    asg <- findInterval(0:S, cand[, j] + 0.5) + 1L
    share <- vapply(seq_len(k), function(g) sum(q[asg == g]), 0)
    v <- sum((share - 1 / k)^2)
    if (v < score - 1e-12) { score <- v; best <- list(assign = asg, share = share, cuts = cand[, j]) }
  }
  best
}

appRoutingProb <- function(dist, assign, k) {
  vapply(seq_len(k), function(g) rowSums(dist[, assign == g, drop = FALSE]), numeric(nrow(dist)))
}

appRoutingAccuracy <- function(dist, pop, k) {
  cuts <- appRoutingCuts(dist, pop, k)
  pg <- appRoutingProb(dist, cuts$assign, k)
  target <- pmin(k, floor((cumsum(pop) - pop / 2) * k) + 1L)
  c(list(accuracy = sum(pop * pg[cbind(seq_along(pop), target)]), prob = pg), cuts)
}

appShareRanges <- function(theta, w, k, overlap = 0) {
  cdf <- cumsum(w) / sum(w)
  width <- 1 / (k - (k - 1) * overlap); step <- width * (1 - overlap)
  at <- function(p) theta[which(cdf >= p - 1e-12)[1]]
  t(vapply(seq_len(k), function(g) {
    lo <- (g - 1) * step; hi <- min(1, lo + width)
    c(if (g == 1L) theta[1] else at(lo), if (g == k) theta[length(theta)] else at(hi))
  }, c(0, 0)))
}

appMiddleRange <- function(theta, w, level = 0.9) {
  cdf <- cumsum(w) / sum(w); tail <- (1 - level) / 2
  c(theta[which(cdf >= tail - 1e-12)[1]], theta[which(cdf >= 1 - tail - 1e-12)[1]])
}

appProbFisher <- function(item, theta, h = 1e-4) {
  t0 <- matrix(theta, ncol = 1)
  p0 <- as.matrix(mirt::probtrace(item, t0))
  pp <- as.matrix(mirt::probtrace(item, matrix(theta + h, ncol = 1)))
  pm <- as.matrix(mirt::probtrace(item, matrix(theta - h, ncol = 1)))
  if (any(!is.finite(p0)) || any(p0 < -1e-8) || any(abs(rowSums(p0) - 1) > 1e-5)) stop("invalid response-category probabilities")
  d <- (pp - pm) / (2 * h)
  pmax(rowSums(d^2 / pmax(p0, 1e-10)), 0)
}

appInfoMatrix <- function(fit, theta) {
  ids <- mirt::extract.mirt(fit, "itemnames")
  out <- t(vapply(seq_along(ids), function(j) {
    item <- mirt::extract.item(fit, j)
    native <- tryCatch(as.numeric(mirt::iteminfo(item, Theta = matrix(theta, ncol = 1))), error = function(e) NULL)
    if (!is.null(native) && length(native) == length(theta) && all(is.finite(native)) && all(native >= -1e-8))
      pmax(native, 0)
    else appProbFisher(item, theta)
  }, numeric(length(theta))))
  rownames(out) <- ids
  out
}

appAssemble <- function(information, length, objective = c("average", "maximin", "minimax"), target = NULL, weights = NULL,
                        content = NULL, quota = NULL, include = NULL, exclude = NULL, enemy = NULL, shape = NULL) {
  objective <- match.arg(objective)
  I <- as.matrix(information); n <- nrow(I); K <- ncol(I); ids <- rownames(I)
  if (is.null(weights)) weights <- rep(1, K)
  weights <- weights / sum(weights)
  if (is.null(shape)) shape <- rep(1, K)
  if (length(shape) != K || any(!is.finite(shape)) || any(shape < 0) || sum(shape) <= 0) stop("the shape of the information is not usable")
  free_height <- objective == "minimax" && is.null(target)
  if (objective == "minimax" && !free_height && length(target) != K) stop("the target is not usable")
  nx <- switch(objective, average = 0L, maximin = 1L, minimax = if (free_height) 2L else 1L)
  nv <- n + nx
  rows <- list(); dir <- character(); rhs <- numeric()
  add <- function(coef, d, r) { rows[[length(rows) + 1]] <<- coef; dir <<- c(dir, d); rhs <<- c(rhs, r) }
  vec <- function(items = rep(0, n), extra = rep(0, nx)) c(items, extra)
  add(vec(rep(1, n)), "==", length)
  if (!is.null(quota))
    for (g in names(quota)) add(vec(as.numeric(content == g)), "==", quota[[g]])
  if (!is.null(enemy) && nrow(enemy) > 0)
    for (r in seq_len(nrow(enemy))) { v <- rep(0, n); v[match(enemy[r, 1], ids)] <- 1; v[match(enemy[r, 2], ids)] <- 1; add(vec(v), "<=", 1) }
  for (id in include) { v <- rep(0, n); v[match(id, ids)] <- 1; add(vec(v), "==", 1) }
  for (id in exclude) { v <- rep(0, n); v[match(id, ids)] <- 1; add(vec(v), "==", 0) }
  if (objective == "maximin")
    for (k in seq_len(K)) add(c(I[, k], -shape[k]), ">=", 0)
  if (objective == "minimax" && !free_height)
    for (k in seq_len(K)) { add(c(I[, k], -1), "<=", target[k]); add(c(I[, k], 1), ">=", target[k]) }
  if (free_height)
    for (k in seq_len(K)) { add(c(I[, k], -shape[k], -1), "<=", 0); add(c(I[, k], -shape[k], 1), ">=", 0) }
  obj <- switch(objective, average = as.vector(I %*% weights), maximin = c(rep(0, n), 1),
                minimax = if (free_height) c(rep(0, n), 0, 1) else c(rep(0, n), 1))
  types <- c(rep("B", n), rep("C", nx))
  sol <- Rglpk::Rglpk_solve_LP(obj, do.call(rbind, rows), dir, rhs, types = types,
                               max = objective %in% c("average", "maximin"))
  if (!identical(as.integer(sol$status), 0L)) stop("no feasible test: the constraints cannot be met together")
  chosen <- which(sol$solution[seq_len(n)] > 0.5)
  tif <- as.numeric(colSums(I[chosen, , drop = FALSE]))
  height <- switch(objective, average = NA_real_, maximin = min(tif[shape > 0] / shape[shape > 0]),
                   minimax = if (free_height) as.numeric(sol$solution[n + 1L]) else NA_real_)
  if (free_height) target <- height * shape
  list(selected = ids[chosen], index = chosen, tif = tif,
       value = switch(objective, average = sum(weights * tif), maximin = height, minimax = max(abs(tif - target))),
       height = height, weights = weights, target = target, shape = shape)
}

appScoreMap <- function(fit, length, lower = -8, upper = 8, points = 3201L) {
  grid <- seq(lower, upper, length.out = points)
  n <- mirt::extract.mirt(fit, "nitems")
  score <- tryCatch(as.numeric(mirt::expected.test(fit, matrix(grid, ncol = 1))) * length / n, error = function(e) NULL)
  if (is.null(score) || !all(is.finite(score)) || any(diff(score) < -1e-9)) return(NULL)
  list(grid = grid, score = score,
       toScore = function(theta) stats::approx(grid, score, xout = theta, rule = 1)$y,
       toTheta = function(x) stats::approx(score + seq_along(score) * 1e-12, grid, xout = x, rule = 1)$y)
}

appLinkTypes <- c("Rasch", "2PL", "3PL", "graded", "gpcm", "nominal")
appLinkDich  <- c("Rasch", "2PL", "3PL")

appItemTypes <- function(model) as.character(mirt::extract.mirt(model, "itemtype"))

appLinkProblem <- function(source, target, anchors, method, engine) {
  types <- unique(c(appItemTypes(source), appItemTypes(target)))
  bad <- setdiff(types, appLinkTypes)
  if (length(bad))
    return(sprintf("There is no linking method for the item type%s %s. The linear linking (target = A * source + B) is available for the Rasch, 1PL, 2PL and 3PL models, the graded response model, the generalized partial credit model, the nominal response model and tests that mix them.",
                   if (length(bad) > 1) "s" else "", paste(bad, collapse = ", ")))
  if (engine == "equateIRT" && any(!types %in% appLinkDich))
    return("The package equateIRT links the dichotomous models (Rasch, 1PL, 2PL, 3PL) only.")
  if (engine == "equateIRT" && length(types) != 1L)
    return("The package equateIRT needs the same model for both forms.")
  if (method %in% c("MM", "MS") && "nominal" %in% types)
    return("The mean-mean and mean-sigma methods use the locations of the items, which nominal items do not have. Use the Haebara or the Stocking-Lord method.")
  if (method == "MG" && engine != "equateIRT")
    return("The mean-geometric mean method is available with the package equateIRT only.")
  its_s <- as.character(mirt::extract.mirt(source, "itemnames")); its_t <- as.character(mirt::extract.mirt(target, "itemnames"))
  if (length(anchors) < 2L || anyNA(anchors) || anyDuplicated(anchors) || !all(anchors %in% its_s) || !all(anchors %in% its_t))
    return("At least two items that are in both forms are needed as anchors.")
  if (!identical(appItemTypes(source)[match(anchors, its_s)], appItemTypes(target)[match(anchors, its_t)]))
    return("The anchor items must have the same item type in both forms.")
  ks <- mirt::extract.mirt(source, "K")[match(anchors, its_s)]; kt <- mirt::extract.mirt(target, "K")[match(anchors, its_t)]
  if (!identical(as.integer(ks), as.integer(kt)))
    return("The anchor items must have the same number of response categories in both forms.")
  NULL
}

appLink <- function(source, target, anchors, method = c("SL", "HB", "MM", "MS", "MG"), engine = c("plink", "equateIRT"),
                    symmetric = FALSE) {
  method <- match.arg(method); engine <- match.arg(engine)
  problem <- appLinkProblem(source, target, anchors, method, engine)
  if (!is.null(problem)) stop(problem, call. = FALSE)
  its_s <- as.character(mirt::extract.mirt(source, "itemnames")); its_t <- as.character(mirt::extract.mirt(target, "itemnames"))
  V <- matrix(NA_real_, 2L, 2L, dimnames = list(c("A", "B"), c("A", "B")))
  if (engine == "plink") {
    forms <- mirt::read.mirt(list(source = source, target = target))
    common <- cbind(match(anchors, its_s), match(anchors, its_t))
    combined <- plink::combine.pars(forms, common, grp.names = c("source", "target"))
    args <- list(combined, method = method, rescale = method, base.grp = 2L, symmetric = symmetric)
    if (method %in% c("HB", "SL")) args$startvals <- c(1, 0)
    raw <- suppressWarnings(do.call(plink::plink, args))
    co <- as.matrix(plink::link.con(raw, method = method))
    A <- as.numeric(co[1L, 1L]); B <- as.numeric(co[1L, 2L])
  } else {
    name <- switch(method, MM = "mean-mean", MG = "mean-gmean", MS = "mean-sigma", HB = "Haebara", SL = "Stocking-Lord")
    models <- equateIRT::modIRT(est.mods = list(source, target), names = c("source", "target"), display = FALSE)
    raw <- equateIRT::direc(mods = models, which = c("source", "target"), method = name, items.select = anchors)
    A <- as.numeric(raw$A); B <- as.numeric(raw$B)
    if (!is.null(raw$varAB) && identical(dim(raw$varAB), c(2L, 2L))) { V <- raw$varAB; dimnames(V) <- list(c("A", "B"), c("A", "B")) }
  }
  if (!is.finite(A) || !is.finite(B) || A <= 0) stop("The linking did not give usable constants: look at the anchor items and at the fit of the models.", call. = FALSE)
  list(A = A, B = B, vcov = V, method = method, engine = engine, anchors = anchors, raw = raw, source = source, target = target)
}

appExpected <- function(model, theta, items = NULL) {
  nm <- as.character(mirt::extract.mirt(model, "itemnames")); if (is.null(items)) items <- nm
  out <- matrix(0, length(theta), length(items), dimnames = list(NULL, items))
  for (k in seq_along(items))
    out[, k] <- as.numeric(mirt::expected.item(mirt::extract.item(model, match(items[k], nm)), Theta = matrix(theta, ncol = 1), min = 0))
  out
}

appMaxScore <- function(model) sum(mirt::extract.mirt(model, "K") - 1L)

appTrueScore <- function(link) {
  S <- link$source; Tg <- link$target
  tcc <- function(model, th) rowSums(appExpected(model, th))
  maxs <- appMaxScore(S)
  out <- data.frame(score = 0:maxs, theta = NA_real_, theta_target = NA_real_, equated = NA_real_)
  lo <- -12; hi <- 12
  for (x in 1:(maxs - 1)) {
    th <- tryCatch(stats::uniroot(function(t) tcc(S, t) - x, c(lo, hi), tol = 1e-8)$root, error = function(e) NA_real_)
    if (is.finite(th)) { out$theta[x + 1] <- th; out$theta_target[x + 1] <- link$A * th + link$B; out$equated[x + 1] <- tcc(Tg, link$A * th + link$B) }
  }
  out$equated[1] <- 0; out$equated[maxs + 1] <- appMaxScore(Tg)
  out
}

appScoreDist <- function(model, theta, weights) {
  nit <- mirt::extract.mirt(model, "nitems"); dist <- NULL
  for (i in seq_len(nit)) {
    P <- as.matrix(mirt::probtrace(mirt::extract.item(model, i), matrix(theta, ncol = 1)))
    if (is.null(dist)) dist <- P
    else {
      K <- ncol(P); old <- ncol(dist); new <- matrix(0, nrow(P), old + K - 1)
      for (k in seq_len(K)) new[, k:(k + old - 1)] <- new[, k:(k + old - 1)] + dist * P[, k]
      dist <- new
    }
  }
  as.numeric(crossprod(dist, weights / sum(weights)))
}

appObservedScore <- function(link, points = 61L) {
  th <- seq(-5, 5, length.out = points); w <- stats::dnorm(th)
  fs <- appScoreDist(link$source, th, w); ft <- appScoreDist(link$target, link$A * th + link$B, w)
  pr <- function(f) cumsum(f) - f / 2
  ys <- seq_along(ft) - 1
  eq <- stats::approx(x = pr(ft), y = ys, xout = pr(fs), rule = 2, ties = "ordered")$y
  data.frame(score = seq_along(fs) - 1, source = fs, target_score = eq)
}

appAnchorTable <- function(link, points = 81L) {
  th <- seq(-4, 4, length.out = points); w <- stats::dnorm(th); w <- w / sum(w)
  es <- appExpected(link$source, th, link$anchors); et <- appExpected(link$target, link$A * th + link$B, link$anchors)
  d <- es - et
  data.frame(item = link$anchors, rmsd = sqrt(colSums(w * d^2)), max = apply(abs(d), 2, max), stringsAsFactors = FALSE)
}

appAnchorPars <- function(link) {
  types <- unique(c(appItemTypes(link$source), appItemTypes(link$target)))
  if (any(!types %in% c("Rasch", "2PL", "3PL"))) return(NULL)
  cs <- mirt::coef(link$source, IRTpars = TRUE, simplify = TRUE)$items; ct <- mirt::coef(link$target, IRTpars = TRUE, simplify = TRUE)$items
  a <- link$anchors
  data.frame(item = a, a_source = cs[a, "a"] / link$A, a_target = ct[a, "a"], b_source = link$A * cs[a, "b"] + link$B, b_target = ct[a, "b"],
             stringsAsFactors = FALSE)
}

appDriftTypes <- c("Rasch", "2PL", "3PL", "graded", "gpcm")

appAnchorDrift <- function(link, se_source = NULL, se_target = NULL) {
  types <- unique(c(appItemTypes(link$source), appItemTypes(link$target)))
  if (any(!types %in% appDriftTypes)) return(NULL)
  pick <- function(model, se_model) {
    its <- as.character(mirt::extract.mirt(model, "itemnames"))
    cf <- mirt::coef(model, IRTpars = TRUE, simplify = FALSE)
    se <- if (!is.null(se_model)) tryCatch(mirt::coef(se_model, IRTpars = TRUE, printSE = TRUE, simplify = FALSE), error = function(e) NULL) else NULL
    out <- lapply(link$anchors, function(it) {
      m <- cf[[match(it, its)]]; m <- m[1L, , drop = FALSE]
      bcols <- grep("^b[0-9]*$", colnames(m))
      s <- if (!is.null(se)) se[[match(it, its)]] else NULL
      list(a = if ("a" %in% colnames(m)) as.numeric(m[1L, "a"]) else NA_real_, b = mean(as.numeric(m[1L, bcols]), na.rm = TRUE),
           se_a = if (!is.null(s) && "a" %in% colnames(s)) as.numeric(s["SE", "a"]) else NA_real_,
           se_b = if (!is.null(s) && length(bcols) == 1L && "b" %in% colnames(s)) as.numeric(s["SE", "b"]) else NA_real_)
    })
    names(out) <- link$anchors
    out
  }
  ps <- pick(link$source, se_source); pt <- pick(link$target, se_target)
  A <- link$A; B <- link$B
  g <- function(x, f) vapply(x, function(e) e[[f]], 0)
  db <- g(pt, "b") - (A * g(ps, "b") + B)
  seb <- sqrt(g(pt, "se_b")^2 + A^2 * g(ps, "se_b")^2)
  tab <- data.frame(item = link$anchors, par = "b", drift = db, se = seb, stringsAsFactors = FALSE)
  if (!all(types == "Rasch")) {
    da <- g(pt, "a") - g(ps, "a") / A
    sea <- sqrt(g(pt, "se_a")^2 + g(ps, "se_a")^2 / A^2)
    tab <- rbind(data.frame(item = link$anchors, par = "a", drift = da, se = sea, stringsAsFactors = FALSE), tab)
  }
  tab$se[!is.finite(tab$se)] <- NA_real_
  list(table = tab, polytomous = any(types %in% c("graded", "gpcm")))
}

secPairs <- function(rows, keys, possible, directed = TRUE) {
  ok <- data.frame(first = character(), second = character(), stringsAsFactors = FALSE)
  bad <- character()
  for (r in rows) {
    a <- trimws(as.character(if (is.null(r[[keys[1]]])) "" else r[[keys[1]]]))
    b <- trimws(as.character(if (is.null(r[[keys[2]]])) "" else r[[keys[2]]]))
    if (!nzchar(a) || !nzchar(b)) next
    if (a == b) { bad <- c(bad, paste0(a, " and ", b, " (the same examinee)")); next }
    unknown <- c(a, b)[!c(a, b) %in% possible]
    if (length(unknown)) { bad <- c(bad, paste0(a, " and ", b, " (", paste(unknown, collapse = " and "), " not found)")); next }
    if (!directed) { s <- sort(c(a, b)); a <- s[1]; b <- s[2] }
    ok[nrow(ok) + 1L, ] <- c(a, b)
  }
  list(pairs = unique(ok), bad = bad)
}

secPersons <- function(rows, key, possible) {
  keep <- character(); bad <- character()
  for (r in rows) {
    v <- if (is.list(r)) r[[key]] else r
    a <- trimws(as.character(if (is.null(v) || !length(v)) "" else v[1]))
    if (is.na(a) || !nzchar(a)) next
    if (a %in% possible) keep <- c(keep, a) else bad <- c(bad, paste0(a, " (not found)"))
  }
  list(persons = unique(keep), bad = bad)
}

secPbPmf <- function(q) {
  if (anyNA(q) || any(q < 0 | q > 1)) stop("Invalid probabilities")
  f <- 1
  for (p in q) f <- c(f * (1 - p), 0) + c(0, f * p)
  f / sum(f)
}
secPbUpper <- function(q, observed) {
  f <- secPbPmf(q)
  sum(f[seq.int(observed + 1L, length(f))])
}
secSoftmax <- function(v) { w <- exp(v - max(v)); w / sum(w) }

secProbs <- function(model, theta, nitems) {
  Theta <- matrix(theta, ncol = 1)
  lapply(seq_len(nitems), function(j) as.matrix(mirt::probtrace(mirt::extract.item(model, j), Theta)))
}

secScoreProbs <- function(probs, kind, correct = NULL) {
  if (!identical(kind, "nested")) return(probs)
  lapply(seq_along(probs), function(j) { p <- probs[[j]][, correct[j]]; cbind(1 - p, p) })
}

secPsi <- function(model, kind, items, K = 2L, correct = NULL) {
  J <- length(items)
  if (identical(kind, "gpcm")) {
    pp <- as.data.frame(mirt::coef(model, simplify = TRUE, IRTpars = TRUE)$items)
    bn <- paste0("b", seq_len(K - 1L))
    slope <- intersect(c("a", "a1"), names(pp))[1]
    if (is.na(slope) || !all(bn %in% names(pp))) stop("Unexpected parameter names of the generalized partial credit model")
    shift <- if ("c" %in% names(pp)) pp$c else 0
    psi <- cbind(a = pp[[slope]], c0 = 0, as.matrix(pp[, bn, drop = FALSE]) + shift)
    colnames(psi) <- c("a", paste0("c", 0:(K - 1L)))
  } else if (identical(kind, "nested")) {
    pp <- mirt::coef(model, simplify = TRUE, IRTpars = FALSE)$items
    if (!all(c("a1", "d", "g") %in% colnames(pp))) stop("Unexpected parameter names of the nested logistic model")
    psi <- cbind(a = pp[, "a1"], b = -pp[, "d"] / pp[, "a1"], c = pp[, "g"])
  } else {
    pp <- mirt::coef(model, simplify = TRUE, IRTpars = TRUE)$items
    if (!all(c("a", "b", "g") %in% colnames(pp))) stop("Unexpected parameter names of the logistic model")
    psi <- cbind(a = pp[, "a"], b = pp[, "b"], c = pp[, "g"])
  }
  rownames(psi) <- items
  probe <- c(-1.7, -0.2, 0.9, 2)
  for (j in seq_len(J)) {
    ref <- as.matrix(mirt::probtrace(mirt::extract.item(model, j), matrix(probe, ncol = 1)))
    if (identical(kind, "gpcm")) {
      calc <- t(vapply(probe, function(th) {
        aa <- psi[j, "a"]; steps <- as.numeric(psi[j, paste0("c", 0:(K - 1L))])
        secSoftmax((0:(K - 1L)) * aa * th - aa * cumsum(steps))
      }, numeric(K)))
      target <- ref
    } else {
      calc <- psi[j, "c"] + (1 - psi[j, "c"]) * stats::plogis(psi[j, "a"] * (probe - psi[j, "b"]))
      target <- if (identical(kind, "nested")) as.numeric(ref[, correct[j]]) else as.numeric(ref[, 2L])
    }
    if (any(!is.finite(calc)) || max(abs(calc - target)) > 1e-4)
      stop(sprintf("the parameters of item %s could not be converted for the statistics (the model is not one that they cover)", items[j]))
  }
  psi
}

secExtract <- function(ans, row = "1-2") {
  if (!(row %in% rownames(ans$pval))) stop("The requested pair is absent from the output of the package aberrance")
  out <- list()
  for (m in colnames(ans$pval)) {
    out[[paste0("stat_", m)]] <- unname(ans$stat[row, m])
    out[[paste0("p_", m)]] <- unname(ans$pval[row, m])
  }
  as.data.frame(out, check.names = FALSE)
}

secPairTests <- function(scores, psi, theta, pairs, ids, alpha, directed) {
  methods <- if (directed) c("OMG_S", "GBT_S") else c("OMG_S", "WOMG_S", "GBT_S", "M4_S")
  out <- vector("list", nrow(pairs))
  for (k in seq_len(nrow(pairs))) {
    i <- match(pairs$first[k], ids); v <- match(pairs$second[k], ids)
    x <- scores[c(i, v), , drop = FALSE]; xi <- cbind(theta = theta[c(i, v)])
    ans <- if (directed) aberrance::detect_ac(method = methods, psi = psi, xi = xi, x = x, alpha = alpha)
           else aberrance::detect_as(method = methods, psi = psi, xi = xi, x = x, alpha = alpha)
    out[[k]] <- secExtract(ans, "1-2")
  }
  out <- do.call(rbind, out)
  for (m in methods) out[[paste0("flag_", m)]] <- !is.na(out[[paste0("p_", m)]]) & out[[paste0("p_", m)]] <= alpha
  cbind(pairs, out)
}

secPkTests <- function(scores, psi, kind, ci, people, ids, alpha, guessing = FALSE) {
  methods <- if (guessing) c("L_S", "S_S", "W_S") else c("L_S", "ML_S", "LR_S", "S_S", "W_S")
  x <- scores[match(people, ids), , drop = FALSE]
  ans <- aberrance::detect_pk(method = methods, ci = ci, psi = psi, x = x, alpha = alpha)
  out <- data.frame(person = people, stringsAsFactors = FALSE)
  for (m in colnames(ans$pval)) {
    out[[paste0("stat_", m)]] <- unname(ans$stat[, m])
    out[[paste0("p_", m)]] <- unname(ans$pval[, m])
    out[[paste0("flag_", m)]] <- !is.na(out[[paste0("p_", m)]]) & out[[paste0("p_", m)]] <= alpha
  }
  out
}

secMatchTests <- function(tab, resp, probs, ids, directed) {
  J <- ncol(resp)
  tab$n_matches <- integer(nrow(tab)); tab$expected_matches <- numeric(nrow(tab)); tab$p_exact <- numeric(nrow(tab))
  for (k in seq_len(nrow(tab))) {
    s <- match(tab$first[k], ids); v <- match(tab$second[k], ids)
    q <- vapply(seq_len(J), function(j) {
      if (directed) probs[[j]][v, resp[s, j]] else sum(probs[[j]][s, ] * probs[[j]][v, ])
    }, numeric(1))
    m <- sum(resp[s, ] == resp[v, ])
    tab$n_matches[k] <- m; tab$expected_matches[k] <- sum(q); tab$p_exact[k] <- secPbUpper(q, m)
  }
  tab
}

secPopMatrices <- function(idx, score_probs) {
  J <- length(score_probs); N <- nrow(idx)
  Ks <- vapply(score_probs, ncol, 1L); off <- c(0L, cumsum(Ks))
  X <- matrix(0, N, sum(Ks)); P <- matrix(0, N, sum(Ks))
  Q <- matrix(0, N, sum(Ks^2)); qoff <- c(0L, cumsum(Ks^2))
  for (j in seq_len(J)) {
    cols <- off[j] + seq_len(Ks[j]); ok <- !is.na(idx[, j])
    pj <- score_probs[[j]]; pj[!ok, ] <- 0
    P[, cols] <- pj
    X[cbind(which(ok), off[j] + idx[ok, j])] <- 1
    Q[, qoff[j] + seq_len(Ks[j]^2)] <- do.call(cbind, lapply(seq_len(Ks[j]), function(k) pj[, k] * pj))
  }
  list(X = X, P = P, Q = Q, A = (!is.na(idx)) * 1, Ks = Ks)
}

secPopZ <- function(mats, rows, cols, directed) {
  X <- mats$X[rows, , drop = FALSE]; P <- mats$P[rows, , drop = FALSE]
  M <- X %*% t(mats$X[cols, , drop = FALSE])
  if (directed) {
    E <- X %*% t(mats$P[cols, , drop = FALSE]); V <- E - X %*% t(mats$P[cols, , drop = FALSE]^2)
  } else {
    E <- P %*% t(mats$P[cols, , drop = FALSE]); V <- E - mats$Q[rows, , drop = FALSE] %*% t(mats$Q[cols, , drop = FALSE])
  }
  Z <- (M - E) / sqrt(V); Z[!is.finite(Z) | V < 1e-8] <- NA_real_
  list(z = Z, m = M, shared = mats$A[rows, , drop = FALSE] %*% t(mats$A[cols, , drop = FALSE]))
}

secPopScan <- function(mats, crit, save = NULL, keep = 50000L, chunk = 200L, kinds = c("sim", "cop")) {
  N <- nrow(mats$X); breaks <- seq(-8, 8, by = 0.05); nbin <- length(breaks) - 1L
  new_kind <- function() list(h = numeric(nbin), n = 0, k = 0, involved = logical(N), count = numeric(N), parts = list(), thr = -Inf, size = 0L)
  acc <- list(sim = new_kind(), cop = new_kind())
  trim <- function(a) {
    all <- do.call(rbind, a$parts)
    if (!is.null(all) && nrow(all) > keep) { all <- all[order(all$z, decreasing = TRUE)[seq_len(keep)], , drop = FALSE]; a$thr <- min(all$z) }
    a$parts <- if (is.null(all)) list() else list(all); a$size <- if (is.null(all)) 0L else nrow(all); a
  }
  for (b in seq_len(ceiling(N / chunk))) {
    R <- seq((b - 1L) * chunk + 1L, min(N, b * chunk))
    below <- outer(R, seq_len(N), "<")
    for (w in kinds) {
      pz <- secPopZ(mats, R, seq_len(N), directed = identical(w, "cop"))
      Z <- pz$z; Z[cbind(seq_along(R), R)] <- NA_real_
      if (identical(w, "sim")) Z[!below] <- NA_real_
      a <- acc[[w]]; ok <- is.finite(Z); z <- Z[ok]
      a$h <- a$h + tabulate(findInterval(pmin(pmax(z, breaks[1L] + 1e-9), breaks[nbin + 1L] - 1e-9), breaks), nbin)
      a$n <- a$n + length(z)
      hit <- which(!is.na(Z) & Z >= crit, arr.ind = TRUE); a$k <- a$k + nrow(hit)
      if (nrow(hit)) { a$involved[R[unique(hit[, 1L])]] <- TRUE; a$involved[unique(hit[, 2L])] <- TRUE }
      if (!is.null(save[[w]])) {
        fl <- !is.na(Z) & Z >= save[[w]]$z
        if (any(fl)) {
          if (identical(w, "sim")) { a$count[R] <- a$count[R] + rowSums(fl); a$count <- a$count + colSums(fl) }
          else a$count <- a$count + colSums(fl)
        }
      }
      sel <- which(!is.na(Z) & Z > a$thr)
      if (length(sel)) {
        nr <- length(R)
        a$parts[[length(a$parts) + 1L]] <- data.frame(i = R[(sel - 1L) %% nr + 1L], j = (sel - 1L) %/% nr + 1L, z = Z[sel], m = pz$m[sel], shared = pz$shared[sel])
        a$size <- a$size + length(sel)
        if (a$size > 2L * keep) a <- trim(a)
      }
      acc[[w]] <- a
    }
  }
  for (w in kinds) {
    a <- trim(acc[[w]]); top <- if (length(a$parts)) a$parts[[1L]] else data.frame(i = integer(), j = integer(), z = numeric(), m = numeric(), shared = numeric())
    acc[[w]] <- list(h = a$h, n = a$n, k = a$k, involved = a$involved, count = a$count, top = top[order(top$z, decreasing = TRUE), , drop = FALSE])
  }
  c(list(breaks = breaks, N = N, crit = crit), acc[kinds])
}

secHistQuantile <- function(h, breaks, probs) {
  cum <- cumsum(h); tot <- cum[length(cum)]
  vapply(probs, function(p) {
    k <- which(cum >= p * tot)[1L]; if (is.na(k)) return(NA_real_)
    before <- if (k > 1L) cum[k - 1L] else 0
    breaks[k] + (breaks[k + 1L] - breaks[k]) * (p * tot - before) / max(h[k], 1)
  }, 1)
}

secBH <- function(p, m, alpha) {
  if (!length(p)) return(0L)
  ok <- which(sort(p) <= seq_along(p) * alpha / m)
  if (length(ok)) max(ok) else 0L
}

secPopNull <- function(mats, idx, max_pairs = 3000L, seed = 1L) {
  N <- nrow(idx); J <- ncol(idx)
  total <- N * (N - 1) / 2
  if (total <= max_pairs) {
    pr <- t(utils::combn(N, 2L))
  } else {
    old <- if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) get(".Random.seed", envir = globalenv()) else NULL
    on.exit(if (!is.null(old)) assign(".Random.seed", old, envir = globalenv()), add = TRUE)
    set.seed(seed)
    i <- sample.int(N, max_pairs * 2L, replace = TRUE); v <- sample.int(N, max_pairs * 2L, replace = TRUE)
    keep <- which(i != v)[seq_len(max_pairs)]
    pr <- cbind(pmin(i[keep], v[keep]), pmax(i[keep], v[keep]))
  }
  Ks <- mats$Ks; off <- c(0L, cumsum(Ks))
  S <- vapply(seq_len(J), function(j) { cols <- off[j] + seq_len(Ks[j]); rowSums(mats$P[pr[, 1L], cols, drop = FALSE] * mats$P[pr[, 2L], cols, drop = FALSE]) }, numeric(nrow(pr)))
  if (!is.matrix(S)) S <- matrix(S, nrow = nrow(pr))
  obs <- rowSums(mats$X[pr[, 1L], , drop = FALSE] * mats$X[pr[, 2L], , drop = FALSE])
  nul <- rep(0, J + 1L)
  for (k in seq_len(nrow(pr))) nul <- nul + secPbPmf(pmin(pmax(S[k, ], 0), 1)) / nrow(pr)
  list(observed = tabulate(obs + 1L, nbins = J + 1L) / nrow(pr), expected = nul, pairs = nrow(pr), all = total <= max_pairs, J = J)
}

secZeq <- function(p) stats::qnorm(pmin(pmax(p, 1e-16), 1 - 1e-16), lower.tail = FALSE)

secOrderByZ <- function(Z) {
  n <- nrow(Z); if (n < 3L) return(seq_len(n))
  S <- pmax(Z, t(Z), na.rm = TRUE); S[is.na(S)] <- 0; diag(S) <- max(S, 0)
  d <- stats::as.dist(max(S) - S)
  stats::hclust(d, "average")$order
}

SEC_MAX_SCAN <- 12000L
SEC_MAX_HEAT <- 400L
SEC_MAX_FLAG_CAND <- 5000L

secSelectPairs <- function(top, mode, n, value, exact = NULL, exclude = integer(), cap_rows = 500L, cap_cand = 1000L, keep = 50000L) {
  before <- nrow(top)
  if (length(exclude) && nrow(top)) top <- top[!(top$i %in% exclude | top$j %in% exclude), , drop = FALSE]
  top$zc <- top$z
  among <- FALSE; lost <- 0L
  if (!is.null(exact) && nrow(top)) {
    cand <- utils::head(top, cap_cand)
    zc <- exact(cand)
    lost <- sum(!is.finite(zc))
    cand$zc <- zc; cand <- cand[is.finite(zc), , drop = FALSE]
    top <- cand[order(cand$zc, decreasing = TRUE), , drop = FALSE]
    among <- TRUE
  }
  hit <- if (mode %in% c("above", "below")) top[is.finite(top$zc) & top$zc >= value, , drop = FALSE] else utils::head(top, max(0L, as.integer(n)))
  total <- nrow(hit)
  list(pairs = utils::head(hit, cap_rows), total = total, among = among, lost = lost, cap_cand = cap_cand,
       truncated = !among && (mode %in% c("above", "below")) && before >= keep && total == nrow(top))
}

secFlagFromPairs <- function(pairs, N, directed) {
  out <- logical(N)
  if (nrow(pairs)) { out[pairs$j] <- TRUE; if (!directed) out[pairs$i] <- TRUE }
  out
}

secFlagRule <- function(m, shared, n, unit) if (identical(unit, "pct")) m > n / 100 * shared else m > n

secFlagCount <- function(pairs, N, directed) {
  out <- numeric(N)
  if (nrow(pairs)) {
    cj <- tabulate(pairs$j, nbins = N); out <- out + cj
    if (!directed) out <- out + tabulate(pairs$i, nbins = N)
  }
  out
}

secHeatBlocks <- function(mats, ord, size, directed, chunk = 200L) {
  N <- length(ord); nb <- as.integer(ceiling(N / size))
  cell <- matrix(-Inf, nb, nb)
  pad <- nb * size - N
  for (b in seq_len(ceiling(N / chunk))) {
    pos <- seq((b - 1L) * chunk + 1L, min(N, b * chunk))
    Z <- secPopZ(mats, ord[pos], ord, directed)$z
    Z[cbind(seq_along(pos), pos)] <- NA_real_
    if (!directed) Z[!outer(pos, seq_len(N), ">")] <- NA_real_
    Z[is.na(Z)] <- -Inf
    if (pad > 0L) Z <- cbind(Z, matrix(-Inf, nrow(Z), pad))
    A <- array(Z, c(nrow(Z), size, nb))
    cm <- apply(A, c(1L, 3L), max)
    if (nb == 1L) cm <- matrix(cm, nrow(Z), 1L)
    rb <- ceiling(pos / size)
    for (r in unique(rb)) cell[r, ] <- pmax(cell[r, ], apply(cm[rb == r, , drop = FALSE], 2L, max))
  }
  cell[!is.finite(cell)] <- NA_real_
  cell
}

desVarCol <- function(k) paste0("dv", k)

desNumbers <- function(txt) {
  txt <- gsub(",", ".", trimws(as.character(txt)), fixed = TRUE)
  num <- suppressWarnings(as.numeric(txt))
  if (any(is.na(num))) NULL else num
}

desScore <- function(raw, group, keys) {
  if (is.null(keys)) {
    ok <- raw[!is.na(raw)]
    if (length(ok) && any(!(ok %in% c(0, 1))))
      return(list(problem = paste0("The responses are not scored: fill in the table \"Scoring key\" (the correct answer of every item), ",
                                   "or use items with the responses 0 and 1.")))
    return(list(scored = raw))
  }
  scored <- raw * NA
  lv <- names(keys)
  g <- as.character(group)
  for (l in lv) {
    rows <- which(g == l)
    if (!length(rows)) next
    key <- keys[[l]]
    for (j in seq_len(ncol(raw)))
      scored[rows, j] <- ifelse(is.na(raw[rows, j]), NA, as.numeric(raw[rows, j] == key[j]))
  }
  list(scored = scored)
}

desContr <- function(f) {
  mm <- stats::model.matrix(~ f)[, -1L, drop = FALSE]
  colnames(mm) <- sub("^f", "", colnames(mm)); rownames(mm) <- NULL
  mm
}

desDesign <- function(spec) {
  items <- spec$items
  groups <- if (length(spec$groups) >= 2L) spec$groups else character()
  glev <- if (length(groups)) groups else "all"
  rows <- list()
  notes <- character()
  keep <- integer()
  cols <- list()
  for (k in seq_along(spec$vars)) {
    v <- spec$vars[[k]]
    if (is.null(v)) next
    vals <- v$values
    if (is.null(dim(vals))) vals <- matrix(as.character(vals[items]), length(items), 1L, dimnames = list(items, glev[1]))
    vals <- vals[items, glev, drop = FALSE]
    empty <- is.na(vals) | !nzchar(trimws(vals))
    if (any(empty)) {
      at <- which(empty, arr.ind = TRUE)
      where <- sprintf("%s%s", items[at[, 1]], if (length(groups)) sprintf(" (group %s)", glev[at[, 2]]) else "")
      shown <- paste(utils::head(where, 6L), collapse = ", ")
      return(list(problem = sprintf("The design variable \"%s\" has no value for %s%s. Fill in the table \"Item Design Properties\".", v$name, shown,
                                    if (length(where) > 6L) sprintf(" and %d more", length(where) - 6L) else "")))
    }
    vals[, ] <- trimws(vals)
    num <- desNumbers(vals)
    want <- if (is.null(v$type) || !(v$type %in% c("nominal", "ordinal", "scale"))) "auto" else v$type
    if (identical(want, "scale") && is.null(num)) {
      bad <- unique(as.vector(vals)[is.na(suppressWarnings(as.numeric(gsub(",", ".", as.vector(vals), fixed = TRUE))))])
      return(list(problem = sprintf("The design variable \"%s\" is of the type scale, but its values are not all numbers (%s). Change the type, or correct the values.",
                                    v$name, paste0("\"", utils::head(bad, 3L), "\"", collapse = ", "))))
    }
    type <- if (identical(want, "scale") || (identical(want, "auto") && !is.null(num))) "numeric" else if (identical(want, "ordinal")) "ordinal" else "factor"
    if (identical(type, "numeric")) {
      x <- matrix(num, nrow(vals), ncol(vals), dimnames = dimnames(vals))
      nlev <- length(unique(num))
    } else {
      lv <- unique(as.vector(vals))
      n <- desNumbers(lv)
      lv <- if (!is.null(n)) lv[order(n)] else sort(lv)
      x <- vals
      nlev <- length(lv)
    }
    if (nlev < 2L) {
      notes <- c(notes, sprintf("The design variable \"%s\" has the same value for all items and is left out.", v$name))
      next
    }
    if (length(groups) && all(apply(x, 2, function(z) length(unique(z)) == 1L))) {
      notes <- c(notes, sprintf("The design variable \"%s\" is the same for all items of a group, so it cannot be told from the group effect and is left out.", v$name))
      next
    }
    if (identical(want, "auto") && identical(type, "factor")) {
      isnum <- !is.na(suppressWarnings(as.numeric(gsub(",", ".", as.vector(vals), fixed = TRUE))))
      if (mean(isnum) >= 0.7)
        notes <- c(notes, sprintf("Most values of \"%s\" are numbers, but %s is not, so the variable is treated as categorical.", v$name,
                                  paste0("\"", utils::head(unique(as.vector(vals)[!isnum]), 3L), "\"", collapse = ", ")))
    }
    keep <- c(keep, k)
    varies <- any(apply(x, 1, function(z) length(unique(z)) > 1L))
    decomp <- length(groups) >= 2L && varies
    if (length(groups) >= 2L && !varies)
      notes <- c(notes, sprintf("The design variable \"%s\" does not differ between the groups of an item, so it is an item property and stays as it is.", v$name))
    cols[[desVarCol(k)]] <- list(x = x, type = type, name = v$name, levels = if (identical(type, "numeric")) NULL else lv,
                                 within = varies, decomp = decomp)
  }
  pseudo <- character(); item <- character(); form <- character()
  for (g in glev) for (it in items) {
    pseudo <- c(pseudo, if (length(groups)) sprintf("%s [%s]", it, g) else it)
    item <- c(item, it); form <- c(form, g)
  }
  d <- data.frame(item = factor(item, levels = items), stringsAsFactors = FALSE)
  if (length(groups)) {
    d$form <- factor(form, levels = groups)
    for (i in seq_along(groups)[-1L]) d[[paste0("gd", i)]] <- as.numeric(form == groups[i])
  }
  for (nm in names(cols)) {
    cc <- cols[[nm]]
    vals <- unlist(lapply(glev, function(g) cc$x[items, g]))
    if (identical(cc$type, "numeric")) { d[[nm]] <- as.numeric(vals); next }
    f <- if (identical(cc$type, "ordinal")) factor(vals, levels = cc$levels, ordered = TRUE) else factor(vals, levels = cc$levels)
    d[[paste0("fc", sub("^dv", "", nm))]] <- f
    d[[nm]] <- desContr(f)
  }
  for (nm in names(cols)) {
    cc <- cols[[nm]]
    if (!isTRUE(cc$decomp)) next
    k <- sub("^dv", "", nm)
    if (identical(cc$type, "numeric")) {
      mm <- matrix(d[[nm]], ncol = 1L); lab <- ""
    } else {
      mm <- stats::model.matrix(stats::as.formula(paste("~", nm)), d)[, -1L, drop = FALSE]
      lab <- if (identical(cc$type, "ordinal")) colnames(stats::contr.poly(length(cc$levels)))[seq_len(ncol(mm))] else cc$levels[-1L][seq_len(ncol(mm))]
    }
    keep_j <- integer(); bm <- character()
    for (j in seq_len(ncol(mm))) {
      m <- stats::ave(mm[, j], as.character(d$item))
      if (stats::var(m) < 1e-12) next
      keep_j <- c(keep_j, j)
      d[[sprintf("bm%s_%d", k, length(keep_j))]] <- m
    }
    cols[[nm]]$bm_labels <- lab[keep_j]
    if (!length(keep_j)) { cols[[nm]]$decomp <- FALSE; next }
    X <- stats::model.matrix(stats::as.formula(paste("~ ", paste(names(cols), collapse = " + "), " + ",
                                                    paste(grep(sprintf("^bm%s_[0-9]+$", k), names(d), value = TRUE), collapse = " + "))), d)
    pv <- { q <- base::qr(X); q$pivot[seq_len(q$rank)] }
    bmn <- grep(sprintf("^bm%s_[0-9]+$", k), colnames(X), value = TRUE)
    out <- setdiff(bmn, colnames(X)[pv])
    if (length(out)) {
      for (o in out) d[[o]] <- NULL
      left <- grep(sprintf("^bm%s_[0-9]+$", k), names(d), value = TRUE)
      keep_j <- keep_j[!(sprintf("bm%s_%d", k, seq_along(keep_j)) %in% out)]
      for (i in seq_along(left)) if (left[i] != sprintf("bm%s_%d", k, i)) { d[[sprintf("bm%s_%d", k, i)]] <- d[[left[i]]]; d[[left[i]]] <- NULL }
      cols[[nm]]$bm_labels <- lab[keep_j]
      notes <- c(notes, sprintf("Not all the between-item parts of \"%s\" can be told apart with %d items: %d were left out.", cc$name, length(items), length(out)))
      if (!length(keep_j)) cols[[nm]]$decomp <- FALSE
    }
  }
  rownames(d) <- pseudo
  list(design = d, kept = keep, info = cols, notes = notes, pseudo = pseudo)
}

desClose <- function(terms) {
  out <- list(); seen <- character(); added <- list()
  add <- function(t) {
    k <- paste(t, collapse = ":")
    if (k %in% seen) return(FALSE)
    seen <<- c(seen, k); out[[length(out) + 1L]] <<- t
    TRUE
  }
  for (t in terms) add(t)
  for (t in terms) {
    n <- length(t)
    if (n < 2L) next
    for (m in seq_len(n - 1L)) for (idx in utils::combn(seq_len(n), m, simplify = FALSE))
      if (add(t[idx])) added[[length(added) + 1L]] <- t[idx]
  }
  ord <- order(lengths(out), seq_along(out))
  list(terms = out[ord], added = added)
}

desFormulas <- function(design, spec, kept) {
  dv <- vapply(kept, desVarCol, "")
  grouped <- "form" %in% names(design)
  allowed <- c(if (grouped) "form", dv)
  terms <- spec$terms
  if (is.null(terms)) terms <- list()
  terms <- lapply(terms, function(t) intersect(allowed, t))
  terms <- terms[lengths(terms) > 0L]
  slopes <- intersect(vapply(spec$slopes, desVarCol, ""), dv)
  slopes <- slopes[vapply(slopes, function(s) is.numeric(design[[s]]) && is.null(dim(design[[s]])), TRUE)]
  need <- setdiff(slopes, unlist(terms[lengths(terms) == 1L]))
  closed <- desClose(c(terms, as.list(need)))
  closed$added <- c(as.list(need), closed$added)
  lone <- function(t) identical(t, "form")
  closed$terms <- closed$terms[!vapply(closed$terms, lone, TRUE)]
  closed$added <- closed$added[!vapply(closed$added, lone, TRUE)]
  terms <- closed$terms
  used <- setdiff(unique(unlist(terms)), "form")
  gd <- grep("^gd[0-9]+$", names(design), value = TRUE)
  has_g <- vapply(terms, function(t) "form" %in% t, TRUE)
  gint <- lapply(terms[has_g], function(t) setdiff(t, "form"))
  expand <- function(t) if ("form" %in% t) vapply(gd, function(x) paste(c(setdiff(t, "form"), x), collapse = ":"), "") else paste(t, collapse = ":")
  tl <- unlist(lapply(terms, expand), use.names = FALSE)
  tl_base <- vapply(terms[!has_g], paste, "", collapse = ":")
  bm <- grep("^bm[0-9]+_[0-9]+$", names(design), value = TRUE)
  bm <- bm[paste0("dv", sub("^bm([0-9]+)_.*$", "\\1", bm)) %in% used]
  parts <- c(tl, bm)
  fixed <- stats::as.formula(paste("~ 1", if (length(parts)) paste("+", paste(parts, collapse = " + ")) else ""))
  parts_base <- c(tl_base, bm)
  base_fixed <- stats::as.formula(paste("~ 1", if (length(parts_base)) paste("+", paste(parts_base, collapse = " + ")) else ""))
  rs <- character()
  for (s in slopes) {
    nm <- paste0("rs", sub("^dv", "", s))
    design[[nm]] <- design[[s]] - mean(design[[s]])
    rs <- c(rs, nm)
  }
  ig <- grouped && isTRUE(spec$igdev)
  rint <- isTRUE(spec$rint) || length(rs) > 0L || ig
  random <- list()
  if (rint) {
    re1 <- if (length(rs)) paste("~ 1 +", paste(rs, collapse = " + "), "| item") else "~ 1 | item"
    random <- list(stats::as.formula(re1))
  }
  if (ig) {
    random <- c(random, list(~ 1 | items))
  }
  list(fixed = fixed, base_fixed = base_fixed, gint = gint, random = random, mixed = length(random) > 0L, slopes = slopes, rs = rs, design = design,
       added = closed$added, terms = terms)
}

desLayout <- function(scored, group, items, groups) {
  if (length(groups) < 2L) {
    out <- scored[, items, drop = FALSE]; colnames(out) <- items
    return(out)
  }
  g <- as.character(group)
  cols <- list(); nm <- character()
  for (l in groups) for (it in items) {
    z <- rep(NA_real_, nrow(scored)); r <- g == l & !is.na(g)
    z[r] <- scored[r, it]
    cols[[length(cols) + 1L]] <- z; nm <- c(nm, sprintf("%s [%s]", it, l))
  }
  out <- do.call(cbind, cols); colnames(out) <- nm
  out
}

desStart <- function(lay, design, forms, items, itemtype) {
  m0 <- tryCatch(suppressWarnings(suppressMessages(mirt::mirt(as.data.frame(lay), 1, itemtype = itemtype, verbose = FALSE))), error = function(e) NULL)
  if (is.null(m0)) return(NULL)
  cf <- tryCatch(mirt::coef(m0, simplify = TRUE, IRTpars = FALSE)$items, error = function(e) NULL)
  if (is.null(cf) || !all(rownames(design) %in% rownames(cf))) return(NULL)
  dh <- cf[rownames(design), "d"]; ah <- cf[rownames(design), "a1"]
  ok <- is.finite(dh) & abs(dh) < 8
  if (sum(ok) < 3L) return(NULL)
  dd <- design; dd$.dhat <- dh
  fit <- tryCatch(stats::lm(stats::update(forms$fixed, .dhat ~ .), data = dd[ok, , drop = FALSE]), error = function(e) NULL)
  if (is.null(fit)) return(NULL)
  beta <- stats::coef(fit); beta[is.na(beta)] <- 0
  res <- rep(NA_real_, nrow(design)); res[ok] <- stats::residuals(fit)
  ires <- tapply(res, as.character(design$item), mean, na.rm = TRUE)
  v <- stats::var(ires, na.rm = TRUE)
  a <- tapply(ah[ok], as.character(design$item)[ok], mean)
  list(beta = beta, a = a, var = if (is.finite(v)) min(max(v, 0.05), 1.5) else 0.3)
}

desFlat <- function(design, fixed) {
  mats <- names(design)[vapply(design, function(x) !is.null(dim(x)), TRUE)]
  if (!length(mats)) return(list(design = design, fixed = fixed, map = character()))
  map <- character(); alt <- list()
  for (v in mats) {
    cn <- colnames(design[[v]]); fl <- sprintf("%s_c%d", v, seq_along(cn))
    m <- design[[v]]
    for (j in seq_along(cn)) design[[fl[j]]] <- as.numeric(m[, j])
    design[[v]] <- NULL
    alt[[v]] <- fl; map <- c(map, stats::setNames(paste0(v, cn), fl))
  }
  tl <- attr(stats::terms(fixed), "term.labels")
  out <- unlist(lapply(tl, function(t) {
    parts <- strsplit(t, ":", fixed = TRUE)[[1L]]
    g <- do.call(expand.grid, c(lapply(parts, function(q) if (q %in% names(alt)) alt[[q]] else q), list(stringsAsFactors = FALSE)))
    apply(g, 1L, paste, collapse = ":")
  }), use.names = FALSE)
  list(design = design, fixed = stats::as.formula(paste("~ 1", if (length(out)) paste("+", paste(out, collapse = " + ")) else "")), map = map)
}
desUnflat <- function(nm, map) {
  if (!length(map)) return(nm)
  vapply(nm, function(n) paste(vapply(strsplit(n, ":", fixed = TRUE)[[1L]], function(p) if (p %in% names(map)) unname(map[p]) else p, ""), collapse = ":"), "", USE.NAMES = FALSE)
}

desFit <- function(lay, design, forms, items, itemtype = "2PL", se = TRUE, lr = FALSE, group = NULL, seed = NULL, cycles = NULL) {
  jamirtMirtPatch()
  flat <- desFlat(design, forms$fixed)
  covdata <- data.frame(id = seq_len(nrow(lay)))
  lr.fixed <- ~ 1
  if (lr && !is.null(group)) {
    covdata$group <- factor(group, levels = levels(design$form))
    lr.fixed <- ~ group
  }
  if (!is.null(seed)) set.seed(seed)
  dat <- as.data.frame(lay)
  cons <- NULL
  pv <- mirt::mixedmirt(dat, covdata, 1, fixed = flat$fixed, random = forms$random, itemdesign = flat$design, itemtype = itemtype,
                        lr.fixed = lr.fixed, pars = "values", verbose = FALSE)
  if (identical(itemtype, "2PL") && ncol(lay) > length(items)) {
    ar <- pv[pv$name == "a1", ]
    cons <- lapply(items, function(it) ar$parnum[ar$item %in% rownames(design)[as.character(design$item) == it]])
    cons <- cons[lengths(cons) > 1L]
  }
  rr <- which(pv$item == "RANDOM")
  setvar <- function(p, item_var) {
    for (i in rr) {
      nm <- p$name[i]; parts <- strsplit(sub("^COV_", "", nm), "_")[[1L]]
      p$value[i] <- if (nm == "COV_item_item") item_var else if (length(parts) == 2L && parts[1L] == parts[2L]) 0.01 else 0
    }
    p
  }
  pv0 <- setvar(pv, 0.3)
  better <- function() {
    st <- desStart(lay, flat$design, list(fixed = flat$fixed), items, itemtype)
    p <- setvar(pv, if (is.null(st)) 0.3 else st$var)
    if (!is.null(st)) {
      fx <- which(p$item == rownames(design)[1L] & p$name %in% names(st$beta))
      p$value[fx] <- st$beta[p$name[fx]]
      if (identical(itemtype, "2PL")) {
        ia <- which(p$name == "a1")
        it <- as.character(design$item)[match(p$item[ia], rownames(design))]
        p$value[ia] <- ifelse(is.finite(st$a[it]), pmin(pmax(st$a[it], 0.2), 4), p$value[ia])
      }
    }
    p
  }
  tech <- if (!is.null(cycles) && is.finite(cycles)) list(NCYCLES = as.integer(cycles)) else list()
  if (!is.null(seed) && is.finite(seed)) tech$set.seed <- as.integer(seed)
  run <- function(pars, tech) {
    if (!is.null(seed)) set.seed(seed)
    mirt::mixedmirt(dat, covdata, 1, fixed = flat$fixed, random = forms$random, itemdesign = flat$design, itemtype = itemtype,
                    lr.fixed = lr.fixed, constrain = cons, pars = pars, SE = se, technical = tech, verbose = FALSE)
  }
  nocov <- function(p) {
    cv <- which(p$item == "RANDOM" & vapply(p$name, function(nm) {
      parts <- strsplit(sub("^COV_", "", nm), "_")[[1L]]
      length(parts) == 2L && parts[1L] != parts[2L]
    }, TRUE))
    p$value[cv] <- 0; p$est[cv] <- FALSE
    list(pars = p, any = length(cv) > 0L)
  }
  small <- c(tech, list(gain = c(0.05, 0.65, 0.1)))
  out <- tryCatch(run(pv0, tech), error = function(e) e)
  if (!inherits(out, "error")) { attr(out, "desFlatMap") <- flat$map; return(out) }
  pv1 <- better()
  f1 <- nocov(pv1); f0 <- nocov(pv0)
  tries <- list(list(pv1, tech, FALSE), list(pv1, small, FALSE))
  if (f1$any) tries <- c(tries, list(list(f1$pars, small, TRUE), list(f0$pars, small, TRUE)))
  for (tr in tries) {
    out <- tryCatch(run(tr[[1L]], tr[[2L]]), error = function(e) e)
    if (!inherits(out, "error")) {
      if (tr[[3L]]) attr(out, "desFixCov") <- TRUE
      attr(out, "desFlatMap") <- flat$map
      return(out)
    }
  }
  stop(out)
}

desSlopeConstraints <- function(pv, design, items, itemtype, ncols) {
  if (!identical(itemtype, "2PL") || ncols <= length(items)) return(NULL)
  ar <- pv[pv$name == "a1", ]
  cons <- lapply(items, function(it) ar$parnum[ar$item %in% rownames(design)[as.character(design$item) == it]])
  cons <- cons[lengths(cons) > 1L]
  if (length(cons)) cons else NULL
}

desFitEM <- function(lay, design, forms, items, itemtype = "2PL", lr = FALSE, group = NULL, seed = NULL, args = list(), free = FALSE, afix = NULL) {
  covdata <- NULL
  if (lr && !is.null(group)) covdata <- data.frame(group = factor(group, levels = levels(design$form)))
  dat <- as.data.frame(lay)
  base <- c(list(dat, 1, itemtype = itemtype, verbose = FALSE),
            if (!free) list(item.formula = forms$fixed, itemdesign = design),
            if (!is.null(covdata)) list(covdata = covdata, formula = ~ group), args)
  pv <- suppressWarnings(suppressMessages(do.call(mirt::mirt, c(base, list(pars = "values")))))
  if (!is.null(seed)) set.seed(seed)
  if (!is.null(afix) && "a1" %in% pv$name) {
    hit <- pv$name == "a1"
    pv$value[hit] <- afix[as.character(pv$item[hit])]
    pv$est[hit] <- FALSE
    return(suppressWarnings(suppressMessages(do.call(mirt::mirt, c(base, list(pars = pv))))))
  }
  cons <- desSlopeConstraints(pv, design, items, itemtype, ncol(lay))
  suppressWarnings(suppressMessages(do.call(mirt::mirt, c(base, if (length(cons)) list(constrain = cons)))))
}

desFreeD <- function(lay, design, forms, items, itemtype = "2PL", lr = FALSE, group = NULL, seed = NULL, args = list(), a = NULL) {
  args$SE <- FALSE; args$calcNull <- FALSE
  afix <- if (is.null(a)) NULL else stats::setNames(as.numeric(a[as.character(design$item)]), rownames(design))
  m <- tryCatch(desFitEM(lay, design, forms, items, itemtype, lr, group, seed, args, free = TRUE, afix = afix), error = function(e) NULL)
  if (is.null(m)) return(NULL)
  cf <- tryCatch(mirt::coef(m, simplify = TRUE, IRTpars = FALSE)$items, error = function(e) NULL)
  if (is.null(cf) || !all(rownames(design) %in% rownames(cf))) return(NULL)
  as.numeric(cf[rownames(design), "d"])
}

desMGFreeCols <- function(forms, dj) {
  if (!length(forms$gint)) return(character())
  fb <- forms$base_fixed
  mm <- stats::model.matrix(fb, dj)
  labs <- attr(stats::terms(fb), "term.labels")
  asg <- attr(mm, "assign")
  free <- character()
  for (t in forms$gint) free <- c(free, colnames(mm)[asg %in% which(labs == paste(t, collapse = ":"))])
  unique(free)
}

desFitMG <- function(lay, group, dj, forms, items, itemtype = "2PL", groups = levels(group), seed = NULL, args = list(), free = FALSE, afix = NULL, mfix = NULL) {
  dat <- as.data.frame(lay)[, items, drop = FALSE]
  g <- factor(as.character(group), levels = groups)
  base <- c(list(dat, 1, group = g, itemtype = itemtype, verbose = FALSE),
            if (!free) list(item.formula = forms$base_fixed, itemdesign = dj), args)
  pv <- suppressWarnings(suppressMessages(do.call(mirt::multipleGroup, c(base, list(pars = "values")))))
  mrow <- which(pv$name == "MEAN_1" & as.character(pv$group) != groups[1L])
  if (is.null(mfix)) pv$est[mrow] <- TRUE else {
    pv$value[mrow] <- mfix[as.character(pv$group[mrow])]; pv$est[mrow] <- FALSE
  }
  if (!is.null(afix) && "a1" %in% pv$name) {
    hit <- pv$name == "a1"
    pv$value[hit] <- afix[as.character(pv$item[hit])]; pv$est[hit] <- FALSE
  }
  cons <- list()
  ties <- function(rows) if (nrow(rows) > 1L) cons[[length(cons) + 1L]] <<- rows$parnum
  a <- pv[pv$name == "a1" & pv$est & pv$item %in% items, ]
  for (it in unique(as.character(a$item))) ties(a[a$item == it, ])
  if (!free) {
    fcol <- desMGFreeCols(forms, dj)
    cf <- pv[pv$item %in% items & pv$est & !(pv$name %in% c("a1", "d", "g", "u")), ]
    for (nm in unique(cf$name)) {
      r <- cf[cf$name == nm, ]
      if (nm %in% fcol) { for (gg in groups) ties(r[as.character(r$group) == gg, ]) } else ties(r)
    }
  }
  if (!is.null(seed)) set.seed(seed)
  suppressWarnings(suppressMessages(do.call(mirt::multipleGroup, c(base, list(pars = pv), if (length(cons)) list(constrain = cons)))))
}

desExtractMG <- function(m, dj, forms, items, groups, order = NULL) {
  mv <- mirt::mod2values(m)
  mv$group <- as.character(mv$group)
  V <- tryCatch(mirt::vcov(m), error = function(e) NULL)
  has_se <- is.matrix(V) && nrow(V) > 0L && all(is.finite(diag(V)))
  first <- items[1L]
  cn <- mv$name[mv$item == first & mv$group == groups[1L] & !(mv$name %in% c("a1", "d", "g", "u"))]
  fcol <- desMGFreeCols(forms, dj)
  ent <- list()
  for (nm in cn) for (gi in seq_along(groups)) {
    if (gi > 1L && !(nm %in% fcol)) next
    r <- mv[mv$item == first & mv$group == groups[gi] & mv$name == nm, ]
    ent[[length(ent) + 1L]] <- list(nm = nm, gi = gi, name = if (gi == 1L) nm else paste0(nm, ":gd", gi), est = r$value[1L], parnum = r$parnum[1L])
  }
  k <- length(ent)
  nmes <- vapply(ent, function(e) e$name, ""); raw <- vapply(ent, function(e) e$est, 1)
  Tm <- diag(k); dimnames(Tm) <- list(nmes, nmes)
  for (i in seq_len(k)) if (ent[[i]]$gi > 1L) Tm[i, which(vapply(ent, function(e) e$nm == ent[[i]]$nm && e$gi == 1L, TRUE))] <- -1
  est <- as.numeric(Tm %*% raw)
  idx <- if (has_se) vapply(ent, function(e) desVcovAny(V, e$nm, e$parnum), 1L) else rep(NA_integer_, k)
  Vf <- NULL; se <- rep(NA_real_, k)
  if (has_se && !anyNA(idx)) {
    Vf <- Tm %*% V[idx, idx, drop = FALSE] %*% t(Tm); dimnames(Vf) <- list(nmes, nmes)
    se <- sqrt(pmax(diag(Vf), 0))
  }
  psd_fixed <- FALSE
  if (!is.null(Vf)) {
    e <- eigen(Vf, symmetric = TRUE)
    if (min(e$values) < 1e-10 * max(abs(e$values))) {
      vals <- pmax(e$values, 1e-8 * max(abs(e$values)))
      Vf <- e$vectors %*% (vals * t(e$vectors)); dimnames(Vf) <- list(nmes, nmes)
      se <- sqrt(diag(Vf)); psd_fixed <- TRUE
    }
  }
  if (!is.null(order)) {
    o <- c(intersect(order, nmes), setdiff(nmes, order))
    est <- stats::setNames(est, nmes)[o]; se <- stats::setNames(se, nmes)[o]
    if (!is.null(Vf)) Vf <- Vf[o, o, drop = FALSE]
    nmes <- o
  }
  a <- vapply(items, function(it) mv$value[mv$item == it & mv$group == groups[1L] & mv$name == "a1"][1L], 1)
  names(a) <- items
  lr <- do.call(rbind, lapply(groups[-1L], function(gg) {
    r <- mv[mv$item == "GROUP" & mv$group == gg & mv$name == "MEAN_1", ]
    i <- if (has_se) desVcovAny(V, "MEAN_1", r$parnum[1L]) else NA_integer_
    data.frame(name = paste0("group", gg), est = r$value[1L], se = if (is.na(i)) NA_real_ else sqrt(V[i, i]), stringsAsFactors = FALSE)
  }))
  list(coef = data.frame(name = nmes, est = as.numeric(est), se = as.numeric(se), stringsAsFactors = FALSE), vcov = Vf, a = a, lr = lr, mixed = FALSE,
       random = data.frame(name = character(), est = numeric(), se = numeric(), stringsAsFactors = FALSE), has_se = has_se, psd_fixed = psd_fixed,
       converged = tryCatch(isTRUE(mirt::extract.mirt(m, "converged")), error = function(e) NA),
       iterations = tryCatch(mirt::extract.mirt(m, "iterations"), error = function(e) NA))
}

desFreeDMG <- function(lay, group, dj, forms, items, itemtype = "2PL", groups, seed = NULL, args = list(), a = NULL, mfix = NULL) {
  args$SE <- FALSE; args$calcNull <- FALSE
  afix <- if (is.null(a)) NULL else stats::setNames(as.numeric(a[items]), items)
  m <- tryCatch(desFitMG(lay, group, dj, forms, items, itemtype, groups, seed, args, free = TRUE, afix = afix, mfix = mfix), error = function(e) NULL)
  if (is.null(m)) return(NULL)
  mv <- mirt::mod2values(m); mv$group <- as.character(mv$group)
  out <- unlist(lapply(groups, function(g) vapply(items, function(it) mv$value[mv$group == g & mv$item == it & mv$name == "d"][1L], 1)), use.names = FALSE)
  if (length(out) != length(groups) * length(items) || anyNA(out)) NULL else out
}

desGroupModel <- function(lay, group, g, items, itemtype, a, d, mu) {
  dat <- as.data.frame(lay)[which(as.character(group) == g), items, drop = FALSE]
  sv <- suppressWarnings(suppressMessages(mirt::mirt(dat, 1, itemtype = itemtype, pars = "values", verbose = FALSE)))
  for (i in seq_along(items)) {
    sv$value[sv$item == items[i] & sv$name == "a1"] <- a[i]
    sv$value[sv$item == items[i] & sv$name == "d"] <- d[i]
  }
  sv$value[sv$name == "MEAN_1"] <- mu
  sv$est <- sv$name == "a1"
  suppressWarnings(suppressMessages(mirt::mirt(dat, 1, itemtype = itemtype, pars = sv, TOL = NaN, verbose = FALSE, technical = list(warn = FALSE))))
}

desVcovRow <- function(V, name, parnum) {
  rn <- rownames(V)
  hit <- which(startsWith(rn, paste0(name, ".", parnum, ".")) | rn == paste0(name, ".", parnum))
  if (length(hit) == 1L) hit else NA_integer_
}

desVcovAny <- function(V, name, parnum) {
  rn <- rownames(V)
  parts <- regmatches(rn, regexec("^(.*?)((?:\\.[0-9]+)+)$", rn, perl = TRUE))
  hit <- which(vapply(parts, function(p) length(p) == 3L && identical(p[2L], name) &&
                        parnum %in% as.integer(strsplit(sub("^\\.", "", p[3L]), ".", fixed = TRUE)[[1L]]), TRUE))
  if (length(hit) == 1L) hit else NA_integer_
}

desExtract <- function(m, design, forms, items) {
  mv <- mirt::mod2values(m)
  first <- rownames(design)[1L]
  fx <- mv[mv$item == first & !(mv$name %in% c("a1", "d", "g", "u")), , drop = FALSE]
  V <- tryCatch(mirt::vcov(m), error = function(e) NULL)
  has_se <- is.matrix(V) && nrow(V) > 0L && all(is.finite(diag(V)))
  idx <- if (has_se) vapply(seq_len(nrow(fx)), function(i) desVcovRow(V, fx$name[i], fx$parnum[i]), 1L) else rep(NA_integer_, nrow(fx))
  se <- if (has_se) ifelse(is.na(idx), NA_real_, sqrt(diag(V)[idx])) else rep(NA_real_, nrow(fx))
  Vf <- if (has_se && !anyNA(idx)) V[idx, idx, drop = FALSE] else NULL
  if (!is.null(Vf)) dimnames(Vf) <- list(fx$name, fx$name)
  psd_fixed <- FALSE
  if (!is.null(Vf)) {
    e <- eigen(Vf, symmetric = TRUE)
    if (min(e$values) < 1e-10 * max(abs(e$values))) {
      vals <- pmax(e$values, 1e-8 * max(abs(e$values)))
      Vf <- e$vectors %*% (vals * t(e$vectors)); dimnames(Vf) <- list(fx$name, fx$name)
      se <- sqrt(diag(Vf)); psd_fixed <- TRUE
    }
  }
  first_col <- vapply(items, function(it) rownames(design)[as.character(design$item) == it][1L], "")
  a <- vapply(first_col, function(cn) mv$value[mv$item == cn & mv$name == "a1"][1L], 1)
  names(a) <- items
  rr <- mv[mv$item == "RANDOM", , drop = FALSE]
  ridx <- if (has_se) vapply(seq_len(nrow(rr)), function(i) desVcovRow(V, rr$name[i], rr$parnum[i]), 1L) else rep(NA_integer_, nrow(rr))
  rse <- if (has_se) ifelse(is.na(ridx), NA_real_, sqrt(diag(V)[ridx])) else rep(NA_real_, nrow(rr))
  lrr <- mv[mv$item == "BETA" & !grepl("(Intercept)", mv$name, fixed = TRUE), , drop = FALSE]
  lidx <- if (has_se && nrow(lrr)) vapply(seq_len(nrow(lrr)), function(i) desVcovRow(V, lrr$name[i], lrr$parnum[i]), 1L) else rep(NA_integer_, nrow(lrr))
  lse <- if (has_se && nrow(lrr)) ifelse(is.na(lidx), NA_real_, sqrt(diag(V)[lidx])) else rep(NA_real_, nrow(lrr))
  fmap <- attr(m, "desFlatMap")
  nm_out <- desUnflat(fx$name, fmap)
  if (!is.null(Vf)) dimnames(Vf) <- list(nm_out, nm_out)
  list(coef = data.frame(name = nm_out, est = fx$value, se = se, stringsAsFactors = FALSE), vcov = Vf, a = a,
       lr = data.frame(name = sub("^F1_", "", lrr$name), est = lrr$value, se = lse, stringsAsFactors = FALSE), mixed = inherits(m, "MixedClass"),
       random = data.frame(name = rr$name, est = rr$value, se = rse, stringsAsFactors = FALSE), has_se = has_se, psd_fixed = psd_fixed,
       converged = tryCatch(isTRUE(mirt::extract.mirt(m, "converged")), error = function(e) NA),
       iterations = tryCatch(mirt::extract.mirt(m, "iterations"), error = function(e) NA))
}

desOrdLabel <- function(suffix) {
  switch(suffix, ".L" = "linear", ".Q" = "quadratic", ".C" = "cubic", {
    n <- suppressWarnings(as.integer(sub("^[.^]", "", suffix)))
    if (is.na(n)) suffix else sprintf("degree %d", n)
  })
}

desCoefLabel <- function(nm, info, group_name = "Group", groups = character()) {
  if (nm == "(Intercept)") return("Intercept")
  one <- function(part) {
    if (grepl("^gd[0-9]+$", part))
      return(sprintf("%s: %s vs %s", group_name, groups[as.integer(sub("^gd", "", part))], groups[1L]))
    if (startsWith(part, "form")) {
      lv <- substring(part, 5L)
      return(sprintf("%s: %s vs %s", group_name, lv, groups[1L]))
    }
    if (grepl("^bm[0-9]+_[0-9]+$", part)) {
      cc <- info[[paste0("dv", sub("^bm([0-9]+)_.*$", "\\1", part))]]
      if (identical(cc$type, "numeric")) return(sprintf("%s (between items)", cc$name))
      j <- as.integer(sub("^.*_", "", part))
      lab <- if (!is.null(cc$bm_labels) && j <= length(cc$bm_labels)) cc$bm_labels[j] else as.character(j)
      lab <- if (identical(cc$type, "ordinal")) desOrdLabel(lab) else sprintf("%s vs %s", lab, cc$levels[1L])
      return(sprintf("%s (between items): %s", cc$name, lab))
    }
    for (k in names(info)) {
      wi <- if (isTRUE(info[[k]]$decomp)) " (within item)" else ""
      if (part == k) return(paste0(info[[k]]$name, wi))
      if (startsWith(part, k) && !is.null(info[[k]]$levels)) {
        lv <- substring(part, nchar(k) + 1L)
        if (identical(info[[k]]$type, "ordinal")) return(sprintf("%s%s: %s", info[[k]]$name, wi, desOrdLabel(lv)))
        return(sprintf("%s%s: %s vs %s", info[[k]]$name, wi, lv, info[[k]]$levels[1L]))
      }
    }
    part
  }
  parts <- strsplit(nm, ":", fixed = TRUE)[[1L]]
  parts <- c(parts[grepl("^gd[0-9]+$", parts)], parts[!grepl("^gd[0-9]+$", parts)])
  paste(vapply(parts, one, ""), collapse = " \u00d7 ")
}

desTermLabel <- function(term, info, group_name) {
  one <- function(p) if (p == "form" || grepl("^gd[0-9]+$", p)) group_name else if (grepl("^bm[0-9]+_[0-9]+$", p)) paste0(info[[paste0("dv", sub("^bm([0-9]+)_.*$", "\\1", p))]]$name, " (between items)")
                     else if (!is.null(info[[p]])) paste0(info[[p]]$name, if (isTRUE(info[[p]]$decomp)) " (within item)" else "") else p
  parts <- strsplit(term, ":", fixed = TRUE)[[1L]]
  parts <- c(parts[parts == "form" | grepl("^gd[0-9]+$", parts)], parts[!(parts == "form" | grepl("^gd[0-9]+$", parts))])
  paste(vapply(parts, one, ""), collapse = " \u00d7 ")
}

desJB <- function(ex, X, info) {
  nm <- ex$coef$name
  Tm <- diag(length(nm)); dimnames(Tm) <- list(nm, nm)
  pairs <- list()
  for (vn in names(info)) {
    cc <- info[[vn]]
    if (!isTRUE(cc$decomp)) next
    k <- sub("^dv", "", vn)
    bms <- grep(sprintf("^bm%s_[0-9]+$", k), nm, value = TRUE)
    wn <- character()
    for (b in bms) {
      j <- as.integer(sub("^.*_", "", b))
      w <- if (identical(cc$type, "numeric")) vn else paste0(vn, cc$bm_labels[j])
      if (!(w %in% nm) || !(w %in% colnames(X)) || !(b %in% colnames(X))) next
      Tm[b, w] <- 1
      X[, w] <- X[, w] - X[, b]
      wn <- c(wn, w)
    }
    if (length(wn)) pairs[[length(pairs) + 1L]] <- list(w = wn, b = bms)
  }
  est <- as.numeric(Tm %*% ex$coef$est)
  V <- if (is.null(ex$vcov)) NULL else { v <- Tm %*% ex$vcov %*% t(Tm); dimnames(v) <- list(nm, nm); v }
  if (!is.null(V)) for (pr in pairs) { V[pr$w, pr$b] <- 0; V[pr$b, pr$w] <- 0 }
  ex$coef$est <- est
  if (!is.null(V)) { ex$vcov <- V; ex$coef$se <- sqrt(pmax(diag(V), 0)) }
  list(ex = ex, X = X)
}

desDrop <- function(ex, cols, X, total, df2) {
  na <- c(F = NA_real_, df1 = length(cols), df2 = df2, dr2 = NA_real_, p = NA_real_)
  nm <- ex$coef$name
  cols <- cols[cols %in% nm]
  if (!length(cols) || is.null(ex$vcov) || !all(nm %in% colnames(X)) || !is.finite(total) || total <= 0) return(na)
  b <- stats::setNames(ex$coef$est, nm)
  Vt <- ex$vcov[cols, cols, drop = FALSE]
  e <- tryCatch(eigen(Vt, symmetric = TRUE, only.values = TRUE)$values, error = function(e) NA_real_)
  if (anyNA(e) || min(e) <= 1e-7 * max(e)) return(na)
  sol <- tryCatch(solve(Vt, b[cols]), error = function(e) NULL)
  if (is.null(sol)) return(na)
  w <- as.numeric(t(b[cols]) %*% sol)
  q <- length(cols)
  rest <- setdiff(nm, cols)
  pv <- function(v) mean((v - mean(v))^2)
  fit <- as.numeric(X[, nm, drop = FALSE] %*% b[nm])
  proj <- if (length(rest)) as.numeric(qr.fitted(qr(X[, rest, drop = FALSE]), fit)) else rep(0, length(fit))
  full <- pv(fit); red <- pv(proj)
  c(F = w / q, df1 = q, df2 = df2, dr2 = max(0, full - red) / total,
    p = if (is.finite(df2) && df2 >= 1) stats::pf(w / q, q, df2, lower.tail = FALSE) else NA_real_)
}

desVariance <- function(ex, design, fixed, forms) {
  X <- stats::model.matrix(fixed, design)
  b <- stats::setNames(ex$coef$est, ex$coef$name)[colnames(X)]
  b[is.na(b)] <- 0
  pv <- function(v) mean((v - mean(v))^2)
  asg <- attr(X, "assign"); labs <- attr(stats::terms(fixed), "term.labels")
  dcols <- asg > 0L & !(asg %in% which(labs == "form"))
  vf <- pv(as.numeric(X %*% b))
  vd <- if (any(dcols)) pv(as.numeric(X[, dcols, drop = FALSE] %*% b[dcols])) else 0
  rr <- stats::setNames(ex$random$est, ex$random$name)
  rv <- function(nm) { v <- unname(rr[nm]); if (is.na(v)) 0 else max(v, 0) }
  vr <- rv("COV_item_item") + rv("COV_items_items")
  for (s in forms$rs) vr <- vr + rv(sprintf("COV_%s_%s", s, s)) * mean((design[[s]] - mean(design[[s]]))^2)
  list(total = vf + vr, fixed = vf, design = vd, random = vr)
}

desFitStats <- function(m, ex, design, forms) {
  one <- function(w) tryCatch(as.numeric(mirt::extract.mirt(m, w)), error = function(e) NA_real_)
  v <- tryCatch(desVariance(ex, design, forms$fixed, forms), error = function(e) NULL)
  list(loglik = one("logLik"), npar = one("nest"), aic = one("AIC"), bic = one("BIC"),
       n = tryCatch(nrow(mirt::extract.mirt(m, "data")), error = function(e) NA_integer_),
       r2_fixed = if (is.null(v) || !(v$total > 0)) NA_real_ else v$fixed / v$total,
       r2_design = if (is.null(v) || !(v$total > 0)) NA_real_ else v$design / v$total)
}

desFixedTable <- function(ex, info, group_name, groups, level = 0.95, design = NULL, forms = NULL, df2 = NA_real_, r2 = NA_real_, mixed = TRUE) {
  q <- stats::qnorm(1 - (1 - level) / 2)
  joint <- !is.null(ex$vcov)
  nm <- ex$coef$name
  est <- ex$coef$est; se <- ex$coef$se
  sdy <- NA_real_; sdx <- rep(NA_real_, length(nm)); asg <- rep(NA_integer_, length(nm)); labs <- character(); X <- NULL; total <- NA_real_
  if (!is.null(design) && !is.null(forms)) {
    X <- stats::model.matrix(forms$fixed, design)
    labs <- attr(stats::terms(forms$fixed), "term.labels")
    ex0 <- ex
    if (any(vapply(info, function(cc) isTRUE(cc$decomp), TRUE))) {
      jb <- desJB(ex, X, info)
      ex <- jb$ex; X <- jb$X
      est <- ex$coef$est; se <- ex$coef$se
    }
    hit <- match(nm, colnames(X))
    sdx <- vapply(seq_along(nm), function(i) if (is.na(hit[i])) NA_real_ else sqrt(mean((X[, hit[i]] - mean(X[, hit[i]]))^2)), 1)
    asg <- attr(X, "assign")[hit]
    v <- tryCatch(desVariance(ex0, design, forms$fixed, forms), error = function(e) NULL)
    if (!is.null(v) && v$total > 0) {
      total <- if (!mixed && is.finite(r2) && r2 > 0) v$fixed / r2 else v$total
      sdy <- sqrt(total)
      if (mixed) r2 <- v$fixed / v$total
    }
  }
  beta <- est * sdx / sdy
  beta[nm == "(Intercept)"] <- NA_real_
  label <- vapply(nm, desCoefLabel, "", info = info, group_name = group_name, groups = groups, USE.NAMES = FALSE)
  blank <- list(term = "", est = NA_real_, se = NA_real_, beta = NA_real_, z = NA_real_, p = NA_real_, lower = NA_real_, upper = NA_real_)
  coef_row <- function(label, est, se, beta = NA_real_) {
    z <- est / se
    r <- blank
    r[c("term", "est", "se", "beta", "z", "p", "lower", "upper")] <- list(label, est, se, beta, z, 2 * stats::pnorm(-abs(z)), est - q * se, est + q * se)
    r
  }
  rows <- lapply(seq_along(nm), function(i) coef_row(label[i], est[i], se[i], beta[i]))
  if (!is.null(ex$lr) && nrow(ex$lr)) {
    for (i in seq_len(nrow(ex$lr))) {
      lv <- sub("^group", "", ex$lr$name[i])
      rows[[length(rows) + 1L]] <- coef_row(sprintf("%s: %s vs %s (mean ability)", group_name, lv, groups[1L]), ex$lr$est[i], ex$lr$se[i])
    }
  }
  fixed <- do.call(rbind, lapply(rows, function(r) as.data.frame(r, stringsAsFactors = FALSE)))
  oblank <- list(term = "", F = NA_real_, df1 = NA_real_, df2 = NA_real_, p = NA_real_, r2 = NA_real_, dr2 = NA_real_)
  test_row <- function(term, cols, r2 = NA_real_) {
    d <- desDrop(ex, cols, X, total, df2)
    r <- oblank
    r[c("term", "F", "df1", "df2", "p", "r2", "dr2")] <- list(term, unname(d["F"]), unname(d["df1"]), unname(d["df2"]), unname(d["p"]), NA_real_, unname(d["dr2"]))
    r
  }
  orows <- list(); overall <- NULL
  if (joint && !is.null(X)) {
    slopes <- nm[nm != "(Intercept)"]
    if (length(slopes)) {
      d <- desDrop(ex, slopes, X, total, df2)
      overall <- data.frame(r2 = if (is.finite(r2)) r2 else NA_real_, F = unname(d["F"]), df1 = unname(d["df1"]), df2 = unname(d["df2"]), p = unname(d["p"]))
    }
    labs_g <- gsub("gd[0-9]+", "form", labs)
    block <- ifelse(grepl("^bm[0-9]+_[0-9]+$", labs), sub("_[0-9]+$", "", labs), labs_g)
    for (blk in unique(block)) {
      ts <- which(block == blk)
      idx <- which(!is.na(asg) & asg %in% ts)
      if (!length(idx)) next
      orows[[length(orows) + 1L]] <- test_row(desTermLabel(labs_g[ts[1L]], info, group_name), nm[idx])
    }
    for (v in names(info)) {
      cols <- nm[grepl(paste0("(^|:)", v), nm)]
      main <- cols[!grepl(":", cols)]
      if (length(cols) > length(main))
        orows[[length(orows) + 1L]] <- test_row(sprintf("%s, all terms with %s", info[[v]]$name, info[[v]]$name), cols)
    }
  }
  omnibus <- if (length(orows)) do.call(rbind, lapply(orows, function(r) as.data.frame(r, stringsAsFactors = FALSE))) else NULL
  list(fixed = fixed, omnibus = omnibus, overall = overall)
}

desRandomTable <- function(ex, info, rs_names) {
  out <- data.frame(component = character(), variance = numeric(), sd = numeric(), se_sd = numeric(), stringsAsFactors = FALSE)
  rr <- ex$random; get <- function(nm) { i <- match(nm, rr$name); if (is.na(i)) c(NA_real_, NA_real_) else c(rr$est[i], rr$se[i]) }
  add <- function(label, nm) {
    v <- get(nm); if (is.na(v[1L])) return()
    sdv <- sqrt(max(v[1L], 0))
    out[nrow(out) + 1L, ] <<- list(label, v[1L], sdv, if (is.na(v[2L]) || sdv == 0) NA_real_ else v[2L] / (2 * sdv))
  }
  add("Item: intercept", "COV_item_item")
  add("Item \u00d7 group: intercept", "COV_items_items")
  for (s in rs_names) {
    k <- sub("^rs", "", s)
    add(sprintf("Item: slope of %s", info[[paste0("dv", k)]]$name), sprintf("COV_%s_%s", s, s))
  }
  cor <- data.frame(component = character(), r = numeric(), stringsAsFactors = FALSE)
  for (s in rs_names) {
    k <- sub("^rs", "", s)
    cv <- get(sprintf("COV_%s_item", s))[1L]; v1 <- get("COV_item_item")[1L]; v2 <- get(sprintf("COV_%s_%s", s, s))[1L]
    if (!anyNA(c(cv, v1, v2)) && v1 > 0 && v2 > 0)
      cor[nrow(cor) + 1L, ] <- list(sprintf("Item: correlation of intercept and slope of %s", info[[paste0("dv", k)]]$name), cv / sqrt(v1 * v2))
  }
  list(variances = out, correlations = cor)
}

desItemTotals <- function(m, ex, design, forms, mixed = TRUE, free = NULL) {
  X <- stats::model.matrix(forms$fixed, design)
  b <- stats::setNames(ex$coef$est, ex$coef$name)[colnames(X)]
  fixed <- as.numeric(X %*% b)
  u <- rep(0, nrow(design)); ok <- !mixed
  re <- if (mixed) tryCatch(suppressWarnings(mirt::randef(m)$item), error = function(e) NULL) else NULL
  if (is.matrix(re) && "item" %in% colnames(re) && all(as.character(design$item) %in% rownames(re))) {
    iu <- match(as.character(design$item), rownames(re))
    u <- re[iu, "item"]
    for (s in forms$rs) if (s %in% colnames(re)) u <- u + re[iu, s] * design[[s]]
    ok <- all(is.finite(u))
    if (!ok) u <- rep(0, nrow(design))
    ig <- tryCatch(suppressWarnings(mirt::randef(m)$items), error = function(e) NULL)
    if (ok && is.matrix(ig) && all(rownames(design) %in% rownames(ig)) && "items" %in% colnames(ig)) {
      v <- ig[rownames(design), "items"]
      if (all(is.finite(v))) u <- u + v
    }
  }
  bmc <- grep("^bm[0-9]+_[0-9]+$", colnames(X))
  bmv <- if (length(bmc)) as.numeric(X[, bmc, drop = FALSE] %*% b[bmc]) else rep(0, nrow(X))
  data.frame(pseudo = rownames(design), item = as.character(design$item),
             form = if ("form" %in% names(design)) as.character(design$form) else NA_character_,
             a = as.numeric(ex$a[as.character(design$item)]), d_fixed = fixed, d = fixed + u, d_obs = if (!mixed && !is.null(free)) free else fixed + u, bm_dev = bmv - mean(bmv), random = ok, stringsAsFactors = FALSE)
}
