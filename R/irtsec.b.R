IRTSECClass <- R6::R6Class(
  "IRTSECClass",
  inherit = IRTSECBase,
  private = jamirtMerge(jamirtSharedPrivate, jamirtAppPrivate, list(
    .init = function() {
      if (is.function(private$.appInit))
        private$.appInit()
    },

    .postInit = function() {
      try(private$.dropStaleModel(), silent = TRUE)
      private$.dedupTitles()
    },

    .secNames = c(OMG_S = "Wollack's \u03c9", WOMG_S = "Weighted Wollack's \u03c9_W", GBT_S = "GBT", M4_S = "M4", L_S = "LRT", ML_S = "Modified LRT",
                  LR_S = "Lugannani-Rice", S_S = "S", W_S = "W"),

    .secBasis = NULL,

    .secStatKeys = list(copy = c(omega = "OMG_S", gbt = "GBT_S"), sim = c(omega = "OMG_S", womega = "WOMG_S", gbt = "GBT_S", m4 = "M4_S"),
                        pk = c(L = "L_S", ML = "ML_S", LR = "LR_S", S = "S_S", W = "W_S")),

    .secTicked = function(w) {
      keys <- private$.secStatKeys[[w]]
      unname(keys[vapply(names(keys), function(k) isTRUE(self$options[[paste0("sec_", w, "_", k)]]), TRUE)])
    },

    .secPrepare = function(fit) {
      o <- self$options
      type <- as.character(o$itemtype)
      if (!is.na(private$.variant()))
        return(list(problem = "The restrictive model versions are not covered by the statistics of this analysis: choose the Rasch, 2PL, 3PL or generalized partial credit model."))
      if (!(type %in% c("Rasch", "2PL", "3PL", "gpcmIRT")) || (identical(type, "3PL") && identical(as.character(o$asymptote), "upper")))
        return(list(problem = paste0("The statistics cover the one-, two- and three-parameter logistic models, the generalized partial credit model ",
                                     "and the nested logistic models (2PL or 3PL with a scoring key under Model options, Scoring).")))
      nested <- private$.nested()
      kind <- if (nested) "nested" else if (identical(type, "gpcmIRT")) "gpcm" else "dich"
      items <- private$.asChr(o$items)
      data <- private$.modelData()
      N <- nrow(data); J <- ncol(data)
      colnames(data) <- items
      model <- fit$model
      scores <- data; raw <- NULL; correct <- NULL; K <- 2L; cats <- NULL
      if (identical(kind, "nested")) {
        key <- private$.mirtKey()$key
        raw <- data
        scores <- (raw == matrix(key, N, J, byrow = TRUE)) * 1
        scores[is.na(raw)] <- NA
        cats <- lapply(seq_len(J), function(j) sort(unique(raw[!is.na(raw[, j]), j])))
        correct <- vapply(seq_len(J), function(j) match(key[j], cats[[j]]), 1)
        ref <- vapply(seq_len(J), function(j) { cc <- tryCatch(mirt::extract.item(model, j)@correctcat, error = function(e) NA_real_); as.numeric(cc) }, 1)
        if (!anyNA(ref) && all(is.finite(ref))) correct <- ref
      } else if (identical(kind, "gpcm")) {
        scores <- apply(data, 2, function(x) match(x, sort(unique(x))) - 1)
        K <- unique(apply(scores, 2, max, na.rm = TRUE) + 1)
        if (length(K) != 1L || K < 3L)
          return(list(problem = "The generalized partial credit model needs the same number (three or more) of response categories for all items."))
        K <- as.integer(K)
      } else if (!all(scores %in% c(0, 1, NA))) {
        return(list(problem = "The logistic models need responses scored 0 and 1 (or a scoring key under Model options, Scoring)."))
      }
      storage.mode(scores) <- "integer"
      ids <- if (length(o$sec_id) == 1L && nzchar(as.character(o$sec_id))) as.character(self$data[[as.character(o$sec_id)]]) else as.character(seq_len(N))
      if (anyDuplicated(ids) || anyNA(ids) || any(!nzchar(ids)))
        return(list(problem = "The examinee IDs must be different for every examinee, with no missing values."))
      est <- private$.secTheta(model, N)
      if (!is.null(est$error))
        return(list(problem = est$error))
      have <- !is.na(est$theta)
      if (sum(have) < 2L)
        return(list(problem = "The abilities (EAP) could be estimated for fewer than two examinees: the analysis needs examinees with responses."))
      theta <- ifelse(have, est$theta, 0)
      psi <- tryCatch(secPsi(model, kind, items, K = K, correct = correct), error = function(e) e)
      if (inherits(psi, "error"))
        return(list(problem = paste0("The item parameters could not be passed on to the statistics: ", conditionMessage(psi))))
      complete <- stats::complete.cases(scores) & have
      list(kind = kind, items = items, scores = scores, raw = raw, cats = cats, correct = correct, K = K, ids = ids, theta = theta, psi = psi, complete = complete,
           have = have, guessing = identical(type, "3PL"), model = model)
    },

    .secTheta = function(model, n) {
      err <- NULL
      th <- tryCatch(as.numeric(do.call(mirt::fscores, c(list(model, method = "EAP"), private$.densityArgs()))),
                     error = function(e) { err <<- conditionMessage(e); NULL })
      if (is.null(th))
        return(list(error = paste0("The abilities of the examinees (EAP) could not be estimated", if (!is.null(err)) paste0(": ", err) else "", ".")))
      if (length(th) != n)
        return(list(error = sprintf("The abilities of the examinees (EAP) could not be estimated: mirt returned %d abilities for %d examinees.", length(th), n)))
      th[!is.finite(th)] <- NA_real_
      list(theta = th)
    },

    .secRows = function(x) if (is.null(x)) list() else x,

    .secDropIncomplete = function(p, prep) {
      bad <- p$bad
      if (nrow(p$pairs)) {
        gone <- !(p$pairs$first %in% prep$ids[prep$complete] & p$pairs$second %in% prep$ids[prep$complete])
        if (any(gone))
          bad <- c(bad, paste0(p$pairs$first[gone], " and ", p$pairs$second[gone], " (missing responses)"))
        p$pairs <- p$pairs[!gone, , drop = FALSE]
      }
      p$bad <- bad
      p
    },

    .secNote = function(table, bad, what = "These were not tested: ") {
      table$setNote("bad", if (length(bad)) paste0(what, paste(utils::head(bad, 8), collapse = "; "), if (length(bad) > 8) paste0("; and ", length(bad) - 8, " more"), ".") else NULL)
    },

    .secSel = function(w) {
      o <- self$options
      pick <- function(k) o[[paste0("sec_", w, "_", k)]]
      mode <- as.character(pick("mode")); if (length(mode) != 1L || !(mode %in% c("top", "below"))) mode <- "top"
      n <- private$.appNum(pick("n")); p <- private$.appNum(pick("value"))
      by <- as.character(pick("by")); if (length(by) != 1L) by <- if (identical(w, "pk")) "L_S" else "OMG_S"
      good <- is.finite(p) && p > 0 && p < 1
      list(mode = mode, n = if (is.finite(n)) as.integer(n) else 0L, p = p, value = if (good) stats::qnorm(1 - p) else NA_real_, by = by,
           on = if (identical(mode, "below")) good else is.finite(n) && n >= 1)
    },

    .secFlagRule = function(w) {
      o <- self$options
      by <- as.character(o[[paste0("sec_flag_", w, "_by")]])
      k <- suppressWarnings(as.integer(o[[paste0("sec_flag_", w, "_k")]]))
      list(on = isTRUE(o[[paste0("sec_flag_", w)]]), by = if (length(by) == 1L) by else if (identical(w, "pk")) "L_S" else "OMG_S",
           k = if (length(k) == 1L && is.finite(k) && k >= 1L) k else 1L)
    },

    .secExcluded = function(text, ids_use) {
      txt <- if (is.null(text)) "" else paste(as.character(text), collapse = "\n")
      x <- trimws(strsplit(txt, "[\r\n]+")[[1L]]); x <- unique(x[nzchar(x)])
      list(ids = x, pos = { p <- match(x, ids_use); p[!is.na(p)] })
    },

    .secSelText = function(sel, what) {
      nm <- private$.secNames[[sel$by]]
      if (identical(sel$mode, "below")) sprintf("%s with p-value below %s (%s)", what, format(sel$p), nm)
      else sprintf("the %d %s with the smallest p (%s)", sel$n, what, nm)
    },

    .secExactZ = function(prep, use, cand, by, alpha, directed) {
      ids <- prep$ids
      first <- ids[use][cand$i]; second <- ids[use][cand$j]
      ok <- prep$complete[use][cand$i] & prep$complete[use][cand$j]
      z <- rep(NA_real_, nrow(cand))
      if (any(ok)) {
        two <- data.frame(first = first[ok], second = second[ok], stringsAsFactors = FALSE)
        tab <- secPairTests(prep$scores, prep$psi, prep$theta, two, ids, alpha, directed)
        z[ok] <- secZeq(tab[[paste0("p_", by)]])
      }
      z
    },

    .secPairSet = function(w, named, scan, sel, excl, prep, use, alpha) {
      directed <- identical(w, "copy"); ids_use <- prep$ids[use]
      top <- if (is.null(scan)) data.frame(i = integer(), j = integer(), z = numeric(), m = numeric(), shared = numeric()) else scan[[if (directed) "cop" else "sim"]]$top
      info <- list(sel = NULL, among = FALSE, total = 0L, lost = 0L, truncated = FALSE, capped = FALSE)
      chosen <- top[0, , drop = FALSE]
      if (isTRUE(sel$on)) {
        exact <- if (identical(sel$by, "OMG_S")) NULL else function(cand) private$.secExactZ(prep, use, cand, sel$by, alpha, directed)
        s <- secSelectPairs(top, sel$mode, sel$n, sel$value, exact, exclude = excl)
        chosen <- s$pairs; info <- c(list(sel = sel), s[c("among", "total", "lost", "truncated", "cap_cand")]); info$capped <- s$total > nrow(chosen)
      }
      key <- function(a, b) if (directed) paste(a, b, sep = "\r") else paste(pmin(a, b), pmax(a, b), sep = "\r")
      out <- data.frame(first = named$first, second = named$second, listed = rep("Named", nrow(named)), i = match(named$first, ids_use), j = match(named$second, ids_use),
                        z = rep(NA_real_, nrow(named)), stringsAsFactors = FALSE)
      add <- data.frame(first = ids_use[chosen$i], second = ids_use[chosen$j], listed = rep("Selected", nrow(chosen)), i = chosen$i, j = chosen$j, z = chosen$zc, stringsAsFactors = FALSE)
      add <- add[!(key(add$first, add$second) %in% key(out$first, out$second)), , drop = FALSE]
      list(pairs = rbind(out, add), info = info)
    },

    .secValue = function(x, m) if (m %in% c("OMG_S", "WOMG_S", "L_S", "ML_S", "S_S", "W_S")) as.numeric(x) else NA_real_,

    .secPairTable = function(w, name, set, prep, use, alpha, scan, ids) {
      directed <- identical(w, "copy"); res <- self$results
      ps <- set$pairs; ticked <- private$.secTicked(w)
      if (!nrow(ps) || !length(ticked)) return(list(omega_only = 0L))
      comp <- prep$complete
      full <- !is.na(ps$i) & !is.na(ps$j) & comp[match(ps$first, ids)] & comp[match(ps$second, ids)]
      tested <- ps[full, c("first", "second"), drop = FALSE]
      tab <- NULL
      if (nrow(tested)) {
        tab <- tryCatch({
          out <- secPairTests(prep$scores, prep$psi, prep$theta, tested, ids, alpha, directed)
          b <- private$.secBasis
          mt <- secMatchTests(tested, b$resp, b$probs, ids, directed)
          out$n_ident <- mt$n_matches; out$e_ident <- mt$expected_matches
          out
        }, error = function(e) e)
        if (inherits(tab, "error")) { self$results[[name]]$setError(paste0("The ", if (directed) "answer-copying" else "answer-similarity", " statistics could not be computed: ", conditionMessage(tab))); return(NULL) }
      }
      keys <- if (directed) c("source", "copier") else c("person1", "person2")
      rows <- list(); at <- 0L; only <- 0L
      one <- function(k, m, p, value, ...) {
        r <- c(list(a = ps$first[k], b = ps$second[k]), list(...), list(stat = private$.secNames[[m]], value = value, p = p))
        names(r)[1:2] <- keys
        rows[[length(rows) + 1L]] <<- r
      }
      for (k in seq_len(nrow(ps))) {
        if (full[k]) {
          at <- at + 1L; t <- tab[at, , drop = FALSE]; first <- TRUE
          for (m in ticked) {
            v <- private$.secValue(t[[paste0("stat_", m)]], m)
            if (first) one(k, m, t[[paste0("p_", m)]], v, expected = t$e_ident, observed = as.integer(t$n_ident))
            else one(k, m, t[[paste0("p_", m)]], v)
            first <- FALSE
          }
        } else {
          only <- only + 1L
          z <- if (is.finite(ps$z[k]) && identical(set$info$sel$by, "OMG_S")) ps$z[k] else as.numeric(secPopZ(scan$mats, ps$i[k], ps$j[k], directed)$z)
          if ("OMG_S" %in% ticked) one(k, "OMG_S", stats::pnorm(z, lower.tail = FALSE), z)
        }
      }
      private$.appRows(res[[name]], rows)
      list(omega_only = only)
    },

    .secListNote = function(table, info, what, n_excl = 0L, omega_only = 0L) {
      parts <- character()
      if (!is.null(info$sel)) {
        sel <- info$sel
        if (info$total < 1L) parts <- c(parts, sprintf("No %s qualify: %s.", what, private$.secSelText(sel, what)))
        if (info$lost > 0L) parts <- c(parts, sprintf("%d of them could not be ranked by this criterion because of missing responses.", info$lost))
        if (isTRUE(info$capped)) parts <- c(parts, "Only the first 500 are listed.")
        if (isTRUE(info$truncated)) parts <- c(parts, "The scan keeps the 50,000 pairs with the largest omega: more pairs than that qualify.")
      }
      if (omega_only > 0L) parts <- c(parts, paste0("Some pairs include an examinee with missing responses: for them only ", private$.secNames[["OMG_S"]], ", from the items that both answered, is given."))
      table$setNote("list", if (length(parts)) paste(parts, collapse = " ") else NULL)
    },

    .run = function() {
      if (!private$.itemsReady())
        return()
      private$.dropStaleModel()
      fit <- private$.getModel()
      private$.appMessage(NULL)
      res <- self$results
      tabs <- c("secSim", "secSimTop", "secCopy", "secCopyTop", "secPk", "secPkTop", "secSummary")
      for (nm in tabs) { res[[nm]]$deleteRows(); for (k in c("bad", "what", "noeap", "list", "scan", "unavailable")) res[[nm]]$setNote(k, NULL) }
      states <- c("sec_img_sim", "sec_img_copy", "sec_img_hist", "sec_img_null", "sec_img_perf", "sec_img_pk")
      for (s in states) private$.res()[[s]]$setState(NULL)
      if (!identical(fit$status, "ok")) {
        private$.appMessage(private$.appFitText(fit))
        return()
      }
      o <- self$options
      level <- suppressWarnings(as.numeric(o$ci_level)); alpha <- 1 - level / 100
      if (length(alpha) != 1L || !is.finite(alpha) || alpha <= 0 || alpha >= 1) {
        private$.appMessage("The confidence level must be greater than 0 and less than 100.")
        return()
      }
      prep <- private$.secPrepare(fit)
      if (!is.null(prep$problem)) {
        private$.appMessage(prep$problem)
        return()
      }
      ids <- prep$ids; J <- length(prep$items); N <- length(ids)
      if (any(!prep$have)) {
        lost <- sum(!prep$have)
        for (nm in tabs)
          res[[nm]]$setNote("noeap", sprintf("%d %s no ability estimate (EAP) because %s no responses and %s left out of the tests and of the plots.", lost,
                                             if (lost == 1L) "examinee has" else "examinees have", if (lost == 1L) "he or she gave" else "they gave", if (lost == 1L) "is" else "are"))
      }
      cp <- private$.secDropIncomplete(secPairs(private$.secRows(o$sec_copy), c("source", "copier"), ids, TRUE), prep)
      sp <- private$.secDropIncomplete(secPairs(private$.secRows(o$sec_sim), c("person1", "person2"), ids, FALSE), prep)
      pkp <- secPersons(private$.secRows(o$sec_pk), "person", ids)
      pk_people <- pkp$persons[pkp$persons %in% ids[prep$complete]]
      lost <- setdiff(pkp$persons, pk_people)
      pk_bad <- c(pkp$bad, if (length(lost)) paste0(lost, " (missing responses)"))
      ci <- unique(stats::na.omit(match(private$.asChr(o$sec_ci), prep$items)))
      scores <- prep$scores
      alpha_z <- stats::qnorm(1 - alpha)
      use <- which(prep$have); ids_use <- ids[use]
      sel <- list(copy = private$.secSel("copy"), sim = private$.secSel("sim"), pk = private$.secSel("pk"))
      fl <- list(copy = private$.secFlagRule("copy"), sim = private$.secFlagRule("sim"), pk = private$.secFlagRule("pk"))
      excl <- lapply(c(copy = "sec_copy_excl", sim = "sec_sim_excl", pk = "sec_pk_excl"), function(k) private$.secExcluded(o[[k]], ids_use))
      pk_ready <- length(ci) > 1L && length(setdiff(seq_len(J), ci)) > 1L

      probs <- secProbs(prep$model, prep$theta, J)
      score_probs <- secScoreProbs(probs, prep$kind, prep$correct)
      idx <- scores + 1L
      private$.secBasis <- list(resp = idx, probs = score_probs)
      mats <- NULL; scan <- NULL; scan_msg <- NULL
      if (length(use) > SEC_MAX_SCAN) {
        scan_msg <- sprintf("The scan of all pairs is not done for more than %s examinees (here %s).", format(SEC_MAX_SCAN, big.mark = ","), format(length(use), big.mark = ","))
      } else mats <- secPopMatrices(idx[use, , drop = FALSE], lapply(score_probs, function(m) m[use, , drop = FALSE]))
      if (!is.null(mats)) {
        save <- list()
        if (fl$copy$on && identical(fl$copy$by, "OMG_S")) save$cop <- list(z = alpha_z)
        if (fl$sim$on && identical(fl$sim$by, "OMG_S")) save$sim <- list(z = alpha_z)
        scan <- secPopScan(mats, alpha_z, save = save, kinds = c("cop", "sim"))
        scan$mats <- mats
      }
      if (!is.null(scan_msg)) for (nm in c("secSim", "secSimTop", "secCopy", "secCopyTop", "secSummary")) res[[nm]]$setNote("scan", scan_msg)

      set <- list(); omega_only <- c(copy = 0L, sim = 0L)
      for (w in c("sim", "copy")) {
        directed <- identical(w, "copy"); pre <- if (directed) "secCopy" else "secSim"
        named <- if (directed) cp$pairs else sp$pairs
        s_named <- private$.secPairSet(w, named, scan, list(on = FALSE), integer(), prep, use, alpha)
        s_rep <- private$.secPairSet(w, named[0, , drop = FALSE], scan, sel[[w]], excl[[w]]$pos, prep, use, alpha)
        d1 <- private$.secPairTable(w, pre, s_named, prep, use, alpha, scan, ids)
        d2 <- private$.secPairTable(w, paste0(pre, "Top"), s_rep, prep, use, alpha, scan, ids)
        if (is.null(d1) || is.null(d2)) next
        omega_only[[w]] <- d2$omega_only
        private$.secNote(res[[pre]], if (directed) cp$bad else sp$bad)
        private$.secListNote(res[[paste0(pre, "Top")]], s_rep$info, "pairs", length(excl[[w]]$pos), d2$omega_only)
        res[[pre]]$setNote("what", NULL)
        set[[w]] <- list(named = s_named, report = s_rep)
        if (!length(private$.secTicked(w))) next
        if (!nrow(s_named$pairs) && !length(if (directed) cp$bad else sp$bad)) res[[pre]]$setVisible(FALSE)
        if (!isTRUE(sel[[w]]$on)) res[[paste0(pre, "Top")]]$setVisible(FALSE)
      }

      pk_all <- NULL
      if (pk_ready && any(prep$complete)) {
        pk_all <- tryCatch(secPkTests(scores, prep$psi, prep$kind, ci, ids[prep$complete], ids, alpha, prep$guessing), error = function(e) e)
        if (inherits(pk_all, "error")) {
          for (nm in c("secPk", "secPkTop")) res[[nm]]$setError(paste0("The preknowledge tests could not be computed: ", conditionMessage(pk_all)))
          pk_all <- NULL
        }
      }
      ticked <- if (!is.null(pk_all)) intersect(private$.secTicked("pk"), sub("^p_", "", grep("^p_", names(pk_all), value = TRUE))) else character()
      pk_rows <- function(persons) {
        rows <- list()
        for (person in persons) for (m in ticked) rows[[length(rows) + 1L]] <- list(person = person, stat = private$.secNames[[m]], value = private$.secValue(pk_all[[paste0("stat_", m)]][match(person, pk_all$person)], m), p = pk_all[[paste0("p_", m)]][match(person, pk_all$person)])
        rows
      }
      if (!is.null(pk_all) && length(pk_people)) private$.appRows(res$secPk, pk_rows(pk_people))
      unavailable <- setdiff(private$.secTicked("pk"), ticked)
      if (!is.null(pk_all) && length(unavailable)) for (nm in c("secPk", "secPkTop"))
        res[[nm]]$setNote("unavailable", paste0(paste(private$.secNames[unavailable], collapse = " and "), if (length(unavailable) == 1L) " is" else " are", " not available under the three-parameter model."))
      pk_info <- NULL
      if (!is.null(pk_all) && isTRUE(sel$pk$on)) {
        by <- sel$pk$by
        if (!(paste0("p_", by) %in% names(pk_all))) { pk_info <- list(fallback = by); by <- "L_S" }
        zc <- secZeq(pk_all[[paste0("p_", by)]]); ord <- order(zc, decreasing = TRUE); ord <- ord[is.finite(zc[ord])]
        ord <- ord[!(pk_all$person[ord] %in% excl$pk$ids)]
        hit <- if (identical(sel$pk$mode, "below")) ord[zc[ord] >= sel$pk$value] else utils::head(ord, max(0L, sel$pk$n))
        total <- length(hit); pk_info <- c(pk_info, list(by = by, total = total, capped = total > 500L))
        private$.appRows(res$secPkTop, pk_rows(pk_all$person[utils::head(hit, 500L)]))
        parts <- character()
        if (!is.null(pk_info$fallback)) parts <- c(parts, sprintf("%s is not available for this model: the report uses the likelihood-ratio test.", private$.secNames[[pk_info$fallback]]))
        if (total < 1L) parts <- c(parts, "No examinee qualifies.")
        if (isTRUE(pk_info$capped)) parts <- c(parts, "Only the first 500 are listed.")
        res$secPkTop$setNote("list", if (length(parts)) paste(parts, collapse = " ") else NULL)
      }
      private$.secNote(res$secPk, pk_bad, "These examinees were not tested: ")
      what_pk <- if (!pk_ready) paste0("Choose the suspected compromised items (at least two, leaving at least two others) under Item Preknowledge. ",
        "The set must be suspected or known independently of these data.") else paste0("The tests compare each examinee's performance on the ",
        length(ci), " suspected compromised items with the performance on the other items (signed tests: a small p-value means better performance on the compromised items).")
      res$secPk$setNote("what", if (!pk_ready) "Choose the suspected compromised items (at least two, leaving at least two others) under Item Preknowledge." else NULL)
      if (length(private$.secTicked("pk"))) {
        if (!length(pk_people) && !length(pk_bad)) res$secPk$setVisible(FALSE)
        if (!isTRUE(sel$pk$on)) res$secPkTop$setVisible(FALSE)
      }

      private$.secSummary(scan, pk_all, prep, alpha, ids)

      private$.secPlots(prep, use, mats, scan, scan_msg, pk_all, pk_people, ci, alpha, alpha_z, score_probs, J, pk_ready)

      private$.secSaves(prep, use, scan, pk_all, alpha, alpha_z, fl)
    },

    .secSummary = function(scan, pk_all, prep, alpha, ids) {
      res <- self$results; rows <- list(); truncated <- FALSE
      nominal <- sprintf("Comparison with %s%% rate", format(signif(100 * alpha, 6)))
      gname <- as.character(self$options$sec_group)
      grp <- if (length(gname) == 1L && nzchar(gname) && gname %in% names(self$data)) self$data[[gname]] else NULL
      if (!is.null(grp) && !is.factor(grp)) grp <- factor(grp)
      use <- which(prep$have)
      add <- function(label, type, k, n, inv, bh, bh_inv, N) {
        pc <- function(x, d) if (d > 0) 100 * x / d else NA_real_
        rows[[length(rows) + 1L]] <<- list(group = label, index = type, method = nominal, flagged = pc(k, n), people = pc(inv, N))
        rows[[length(rows) + 1L]] <<- list(group = label, index = type, method = "Benjamini-Hochberg", flagged = pc(bh, n), people = pc(bh_inv, N))
      }
      pairs <- function(label, sc) {
        for (w in c("sim", "cop")) {
          a <- sc[[w]]
          if (is.null(a)) next
          p <- stats::pnorm(a$top$z, lower.tail = FALSE)
          bh <- secBH(p, a$n, alpha)
          if (bh > 0L && bh >= nrow(a$top)) truncated <<- TRUE
          bh_inv <- if (bh > 0L) length(unique(c(a$top$i[seq_len(bh)], a$top$j[seq_len(bh)]))) else 0L
          add(label, if (identical(w, "cop")) "Answer copying" else "Answer similarity", a$k, a$n, sum(a$involved), bh, bh_inv, max(sc$N, 1))
        }
      }
      pk <- function(label, keep) {
        if (is.null(pk_all) || is.null(pk_all$p_L_S)) return()
        p <- pk_all$p_L_S[keep & is.finite(pk_all$p_L_S)]
        if (!length(p)) return()
        k <- sum(p <= alpha); bh <- secBH(p, length(p), alpha)
        add(label, "Item preknowledge", k, length(p), k, bh, bh, length(p))
      }
      pairs("All examinees", scan)
      pk("All examinees", rep(TRUE, length(pk_all$person)))
      few <- character()
      if (!is.null(grp)) {
        g_use <- grp[use]
        g_pk <- if (!is.null(pk_all)) grp[match(pk_all$person, ids)] else NULL
        for (g in levels(droplevels(grp[!is.na(grp)]))) {
          at <- which(!is.na(g_use) & g_use == g)
          if (!is.null(scan$mats) && length(at) >= 2L) {
            m <- scan$mats
            sub <- list(X = m$X[at, , drop = FALSE], P = m$P[at, , drop = FALSE], Q = m$Q[at, , drop = FALSE], A = m$A[at, , drop = FALSE], Ks = m$Ks)
            pairs(g, secPopScan(sub, stats::qnorm(1 - alpha), kinds = c("cop", "sim")))
          } else if (!is.null(scan$mats)) few <- c(few, g)
          if (!is.null(g_pk)) pk(g, !is.na(g_pk) & g_pk == g)
        }
      }
      private$.appRows(res$secSummary, rows)
      res$secSummary$setNote("what", NULL)
    },

    .secHeatState = function(w, scan, prep, use, alpha_z) {
      directed <- identical(w, "copy"); ids_use <- prep$ids[use]; N <- length(use)
      if (N < 3L) return(list(empty = "There are too few examinees for a heat map."))
      a <- scan[[if (directed) "cop" else "sim"]]
      cand <- if (N <= SEC_MAX_HEAT) seq_len(N) else {
        top <- a$top[a$top$z >= alpha_z, , drop = FALSE]
        utils::head(unique(as.vector(rbind(top$i, top$j))), SEC_MAX_HEAT)
      }
      ord <- seq_len(N)
      if (length(cand) >= 3L) {
        Zc <- secPopZ(scan$mats, cand, cand, directed)$z; diag(Zc) <- NA_real_
        cand <- cand[secOrderByZ(Zc)]
        ord <- c(cand, setdiff(seq_len(N), cand))
      }
      size <- as.integer(ceiling(N / SEC_MAX_HEAT))
      cell <- secHeatBlocks(scan$mats, ord, size, directed)
      cell <- matrix(as.integer(round(cell * 100)), nrow(cell))
      list(cell = cell, size = size, n = N, labels = if (size == 1L) ids_use[ord] else NULL, crit = alpha_z, k = a$k, npairs = a$n, directed = directed)
    },

    .secPlots = function(prep, use, mats, scan, scan_msg, pk_all, pk_people, ci, alpha, alpha_z, score_probs, J, pk_ready) {
      res <- private$.res(); o <- self$options
      gname <- as.character(o$sec_group)
      grp <- if (length(gname) == 1L && nzchar(gname) && gname %in% names(self$data)) self$data[[gname]] else NULL
      if (!is.null(grp) && !is.factor(grp)) grp <- factor(grp)
      glevels <- if (is.null(grp)) character() else levels(droplevels(grp[!is.na(grp)]))
      g_use <- if (is.null(grp)) NULL else grp[use]
      subScan <- function(at) {
        if (is.null(mats) || length(at) < 3L) return(NULL)
        m <- mats; sub <- list(X = m$X[at, , drop = FALSE], P = m$P[at, , drop = FALSE], Q = m$Q[at, , drop = FALSE], A = m$A[at, , drop = FALSE], Ks = m$Ks)
        sc <- secPopScan(sub, alpha_z, kinds = c("cop", "sim")); sc$mats <- sub; sc$N <- length(at); sc
      }
      byGroup <- function(make) lapply(glevels, function(g) { at <- which(!is.na(g_use) & g_use == g); s <- make(at); if (is.null(s)) NULL else { s$group <- g; s } })
      ev <- function(p) -log10(pmax(p, 1e-15))
      nothing <- function(msg) list(empty = msg)
      why <- if (!is.null(scan_msg)) scan_msg else "There are no examinees to compare."
      heat <- function(w) {
        kind <- if (identical(w, "copy")) "cop" else "sim"
        if (is.null(scan[[kind]])) return(nothing(why))
        if (!length(glevels)) return(private$.secHeatState(w, scan, prep, use, alpha_z))
        list(groups = byGroup(function(at) { sc <- subScan(at)
          if (is.null(sc) || is.null(sc[[kind]])) list(empty = "Too few examinees") else private$.secHeatState(w, sc, prep, use[at], alpha_z) }))
      }
      if (isTRUE(o$sec_plot_sim)) res$sec_img_sim$setState(heat("sim"))
      if (isTRUE(o$sec_plot_copy)) res$sec_img_copy$setState(heat("copy"))
      G <- length(glevels)
      for (nm in c("sec_img_sim", "sec_img_copy"))
        private$.setImageSize(res[[nm]], if (G > 1L) 520 * 2L else 520, if (G > 1L) 470 * ceiling(G / 2) + 70 else 520)
      if (isTRUE(o$sec_plot_hist))
        res$sec_img_hist$setState(if (is.null(scan$sim)) nothing(why) else {
          one <- function(s) list(h = s$h, n = s$n)
          list(series = if (length(glevels)) Filter(Negate(is.null), byGroup(function(at) { sc <- subScan(at); if (is.null(sc) || is.null(sc$sim)) NULL else one(sc$sim) }))
                        else list(one(scan$sim)),
               breaks = seq(-8, 8, by = 0.05), crit = alpha_z, level = 100 * (1 - alpha))
        })
      if (isTRUE(o$sec_plot_null)) {
        res$sec_img_null$setState(if (is.null(mats)) nothing(why) else {
          seed <- suppressWarnings(as.integer(o$seed)); if (length(seed) != 1L || is.na(seed)) seed <- 1L
          null1 <- function(at, label) {
            if (length(at) < 2L) return(NULL)
            m <- mats; sub <- list(X = m$X[at, , drop = FALSE], P = m$P[at, , drop = FALSE], Q = m$Q[at, , drop = FALSE], A = m$A[at, , drop = FALSE], Ks = m$Ks)
            nl <- secPopNull(sub, (prep$scores + 1L)[use[at], , drop = FALSE], seed = seed)
            rbind(data.frame(matches = 0:J, probability = nl$observed, series = "Observed", group = label),
                  data.frame(matches = 0:J, probability = nl$expected, series = "Expected", group = label))
          }
          data <- if (length(glevels)) do.call(rbind, lapply(glevels, function(g) null1(which(!is.na(g_use) & g_use == g), g)))
                  else null1(seq_along(use), "All")
          list(data = data, J = J, grouped = length(glevels) > 0L, groups = glevels)
        })
      }
      who <- function(ids) factor(ifelse(ids %in% pk_people, "Named", "Other"), levels = c("Other", "Named"))
      if (isTRUE(o$sec_plot_perf)) {
        res$sec_img_perf$setState(if (!pk_ready) nothing("Choose the suspected compromised items under Item Preknowledge.") else {
          Ks <- ncol(score_probs[[1]])
          expected <- sapply(seq_len(J), function(j) as.numeric(score_probs[[j]] %*% (seq_len(ncol(score_probs[[j]])) - 1)))
          resid <- (prep$scores - expected) / (Ks - 1L)
          si <- setdiff(seq_len(J), ci)
          d <- data.frame(secure = rowMeans(resid[, si, drop = FALSE], na.rm = TRUE), suspected = rowMeans(resid[, ci, drop = FALSE], na.rm = TRUE), tested = who(prep$ids))
          d$group <- if (is.null(grp)) "All" else as.character(grp)
          keep <- prep$have & is.finite(d$secure) & is.finite(d$suspected) & (is.null(grp) | !is.na(d$group))
          list(data = d[keep, , drop = FALSE], grouped = !is.null(grp))
        })
      }
      if (isTRUE(o$sec_plot_pk)) {
        res$sec_img_pk$setState(if (!pk_ready) nothing("Choose the suspected compromised items under Item Preknowledge.") else
          if (is.null(pk_all)) nothing("No examinee has complete responses: the preknowledge tests need all the items answered.") else {
            e <- ev(pk_all$p_L_S); fin <- is.finite(e); e <- e[fin]; persons <- pk_all$person[fin]
            gr <- if (is.null(grp)) rep("All", length(e)) else as.character(grp[match(persons, prep$ids)])
            d <- data.frame(evidence = e, group = gr)
            d <- d[!is.na(d$group), , drop = FALSE]
            d <- do.call(rbind, lapply(split(d, d$group), function(x) { x <- x[order(x$evidence), , drop = FALSE]; x$rank <- seq_len(nrow(x)); x }))
            list(data = d, alpha = alpha, grouped = !is.null(grp))
          })
      }
    },

    .secSaves = function(prep, use, scan, pk_all, alpha, alpha_z, fl) {
      res <- self$results; N <- length(prep$ids); rn <- rownames(self$data)
      if (length(rn) != N) return()
      put <- function(name, vals) { res[[name]]$setRowNums(rn); res[[name]]$setValues(vals) }
      for (w in c("copy", "sim")) {
        f <- fl[[w]]; name <- paste0("sec_flag_", w)
        if (!f$on || !res[[name]]$isNotFilled() || is.null(scan)) next
        directed <- identical(w, "copy"); a <- scan[[if (directed) "cop" else "sim"]]
        count <- if (identical(f$by, "OMG_S")) a$count else {
          cand <- utils::head(a$top[a$top$z >= alpha_z - 1, , drop = FALSE], SEC_MAX_FLAG_CAND)
          zc <- private$.secExactZ(prep, use, cand, f$by, alpha, directed)
          secFlagCount(cand[is.finite(zc) & zc >= alpha_z, , drop = FALSE], length(use), directed)
        }
        vals <- rep(NA_integer_, N); vals[use] <- as.integer(count >= f$k)
        put(name, vals)
      }
      f <- fl$pk
      if (f$on && res$sec_flag_pk$isNotFilled() && !is.null(pk_all)) {
        p <- pk_all[[paste0("p_", f$by)]]
        if (!is.null(p)) {
          at <- match(pk_all$person, prep$ids)
          vals <- rep(NA_integer_, N)
          vals[at] <- as.integer(!is.na(p) & p <= alpha)
          put("sec_flag_pk", vals)
        }
      }
    },

    .secDraw = function(image, build) {
      d <- private$.stateOf(image)
      if (is.null(d)) return(FALSE)
      if (!is.null(d$empty)) return(private$.appPlotMessage(d$empty))
      if (!private$.needPackages("ggplot2")) return(TRUE)
      private$.ggDraw(build(d))
    },

    .secHeat = function(d, xlab, ylab, strip = NULL, top = NULL) {
      nb <- nrow(d$cell)
      g <- expand.grid(r = seq_len(nb), c = seq_len(nb)); g$z <- as.vector(d$cell) / 100; g <- g[is.finite(g$z), , drop = FALSE]
      hi <- if (is.null(top)) max(c(g$z, d$crit, 1e-6)) else top; flagged <- g[g$z >= d$crit, , drop = FALSE]
      if (!is.null(strip)) g$panel <- strip
      p <- ggplot2::ggplot(g, ggplot2::aes(c, r, fill = z)) + ggplot2::geom_tile() +
        ggplot2::scale_fill_gradientn(colours = private$.ggSequential(9L), limits = c(0, hi), oob = scales::squish, name = quote(italic(omega)),
                                      guide = ggplot2::guide_colourbar(barwidth = grid::unit(12, "lines")))
      if (nrow(flagged) && nrow(flagged) <= 3000L)
        p <- p + ggplot2::geom_tile(data = flagged, ggplot2::aes(c, r), fill = NA, colour = "black", linewidth = 0.25, inherit.aes = FALSE)
      few <- !is.null(d$labels) && nb <= 60L
      size <- if (few) max(6, min(12, 400 / nb)) else 12
      p <- p + ggplot2::coord_equal() +
        ggplot2::scale_x_continuous(breaks = if (few) seq_len(nb) else NULL, labels = if (few) d$labels else NULL, expand = c(0, 0), position = "top") +
        ggplot2::scale_y_reverse(breaks = if (few) seq_len(nb) else NULL, labels = if (few) d$labels else NULL, expand = c(0, 0)) +
        ggplot2::labs(x = xlab, y = ylab) + private$.ggTheme(legend = TRUE) +
        ggplot2::theme(axis.line = ggplot2::element_blank(),
                       axis.text.x = ggplot2::element_text(angle = 90, hjust = 0, vjust = 0.5, size = size),
                       axis.text.y = ggplot2::element_text(size = size))
      if (!is.null(strip)) p <- p + ggplot2::facet_wrap(~ panel)
      p
    },

    .secHeatPlot = function(d, xlab, ylab) {
      if (is.null(d$groups)) return(private$.secHeat(d, xlab, ylab))
      ok_ <- Filter(function(s) is.null(s$empty), d$groups)
      if (!length(ok_)) return(ggplot2::ggplot() + ggplot2::theme_void())
      top <- max(unlist(lapply(ok_, function(s) c(s$cell / 100, s$crit))), 1e-6, na.rm = TRUE)
      plots <- lapply(ok_, function(s) private$.secHeat(s, xlab, ylab, strip = s$group, top = top))
      if (length(plots) == 1L) return(plots[[1]])
      patchwork::wrap_plots(plots, ncol = min(2L, length(plots))) + patchwork::plot_layout(guides = "collect") &
        ggplot2::theme(legend.position = "bottom")
    },

    .sec_img_sim = function(image, ...) private$.secDraw(image, function(d) private$.secHeatPlot(d, "Examinee", "Examinee")),

    .sec_img_copy = function(image, ...) private$.secDraw(image, function(d) private$.secHeatPlot(d, "Suspected copier", "Hypothesized source")),

    .sec_img_hist = function(image, ...) private$.secDraw(image, function(d) {
      mids <- (d$breaks[-1L] + d$breaks[-length(d$breaks)]) / 2
      dens <- function(s) {
        w <- s$h / max(sum(s$h), 1)
        m <- sum(w * mids); sdv <- sqrt(max(sum(w * (mids - m)^2), 1e-6))
        bw <- max(1.06 * sdv * max(s$n, 2)^(-1 / 5), 0.1)
        k <- stats::density(mids, weights = w, bw = bw, from = min(mids), to = max(mids), n = 512)
        data.frame(omega = k$x, density = k$y)
      }
      grouped <- !is.null(d$series[[1]]$group)
      x <- do.call(rbind, lapply(d$series, function(s) { z <- dens(s); z$group <- if (grouped) s$group else "All"; z }))
      x$group <- factor(x$group, levels = unique(x$group))
      top <- max(x$omega[x$density > 1e-4 * max(x$density)], d$crit) + 0.5
      low <- min(x$omega[x$density > 1e-4 * max(x$density)], -4) - 0.5
      line_lab <- sprintf("%s%% level critical value", format(d$level))
      p <- ggplot2::ggplot(x, ggplot2::aes(omega, density))
      p <- if (grouped) {
        cols <- private$.ggGroupColours(nlevels(x$group), "map")
        p + ggplot2::geom_density(ggplot2::aes(fill = group, colour = group), stat = "identity", alpha = 0.25) +
          ggplot2::scale_fill_manual(name = "Group", values = cols) + ggplot2::scale_colour_manual(name = "Group", values = cols)
      } else p + ggplot2::geom_density(stat = "identity", fill = private$.ggColour("curve"), colour = private$.ggColour("curve"), alpha = 0.25)
      p + ggplot2::geom_vline(ggplot2::aes(xintercept = d$crit, linetype = line_lab)) +
        ggplot2::scale_linetype_manual(name = NULL, values = stats::setNames("dashed", line_lab)) +
        ggplot2::coord_cartesian(xlim = c(low, top)) +
        ggplot2::labs(x = quote(paste("Wollack's ", italic(omega))), y = "Probability density") +
        private$.ggTheme(legend = TRUE) + ggplot2::theme(legend.box = "vertical")
    }),

    .sec_img_null = function(image, ...) private$.secDraw(image, function(d) {
      x <- d$data; x$series <- factor(x$series, levels = c("Observed", "Expected")); x$pct <- 100 * x$probability
      cols <- stats::setNames(private$.ggPalette(2L), c("Observed", "Expected"))
      p <- ggplot2::ggplot(x, ggplot2::aes(matches, pct, colour = series, group = interaction(series, group))) +
        ggplot2::geom_line(linewidth = 0.9) +
        (if (isTRUE(d$grouped)) ggplot2::geom_point(ggplot2::aes(shape = group), size = 2.4) else ggplot2::geom_point(size = 2.4)) +
        ggplot2::scale_colour_manual(name = NULL, values = cols) +
        ggplot2::scale_x_continuous(breaks = pretty(c(0, d$J))) +
        ggplot2::scale_y_continuous(limits = c(0, 100), labels = function(v) paste0(v, "%")) +
        ggplot2::labs(x = "Number of identical item scores", y = "Percentage of pairs")
      if (isTRUE(d$grouped)) p <- p + ggplot2::scale_shape_discrete(name = "Group")
      p + private$.ggTheme(legend = TRUE) + ggplot2::theme(legend.box = "vertical")
    }),

    .sec_img_perf = function(image, ...) private$.secDraw(image, function(d) {
      x <- d$data
      p <- ggplot2::ggplot(x, ggplot2::aes(secure, suspected, colour = tested)) +
        ggplot2::geom_hline(yintercept = 0, linetype = "dotted") + ggplot2::geom_vline(xintercept = 0, linetype = "dotted") +
        (if (isTRUE(d$grouped)) ggplot2::geom_point(ggplot2::aes(shape = group), alpha = 0.6, size = 2) else ggplot2::geom_point(alpha = 0.6, size = 2)) +
        ggplot2::scale_colour_manual(values = c(Other = "grey45", Selected = private$.ggPalette(2L)[1], Named = private$.ggPalette(2L)[2]), guide = "none") +
        ggplot2::labs(x = "Other items", y = "Compromised items")
      if (isTRUE(d$grouped)) p <- p + ggplot2::scale_shape_discrete(name = "Group")
      p + private$.ggTheme(legend = isTRUE(d$grouped))
    }),

    .sec_img_pk = function(image, ...) private$.secDraw(image, function(d) {
      x <- d$data; lv <- -log10(d$alpha)
      lab <- paste0("italic(p) == '", sub("^0", "", format(d$alpha)), "'")
      p <- ggplot2::ggplot(x, ggplot2::aes(rank, evidence))
      p <- if (isTRUE(d$grouped)) p + ggplot2::geom_line(ggplot2::aes(colour = group), linewidth = 0.9) +
        ggplot2::scale_colour_manual(name = "Group", values = private$.ggPalette(length(unique(x$group))))
      else p + ggplot2::geom_line(colour = "black", linewidth = 0.9)
      p + ggplot2::geom_hline(yintercept = lv, linetype = "dashed") +
        ggplot2::annotate("text", x = min(x$rank), y = lv, label = lab, parse = TRUE, hjust = 0, vjust = -0.5, size = 16 / ggplot2::.pt) +
        ggplot2::labs(x = "Examinee preknowledge evidence rank", y = quote(-log[10] ~ italic(p))) +
        private$.ggTheme(legend = isTRUE(d$grouped))
    })
  ))
)

jamirtFinalize(IRTSECClass)
