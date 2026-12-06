IRTEQClass <- R6::R6Class(
  "IRTEQClass",
  inherit = IRTEQBase,
  private = jamirtMerge(jamirtSharedPrivate, jamirtAppPrivate, list(
    .init = function() {
      if (is.function(private$.appInit))
        private$.appInit()
    },

    .postInit = function() {
      try(private$.dropStaleModel(), silent = TRUE)
      private$.dedupTitles()
    },

    .eqLabels = c(SL = "Stocking-Lord", HB = "Haebara", MM = "Mean-mean", MS = "Mean-sigma", MG = "Mean-geometric mean"),

    .eqMethods = function() {
      o <- self$options
      on <- c(SL = isTRUE(o$eq_m_sl), HB = isTRUE(o$eq_m_hb), MM = isTRUE(o$eq_m_mm), MS = isTRUE(o$eq_m_ms), MG = isTRUE(o$eq_m_mg))
      names(which(on))
    },

    .eqFormsFind = function(dat) {
      name <- as.character(self$options$eq_form)
      if (length(name) == 1L && !is.na(name) && nzchar(name) && name %in% names(self$data)) {
        f <- self$data[[name]]
        f <- droplevels(if (is.factor(f)) f else factor(f))
        if (nlevels(f) != 2L)
          return(list(problem = "The test form variable needs exactly two levels, one for each form."))
        answered <- rowSums(!is.na(as.matrix(dat))) > 0
        rows <- lapply(levels(f), function(l) which(!is.na(f) & f == l & answered))
        if (any(lengths(rows) < 2L))
          return(list(problem = "Each test form needs examinees with answers."))
        nm <- colnames(dat)
        cols <- lapply(rows, function(r) nm[colSums(!is.na(as.matrix(dat[r, , drop = FALSE]))) > 0])
        return(list(rows = list(f1 = rows[[1]], f2 = rows[[2]]), cols = list(f1 = cols[[1]], f2 = cols[[2]]), given = TRUE))
      }
      A <- !is.na(as.matrix(dat))
      idx <- which(rowSums(A) > 0)
      if (length(idx) < 4L)
        return(list(problem = "There are too few examinees with answers."))
      P <- A[idx, , drop = FALSE]
      key <- apply(P * 1L, 1, paste, collapse = "")
      freq <- sort(table(key), decreasing = TRUE)
      same <- "The two forms cannot be told apart: the examinees of each form must leave the items of the other form empty, and each form needs items of its own."
      if (length(freq) < 2L)
        return(list(problem = same))
      pat <- do.call(rbind, lapply(names(freq), function(k) P[match(k, key), ]))
      c1 <- pat[1, ]
      dist1 <- rowSums(pat != matrix(c1, nrow(pat), ncol(pat), byrow = TRUE))
      cand <- which(as.numeric(freq) >= max(2, 0.02 * length(idx)) & seq_along(freq) > 1L)
      if (!length(cand)) cand <- 2L
      c2 <- pat[cand[which.max(dist1[cand])], ]
      centers <- rbind(c1, c2)
      dist_to <- function(center) rowSums(P != matrix(center, nrow(P), ncol(P), byrow = TRUE))
      cl <- rep(1L, nrow(P))
      for (it in 1:25) {
        new <- ifelse(dist_to(centers[2, ]) < dist_to(centers[1, ]), 2L, 1L)
        if (it > 1L && identical(new, cl)) break
        cl <- new
        if (any(tabulate(cl, 2L) == 0L)) return(list(problem = same))
        centers <- rbind(colMeans(P[cl == 1L, , drop = FALSE]) >= 0.5, colMeans(P[cl == 2L, , drop = FALSE]) >= 0.5)
      }
      if (all(centers[1, ] == centers[2, ]) || any(tabulate(cl, 2L) == 0L))
        return(list(problem = same))
      unique1 <- centers[1, ] & !centers[2, ]; unique2 <- centers[2, ] & !centers[1, ]
      if (!any(unique1) || !any(unique2))
        return(list(problem = same))
      own <- ifelse(cl == 1L, dist_to(centers[1, ]), dist_to(centers[2, ]))
      if (mean(own > 0.25 * ncol(P)) > 0.05)
        return(list(problem = "The examinees answered more than two different sets of items. Keep the two forms in the data: the items that a form does not contain must be empty for its examinees."))
      first <- which(centers[1, ] != centers[2, ])[1]
      f1 <- if (centers[1, first]) 1L else 2L
      f2 <- 3L - f1
      nm <- colnames(dat)
      list(rows = list(f1 = idx[cl == f1], f2 = idx[cl == f2]), cols = list(f1 = nm[centers[f1, ]], f2 = nm[centers[f2, ]]))
    },

    .eqPrepare = function() {
      o <- self$options
      dat <- private$.modelData()
      fm <- private$.eqFormsFind(dat)
      if (!is.null(fm$problem))
        return(fm)
      usable <- function(rows, cols)
        cols[vapply(cols, function(cn) { v <- dat[rows, cn]; v <- v[!is.na(v)]; length(v) >= 2 && length(unique(v)) >= 2 }, TRUE)]
      forms <- list(f1 = list(rows = fm$rows$f1, cols = usable(fm$rows$f1, fm$cols$f1)),
                    f2 = list(rows = fm$rows$f2, cols = usable(fm$rows$f2, fm$cols$f2)))
      common <- intersect(forms$f1$cols, forms$f2$cols)
      custom <- identical(as.character(o$eq_anchor_mode), "custom")
      chosen <- if (custom) private$.asChr(o$eq_anchors) else character()
      anchors <- if (custom) chosen else common
      anchors <- anchors[anchors %in% colnames(dat)]
      src <- if (identical(as.character(o$eq_direction), "second")) "f2" else "f1"
      prep <- list(forms = forms, src = src, tgt = setdiff(c("f1", "f2"), src), common = common, anchors = anchors, data = dat)
      prep$given <- isTRUE(fm$given)
      if (length(chosen) > 0 && !all(chosen %in% common)) {
        prep$problem <- paste0("These anchor items are not answered (with different responses) in both forms: ",
                               paste(setdiff(chosen, common), collapse = ", "), ".")
        return(prep)
      }
      if (length(anchors) < 2)
        prep$problem <- if (custom) "Choose at least two anchor items: items that both forms contain." else "At least two items answered in both forms are needed as anchors."
      prep
    },

    .eqModels = function(prep) {
      holder <- private$.res()$eqModelState
      cached <- private$.stateOf(holder)
      if (!is.null(cached) && identical(cached$mirtType, private$.fitKey()))
        return(cached)
      if (private$.binaryScoring()) {
        key <- private$.keyResult()
        if (!is.null(key$problem)) {
          value <- list(status = "invalid", model = NULL, message = key$problem)
          holder$setState(private$.packModels(value))
          return(value)
        }
      }
      fit_one <- function(form)
        private$.fitModel(private$.mirtType(), pars = NULL, model = 1, data = prep$data[prep$forms[[form]]$rows, prep$forms[[form]]$cols, drop = FALSE], null = FALSE)
      m1 <- fit_one("f1")
      value <- NULL
      if (is.null(m1)) value <- list(status = "error", model = NULL, why = paste0(" (form 1.)", private$.fitErrorText()))
      m2 <- if (is.null(value)) fit_one("f2") else NULL
      if (is.null(value) && is.null(m2)) value <- list(status = "error", model = NULL, why = paste0(" (form 2.)", private$.fitErrorText()))
      if (is.null(value)) {
        conv <- function(m) isTRUE(tryCatch(mirt::extract.mirt(m, "converged"), error = function(e) TRUE))
        value <- if (conv(m1) && conv(m2)) list(status = "ok", model = list(f1 = m1, f2 = m2)) else list(status = "noconv", model = NULL)
      }
      value$mirtType <- private$.fitKey()
      holder$setState(private$.packModels(value))
      value
    },

    .eqSEModels = function(prep, models) {
      holder <- private$.res()$eqSeState
      cached <- private$.stateOf(holder)
      if (!is.null(cached) && identical(cached$mirtType, private$.fitKey()))
        return(cached)
      why <- character()
      se_one <- function(model, form) {
        types <- unique(c(as.character(self$options$se_type), "Fisher", "crossprod"))
        for (type in types) {
          args <- list(prep$data[prep$forms[[form]]$rows, prep$forms[[form]]$cols, drop = FALSE], model = 1, itemtype = private$.mirtType(),
                       method = self$options$estimator, dentype = private$.dentype(), calcNull = FALSE, verbose = FALSE,
                       technical = private$.technical(), pars = mirt::mod2values(model), TOL = NaN, SE = TRUE, SE.type = type)
          fit <- tryCatch(suppressWarnings(suppressMessages(do.call(mirt::mirt, args))), error = function(e) e)
          if (inherits(fit, "error")) { why <<- c(why, paste0(type, ": ", conditionMessage(fit))); next }
          v <- tryCatch(mirt::vcov(fit), error = function(e) NULL)
          if (is.null(v) || anyNA(v) || any(diag(v) < 0)) { why <<- c(why, paste0(type, ": the covariance matrix of the item parameters is not usable")); next }
          return(fit)
        }
        NULL
      }
      m1 <- se_one(models$f1, "f1"); m2 <- if (!is.null(m1)) se_one(models$f2, "f2") else NULL
      value <- if (is.null(m1) || is.null(m2)) list(status = "unavailable", model = NULL, why = paste(unique(why), collapse = "; ")) else list(status = "ok", model = list(f1 = m1, f2 = m2))
      value$mirtType <- private$.fitKey()
      holder$setState(private$.packModels(value))
      value
    },

    .eqLinkOne = function(prep, models, method) {
      src <- models[[prep$src]]; tgt <- models[[prep$tgt]]
      types <- unique(c(appItemTypes(src), appItemTypes(tgt)))
      dich <- length(types) == 1L && types %in% appLinkDich
      sym <- (identical(method, "SL") && isTRUE(self$options$eq_sym_sl)) || (identical(method, "HB") && isTRUE(self$options$eq_sym_hb))
      engine <- if (identical(method, "MG")) "equateIRT" else if (sym) "plink" else if (dich) "equateIRT" else "plink"
      problem <- appLinkProblem(src, tgt, prep$anchors, method, engine)
      if (!is.null(problem))
        return(list(problem = gsub("The package equateIRT", "This method", problem, fixed = TRUE)))
      use <- list(source = src, target = tgt)
      se_why <- NULL
      if (identical(engine, "equateIRT")) {
        se <- private$.eqSEModels(prep, models)
        if (!identical(se$status, "ok")) {
          if (identical(method, "MG"))
            return(list(problem = paste0("the standard errors of the item parameters, which it needs, could not be computed (", se$why, ").")))
          se_why <- se$why
          engine <- "plink"
        } else {
          use <- list(source = se$model[[prep$src]], target = se$model[[prep$tgt]])
        }
      }
      link <- tryCatch(appLink(use$source, use$target, prep$anchors, method, engine, symmetric = sym), error = function(e) e)
      if (inherits(link, "error"))
        return(list(problem = conditionMessage(link)))
      link$label <- paste0(private$.eqLabels[[method]], if (sym) " (symmetric)" else "")
      link$seWhy <- se_why
      link$engine <- engine
      link$source <- src; link$target <- tgt
      link
    },

    .eqFormName = function(form) {
      k <- if (identical(form, "f1")) 1L else 2L
      name <- trimws(as.character(self$options[[paste0("eq_name", k)]]))
      if (length(name) == 1L && !is.na(name) && nzchar(name)) name else paste("Form", k)
    },

    .eqParsFill = function(prep, models) {
      res <- self$results
      index <- private$.res()
      kept <- list(Coefs = if (exists("Coefs", envir = index, inherits = FALSE)) get("Coefs", envir = index) else NULL,
                   seModelState = get("seModelState", envir = index))
      on.exit({
        if (is.null(kept$Coefs)) rm("Coefs", envir = index) else assign("Coefs", kept$Coefs, envir = index)
        assign("seModelState", kept$seModelState, envir = index)
        private$.coefsDone <- FALSE
      }, add = TRUE)
      merged <- res$eqPars
      se <- if (private$.limitsWanted()) private$.eqSEModels(prep, models) else NULL
      pieces <- list()
      for (k in 1:2) {
        form <- c("f1", "f2")[k]
        table <- res[[paste0("eqPars", k)]]
        assign("Coefs", table, envir = index)
        assign("seModelState", list(state = if (is.null(se)) NULL else if (identical(se$status, "ok")) list(status = "ok", model = se$model[[form]]) else list(status = "unavailable")),
               envir = index)
        private$.coefsDone <- FALSE
        ok <- tryCatch({ private$.fillCoefs(models[[form]], compute = FALSE); TRUE }, error = function(e) conditionMessage(e))
        if (!isTRUE(ok)) { merged$setError(paste0("The item parameters could not be shown: ", ok)); return(invisible()) }
        pieces[[k]] <- private$.eqCopyTable(table)
      }
      for (k in 1:2) {
        for (cn in setdiff(names(pieces[[k]]$columns), c("item", "form"))) {
          if (is.null(merged$columns[[cn]])) {
            info <- pieces[[k]]$columns[[cn]]
            merged$addColumn(name = cn, title = info$title, type = info$type, format = info$format)
          }
        }
      }
      merged$deleteRows()
      for (k in 1:2) {
        form <- c("f1", "f2")[k]
        for (i in seq_along(pieces[[k]]$rows)) {
          values <- pieces[[k]]$rows[[i]]
          first <- nzchar(as.character(values$item))
          values$form <- if (first) private$.eqFormName(form) else ""
          merged$addRow(rowKey = paste0(form, "_", i), values = values)
          if (k == 2L && i == 1L)
            merged$addFormat(rowKey = paste0(form, "_", i), col = 1, format = jmvcore::Cell.BEGIN_GROUP)
        }
      }
      for (key in names(pieces[[1]]$notes))
        merged$setNote(key, pieces[[1]]$notes[[key]])
      for (key in names(pieces[[2]]$notes))
        if (is.null(pieces[[1]]$notes[[key]])) merged$setNote(key, pieces[[2]]$notes[[key]])
      merged$setNote("forms", NULL)
      merged$setTitle(private$.paramsTitle())
      merged$setVisible(TRUE)
      invisible()
    },

    .eqCopyTable = function(table) {
      cols <- vapply(table$columns, function(cc) cc$name, "")
      info <- lapply(table$columns, function(cc) list(title = if (!is.null(private$.columnTitles[[cc$name]])) private$.columnTitles[[cc$name]] else cc$title, type = cc$type, format = cc$format))
      names(info) <- cols
      rows <- lapply(seq_len(table$rowCount), function(i) {
        v <- lapply(cols, function(cn) table$getCell(rowNo = i, col = cn)$value)
        names(v) <- cols
        v
      })
      notes <- table$notes
      list(columns = info, rows = rows, notes = lapply(notes, function(n) n$note))
    },

    .fmtCov = function(x) {
      if (!is.finite(x)) return("")
      if (x != 0 && abs(x) < 0.0001) return(if (x > 0) "< .0001" else "> \u2212.0001")
      gsub("-", "\u2212", formatC(x, format = "f", digits = 4), fixed = TRUE)
    },

    .eqCoefRows = function(links) {
      limits <- private$.limitsWanted(); show_se <- private$.seWanted()
      z <- stats::qnorm(1 - (1 - private$.ciLevel() / 100) / 2)
      rows <- list(); with_limits <- FALSE
      for (l in links) {
        se <- suppressWarnings(sqrt(diag(l$vcov)))
        ok <- limits && all(is.finite(se))
        A <- l$A; B <- l$B; cov <- ""
        if (ok) {
          with_limits <- TRUE
          lim <- function(est, s) if (show_se) paste0("(", private$.fmtNumber(s), ")") else private$.ciText(est - z * s, est + z * s)
          limA <- lim(l$A, se[[1]]); limB <- lim(l$B, se[[2]])
          A <- private$.centredEstimate(l$A, limA); B <- private$.centredEstimate(l$B, limB)
          cov <- private$.fmtCov(l$vcov[1, 2])
        }
        rows[[length(rows) + 1L]] <- list(method = l$label, A = A, B = B, covAB = cov)
        if (ok) rows[[length(rows) + 1L]] <- list(method = "", A = limA, B = limB, covAB = "")
      }
      list(rows = rows, with_limits = with_limits)
    },

    .eqDriftState = function(prep, models, link) {
      se <- if (private$.limitsWanted()) private$.eqSEModels(prep, models) else NULL
      drift <- tryCatch(appAnchorDrift(link, if (!is.null(se) && identical(se$status, "ok")) se$model[[prep$src]] else NULL,
                                       if (!is.null(se) && identical(se$status, "ok")) se$model[[prep$tgt]] else NULL), error = function(e) NULL)
      list(drift = drift, level = private$.ciLevel(), limits = private$.limitsWanted())
    },

    .eqCurves = function() {
      res <- private$.res(); opts <- self$options
      ready <- private$.itemsReady()
      usable <- ready
      nominal <- identical(private$.type(), "nominal")
      some <- usable && length(private$.plotIndices()) > 0
      res$icc_plot$setVisible(some && !nominal && isTRUE(opts$icc))
      res$ccc_plot$setVisible(some && private$.polytomousType() && isTRUE(opts$ccc))
      res$tcc_plot$setVisible(usable && !nominal && isTRUE(opts$tcc))
      n <- if (ready) max(1L, length(private$.plotIndices())) else 1L
      facet <- n > 1 && private$.facetItems()
      layout <- private$.facetLayout(n)
      size <- function(cell, extra = 0) c(max(450, 90 + extra + cell[1] * layout[1]), max(400, 110 + cell[2] * layout[2]))
      panels <- n > 1
      private$.setImageSize(res$ccc_plot, if (panels) size(c(200, 190), 90)[1] else 468, if (panels) size(c(200, 190), 90)[2] + 52 else 520)
      private$.setImageSize(res$icc_plot, if (facet) size(c(200, 190))[1] else if (n > 1) 504 else 468, if (facet) size(c(200, 190))[2] + 52 else if (n > 1) 576 else 520)
      private$.setImageSize(res$tcc_plot, 468, 520)
      if (!is.null(res$eq_info_plot)) private$.setImageSize(res$eq_info_plot, 468, 520)
    },

    .appInit = function() {
      try(private$.eqCurves(), silent = TRUE)
    },

    .run = function() {
      private$.eqCurves()
      if (!private$.itemsReady())
        return()
      private$.appMessage(NULL)
      res <- self$results
      for (nm in c("eqPars", "eqPars1", "eqPars2")) res[[nm]]$setVisible(FALSE)
      prep <- private$.eqPrepare()
      if (is.null(prep$forms)) {
        private$.appMessage(prep$problem)
        return()
      }
      o <- self$options
      if (!is.null(prep$problem)) {
        private$.appMessage(prep$problem)
        return()
      }
      methods <- private$.eqMethods()
      if (!length(methods)) {
        private$.appMessage("Tick at least one linking method.")
        return()
      }
      fit <- private$.eqModels(prep)
      if (!identical(fit$status, "ok")) {
        private$.appMessage(private$.appFitText(fit))
        return()
      }
      models <- fit$model
      private$.eqParsFill(prep, models)
      links <- list(); skipped <- character()
      for (mt in methods) {
        one <- private$.eqLinkOne(prep, models, mt)
        if (!is.null(one$problem)) {
          skipped <- c(skipped, paste0(private$.eqLabels[[mt]], ": ", one$problem))
          next
        }
        links[[length(links) + 1L]] <- one
      }
      if (!length(links)) {
        private$.appRows(res$eqCoefs, list())
        private$.appMessage(paste0("The forms could not be linked. ", paste(skipped, collapse = " ")))
        return()
      }
      made <- private$.eqCoefRows(links)
      private$.appRows(res$eqCoefs, made$rows)
      res$eqCoefs$getColumn("covAB")$setVisible(made$with_limits)
      why <- unique(unlist(lapply(links, function(l) l$seWhy)))
      no_se <- any(vapply(links, function(l) !all(is.finite(suppressWarnings(sqrt(diag(l$vcov))))), TRUE))
      res$eqCoefs$setNote("se", if (private$.limitsWanted() && no_se)
        paste0("Standard errors are given for the dichotomous models (Rasch, 1PL, 2PL, 3PL) with the usual (not the symmetric) criterion.",
               if (length(why)) paste0(" They could not be computed here: ", paste(why, collapse = "; "), ".") else "") else NULL)
      res$eqCoefs$setNote("skipped", if (length(skipped)) paste0("Not computed - ", paste(skipped, collapse = " ")) else NULL)
      link <- links[[1]]
      res$eqCoefs$setRefs(c("mirt", unique(vapply(links, function(l) if (is.null(l$engine)) "plink" else l$engine, ""))))
      res$eqCoefs$setNote("forms", if (!isTRUE(prep$given)) "The two test forms were inferred from which items each examinee left empty. Give the test form variable to set them directly." else NULL)

      if (isTRUE(o$eq_anchor_tab)) {
        tab <- appAnchorTable(link); pars <- appAnchorPars(link)
        rows <- lapply(seq_len(nrow(tab)), function(i) {
          row <- as.list(tab[i, ])
          if (!is.null(pars)) row <- c(row, as.list(pars[i, setdiff(names(pars), "item")]))
          row
        })
        private$.appRows(res$eqAnchors, rows)
        for (nm in c("a_source", "a_target", "b_source", "b_target")) res$eqAnchors$getColumn(nm)$setVisible(!is.null(pars))
        res$eqAnchors$setNote("rmsd", NULL)
      }

      tse <- NULL
      if (isTRUE(o$eq_tse) || isTRUE(o$eq_true)) tse <- appTrueScore(link)
      if (isTRUE(o$eq_tse)) {
        private$.appRows(res$eqTSE, lapply(seq_len(nrow(tse)), function(i) list(score = tse$score[i], equated = tse$equated[i])))
      }
      if (isTRUE(o$eq_ose) || isTRUE(o$eq_score)) ose <- appObservedScore(link)
      if (isTRUE(o$eq_ose)) {
        private$.appRows(res$eqOSE, lapply(seq_len(nrow(ose)), function(i) list(score = ose$score[i], equated = ose$target_score[i])))
      }

      curve_state <- list(source = prep$src, target = prep$tgt, A = link$A, B = link$B, names = c(source = private$.eqFormName(prep$src), target = private$.eqFormName(prep$tgt)),
                          items = private$.asChr(o$items)[private$.plotIndices()])
      flat <- private$.res()
      flat$icc_plot$setState(curve_state)
      flat$ccc_plot$setState(curve_state)
      flat$tcc_plot$setState(curve_state)
      res$eq_info_plot$setState(list(A = link$A, B = link$B, anchors = link$anchors, source = prep$src, target = prep$tgt,
                                     which = as.character(o$eq_info_items)))
      drift_state <- if (isTRUE(o$eq_plot_drift)) private$.eqDriftState(prep, models, link) else NULL
      res$eq_drift_plot$setState(drift_state)
      if (!is.null(drift_state$drift$table)) {
        np <- length(unique(drift_state$drift$table$par)); ni <- length(unique(drift_state$drift$table$item))
        private$.setImageSize(res$eq_drift_plot, max(468, 120 + 300 * np), max(450, 150 + 26 * ni))
      }

      total <- function(form) {
        x <- as.matrix(mirt::extract.mirt(models[[form]], "data"))
        s <- rowSums(x)
        s[rowSums(is.na(x)) > 0L] <- NA_real_
        s
      }

      if (isTRUE(o$eq_theta) && res$eq_theta$isNotFilled()) {
        theta <- rep(NA_real_, nrow(self$data))
        pick <- function(form, A, B) {
          rows <- prep$forms[[form]]$rows; cols <- prep$forms[[form]]$cols
          x <- prep$data[rows, cols, drop = FALSE]
          ok <- rowSums(!is.na(x)) > 0
          est <- rep(NA_real_, length(rows))
          if (any(ok)) est[ok] <- tryCatch(as.numeric(mirt::fscores(models[[form]], method = "EAP", verbose = FALSE)[ok, 1]), error = function(e) NA_real_)
          A * est + B
        }
        theta[prep$forms[[prep$src]]$rows] <- pick(prep$src, link$A, link$B)
        theta[prep$forms[[prep$tgt]]$rows] <- pick(prep$tgt, 1, 0)
        res$eq_theta$setRowNums(rownames(self$data))
        res$eq_theta$setValues(theta)
      }

      if (isTRUE(o$eq_score) && res$eq_score$isNotFilled()) {
        score <- rep(NA_real_, nrow(self$data))
        ss <- total(prep$src); st <- total(prep$tgt)
        score[prep$forms[[prep$src]]$rows] <- ifelse(is.na(ss) | ss < 0 | ss > max(ose$score), NA_real_, ose$target_score[pmin(pmax(ss, 0), max(ose$score)) + 1])
        score[prep$forms[[prep$tgt]]$rows] <- st
        res$eq_score$setRowNums(rownames(self$data))
        res$eq_score$setValues(score)
      }

      if (isTRUE(o$eq_true) && res$eq_true$isNotFilled()) {
        score <- rep(NA_real_, nrow(self$data))
        ss <- total(prep$src); st <- total(prep$tgt)
        score[prep$forms[[prep$src]]$rows] <- ifelse(is.na(ss) | ss < 0 | ss > max(tse$score), NA_real_, tse$equated[pmin(pmax(ss, 0), max(tse$score)) + 1])
        score[prep$forms[[prep$tgt]]$rows] <- st
        res$eq_true$setRowNums(rownames(self$data))
        res$eq_true$setValues(score)
      }
    },

    .formTitle = function() "Form",

    .formTheta = function() if (identical(private$.eqScale, "source")) quote(theta[source]) else quote(theta[target]),

    .eqScale = "target",

    .eqCurveState = NULL,

    .eqFormModels = function() {
      d <- private$.eqCurveState
      list(Source = list(model = d$source, A = if (identical(private$.eqScale, "source")) 1 else d$A, B = if (identical(private$.eqScale, "source")) 0 else d$B),
           Target = list(model = d$target, A = if (identical(private$.eqScale, "source")) 1 / d$A else 1, B = if (identical(private$.eqScale, "source")) -d$B / d$A else 0))
    },

    .formItemData = function(model, index, range, what) {
      d <- private$.eqCurveState
      items <- d$items
      forms <- private$.eqFormModels()
      out <- lapply(names(forms), function(f) {
        m <- forms[[f]]$model; A <- forms[[f]]$A; B <- forms[[f]]$B
        idx <- match(items, colnames(m@Data$data)); idx <- idx[!is.na(idx)]
        if (!length(idx)) return(NULL)
        x <- private$.ggItemData(m, idx, (range - B) / A, what, envelope = NULL)
        x$theta <- A * x$theta + B
        x$group <- f
        x
      })
      out <- do.call(rbind, out)
      out$item <- factor(out$item, levels = items)
      out$group <- factor(out$group, levels = c("Source", "Target"))
      out
    },

    .formTestData = function(model, range) {
      theta <- private$.thetaGrid(range, 200)
      forms <- private$.eqFormModels()
      which <- private$.eqInfoItems
      out <- lapply(names(forms), function(f) {
        m <- forms[[f]]$model; A <- forms[[f]]$A; B <- forms[[f]]$B
        ts <- matrix((theta - B) / A, ncol = 1)
        idx <- if (is.null(which)) seq_len(ncol(m@Data$data)) else match(which, colnames(m@Data$data))
        idx <- idx[!is.na(idx)]
        score <- as.numeric(mirt::expected.test(m, ts))
        info <- as.numeric(mirt::testinfo(m, ts, which.items = idx)) / A^2
        data.frame(group = f, theta = theta, score = score, info = info, se = 1 / sqrt(info), rxx = NA_real_, score_lo = NA_real_, score_hi = NA_real_,
                   info_lo = NA_real_, info_hi = NA_real_, se_lo = NA_real_, se_hi = NA_real_, rxx_lo = NA_real_, rxx_hi = NA_real_)
      })
      out <- do.call(rbind, out)
      out$group <- factor(out$group, levels = c("Source", "Target"))
      out
    },

    .formScoreLimits = function(index = NULL) {
      d <- private$.eqCurveState
      lim <- function(m, items) {
        nm <- colnames(m@Data$data); k <- if (is.null(items)) seq_along(nm) else stats::na.omit(match(items, nm))
        if (!length(k)) return(NULL)
        K <- as.numeric(mirt::extract.mirt(m, "K"))[k]; mins <- as.numeric(m@Data$mins)[k]
        if (is.null(items)) c(sum(mins), sum(mins + K - 1)) else c(min(mins), max(mins + K - 1))
      }
      r <- rbind(lim(d$source, if (is.null(index)) NULL else d$items), lim(d$target, if (is.null(index)) NULL else d$items))
      c(min(r[, 1]), max(r[, 2]))
    },

    .eqResolveForms = function(d) {
      if (is.null(d) || !is.character(d$source))
        return(d)
      models <- private$.stateOf(private$.res()$eqModelState)$model
      d$source <- models[[d$source]]
      d$target <- models[[d$target]]
      if (is.null(d$source) || is.null(d$target)) NULL else d
    },

    .eqDrawForms = function(image, figure, what, scale = "target", info_items = NULL) {
      d <- private$.eqResolveForms(private$.stateOf(image))
      if (is.null(d)) return(FALSE)
      if (!private$.needPackages("ggplot2")) return(TRUE)
      private$.eqCurveState <- d; private$.eqScale <- scale; private$.eqInfoItems <- info_items
      on.exit({ private$.eqScale <- "target"; private$.eqInfoItems <- NULL })
      figure(NULL, what)
    },

    .eqInfoItems = NULL,

    .eq_icc_plot = function(image, ...) {
      if (is.null(private$.stateOf(image)) || !length(private$.stateOf(image)$items)) return(FALSE)
      private$.eqDrawForms(image, private$.ggGroupItemFigure, "icc")
    },

    .eq_ccc_plot = function(image, ...) {
      if (is.null(private$.stateOf(image)) || !length(private$.stateOf(image)$items)) return(FALSE)
      private$.eqDrawForms(image, private$.ggGroupItemFigure, "ccc")
    },

    .eq_tcc_plot = function(image, ...) private$.eqDrawForms(image, private$.ggGroupTestFigure, "score"),

    .eq_info_plot = function(image, ...) {
      d <- private$.stateOf(image)
      if (is.null(d)) return(FALSE)
      private$.eqDrawForms(image, private$.ggGroupTestFigure, "info", scale = "source", info_items = if (identical(d$which, "anchors")) d$anchors else NULL)
    },

    .eq_drift_plot = function(image, ...) {
      d <- private$.stateOf(image)
      if (is.null(d)) return(FALSE)
      dr <- d$drift
      if (is.null(dr))
        return(private$.appPlotMessage("The drift is computed for the Rasch, 1PL, 2PL, 3PL, graded response and generalized partial credit models."))
      if (!private$.needPackages(c("ggplot2", "patchwork"))) return(TRUE)
      tab <- dr$table
      pars <- unique(tab$par)
      items <- unique(tab$item)
      z <- stats::qnorm(1 - (1 - d$level / 100) / 2)
      colour <- private$.ggColour("curve")
      plots <- lapply(pars, function(p) {
        t <- tab[tab$par == p, , drop = FALSE]
        t <- t[match(items, t$item), , drop = FALSE]
        t$item <- factor(items, levels = rev(items))
        t$lo <- t$drift - z * t$se; t$hi <- t$drift + z * t$se
        greek <- grepl("[^ -~]", p)
        xlab <- if (greek) paste("Drift in", p) else bquote("Drift in" ~ italic(.(p)))
        g <- ggplot2::ggplot(t, ggplot2::aes(x = drift, y = item)) + ggplot2::geom_vline(xintercept = 0, linetype = "dashed", colour = "grey40")
        g <- if (isTRUE(d$limits) && any(is.finite(t$lo)))
          g + ggplot2::geom_segment(ggplot2::aes(x = lo, xend = hi, yend = item), colour = colour, linewidth = 0.8, na.rm = TRUE) +
            ggplot2::geom_point(ggplot2::aes(x = lo), size = 2.6, colour = colour, na.rm = TRUE) +
            ggplot2::geom_point(ggplot2::aes(x = hi), size = 2.6, colour = colour, na.rm = TRUE)
        else g + ggplot2::geom_point(size = 2.6, colour = colour, na.rm = TRUE)
        g +
          ggplot2::labs(x = xlab, y = if (identical(p, pars[1])) "Item" else NULL) + private$.ggTheme()
      })
      private$.ggDraw(if (length(plots) == 1L) plots[[1]] else patchwork::wrap_plots(plots, nrow = 1))
    },

    .plotIndices = function() {
      index <- private$.chosenIndices(self$options$plot_items)
      index
    }
  ))
)

jamirtFinalize(IRTEQClass)
