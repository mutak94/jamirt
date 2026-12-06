IRTCALClass <- R6::R6Class(
  "IRTCALClass",
  inherit = IRTCALBase,
  private = jamirtMerge(jamirtSharedPrivate, jamirtAppPrivate, list(
    .init = function() {
      if (is.function(private$.appInit))
        private$.appInit()
    },

    .postInit = function() {
      try(private$.dropStaleModel(), silent = TRUE)
      private$.dedupTitles()
    },

    .calLevels = function() {
      o <- self$options
      lv <- numeric()
      if (isTRUE(o$cal_range)) {
        from <- private$.appNum(o$cal_rfrom); to <- private$.appNum(o$cal_rto); step <- private$.appNum(o$cal_rstep)
        if (!all(is.finite(c(from, to, step))) || step <= 0 || to < from)
          return(list(problem = "The range of abilities needs a lowest value, a highest value above it and a positive step."))
        if ((to - from) / step > 500)
          return(list(problem = "The range of abilities has more than 500 levels: raise the step."))
        lv <- c(lv, seq(from, to, by = step))
      }
      if (isTRUE(o$cal_levels))
        lv <- c(lv, stats::na.omit(vapply(o$cal_lev, private$.appNum, 0)))
      lv <- sort(unique(round(lv, 8)))
      if (private$.unipolar())
        lv <- lv[lv > 0]
      if (length(lv) < 3L)
        return(list(problem = paste0("Give at least three abilities of the design under Abilities of the Design: a range with its step, or select abilities",
                                     if (private$.unipolar()) " (the unipolar log-logistic model needs positive abilities)." else ".")))
      list(levels = lv)
    },

    .calCurves = function() {
      res <- private$.res(); opts <- self$options
      ready <- private$.itemsReady()
      fit_state <- private$.stateOf(res$modelState)
      usable <- ready && (is.null(fit_state) || identical(fit_state$status, "ok"))
      nominal <- identical(private$.type(), "nominal")
      some <- usable && length(private$.plotIndices()) > 0
      res$icc_plot$setVisible(some && !nominal && isTRUE(opts$icc))
      res$ccc_plot$setVisible(some && private$.polytomousType() && isTRUE(opts$ccc))
      res$tcc_plot$setVisible(usable && !nominal && isTRUE(opts$tcc))
      n <- if (ready) length(private$.plotIndices()) else 1L
      facet <- n > 1 && private$.facetItems()
      layout <- private$.facetLayout(n)
      size <- function(cell, extra = 0) c(max(450, 90 + extra + cell[1] * layout[1]), max(400, 110 + cell[2] * layout[2]))
      private$.setImageSize(res$ccc_plot, if (facet) size(c(200, 190), 90)[1] else 450, if (facet) size(c(200, 190), 90)[2] else 450)
      private$.setImageSize(res$icc_plot, if (facet) size(c(200, 190))[1] else 450, if (facet) size(c(200, 190))[2] else 450)
    },

    .appInit = function() {
      try(private$.calCurves(), silent = TRUE)
      res <- self$results
      crit <- private$.calCrit()
      names_ <- c(D = "D-optimal design", A = "A-optimal design")
      for (i in seq_along(crit))
        res$calCriteria$addRow(rowKey = i, values = list(optimal = names_[[crit[i]]]))
      lv <- tryCatch(private$.calLevels(), error = function(e) list())
      if (length(crit) && !is.null(lv$levels))
        for (i in seq_along(lv$levels))
          res$calPlan$addRow(rowKey = i, values = list(level = lv$levels[i]))
    },

    .calCrit = function() {
      o <- self$options
      names(which(c(D = isTRUE(o$cal_crit_d), A = isTRUE(o$cal_crit_a))))
    },

    .calEmptyItems = function() {
      items <- private$.asChr(self$options$items)
      if (!length(items) || nrow(self$data) < 1) return(character())
      items[vapply(items, function(it) !is.null(self$data[[it]]) && all(is.na(private$.responseText(self$data[[it]]))), TRUE)]
    },

    .calOverlap = function(k) {
      if (!isTRUE(self$options$cal_ms_overlap_on))
        return(1 / k)
      v <- private$.appNum(self$options$cal_ms_overlap)
      if (!is.finite(v) || v < 0 || v > 100) NA_real_ else v / 100
    },

    .calMsSetup = function(result, fit, levels) {
      o <- self$options
      k <- as.integer(o$cal_ms_k)
      nitems <- length(result$items)
      location <- appItemLocation(fit$model)
      if (anyNA(location))
        return(list(problem = paste0("The multistage design places each item by its difficulty: it needs items whose expected score ",
                                     "increases with the ability.")))
      slope <- appItemSlope(fit$model)
      overlap <- private$.calOverlap(k)
      if (is.na(overlap))
        return(list(problem = "The overlap of the item difficulty ranges is a percentage from 0 to 100."))
      first <- identical(as.character(o$cal_stage), "first")
      if (identical(as.character(o$cal_ms_mode), "given") && !first) {
        rows <- o$cal_ms_ranges
        cell <- function(g, side) if (is.null(rows) || length(rows) < g) NA_real_ else private$.appNum(rows[[g]][[side]])
        ranges <- cbind(vapply(seq_len(k), function(g) cell(g, "low"), 0), vapply(seq_len(k), function(g) cell(g, "high"), 0))
        defaulted <- !any(is.finite(ranges))
        if (defaulted) {
          ranges <- appShareRanges(result$rtheta, result$rweights, k, overlap)
        } else if (!all(is.finite(ranges))) {
          return(list(waiting = TRUE, mode = "given", k = k))
        }
        if (any(ranges[, 2] <= ranges[, 1]))
          return(list(problem = "In every group the highest ability must be above the lowest one."))
        groups <- appMultistageGroups(ranges, location)
        none <- which(vapply(groups, function(g) length(g$items) == 0L, TRUE))
        if (length(none))
          return(list(problem = paste0("No item has a difficulty within the ability range of ", if (length(none) == 1L) "group " else "groups ",
                                       paste(none, collapse = ", "), ": widen the range or use fewer groups.")))
        return(list(mode = "given", ranges = ranges, groups = groups, location = location, slope = slope,
                    m = vapply(groups, function(g) length(g$items), 0L), route = integer(), defaulted = defaulted, overlap = overlap))
      }
      theta <- result$rtheta; pop <- result$rweights
      typed <- private$.asChr(o$cal_ms_route)
      if (!length(typed))
        return(list(waiting = TRUE, mode = "routing", k = k))
      route <- unique(match(typed, result$items))
      if (anyNA(route))
        return(list(problem = paste0("These routing items are not items of the model: ", paste(typed[is.na(match(typed, result$items))], collapse = ", "), ".")))
      if (length(route) > nitems - 1L)
        return(list(problem = paste0("At most ", nitems - 1L, " items can be routing items: the others are answered after the routing test.")))
      later <- private$.asChr(o$cal_ms_next)
      st2 <- if (length(later)) unique(match(later, result$items)) else setdiff(seq_len(nitems), route)
      unlisted <- if (length(later) && !anyNA(st2)) setdiff(seq_len(nitems), c(route, st2)) else integer()
      if (length(unlisted)) st2 <- sort(c(st2, unlisted))
      if (length(later) && anyNA(st2))
        return(list(problem = paste0("These items yet to be tested are not items of the model: ", paste(later[is.na(match(later, result$items))], collapse = ", "), ".")))
      if (any(st2 %in% route))
        return(list(problem = "An item cannot be both already tested and yet to be tested."))
      if (!length(st2))
        return(list(problem = "No item is left for the groups to answer after the routing test."))
      empty <- match(private$.calEmptyItems(), result$items)
      if (any(route %in% empty) && !all(route %in% empty))
        return(list(problem = paste0("The items already tested need responses in the data: there are none for ", paste(result$items[intersect(route, empty)], collapse = ", "), ".")))
      have_data <- !any(route %in% empty)
      if (first && !have_data)
        return(list(problem = "In the first stage the examinees of the data have answered the items already tested: there are no responses to them in the data."))
      if (any(st2 %in% route))
        return(list(problem = "An item cannot be both already tested and yet to be tested."))
      dist <- appRouteScoreDist(fit$model, route, theta)
      if (ncol(dist) - 1L < k - 1L)
        return(list(problem = paste0("The routing items have too few possible scores to form ", k, " groups: use more routing items or fewer groups.")))
      cuts <- NULL; data_n <- 0L
      if (have_data) {
        dat <- tryCatch(as.matrix(mirt::extract.mirt(fit$model, "data")), error = function(e) NULL)
        if (!is.null(dat) && all(route <= ncol(dat))) {
          sc <- rowSums(dat[, route, drop = FALSE]); sc <- sc[is.finite(sc) & sc >= 0 & sc <= ncol(dist) - 1L]
          if (length(sc) >= k) {
            cnt <- tabulate(sc + 1L, nbins = ncol(dist))
            cuts <- appRoutingCuts(matrix(cnt / sum(cnt), nrow = 1), 1, k); data_n <- length(sc)
          }
        }
      }
      if (first && data_n == 0L)
        return(list(problem = paste0("There are too few examinees with responses to all the items already tested to form ", k, " groups.")))
      if (is.null(cuts)) cuts <- appRoutingCuts(dist, pop, k)
      if (any(cuts$share < 1e-4))
        return(list(problem = paste0("The routing test cannot separate ", k, " groups: use more routing items or fewer groups.")))
      pg <- appRoutingProb(dist, cuts$assign, k)
      gw <- lapply(seq_len(k), function(g) { w <- pop * pg[, g]; w / sum(w) })
      ranges <- t(vapply(gw, function(w) appMiddleRange(theta, w), c(0, 0)))
      groups <- lapply(appMultistageGroups(ranges, location[st2]), function(g) { g$items <- c(route, st2[g$items]); g })
      m <- vapply(groups, function(g) length(g$items) - length(route), 0L)
      score <- t(vapply(seq_len(k), function(g) { sc <- which(cuts$assign == g) - 1L
        if (length(sc)) as.numeric(range(sc)) else c(NA_real_, NA_real_) }, c(0, 0)))
      target_ <- pmin(k, floor((cumsum(pop) - pop / 2) * k) + 1L)
      list(mode = "routing", ranges = ranges, groups = groups, location = location, slope = slope, m = m, route = route, share = cuts$share,
           unlisted = result$items[unlisted],
           assign = cuts$assign, gw = gw, accuracy = sum(pop * pg[cbind(seq_along(pop), target_)]), score = score, top = ncol(dist) - 1L,
           from_data = data_n > 0L, data_n = data_n)
    },

    .run = function() {
      private$.calCurves()
      if (!private$.itemsReady())
        return()
      private$.dropStaleModel()
      empties <- private$.calEmptyItems()
      if (length(empties) && !isTRUE(self$options$use_fixed)) {
        private$.appMessage(paste0("These items have no responses: ", paste(utils::head(empties, 6), collapse = ", "), if (length(empties) > 6) ", ..." else "",
                                   ". Nothing can be estimated for them: give their parameters (Use fixed item parameters under Model options)."))
        return()
      }
      if (isTRUE(self$options$cal_ms) && identical(as.character(self$options$cal_stage), "first")) {
        rt <- private$.asChr(self$options$cal_ms_route)
        if (length(rt) && all(rt %in% empties)) {
          private$.appMessage("In the first stage the examinees of the data have answered the items already tested: there are no responses to them in the data.")
          return()
        }
      }
      fit <- private$.getModel()
      private$.appMessage(NULL)
      res <- self$results
      if (!identical(fit$status, "ok")) {
        private$.appMessage(private$.appFitText(fit))
        return()
      }
      o <- self$options
      lv <- private$.calLevels()
      if (!is.null(lv$problem)) {
        private$.appMessage(lv$problem)
        return()
      }
      theta <- lv$levels
      mean_ref <- as.numeric(o$cal_mean); sd_ref <- as.numeric(o$cal_sd)
      uniform <- identical(as.character(o$cal_ref), "uniform")
      refg <- appReferenceGrid(if (uniform) "uniform" else "normal", mean_ref, sd_ref, positive = private$.unipolar())
      if (is.null(refg)) {
        private$.appMessage("The reference population has no weight on the abilities of the model: change its mean and standard deviation.")
        return()
      }
      crit <- private$.calCrit()
      if (!length(crit)) {
        private$.appMessage("Tick at least one criterion under Criteria of the Design.")
        return()
      }
      result <- tryCatch(appCalibration(fit$model, theta, refg$theta, refg$weights, as.numeric(o$cal_tol), as.integer(o$cal_iter), criteria = crit),
                         error = function(e) e)
      if (inherits(result, "error")) {
        private$.appMessage(paste0("The design could not be computed: ", conditionMessage(result)))
        return()
      }
      name <- c(D = "D-optimal design", A = "A-optimal design")
      one <- length(crit) == 1L
      nitems <- length(result$items)

      se_ref <- appStandardErrors(result, result$rweights, total = result$rG$total)
      se_opt <- lapply(crit, function(cr) appStandardErrors(result, result$designs[[cr]]$weights)); names(se_opt) <- crit

      rel <- identical(as.character(o$cal_rule), "rse")
      ta <- private$.appNum(if (rel) o$cal_rtarget_a else o$cal_target_a); tb <- private$.appNum(if (rel) o$cal_rtarget_b else o$cal_target_b)
      if (rel) { ta <- ta / 100; tb <- tb / 100 }
      first_stage <- isTRUE(o$cal_ms) && identical(as.character(o$cal_stage), "first")
      target <- !first_stage && identical(as.character(o$cal_mode), "target")
      has_target <- (is.finite(ta) && ta > 0) || (is.finite(tb) && tb > 0)
      N <- as.numeric(o$cal_n)
      if (target && has_target) {
        need <- appRequiredN(se_opt[[crit[1]]], ta, tb, relative = rel)
        if (is.finite(need) && need <= 1e9) N <- as.numeric(need)
      }
      N <- max(1, N)
      setup_early <- NULL; n_multi <- FALSE
      ms_total <- as.numeric(o$cal_n)
      if (isTRUE(o$cal_ms) && !target && (first_stage || identical(as.character(o$cal_n_for), "multi"))) {
        setup_early <- private$.calMsSetup(result, fit, theta)
        if (is.null(setup_early$problem) && !isTRUE(setup_early$waiting)) {
          if (first_stage) ms_total <- setup_early$data_n
          share <- if (is.null(setup_early$share)) rep(1 / length(setup_early$groups), length(setup_early$groups)) else setup_early$share / sum(setup_early$share)
          m_items <- vapply(setup_early$groups, function(g) length(g$items), 0L)
          N <- max(1, round(ms_total * sum(share * m_items) / nitems))
          n_multi <- TRUE
        }
      }

      plans <- lapply(crit, function(cr) appPlan(result, N, cr)); names(plans) <- crit
      prow <- lapply(seq_along(theta), function(i) {
        r <- list(level = theta[i], reference = plans[[1]]$reference[i])
        for (cr in crit) { r[[paste0("w", cr)]] <- plans[[cr]]$optimal[i]; r[[paste0("n", cr)]] <- plans[[cr]]$n[i] }
        r
      })
      private$.appRows(res$calPlan, prow)
      res$calPlan$setNote("what", NULL)
      slow <- crit[!vapply(crit, function(cr) isTRUE(result$designs[[cr]]$converged), TRUE)]
      res$calPlan$setNote("conv", if (length(slow))
        paste0("The algorithm stopped at the maximum number of iterations before reaching the tolerance (", paste(slow, collapse = ", "),
               "): the design is only approximately optimal. Raise the number of iterations or the tolerance.") else NULL)

      cand <- c(list(Ref = result$baseline), lapply(result$designs, function(d) d$eval))
      ccol <- c(Ref = "cRef", D = "cD", A = "cA")
      erows <- lapply(crit, function(cr) {
        r <- list(optimal = name[[cr]])
        for (k in names(cand)) r[[ccol[[k]]]] <- appEfficiency(result, cand[[k]], cr)
        r
      })
      private$.appRows(res$calCriteria, erows)
      res$calCriteria$setNote("what", NULL)

      if (isTRUE(o$cal_items)) {
        ie <- appItemEfficiency(result, cand, crit, as.numeric(o$cal_tol), as.integer(o$cal_iter))
        irows <- lapply(seq_along(result$items), function(i) {
          r <- list(item = result$items[i], free = result$free[i])
          for (cr in crit) for (k in names(cand))
            r[[paste0(tolower(cr), k)]] <- if (is.null(ie)) NA_real_ else ie[[cr]][i, k]
          r
        })
        private$.appRows(res$calItems, irows)
        res$calItems$setNote("what", if (is.null(ie)) "Some item parameters are constrained to be equal across items: the information of an item alone is not defined." else NULL)
      }

      ms <- NULL
      res$calMs$setNote("what", NULL); res$calMsRe$setNote("what", NULL)
      private$.appRows(res$calMs, list()); private$.appRows(res$calMsRe, list())
      mstate <- NULL; setup <- NULL
      if (isTRUE(o$cal_ms)) {
        setup <- if (!is.null(setup_early)) setup_early else private$.calMsSetup(result, fit, theta)
        if (!is.null(setup$problem)) {
          private$.appMessage(setup$problem)
        } else if (isTRUE(setup$waiting)) {
          mstate <- list(waiting = TRUE, mode = setup$mode, k = setup$k, lo = min(theta), hi = max(theta))
        } else {
          ms <- tryCatch(appMultistage(result, setup$groups, round(N), location = setup$location, slope = setup$slope,
                                       group_prob = setup$share, group_weights = setup$gw),
                         error = function(e) e)
          if (inherits(ms, "error")) {
            private$.appMessage(paste0("The multistage design could not be computed: ", conditionMessage(ms)))
            ms <- NULL
          }
        }
      }
      if (!is.null(ms)) {
        rg <- function(lo, hi, key) stats::setNames(list(lo, hi), paste0(key, c("_lo", "_hi")))
        list_items <- function(ix) { nm <- result$items[ix]; if (length(nm) > 8) paste0(paste(nm[1:8], collapse = ", "), ", ... (", length(nm), " items)") else paste(nm, collapse = ", ") }
        k <- length(ms$groups); routing <- identical(setup$mode, "routing")
        after <- function(g) sort(setdiff(ms$groups[[g]]$items, setup$route))
        mid <- appMiddleRange(result$rtheta, result$rweights)
        bs <- function(ix) if (length(ix)) rg(min(setup$location[ix]), max(setup$location[ix]), "diff") else rg(NA_real_, NA_real_, "diff")
        mrows <- c(list(c(list(group = "Single stage", score_lo = NA_real_, score_hi = NA_real_), rg(mid[1], mid[2], "range"), bs(seq_along(result$items)), list(persons = round(N), items = "All items"))),
                   if (routing) list(c(list(group = "Routing test", score_lo = NA_real_, score_hi = NA_real_), rg(NA_real_, NA_real_, "range"), bs(setup$route), list(persons = sum(ms$persons), items = list_items(sort(setup$route))))),
                   lapply(seq_len(k), function(g) c(list(group = paste("Group", g), score_lo = if (routing) setup$score[g, 1] else NA_real_, score_hi = if (routing) setup$score[g, 2] else NA_real_),
                                                    rg(ms$groups[[g]]$lo, ms$groups[[g]]$hi, "range"), bs(after(g)), list(persons = ms$persons[g], items = list_items(after(g))))))
        private$.appRows(res$calMs, mrows)
        res$calMs$setNote("what", if (!ms$covered) "Some items are in no group: the ranges and the number of items leave them out." else NULL)
        o_ <- ms$overall
        rrows <- c(list(list(item = "All items", location = NA_real_, slope = NA_real_, groups = "",
                             reD = if (is.null(o_)) NA_real_ else o_$D, reA = if (is.null(o_)) NA_real_ else o_$A,
                             reAa = if (is.null(o_)) NA_real_ else o_$a, reB = if (is.null(o_)) NA_real_ else o_$b)),
                   lapply(seq_len(nrow(ms$per_item)), function(i) { x <- ms$per_item[i, ]
                     list(item = x$item, location = x$location, slope = x$slope, groups = x$groups, reD = x$RE_D, reA = x$RE_A, reAa = x$RE_a, reB = x$RE_b) }))
        private$.appRows(res$calMsRe, rrows)
        res$calMsRe$setNote("what", NULL)
        ranges <- t(vapply(ms$groups, function(g) c(g$lo, g$hi), c(0, 0)))
        bgrid <- seq(min(c(theta, setup$location), na.rm = TRUE), max(c(theta, setup$location), na.rm = TRUE), length.out = 121)
        aval <- c(0.5, 1, 1.5, 2)
        curves <- lapply(aval, function(a) t(vapply(bgrid, function(b) appRECurve(result, ms, ranges, a, b), c(0, 0, 0, 0))))
        mstate <- list(mode = setup$mode, route = setup$route, theta = theta, groups = ms$groups, persons = ms$persons, n = round(N), location = setup$location,
                       items = result$items, lo = mid[1], hi = mid[2], bgrid = bgrid, aval = aval, curves = curves, per_item = ms$per_item)
      }
      res$cal_ms_plot$setState(private$.packModels(mstate)); res$cal_re_plot$setState(private$.packModels(mstate))
      rows_ <- 1L + identical(mstate$mode, "routing") + (if (isTRUE(mstate$waiting)) mstate$k else length(mstate$groups))
      private$.setImageSize(res$cal_ms_plot, 620, 110 + 72 * rows_)
      private$.setImageSize(res$cal_re_plot, 780, 720)

      srow <- lapply(seq_len(nrow(se_ref)), function(i) {
        r <- list(item = se_ref$item[i], parameter = se_ref$parameter[i], seRef = se_ref$se1[i] / sqrt(N))
        for (cr in crit) r[[paste0("se", cr)]] <- se_opt[[cr]]$se1[i] / sqrt(N)
        r$seMs <- if (is.null(ms) || is.null(ms$se)) NA_real_ else ms$se$se1[i] / sqrt(sum(ms$persons))
        r
      })
      private$.appRows(res$calSe, srow)
      res$calSe$setNote("what", NULL)

      zrow <- list()
      res$calSize$setNote("what", NULL)
      if (target) {
        if (!has_target) {
          res$calSize$setNote("what", paste0("Enter a target ", if (rel) "relative " else "", "standard error of the discrimination (a) or of the difficulty (b) under Sample size to see the number of examinees needed."))
        } else {
          left_out <- character()
          add <- function(label, se, per_person) {
            n <- appRequiredN(se, ta, tb, relative = rel)
            left_out <<- attr(n, "left_out")
            list(design = label, n = if (is.finite(n) && n < 2e9) as.integer(n) else NA_integer_, responses = if (is.finite(n) && n * per_person < 2e9) as.integer(ceiling(n * per_person)) else NA_integer_,
                 ratio = NA_real_, driver = attr(n, "driver"), nn = as.numeric(n))
          }
          zrow[[1]] <- add("Reference population (no design)", se_ref, nitems)
          for (cr in crit) zrow[[length(zrow) + 1L]] <- add(name[[cr]], se_opt[[cr]], nitems)
          if (!is.null(ms) && !is.null(ms$se))
            zrow[[length(zrow) + 1L]] <- add("Multistage design", ms$se, ms$responses / sum(ms$persons))
          for (r in seq_along(zrow)) zrow[[r]]$ratio <- zrow[[r]]$nn / zrow[[1]]$nn
          res$calSize$setNote("what", NULL)
        }
      } else {
        res$calSize$setNote("what", NULL)
      }
      private$.appRows(res$calSize, lapply(zrow, function(r) r[setdiff(names(r), "nn")]))

      if (isTRUE(o$cal_group) || (isTRUE(o$cal_ms) && isTRUE(o$cal_ms_group))) {
        rn <- rownames(self$data)
        eap <- private$.thetaScores(fit$model, "EAP", rn)
        if (isTRUE(o$cal_group) && res$cal_group$isNotFilled() && !is.null(eap)) {
          used <- plans[[1]]$n > 0
          pick <- vapply(eap, function(x) {
            if (!is.finite(x)) return(NA_real_)
            j <- which.min(abs(theta - x))
            if (used[j]) theta[j] else NA_real_
          }, 0)
          res$cal_group$setRowNums(rn)
          res$cal_group$setValues(pick)
        }
        grp <- NULL
        if (isTRUE(o$cal_ms) && isTRUE(o$cal_ms_group) && !is.null(ms)) {
          grp <- rep(NA_integer_, length(rn))
          if (identical(setup$mode, "routing")) {
            dat <- tryCatch(as.matrix(mirt::extract.mirt(fit$model, "data")), error = function(e) NULL)
            if (!is.null(dat) && nrow(dat) == length(rn)) {
              sc <- rowSums(dat[, setup$route, drop = FALSE])
              ok <- is.finite(sc) & sc >= 0 & sc < length(setup$assign)
              grp[ok] <- as.integer(setup$assign[sc[ok] + 1L])
            }
          } else if (!is.null(eap)) {
            rg_ <- setup$ranges; mid_ <- rowMeans(rg_)
            grp <- vapply(eap, function(x) {
              if (!is.finite(x)) return(NA_integer_)
              inside <- which(x >= rg_[, 1] - 1e-9 & x <= rg_[, 2] + 1e-9)
              if (length(inside)) inside[which.min(abs(mid_[inside] - x))]
              else which.min(pmax(rg_[, 1] - x, x - rg_[, 2], 0))
            }, 0L)
          }
          if (res$cal_ms_group$isNotFilled()) {
            res$cal_ms_group$setRowNums(rn)
            res$cal_ms_group$setValues(as.integer(grp))
          }
        }
        if (is.null(eap) && (isTRUE(o$cal_group) || identical(setup$mode, "given")))
          res$calPlan$setNote("save", "The ability estimates of the examinees could not be computed, so the design groups are not saved.")
        else
          res$calPlan$setNote("save", NULL)
      } else {
        res$calPlan$setNote("save", NULL)
      }

      state <- list(theta = theta, crit = crit, weights = lapply(result$designs, function(d) d$weights), reference = result$reference,
                    rtheta = result$rtheta, rweights = result$rweights, nitems = nitems,
                    sens = lapply(result$designs, function(d) d$eval$sensitivity), q = result$parameters, items = result$items)
      for (nm in c("cal_w_plot", "cal_s_plot"))
        res[[nm]]$setState(private$.packModels(state))
      private$.setImageSize(res$cal_w_plot, 520, 480)
      private$.setImageSize(res$cal_s_plot, if (length(crit) > 1L) 1000 else 520, 480)
    },

    .calColors = function() { p <- private$.ggPalette(3); c(D = p[2], A = p[3]) },

    .calCritNames = function() c(D = "D-optimality", A = "A-optimality"),

    .calCritScale = function(crit, aesthetics = c("colour", "fill")) {
      ggplot2::scale_discrete_manual(aesthetics = aesthetics, name = "Optimality criterion", values = private$.calColors()[crit],
                                     breaks = crit, labels = private$.calCritNames()[crit])
    },

    .calAxis = function(crit, what) if (length(crit) == 1L) paste(private$.calCritNames()[crit], what) else
      paste0(toupper(substr(what, 1, 1)), substr(what, 2, nchar(what))),

    .cal_w_plot = function(image, ...) {
      d <- private$.stateOf(image)
      if (is.null(d)) return(FALSE)
      if (!private$.needPackages("ggplot2")) return(TRUE)
      crit <- d$crit; k <- length(crit)
      lv <- sort(d$theta); step <- if (length(lv) > 1) min(diff(lv)) else 1
      even <- length(lv) > 2 && diff(range(diff(lv))) < 1e-6
      gstep <- if (length(d$rtheta) > 1) diff(d$rtheta[1:2]) else 1
      ref <- data.frame(theta = d$rtheta, density = d$rweights / gstep)
      top_w <- max(unlist(d$weights[crit]), 1e-9)
      fac <- if (even) 1 / step else max(ref$density) / top_w
      width <- 0.8 * step / k
      bars <- do.call(rbind, lapply(seq_len(k), function(i)
        data.frame(theta = d$theta + (i - (k + 1) / 2) * width, w = d$weights[[crit[i]]] * fac, crit = factor(crit[i], levels = crit))))
      xr <- range(lv) + c(-1, 1) * step
      p <- ggplot2::ggplot() +
        ggplot2::geom_density(data = ref, ggplot2::aes(x = theta, y = density), stat = "identity", fill = private$.ggColour("curve"),
                              colour = private$.ggColour("curve"), alpha = 0.25) +
        ggplot2::geom_col(data = bars, ggplot2::aes(x = theta, y = w, fill = crit, colour = crit), width = width, alpha = 0.85) +
        private$.calCritScale(crit) +
        ggplot2::scale_y_continuous(name = "Probability density", expand = ggplot2::expansion(mult = c(0, 0.05)),
                                    sec.axis = ggplot2::sec_axis(~ . / fac, name = private$.calAxis(crit, "design weight"))) +
        ggplot2::coord_cartesian(xlim = xr) +
        ggplot2::labs(x = quote(theta)) + private$.ggTheme(legend = k > 1L)
      private$.ggDraw(p)
    },

    .cal_s_plot = function(image, ...) {
      d <- private$.stateOf(image)
      if (is.null(d)) return(FALSE)
      if (!private$.needPackages(c("ggplot2", "patchwork"))) return(TRUE)
      plots <- lapply(d$crit, function(cr) {
        s <- data.frame(theta = d$theta, s = d$sens[[cr]])
        ggplot2::ggplot(s, ggplot2::aes(x = theta, y = s)) +
          ggplot2::geom_hline(yintercept = d$q, linetype = "dashed", colour = "black") +
          ggplot2::annotate("text", x = max(s$theta), y = d$q, label = "italic(Q)", parse = TRUE, hjust = -0.4, size = 16 / ggplot2::.pt,
                            colour = "black") +
          ggplot2::geom_line(colour = private$.calColors()[[cr]], linewidth = 0.9) +
          ggplot2::scale_y_continuous(limits = c(0, max(s$s, d$q) * 1.05)) +
          ggplot2::coord_cartesian(clip = "off") +
          ggplot2::labs(x = quote(theta), y = paste(private$.calCritNames()[[cr]], "sensitivity")) +
          private$.ggTheme() + ggplot2::theme(plot.margin = ggplot2::margin(5.5, 22, 5.5, 5.5))
      })
      private$.ggDraw(if (length(plots) == 1L) plots[[1]] else patchwork::wrap_plots(plots, nrow = 1))
    },

    .cal_ms_plot = function(image, ...) {
      d <- private$.stateOf(image)
      if (is.null(d)) return(FALSE)
      if (!private$.needPackages("ggplot2")) return(TRUE)
      routing <- identical(d$mode, "routing")
      k <- if (isTRUE(d$waiting)) d$k else length(d$groups)
      rows <- k + 1L + routing
      labels <- c("Single stage", if (routing) "Routing test", paste("Group", seq_len(k)))
      col <- private$.ggPalette(k + 1L + routing)
      y <- rev(seq_len(rows))
      p <- ggplot2::ggplot()
      if (isTRUE(d$waiting)) {
        bars <- data.frame(y = y, lo = d$lo, hi = d$hi)
        p <- p + ggplot2::geom_segment(data = bars, ggplot2::aes(x = lo, xend = hi, y = y, yend = y), colour = "grey85", linewidth = 4.5,
                                       lineend = "butt")
        xr <- c(d$lo, d$hi) + c(-0.3, 0.3)
      } else {
        info <- lapply(seq_len(rows), function(r) {
          g <- r - 1L - routing
          lo <- if (g < 1L) d$lo else d$groups[[g]]$lo; hi <- if (g < 1L) d$hi else d$groups[[g]]$hi
          n <- if (r == 1L) d$n else if (g < 1L) sum(d$persons) else d$persons[g]
          in_row <- if (r == 1L) rep(TRUE, length(d$location)) else if (g < 1L) seq_along(d$location) %in% d$route
                    else seq_along(d$location) %in% setdiff(d$groups[[g]]$items, d$route)
          list(bar = data.frame(y = y[r], lo = lo, hi = hi, n = paste0("N = ", n), row = labels[r]),
               pts = data.frame(y = y[r] - 0.3, x = d$location, row = labels[r], answered = in_row))
        })
        bars <- do.call(rbind, lapply(info, `[[`, "bar")); pts <- do.call(rbind, lapply(info, `[[`, "pts"))
        bars$row <- factor(bars$row, levels = labels); pts$row <- factor(pts$row, levels = labels)
        p <- p +
          ggplot2::geom_segment(data = bars, ggplot2::aes(x = lo, xend = hi, y = y, yend = y, colour = row), linewidth = 4.5, lineend = "butt") +
          ggplot2::geom_text(data = bars, ggplot2::aes(x = (lo + hi) / 2, y = y + 0.3, label = n), size = 13 / ggplot2::.pt) +
          ggplot2::geom_point(data = pts[!pts$answered, ], ggplot2::aes(x = x, y = y), shape = 1, colour = "grey70", size = 2.2) +
          ggplot2::geom_point(data = pts[pts$answered, ], ggplot2::aes(x = x, y = y, colour = row), shape = 19, size = 2.4) +
          ggplot2::scale_colour_manual(values = stats::setNames(col, labels), guide = "none")
        xr <- range(c(bars$lo, bars$hi, d$location)) + c(-0.3, 0.3)
      }
      p <- p + ggplot2::scale_y_continuous(breaks = y, labels = labels, limits = c(0.4, rows + 0.6), expand = c(0, 0)) +
        ggplot2::coord_cartesian(xlim = xr) +
        ggplot2::labs(x = quote(theta), y = NULL) + private$.ggTheme() +
        ggplot2::theme(axis.line.y = ggplot2::element_blank(), axis.ticks.y = ggplot2::element_blank())
      private$.ggDraw(p)
    },

    .cal_re_plot = function(image, ...) {
      d <- private$.stateOf(image)
      if (is.null(d)) return(FALSE)
      if (!private$.needPackages(c("ggplot2", "patchwork"))) return(TRUE)
      ylabs <- list(quote(RE[D]), quote(RE[A]), quote(RE[italic(a)]), quote(RE[italic(b)]))
      cols <- c("RE_D", "RE_A", "RE_a", "RE_b")
      if (isTRUE(d$waiting)) {
        plots <- lapply(ylabs, function(yl) ggplot2::ggplot() + ggplot2::geom_blank(ggplot2::aes(x = c(0, 1), y = c(0, 1))) +
                          ggplot2::labs(x = quote(italic(b)), y = yl) + private$.ggTheme())
        return(private$.ggDraw(patchwork::wrap_plots(plots, ncol = 2)))
      }
      alab <- format(d$aval, trim = TRUE, drop0trailing = TRUE)
      levels_ <- c(alab, "Items")
      values <- c(stats::setNames(private$.ggPalette(length(alab)), alab), Items = "black")
      plots <- lapply(1:4, function(j) {
        ln <- do.call(rbind, lapply(seq_along(d$aval), function(i)
          data.frame(b = d$bgrid, re = d$curves[[i]][, j], key = factor(alab[i], levels = levels_))))
        pt <- data.frame(b = d$location, re = d$per_item[[cols[j]]], key = factor("Items", levels = levels_))
        ggplot2::ggplot() +
          ggplot2::geom_hline(yintercept = 1, linetype = "dashed", colour = "grey40") +
          ggplot2::geom_line(data = ln, ggplot2::aes(x = b, y = re, colour = key), linewidth = 0.9, na.rm = TRUE) +
          ggplot2::geom_point(data = pt, ggplot2::aes(x = b, y = re, colour = key), size = 2.4, na.rm = TRUE) +
          ggplot2::scale_colour_manual(name = quote(italic(a)), values = values, breaks = levels_, drop = FALSE,
                                       guide = ggplot2::guide_legend(override.aes = list(linetype = c(rep(1, length(alab)), 0),
                                                                                         shape = c(rep(NA, length(alab)), 19)))) +
          ggplot2::labs(x = quote(italic(b)), y = ylabs[[j]]) + private$.ggTheme(legend = TRUE)
      })
      private$.ggDraw(patchwork::wrap_plots(plots, ncol = 2) + patchwork::plot_layout(guides = "collect") &
                        ggplot2::theme(legend.position = "bottom"))
    },

    .plotIndices = function() {
      index <- private$.chosenIndices(self$options$plot_items)
      index
    },

    .parsCalibrated = function() private$.parsRequested() && (identical(as.character(self$options$fixed_mode), "calibrated") || length(private$.calEmptyItems()) > 0)
  ))
)

jamirtFinalize(IRTCALClass)
