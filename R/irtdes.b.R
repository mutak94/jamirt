IRTDESClass <- R6::R6Class(
  "IRTDESClass",
  inherit = IRTDESBase,
  private = jamirtMerge(jamirtSharedPrivate, jamirtAppPrivate, list(
    .init = function() {
      if (is.function(private$.appInit))
        private$.appInit()
    },

    .postInit = function() {
      try(private$.dropStaleModel(), silent = TRUE)
      private$.dedupTitles()
    },

    .desGroupVar = function() {
      g <- self$options$group
      if (is.null(g) || length(g) != 1 || is.na(g) || !nzchar(g)) NULL else as.character(g)
    },

    .desGroupRaw = function() {
      v <- private$.desGroupVar()
      if (is.null(v) || !(v %in% names(self$data)))
        return(NULL)
      x <- self$data[[v]]
      f <- if (is.factor(x)) x else factor(x)
      if (length(f) > 0) droplevels(f) else f
    },

    .desGroupLevels = function() {
      f <- private$.desGroupRaw()
      if (is.null(f))
        return(character())
      sel <- self$options$focal_group
      focal <- if (!is.null(sel) && length(sel) == 1 && !is.na(sel) && sel %in% levels(f)) as.character(sel) else levels(f)[1]
      c(focal, setdiff(levels(f), focal))
    },

    .desKeyLevels = function() {
      v <- private$.desGroupVar()
      if (is.null(v) || !(v %in% names(self$data)))
        return(character())
      x <- self$data[[v]]
      levels(if (is.factor(x)) x else factor(x))
    },

    .desKeyTexts = function(items, columns) {
      texts <- matrix(NA_character_, length(items), length(columns), dimnames = list(items, columns))
      for (row in self$options$key_table) {
        item <- if (is.null(row$item)) NA_character_ else as.character(row$item)[1]
        if (is.na(item) || !(item %in% items))
          next
        for (column in columns) {
          value <- row[[column]]
          texts[item, column] <- if (is.null(value) || length(value) == 0) NA_character_ else as.character(value)[1]
        }
      }
      texts
    },

    .desKeys = function(items, groups) {
      grouped <- length(groups) >= 2L
      lev <- private$.desKeyLevels()
      if (grouped && isTRUE(self$options$key_per_group)) {
        position <- match(groups, lev)
        if (anyNA(position) || any(position > 8L))
          return(list(problem = "The table \"Scoring key\" has columns for the first 8 levels of the grouping variable only."))
        columns <- stats::setNames(ifelse(position == 1L, "key", paste0("key", position)), groups)
      } else {
        columns <- stats::setNames(rep("key", max(length(groups), 1L)), if (grouped) groups else "all")
      }
      texts <- private$.desKeyTexts(items, unique(c("key", columns)))
      used <- texts[, unique(columns), drop = FALSE]
      if (all(is.na(used) | !nzchar(trimws(used))))
        return(NULL)
      keys <- list()
      for (g in names(columns)) {
        column <- columns[[g]]
        text <- texts[, column]
        if (column != "key")
          text <- ifelse(is.na(text) | !nzchar(trimws(text)), texts[, "key"], text)
        values <- vapply(items, function(it) {
          v <- private$.keyNumber(text[[it]])
          if (is.null(v)) -Inf else v
        }, 0)
        where <- if (grouped && isTRUE(self$options$key_per_group)) sprintf(" (the column of the group \u2018%s\u2019)", g) else ""
        if (any(is.infinite(values)))
          return(list(problem = sprintf("The scoring key cannot be used: the correct answer of %s is neither a number nor a letter%s.",
                                        private$.listItems(items[is.infinite(values)]), where)))
        if (anyNA(values))
          return(list(problem = sprintf("The scoring key cannot be used: there is no correct answer for %s%s. Fill in the table \"Scoring key\".",
                                        private$.listItems(items[is.na(values)]), where)))
        keys[[g]] <- unname(values)
      }
      list(keys = keys)
    },

    .desRaw = function(items) {
      cols <- lapply(self$data[, items, drop = FALSE], function(x) {
        text <- private$.responseText(x)
        present <- text[!is.na(text)]
        if (length(present) && all(grepl("^[A-Za-z]$", present))) as.numeric(match(toupper(text), LETTERS)) else suppressWarnings(as.numeric(text))
      })
      matrix(unlist(cols, use.names = FALSE), nrow = nrow(self$data), ncol = length(items), dimnames = list(NULL, items))
    },

    .desVariables = function(items, groups = character()) {
      o <- self$options
      grouped <- length(groups) >= 2L
      glev <- if (grouped) groups else "all"
      per_group <- grouped && isTRUE(o$des_per_group)
      vars <- vector("list", length(o$des_vars))
      slope_names <- private$.desTermNames(o$des_slopes)
      for (k in seq_along(o$des_vars)) {
        spec <- o$des_vars[[k]]
        name <- spec$name
        name <- if (is.null(name) || length(name) != 1L || is.na(name)) "" else trimws(as.character(name))
        if (!nzchar(name))
          name <- paste("Variable", k)
        values <- matrix(NA_character_, length(items), length(glev), dimnames = list(items, glev))
        for (row in spec$values) {
          item <- if (is.null(row$item)) NA_character_ else as.character(row$item)[1]
          if (is.na(item) || !(item %in% items))
            next
          cell <- row$value
          cell <- if (is.null(cell) || length(cell) == 0) NA_character_ else as.character(cell)[1]
          rgroup <- if (is.null(row$group) || length(row$group) == 0) "" else as.character(row$group)[1]
          if (per_group) {
            g <- match(rgroup, glev)
            if (!is.na(g)) values[item, g] <- cell
          } else if (all(is.na(values[item, ]))) {
            values[item, ] <- cell
          }
        }
        if (all(is.na(values) | !nzchar(trimws(values))))
          next
        type <- spec$type
        type <- if (is.null(type) || length(type) != 1L || is.na(type) || !(as.character(type) %in% c("nominal", "ordinal", "scale"))) "auto" else as.character(type)
        vars[[k]] <- list(name = name, values = values, slope = name %in% slope_names, type = type)
      }
      vars
    },

    .desTermList = function(x) {
      if (is.null(x))
        return(NULL)
      out <- lapply(x, function(t) trimws(as.character(unlist(t))))
      out[lengths(out) > 0L]
    },

    .desTermNames = function(x) {
      l <- private$.desTermList(x)
      if (is.null(l)) character() else unique(vapply(l, function(t) t[1L], ""))
    },

    .desPersonTerms = function() {
      gname <- private$.desGroupVar()
      raw <- private$.desTermList(self$options$des_pterms)
      main <- FALSE; int <- list(); left <- character()
      if (!is.null(raw) && !is.null(gname)) {
        for (t in raw) {
          if (!(gname %in% t)) { left <- c(left, t); next }
          rest <- setdiff(t, gname)
          if (!length(rest)) main <- TRUE else int[[length(int) + 1L]] <- rest
        }
      }
      list(main = main, int = int, left = unique(left))
    },

    .desTerms = function(vars, kept, grouped, pt = NULL) {
      nm <- vapply(vars, function(v) if (is.null(v)) NA_character_ else v$name, "")
      token <- function(x) {
        k <- match(x, nm)
        if (is.na(k) || !(k %in% kept)) NA_character_ else desVarCol(k)
      }
      raw <- private$.desTermList(self$options$des_terms)
      out <- list(); left <- character()
      for (t in (if (is.null(raw)) list() else raw)) {
        tk <- vapply(t, token, "")
        if (anyNA(tk)) { left <- c(left, t[is.na(tk)]); next }
        out[[length(out) + 1L]] <- unique(tk)
      }
      if (grouped && !is.null(pt)) {
        for (t in pt$int) {
          tk <- vapply(t, token, "")
          if (anyNA(tk)) { left <- c(left, t[is.na(tk)]); next }
          out[[length(out) + 1L]] <- c("form", unique(tk))
        }
      }
      notes <- character()
      if (length(left))
        notes <- c(notes, sprintf("Left out of the model: %s (not a design variable of the table).", paste0("“", unique(left), "”", collapse = ", ")))
      if (!is.null(pt) && length(pt$left))
        notes <- c(notes, sprintf("Left out of the person-level model: %s (only the group and its interactions with the design variables belong to it).",
                                  paste0("“", pt$left, "”", collapse = ", ")))
      list(terms = out, notes = notes)
    },

    .srmsr = function(m) {
      cols <- grep("^SRMSR", names(m), value = TRUE)
      if (length(cols) == 0)
        return(NA_real_)
      values <- suppressWarnings(as.numeric(unlist(m[cols])))
      if (all(is.na(values))) NA_real_ else mean(values, na.rm = TRUE)
    },

    .desGroupRole = function() {
      gv <- private$.desGroupVar()
      levels_ <- private$.desGroupLevels()
      grouped_data <- !is.null(gv) && length(levels_) >= 2L
      pt <- private$.desPersonTerms()
      lr <- grouped_data && (pt$main || length(pt$int) > 0L)
      ig <- grouped_data && gv %in% private$.desTermNames(self$options$des_prand)
      per_group <- grouped_data && isTRUE(self$options$des_per_group)
      mixed <- private$.desMixedWanted()
      grouped <- grouped_data && (per_group || lr || ig)
      stacked <- grouped && (per_group || mixed)
      list(data = grouped_data, grouped = grouped, stacked = stacked, mg = grouped && !stacked, lr = lr, ig = ig, per_group = per_group, pt = pt)
    },

    .desPrepare = function(igdev = TRUE) {
      o <- self$options
      items <- private$.asChr(o$items)
      if (length(items) < 2L || nrow(self$data) == 0L)
        return(list(problem = "Choose at least two items."))
      groups_data <- private$.desGroupLevels()
      gvar <- private$.desGroupVar()
      if (!is.null(gvar) && length(groups_data) < 2L)
        return(list(problem = "The grouping variable has only one level in the data: remove it, or choose another variable."))
      if (length(groups_data) >= 2L && (anyNA(match(groups_data, private$.desKeyLevels())) || any(match(groups_data, private$.desKeyLevels()) > 8L)))
        return(list(problem = "The table \"Item Design Properties\" has columns for eight groups at most: use a grouping variable with fewer levels."))
      role <- private$.desGroupRole()
      grouped <- role$grouped
      groups <- if (grouped) groups_data else character()
      vars <- private$.desVariables(items, groups)
      none <- all(vapply(vars, is.null, TRUE))
      nm <- vapply(vars[!vapply(vars, is.null, TRUE)], function(v) v$name, "")
      if (anyDuplicated(nm))
        return(list(problem = "Two design variables have the same name."))
      raw <- private$.desRaw(items)
      grp_all <- if (role$data) as.character(private$.desGroupRaw()) else rep("all", nrow(raw))
      keep <- !is.na(grp_all) & rowSums(!is.na(raw)) > 0
      if (sum(keep) < 50L)
        return(list(problem = "There are fewer than 50 examinees with responses."))
      raw <- raw[keep, , drop = FALSE]; grp_all <- grp_all[keep]
      key <- private$.desKeys(items, if (role$data) groups_data else character())
      if (!is.null(key$problem))
        return(list(problem = key$problem))
      keys <- key$keys
      sc <- desScore(raw, grp_all, keys)
      if (!is.null(sc$problem))
        return(list(problem = sc$problem))
      grp <- if (grouped) grp_all else rep("all", nrow(raw))
      lv <- if (grouped) groups else "all"
      small <- vapply(lv, function(l) sum(grp == l) < 30L, TRUE)
      if (any(small))
        return(list(problem = sprintf("The group %s has fewer than 30 examinees.", paste(lv[small], collapse = ", "))))
      lay_s <- desLayout(sc$scored, grp, items, groups)
      flat <- apply(lay_s, 2, function(z) length(unique(z[!is.na(z)])) < 2L)
      if (any(flat))
        return(list(problem = sprintf("The scored responses of %s have no variation (everybody is correct, or nobody): check the scoring key of the item%s, or take the item out.",
                                      private$.listItems(colnames(lay_s)[flat]), if (grouped) " in this group" else "")))
      lay <- if (role$stacked || !grouped) lay_s else { l <- sc$scored[, items, drop = FALSE]; colnames(l) <- items; l }
      if (none)
        return(list(base = TRUE, items = items, groups = groups, grouped = grouped, group = grp, lay = lay_s, n = nrow(sc$scored)))
      lr <- role$lr && grouped
      ig <- role$ig && grouped
      spec <- list(items = items, groups = groups, keys = keys, vars = vars, rint = isTRUE(o$des_rint),
                   igdev = grouped && igdev && ig && !any(vapply(vars, function(v) !is.null(v) && v$slope, TRUE)),
                   slopes = which(vapply(vars, function(v) !is.null(v) && v$slope, TRUE)))
      ds <- desDesign(spec)
      if (!is.null(ds$problem))
        return(list(problem = ds$problem))
      if (!length(ds$kept))
        return(list(problem = paste0("No design variable is left: ", paste(ds$notes, collapse = " "))))
      tm <- private$.desTerms(vars, ds$kept, grouped, role$pt)
      spec$terms <- tm$terms
      fm <- desFormulas(ds$design, spec, ds$kept)
      if (!fm$mixed && !length(fm$terms))
        return(list(base = TRUE, why = "terms", items = items, groups = groups, grouped = grouped, group = grp, lay = lay_s, n = nrow(sc$scored)))
      if (grouped && !role$pt$main && any(vapply(fm$terms, function(t) "form" %in% t, TRUE)))
        tm$notes <- c(tm$notes, "The group was added to the fixed effects of the person-level model, because its interactions with design variables need it.")
      if (length(fm$added)) {
        lab <- vapply(fm$added, function(t) desTermLabel(paste(t, collapse = ":"), ds$info, if (grouped) private$.desGroupVar() else "Group"), "")
        tm$notes <- c(tm$notes, sprintf("Added to the fixed effects, because an interaction or a random slope needs them: %s.", paste(lab, collapse = ", ")))
      }
      ds$notes <- c(ds$notes, tm$notes)
      dj <- NULL
      if (role$mg) {
        dj <- ds$design[as.character(ds$design$form) == groups[1L], , drop = FALSE]
        rownames(dj) <- as.character(dj$item)
        dj <- dj[items, setdiff(names(dj), c("item", "form", grep("^gd[0-9]+$", names(dj), value = TRUE))), drop = FALSE]
      }
      lr <- grouped && (role$lr || any(vapply(fm$terms, function(t) "form" %in% t, TRUE)))
      list(items = items, groups = groups, grouped = grouped, group = grp, scored = sc$scored, spec = spec, ds = ds, fm = fm,
           lay = lay, n = nrow(sc$scored), lr = lr, ig = ig, mixed = isTRUE(fm$mixed), mg = isTRUE(role$mg) && grouped, stacked = isTRUE(role$stacked), dj = dj)
    },

    .desEstimator = function(se = TRUE) {
      method <- as.character(self$options$estimator)
      if (se && !(method %in% c("EM", "QMCEM"))) "EM" else method
    },

    .desEMArgs = function(se = TRUE) {
      c(list(method = private$.desEstimator(se), dentype = private$.dentype(), technical = private$.technical()), private$.tolArgs(),
        if (se) list(SE = TRUE))
    },

    .desMixedWanted = function() {
      o <- self$options
      isTRUE(o$des_rint) || length(private$.desTermList(o$des_slopes)) > 0L || length(private$.desTermList(o$des_prand)) > 0L
    },

    .desModel = function(prep) {
      holder <- self$results$desState
      o <- self$options
      stamp <- c(prep$n, ncol(prep$lay), round(sum(prep$lay, na.rm = TRUE)), as.numeric(isTRUE(prep$lr)), as.numeric(isTRUE(prep$ig)), as.numeric(isTRUE(prep$mixed)), as.numeric(isTRUE(prep$mg)),
                 as.numeric(isTRUE(prep$stacked)), length(prep$fm$gint))
      cached <- private$.stateOf(holder)
      if (!is.null(cached) && identical(cached$stamp, stamp))
        return(cached)
      fit_mg <- function(pr) {
        quiet <- function(expr) withCallingHandlers(expr, warning = function(w) invokeRestart("muffleWarning"), message = function(m) invokeRestart("muffleMessage"))
        type <- as.character(o$itemtype)
        fit <- tryCatch(quiet(desFitMG(pr$lay, pr$group, pr$dj, pr$fm, pr$items, type, pr$groups, seed = o$seed, args = private$.desEMArgs())), error = function(e) e)
        if (inherits(fit, "error"))
          return(list(status = "error", why = conditionMessage(fit)))
        ord <- colnames(stats::model.matrix(pr$fm$fixed, pr$fm$design))
        ex <- tryCatch(desExtractMG(fit, pr$dj, pr$fm, pr$items, pr$groups, order = ord), error = function(e) e)
        if (inherits(ex, "error"))
          return(list(status = "error", why = conditionMessage(ex)))
        if (!is.null(o$seed)) set.seed(o$seed)
        mfix <- stats::setNames(ex$lr$est, pr$groups[-1L])
        free <- tryCatch(quiet(desFreeDMG(pr$lay, pr$group, pr$dj, pr$fm, pr$items, type, pr$groups, seed = o$seed, args = private$.desEMArgs(), a = ex$a, mfix = mfix)),
                         error = function(e) NULL)
        tot <- tryCatch(desItemTotals(fit, ex, pr$fm$design, pr$fm, mixed = FALSE, free = free), error = function(e) NULL)
        r2 <- if (!is.null(tot) && !is.null(free) && all(is.finite(free)) && stats::sd(tot$d_fixed) > 0) stats::cor(tot$d_fixed, free)^2 else NA_real_
        list(status = "ok", ex = ex, tot = tot, fm = pr$fm, ds = pr$ds, igdev = FALSE, fixcov = FALSE, mixed = FALSE, r2 = r2, model = fit, mg = TRUE,
             means = stats::setNames(c(0, ex$lr$est), pr$groups))
      }
      fit_one <- function(pr) {
        mixed <- isTRUE(pr$fm$mixed)
        lr <- pr$grouped && isTRUE(pr$lr)
        grp <- if (pr$grouped) pr$group else NULL
        quiet <- function(expr) withCallingHandlers(expr, warning = function(w) invokeRestart("muffleWarning"), message = function(m) invokeRestart("muffleMessage"))
        if (isTRUE(pr$mg)) return(fit_mg(pr))
        fit <- tryCatch(
          quiet(if (mixed) desFit(pr$lay, pr$fm$design, pr$fm, pr$items, itemtype = as.character(o$itemtype), se = TRUE, lr = lr, group = grp,
                                  seed = o$seed, cycles = o$iter)
                else desFitEM(pr$lay, pr$fm$design, pr$fm, pr$items, itemtype = as.character(o$itemtype), lr = lr, group = grp, seed = o$seed,
                              args = private$.desEMArgs())),
          error = function(e) e)
        if (inherits(fit, "error"))
          return(list(status = "error", why = conditionMessage(fit)))
        ex <- tryCatch(desExtract(fit, pr$fm$design, pr$fm, pr$items), error = function(e) e)
        if (inherits(ex, "error"))
          return(list(status = "error", why = conditionMessage(ex)))
        if (!is.null(o$seed)) set.seed(o$seed)
        free <- NULL
        if (!mixed)
          free <- tryCatch(quiet(desFreeD(pr$lay, pr$fm$design, pr$fm, pr$items, itemtype = as.character(o$itemtype), lr = lr, group = grp, seed = o$seed,
                                          args = private$.desEMArgs(), a = ex$a)), error = function(e) NULL)
        tot <- tryCatch(desItemTotals(fit, ex, pr$fm$design, pr$fm, mixed = mixed, free = free), error = function(e) NULL)
        r2 <- if (!mixed && !is.null(tot) && !is.null(free) && all(is.finite(free)) && stats::sd(tot$d_fixed) > 0)
          stats::cor(tot$d_fixed, free)^2 else NA_real_
        list(status = "ok", ex = ex, tot = tot, fm = pr$fm, ds = pr$ds, igdev = isTRUE(pr$spec$igdev), fixcov = isTRUE(attr(fit, "desFixCov")),
             mixed = mixed, r2 = r2, model = if (mixed) NULL else fit)
      }
      value <- fit_one(prep)
      value$requested_ig <- isTRUE(prep$spec$igdev)
      if (!identical(value$status, "ok") && isTRUE(prep$spec$igdev)) {
        prep2 <- private$.desPrepare(FALSE)
        if (is.null(prep2$problem) && !isTRUE(prep2$base)) {
          v2 <- fit_one(prep2)
          if (identical(v2$status, "ok")) {
            v2$requested_ig <- TRUE
            v2$ig_failed <- value$why
            value <- v2
          }
        }
      }
      value$stamp <- stamp
      holder$setState(private$.packModels(value))
      value
    },

    .desBase = function(prep) {
      res <- self$results; o <- self$options
      if (!is.null(o$seed)) set.seed(o$seed)
      fit <- tryCatch(suppressWarnings(suppressMessages(do.call(mirt::mirt, c(list(as.data.frame(prep$lay), 1, itemtype = as.character(o$itemtype), verbose = FALSE),
                                                                              private$.desEMArgs(FALSE))))), error = function(e) e)
      cf <- if (inherits(fit, "error")) NULL else tryCatch(mirt::coef(fit, simplify = TRUE, IRTpars = FALSE)$items, error = function(e) NULL)
      if (is.null(cf)) {
        private$.appMessage(paste0("The model could not be estimated", if (inherits(fit, "error")) paste0(": ", conditionMessage(fit)) else "", "."))
        return()
      }
      cols <- rownames(cf)
      item <- if (prep$grouped) sub(" \\[.*\\]$", "", cols) else cols
      group <- if (prep$grouped) sub("^.* \\[(.*)\\]$", "\\1", cols) else rep("", length(cols))
      a <- if ("a1" %in% colnames(cf)) cf[, "a1"] else rep(NA_real_, length(cols))
      private$.desItemsFill(item, group, a, cf[, "d"])
      res$desItems$setNote("none", if (identical(prep$why, "terms"))
        "The model has no fixed effect yet: put the design variables in the box \"Fixed effects\" of the item-level model."
        else "The model has no design variable yet: fill in the values of at least one variable in the table of the section \"Item Design Properties\" (and give the variable a name in its heading).")
      if (isTRUE(prep$grouped)) private$.desShow(FALSE) else private$.desFillFit(fit)
    },

    .desItemsFill = function(item, group, a, d) {
      table <- self$results$desItems
      cols <- private$.logisticColumns(as.character(self$options$itemtype), TRUE)
      if (any(nzchar(group)) && is.null(table$columns[["group"]]))
        table$addColumn(name = "group", title = "Group", type = "text")
      for (i in seq_along(cols$raw)) {
        if (is.null(table$columns[[cols$raw[i]]]))
          table$addColumn(name = cols$raw[i], title = cols$shown[i], type = "number", format = "zto")
      }
      private$.appRows(table, lapply(seq_along(item), function(i) {
        row <- list(item = item[i], group = group[i])
        for (k in cols$raw)
          row[[k]] <- private$.coefValue(if (identical(k, "d")) d[i] else a[i], k)
        row
      }))
    },

    .desEmpty = function() {
      res <- self$results
      for (nm in c("desFixed", "desOverall", "desOmnibus", "desRandom", "desItems"))
        private$.appRows(res[[nm]], list())
      res$des_var_plot$setState(NULL)
      private$.desShow(FALSE)
    },

    .desFitOn = function() {
      private$.itemsReady() && !private$.desMixedWanted() && !private$.desGroupRole()$per_group
    },

    .desMgOn = function() {
      private$.desFitOn() && isTRUE(private$.desGroupRole()$mg)
    },

    .desEachGroup = function(fun, st = NULL) {
      idx <- private$.res()
      array <- idx$ItemFitG
      orig <- idx$ItemFit
      on.exit(assign("ItemFit", orig, envir = idx), add = TRUE)
      groups <- private$.desGroupLevels()
      for (i in seq_along(groups)) {
        tab <- tryCatch(array$get(key = groups[i]), error = function(e) NULL)
        if (is.null(tab))
          next
        assign("ItemFit", tab, envir = idx)
        gm <- if (is.null(st)) NULL else private$.desGroupFitModel(st, groups[i])
        fun(groups[i], gm)
      }
      invisible(NULL)
    },

    .desGroupFitModel = function(st, g) {
      tryCatch({
        dat <- mirt::extract.mirt(st$model, "data")
        grp <- as.character(mirt::extract.mirt(st$model, "group"))
        items <- colnames(dat)
        tot <- st$tot[as.character(st$tot$form) == g, , drop = FALSE]
        d <- tot$d_fixed[match(items, tot$item)]
        desGroupModel(dat, grp, g, items, as.character(self$options$itemtype), st$ex$a[items], d, st$means[[g]])
      }, error = function(e) NULL)
    },

    .desShow = function(model) {
      res <- self$results; opts <- self$options
      res$desRandom$setVisible(private$.desMixedWanted())
      on <- isTRUE(model) && private$.desFitOn()
      mg <- on && private$.desMgOn()
      shown <- if (on) private$.itemFitDisplayStats() else character()
      res$ModelFit$setVisible(on && length(private$.asChr(opts$fit)) > 0)
      res$RelativeFit$setVisible(on && length(private$.relFitSelected()) > 0)
      res$ItemFitG$setVisible(mg && length(shown) > 0)
      if (mg) {
        res$ItemFit$setVisible(FALSE)
        private$.desEachGroup(function(g, gm) {
          tab <- private$.res()$ItemFit
          failed <- private$.itemFitFailed()
          tab$setVisible(length(shown) > 0 && !all(unname(private$.itemFitMirtStat[shown]) %in% failed))
          tab$setNote("failed", private$.itemFitFailedNote(shown, failed))
        })
        return(invisible(NULL))
      }
      failed <- if (on) private$.itemFitFailed() else character()
      res$ItemFit$setVisible(on && length(shown) > 0 && !all(unname(private$.itemFitMirtStat[shown]) %in% failed))
      res$ItemFit$setNote("failed", if (on) private$.itemFitFailedNote(shown, failed) else NULL)
    },

    .appInit = function() {
      res <- self$results
      try(res$desRandom$setVisible(private$.desMixedWanted()), silent = TRUE)
      try({
        table <- res$desItems
        if (isTRUE(private$.desGroupRole()$grouped) && is.null(table$columns[["group"]]))
          table$addColumn(name = "group", title = "Group", type = "text")
        cols <- private$.logisticColumns(as.character(self$options$itemtype), TRUE)
        for (i in seq_along(cols$raw))
          if (is.null(table$columns[[cols$raw[i]]]))
            table$addColumn(name = cols$raw[i], title = cols$shown[i], type = "number", format = "zto")
      }, silent = TRUE)
      if (!private$.itemsReady() || !private$.desFitOn())
        return()
      opts <- self$options
      selected <- private$.asChr(opts$fit)
      for (key in names(private$.fitLabels))
        if (key %in% selected)
          res$ModelFit$addRow(rowKey = key, values = list(Index = private$.fitLabels[[key]]))
      stats <- private$.itemFitDisplayStats()
      rows <- function(tab) {
        for (item in private$.fitItemNames())
          for (k in seq_along(stats))
            tab$addRow(rowKey = private$.itemFitRowKey(item, stats[k]), values = private$.itemFitLabelValues(item, k, stats[k]))
      }
      if (private$.desMgOn()) {
        array <- res$ItemFitG
        if (length(array$items) == 0)
          for (g in private$.desGroupLevels())
            array$addItem(key = g)
        private$.desEachGroup(function(g, gm) rows(private$.res()$ItemFit))
      } else {
        rows(res$ItemFit)
      }
      for (key in private$.relFitSelected())
        res$RelativeFit$addRow(rowKey = key, values = list(Index = private$.relFitLabels[[key]]))
    },

    .desFillFit = function(model, st = NULL) {
      if (!private$.desFitOn() || is.null(model)) {
        private$.desShow(FALSE)
        return()
      }
      try(private$.fillModelFit(model), silent = TRUE)
      try(private$.fillRelativeFit(model), silent = TRUE)
      if (private$.desMgOn())
        try(private$.desEachGroup(function(g, gm) if (!is.null(gm)) private$.fillItemFit(gm), st), silent = TRUE)
      else
        try(private$.fillItemFit(model), silent = TRUE)
      private$.desShow(TRUE)
    },

    .run = function() {
      if (!private$.itemsReady())
        return()
      private$.appMessage(NULL)
      res <- self$results
      o <- self$options
      res$desItems$setNote("none", NULL)
      prep <- private$.desPrepare()
      if (!is.null(prep$problem)) {
        private$.desEmpty()
        private$.appMessage(prep$problem)
        return()
      }
      if (isTRUE(prep$base)) {
        private$.desEmpty()
        private$.desBase(prep)
        return()
      }
      st <- private$.desModel(prep)
      if (!identical(st$status, "ok"))
        jmvcore::reject("The model could not be estimated: {why}", why = st$why)
      ex <- st$ex; tot <- st$tot
      ds <- st$ds; fm <- st$fm
      design <- fm$design
      mixed <- isTRUE(st$mixed)
      level <- if (is.null(o$ci_level) || !is.finite(o$ci_level)) 0.95 else o$ci_level / 100
      group_name <- if (prep$grouped) private$.desGroupVar() else "Group"
      groups <- if (prep$grouped) prep$groups else character()
      fmt <- private$.appFmt
      kept <- ds$kept

      msgs <- character()
      if (!isTRUE(ex$converged))
        msgs <- c(msgs, sprintf("The estimation did not converge within %d iterations: the results are provisional. Raise the number of iterations (Technical specifications)%s.",
                                as.integer(o$iter), if (mixed) " or simplify the model (fewer random slopes or interactions)" else ""))
      if (isTRUE(prep$ig) && prep$grouped && !isTRUE(st$igdev) && is.null(st$ig_failed))
        msgs <- c(msgs, "The random slope of the group across items (person-level model) was left out: it could not be estimated together with random slopes of design variables.")
      if (!is.null(st$ig_failed))
        msgs <- c(msgs, sprintf("The model with the random slope of the group across items (person-level model) could not be estimated (%s): it was fitted without it.", st$ig_failed))
      if (isTRUE(st$fixcov))
        msgs <- c(msgs, "The estimation failed with the correlation between the random intercept and the random slopes free: the model was fitted with that correlation fixed at 0.")
      lost <- setdiff(prep$spec$slopes, which(vapply(seq_along(self$options$des_vars), function(k) desVarCol(k) %in% fm$slopes, TRUE)))
      lost <- intersect(lost, kept)
      if (length(lost))
        msgs <- c(msgs, sprintf("A random slope is possible for a variable of the type scale only: %s %s no random slope.",
                                paste0("\u201c", vapply(lost, function(k) ds$info[[desVarCol(k)]]$name, ""), "\u201d", collapse = ", "), if (length(lost) > 1L) "have" else "has"))
      if (!mixed && !identical(private$.desEstimator(TRUE), as.character(o$estimator)))
        msgs <- c(msgs, sprintf("mirt gives standard errors for a model with design variables only with the EM and QMCEM algorithms: the model was estimated with EM instead of %s.", as.character(o$estimator)))
      if (!isTRUE(ex$has_se))
        msgs <- c(msgs, "The standard errors of the estimates could not be computed: the tests and intervals are missing.")
      if (mixed) {
        rt0 <- desRandomTable(ex, ds$info, fm$rs)
        unreliable <- any(rt0$variances$variance > 4, na.rm = TRUE) || any(abs(rt0$correlations$r) > 1.0001, na.rm = TRUE) ||
          (isTRUE(ex$has_se) && (anyNA(ex$random$se) || anyNA(ex$coef$se)))
        if (unreliable)
          msgs <- c(msgs, paste0("The random effects could not be estimated reliably (a variance that is far too large, a correlation beyond 1, or missing standard errors): ",
                                 "the data do not support so many random effects. Take out a random slope (of a design variable or of the group), or use more items, and distrust the standard errors."))
      }
      if (length(msgs))
        private$.appMessage(paste(msgs, collapse = " "))

      tabs <- desFixedTable(ex, ds$info, group_name, groups, level, design, fm, df2 = length(prep$items) - nrow(ex$coef), r2 = st$r2, mixed = mixed)
      clean <- function(tab) lapply(seq_len(nrow(tab)), function(i) { r <- as.list(tab[i, ]); r[!vapply(r, is.na, TRUE)] })
      private$.appRows(res$desFixed, clean(tabs$fixed))
      private$.appRows(res$desOverall, if (is.null(tabs$overall)) list() else clean(tabs$overall))
      private$.appRows(res$desOmnibus, if (is.null(tabs$omnibus)) list() else clean(tabs$omnibus))
      res$desFixed$setNote("se", if (isTRUE(ex$psd_fixed)) "The covariance matrix of the estimates was not positive definite and was adjusted (its negative eigenvalues were set to about 0): read the standard errors as approximate." else NULL)
      res$desFixed$setNote("notes", if (length(ds$notes)) paste(ds$notes, collapse = " ") else NULL)
      anydec <- any(vapply(kept, function(k) isTRUE(ds$info[[desVarCol(k)]]$decomp), TRUE))
      res$desOverall$setNote("what", NULL)
      res$desOmnibus$setNote("what", NULL)

      if (mixed) {
        rt <- desRandomTable(ex, ds$info, fm$rs)
        private$.appRows(res$desRandom, lapply(seq_len(nrow(rt$variances)), function(i) as.list(rt$variances[i, ])))
        res$desRandom$setNote("cor", if (nrow(rt$correlations))
          paste(sprintf("%s: %s.", rt$correlations$component, vapply(rt$correlations$r, fmt, "")), collapse = " ") else NULL)
        res$desRandom$setNote("what", NULL)
      } else {
        private$.appRows(res$desRandom, list())
      }

      if (!is.null(tot)) {
        private$.desItemsFill(tot$item, if (prep$grouped) as.character(tot$form) else rep("", nrow(tot)), tot$a, tot$d)
        res$desItems$setNote("pred", if (mixed && !all(tot$random)) "The deviations of the items could not be predicted: the predicted values are the fixed effects only." else NULL)
      } else {
        private$.appRows(res$desItems, list())
      }

      private$.desFillFit(st$model, st)
      res$desRandom$setVisible(mixed)

      if (!is.null(tot)) {
        r2 <- if (!is.null(tabs$overall) && is.finite(tabs$overall$r2[1L])) tabs$overall$r2[1L] else NA_real_
        res$des_var_plot$setState(list(x = tot$d_fixed, y = tot$d_obs, group = if (prep$grouped) match(as.character(tot$form), groups) else rep(1L, nrow(tot)),
                                       groups = if (prep$grouped) groups else "all", grouped = prep$grouped, r2 = r2, mixed = mixed))
      } else {
        res$des_var_plot$setState(NULL)
      }
    },

    .des_var_plot = function(image, ...) {
      d <- private$.stateOf(image)
      if (is.null(d)) return(FALSE)
      if (!private$.needPackages("ggplot2")) return(TRUE)
      df <- data.frame(x = d$x, y = d$y, group = factor(d$groups[d$group], levels = d$groups))
      df <- df[is.finite(df$x) & is.finite(df$y), , drop = FALSE]
      lim <- range(c(df$x, df$y))
      grouped <- isTRUE(d$grouped) && length(d$groups) > 1
      p <- ggplot2::ggplot(df, ggplot2::aes(x = x, y = y)) +
        ggplot2::geom_abline(intercept = 0, slope = 1, colour = "black", linewidth = 0.8) +
        (if (grouped) ggplot2::geom_point(ggplot2::aes(colour = group), size = 2.6, alpha = 0.85)
         else ggplot2::geom_point(colour = private$.ggColour("curve"), size = 2.6, alpha = 0.85)) +
        (if (grouped) ggplot2::scale_colour_manual(name = "Group", values = private$.ggGroupColours(length(d$groups), "curve"))) +
        ggplot2::coord_cartesian(xlim = lim, ylim = lim) +
        ggplot2::labs(x = "Predictors", y = quote(italic(d))) +
        private$.ggTheme(legend = grouped)
      private$.ggDraw(p)
    }
  ))
)

jamirtFinalize(IRTDESClass)
